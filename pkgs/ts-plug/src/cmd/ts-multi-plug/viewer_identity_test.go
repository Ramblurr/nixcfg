package main

import (
	"bufio"
	"context"
	"crypto/tls"
	"encoding/base64"
	"encoding/binary"
	"encoding/json"
	"flag"
	"fmt"
	"io"
	"net"
	"net/http"
	"os"
	"strings"
	"sync"
	"testing"
	"time"

	"tailscale.com/client/tailscale/apitype"
	"tailscale.com/tailcfg"
)

func startTestHTTPSProxyToUpstream(t *testing.T, upstreamAddr string, whois whoisFunc) *testHTTPSProxy {
	t.Helper()

	portMap := NewPortMapFlag(443, 8080)
	if err := portMap.Set("443:" + upstreamAddr); err != nil {
		t.Fatal(err)
	}
	proxy := createReverseProxy(portMap, whois)

	cert, pool := newTestCertificate(t)
	frontLn, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}

	ctx, cancel := context.WithCancel(context.Background())
	srv := newHTTPSServer(proxy, httpsTLSConfig(func(*tls.ClientHelloInfo) (*tls.Certificate, error) {
		return &cert, nil
	}))
	errCh := make(chan error, 1)
	go func() {
		errCh <- serveHTTPS(ctx, srv, frontLn, true)
	}()
	t.Cleanup(func() {
		cancel()
		if err := <-errCh; err != nil {
			t.Errorf("serveHTTPS returned error: %v", err)
		}
	})

	addr := frontLn.Addr().String()
	return &testHTTPSProxy{
		addr: addr,
		url:  "https://" + addr,
		pool: pool,
	}
}

func startTestHTTPSProxyWithWhoIs(t *testing.T, upstreamHandler http.Handler, whois whoisFunc) *testHTTPSProxy {
	t.Helper()

	upstreamLn, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	upstreamSrv := &http.Server{Handler: upstreamHandler}
	go upstreamSrv.Serve(upstreamLn)
	t.Cleanup(func() { upstreamSrv.Close() })

	return startTestHTTPSProxyToUpstream(t, upstreamLn.Addr().String(), whois)
}

func TestViewerReverseProxyIdentityAndUpgrade(t *testing.T) {
	const ownerLogin = "casey@example.com"
	const viewerHost = "wright-casey-browser.example.ts.net"

	var (
		mu       sync.Mutex
		observed http.Header
		obsHost  string
	)
	recordRequest := func(r *http.Request) {
		mu.Lock()
		defer mu.Unlock()
		observed = r.Header.Clone()
		obsHost = r.Host
	}
	lastObserved := func() (string, http.Header) {
		mu.Lock()
		defer mu.Unlock()
		return obsHost, observed.Clone()
	}

	backend := http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		recordRequest(r)
		if r.URL.Path == "/api/status" {
			w.Header().Set("Content-Type", "application/json")
			if r.Header.Get("Tailscale-User-Login") != ownerLogin {
				w.WriteHeader(http.StatusForbidden)
			}
			_ = json.NewEncoder(w).Encode(map[string]any{
				"login": r.Header.Get("Tailscale-User-Login"),
			})
			return
		}
		if r.URL.Path == "/api/websockets" {
			if r.Header.Get("Tailscale-User-Login") != ownerLogin {
				http.Error(w, "forbidden", http.StatusForbidden)
				return
			}
			if !strings.EqualFold(r.Header.Get("Upgrade"), "websocket") {
				http.Error(w, "expected websocket upgrade", http.StatusBadRequest)
				return
			}
			hj, ok := w.(http.Hijacker)
			if !ok {
				http.Error(w, "hijack unsupported", http.StatusInternalServerError)
				return
			}
			conn, rw, err := hj.Hijack()
			if err != nil {
				return
			}
			defer conn.Close()
			key := r.Header.Get("Sec-WebSocket-Key")
			fmt.Fprintf(rw, "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: %s\r\n\r\n", wsAcceptKey(key))
			if err := rw.Flush(); err != nil {
				return
			}
			op, msg, err := readWSFrame(rw)
			if err != nil {
				return
			}
			_ = writeWSFrame(rw, op, append([]byte("viewer-ok: "), msg...), false)
			_ = rw.Flush()
			return
		}
		http.NotFound(w, r)
	})

	cases := []struct {
		name         string
		whois        whoisFunc
		wantLogin    string
		wantName     string
		wantTags     string
		wantNodeName string
		wantHTTPCode int
		wantWSCode   int
	}{
		{
			name: "owner_untagged",
			whois: func(context.Context, string) (*apitype.WhoIsResponse, error) {
				return &apitype.WhoIsResponse{
					Node: &tailcfg.Node{Name: "pixel-casey.example.ts.net."},
					UserProfile: &tailcfg.UserProfile{
						LoginName:     ownerLogin,
						DisplayName:   "Casey",
						ProfilePicURL: "https://example.invalid/casey.png",
					},
				}, nil
			},
			wantLogin:    ownerLogin,
			wantName:     "Casey",
			wantTags:     "",
			wantNodeName: "pixel-casey.example.ts.net",
			wantHTTPCode: http.StatusOK,
			wantWSCode:   http.StatusSwitchingProtocols,
		},
		{
			name: "wrong_member_untagged",
			whois: func(context.Context, string) (*apitype.WhoIsResponse, error) {
				return &apitype.WhoIsResponse{
					Node: &tailcfg.Node{Name: "pixel-viki.example.ts.net."},
					UserProfile: &tailcfg.UserProfile{
						LoginName:     "viki@example.com",
						DisplayName:   "Viki",
						ProfilePicURL: "https://example.invalid/viki.png",
					},
				}, nil
			},
			wantLogin:    "viki@example.com",
			wantName:     "Viki",
			wantTags:     "",
			wantNodeName: "pixel-viki.example.ts.net",
			wantHTTPCode: http.StatusForbidden,
			wantWSCode:   http.StatusForbidden,
		},
		{
			name: "tagged_node_has_empty_user_login",
			whois: func(context.Context, string) (*apitype.WhoIsResponse, error) {
				return &apitype.WhoIsResponse{
					Node: &tailcfg.Node{
						Name: "wright-casey.example.ts.net.",
						Tags: []string{"tag:moot-wright", "tag:moot-homestead", "tag:wright-casey"},
					},
					UserProfile: &tailcfg.UserProfile{
						LoginName:   ownerLogin,
						DisplayName: "Should Not Leak",
					},
				}, nil
			},
			wantLogin:    "",
			wantName:     "",
			wantTags:     "tag:moot-wright,tag:moot-homestead,tag:wright-casey",
			wantNodeName: "wright-casey.example.ts.net",
			wantHTTPCode: http.StatusForbidden,
			wantWSCode:   http.StatusForbidden,
		},
		{
			name: "whois_error_blanks_identity",
			whois: func(context.Context, string) (*apitype.WhoIsResponse, error) {
				return nil, io.EOF
			},
			wantLogin:    "",
			wantName:     "",
			wantTags:     "",
			wantNodeName: "",
			wantHTTPCode: http.StatusForbidden,
			wantWSCode:   http.StatusForbidden,
		},
	}

	prevNodeUsers := nodeUsers
	nodeUsers = nodeUserPolicy{}
	t.Cleanup(func() { nodeUsers = prevNodeUsers })

	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			p := startTestHTTPSProxyWithWhoIs(t, backend, tc.whois)

			checkHeaders := func(t *testing.T, kind string) {
				t.Helper()
				gotHost, got := lastObserved()
				if gotHost != viewerHost {
					t.Errorf("%s Host = %q, want %q", kind, gotHost, viewerHost)
				}
				if got.Get("X-Forwarded-Proto") != "https" {
					t.Errorf("%s X-Forwarded-Proto = %q, want https", kind, got.Get("X-Forwarded-Proto"))
				}
				if _, ok := got["Forwarded"]; ok {
					t.Errorf("%s Forwarded header leaked to upstream: %q", kind, got["Forwarded"])
				}
				if xff := got.Get("X-Forwarded-For"); xff == "203.0.113.9" || xff == "" {
					t.Errorf("%s X-Forwarded-For = %q, want caller IP not spoofed value", kind, xff)
				}
				for k, want := range map[string]string{
					"Tailscale-User-Login": tc.wantLogin,
					"Tailscale-User-Name":  tc.wantName,
					"Tailscale-Node-Tags":  tc.wantTags,
					"Tailscale-Node-Name":  tc.wantNodeName,
					"Tailscale-Node-User":  "",
				} {
					vs := got[k]
					if len(vs) != 1 || vs[0] != want {
						t.Errorf("%s %s = %q, want [%q]", kind, k, vs, want)
					}
				}
			}

			t.Run("http", func(t *testing.T) {
				c := &http.Client{
					Transport: &http.Transport{
						TLSClientConfig: &tls.Config{
							RootCAs:    p.pool,
							NextProtos: []string{"http/1.1"},
						},
					},
				}
				defer c.CloseIdleConnections()

				req, err := http.NewRequest(http.MethodGet, p.url+"/api/status", nil)
				if err != nil {
					t.Fatal(err)
				}
				req.Host = viewerHost
				req.Header.Add("Tailscale-User-Login", ownerLogin)
				req.Header.Add("Tailscale-User-Login", "extra-spoof@example.com")
				req.Header.Set("Tailscale-User-Name", "Spoofed")
				req.Header.Set("Tailscale-User-Profile-Pic", "https://evil.invalid/spoof.png")
				req.Header.Set("Tailscale-Node-Name", "spoofed.example.ts.net")
				req.Header.Set("Tailscale-Node-Tags", "tag:admin")
				req.Header.Set("Tailscale-Node-User", "casey")
				req.Header.Set("X-Forwarded-Proto", "http")
				req.Header.Set("X-Forwarded-For", "203.0.113.9")
				req.Header.Set("Forwarded", "for=203.0.113.9;proto=http")
				req.Header.Set("Connection", "Tailscale-User-Login, Tailscale-Node-Tags, X-Forwarded-Proto")

				resp, err := c.Do(req)
				if err != nil {
					t.Fatal(err)
				}
				defer resp.Body.Close()
				_, _ = io.ReadAll(resp.Body)

				if resp.StatusCode != tc.wantHTTPCode {
					t.Fatalf("HTTP status = %d, want %d", resp.StatusCode, tc.wantHTTPCode)
				}
				checkHeaders(t, "http")
			})

			t.Run("websocket_upgrade", func(t *testing.T) {
				conn, err := tls.Dial("tcp", p.addr, &tls.Config{
					RootCAs:    p.pool,
					NextProtos: []string{"http/1.1"},
				})
				if err != nil {
					t.Fatal(err)
				}
				defer conn.Close()
				conn.SetDeadline(time.Now().Add(5 * time.Second))

				key := base64.StdEncoding.EncodeToString([]byte("viewer-ws-key-12"))
				raw := strings.Join([]string{
					"GET /api/websockets HTTP/1.1",
					"Host: " + viewerHost,
					"Origin: https://" + viewerHost,
					"Upgrade: websocket",
					"Connection: Upgrade, Tailscale-User-Login, Tailscale-Node-Tags, X-Forwarded-Proto",
					"Sec-WebSocket-Key: " + key,
					"Sec-WebSocket-Version: 13",
					"Tailscale-User-Login: " + ownerLogin,
					"Tailscale-User-Name: Spoofed",
					"Tailscale-Node-Name: spoofed.example.ts.net",
					"Tailscale-Node-Tags: tag:admin",
					"Tailscale-Node-User: casey",
					"X-Forwarded-Proto: http",
					"X-Forwarded-For: 203.0.113.9",
					"Forwarded: for=203.0.113.9;proto=http",
					"",
					"",
				}, "\r\n")
				if _, err := io.WriteString(conn, raw); err != nil {
					t.Fatal(err)
				}

				br := bufio.NewReader(conn)
				upResp, err := http.ReadResponse(br, &http.Request{Method: http.MethodGet})
				if err != nil {
					t.Fatal(err)
				}
				if upResp.StatusCode != tc.wantWSCode {
					t.Fatalf("upgrade status = %d, want %d", upResp.StatusCode, tc.wantWSCode)
				}
				checkHeaders(t, "ws")

				if tc.wantWSCode == http.StatusSwitchingProtocols {
					if got, want := upResp.Header.Get("Sec-WebSocket-Accept"), wsAcceptKey(key); got != want {
						t.Fatalf("Sec-WebSocket-Accept = %q, want %q", got, want)
					}
					if err := writeWSFrame(conn, 0x1, []byte("selkies-frame"), true); err != nil {
						t.Fatal(err)
					}
					op, payload, err := readWSFrame(br)
					if err != nil {
						t.Fatal(err)
					}
					if op != 0x1 || string(payload) != "viewer-ok: selkies-frame" {
						t.Errorf("ws echo = (op=%d, %q), want (1, %q)", op, payload, "viewer-ok: selkies-frame")
					}
				}
			})
		})
	}
}

func TestViewerFlagsNeedNoExitOrProxy(t *testing.T) {
	mapping, enabled, skip := *flagHttps, *httpsEnable, *noDefaultHTTPS
	exitNode, resolver := *flagExitNode, *flagDNSResolver
	proxy, ssh, tags := *flagHTTPProxy, *flagSSHStdio, flagSSHAllowTags
	t.Cleanup(func() {
		*flagHttps, *httpsEnable, *noDefaultHTTPS = mapping, enabled, skip
		*flagExitNode, *flagDNSResolver = exitNode, resolver
		*flagHTTPProxy, *flagSSHStdio, flagSSHAllowTags = proxy, ssh, tags
	})

	*flagHttps = *NewPortMapFlag(443, 8080)
	*httpsEnable = false
	*noDefaultHTTPS = false
	*flagExitNode = ""
	*flagDNSResolver = ""
	*flagHTTPProxy = ""
	*flagSSHStdio = ""
	flagSSHAllowTags = nil

	if err := flag.CommandLine.Parse([]string{
		"-hostname", "wright-casey-browser",
		"-https-port", "443:10.77.0.2:3981",
		"-response-header-timeout", "0",
	}); err != nil {
		t.Fatal(err)
	}
	setListenerDefaults()
	if got, want := flagHttps.String(), "443:10.77.0.2:3981"; got != want {
		t.Fatalf("HTTPS listener = %q, want %q", got, want)
	}
	if _, err := parseDNSResolver(*flagExitNode, *flagDNSResolver); err != nil {
		t.Fatalf("parseDNSResolver failed for viewer mode: %v", err)
	}
}

func readViewerWSFrame(r io.Reader) (byte, []byte, error) {
	var hdr [2]byte
	if _, err := io.ReadFull(r, hdr[:]); err != nil {
		return 0, nil, err
	}
	opcode := hdr[0] & 0x0f
	masked := hdr[1]&0x80 != 0
	n := int(hdr[1] & 0x7f)
	switch n {
	case 126:
		var ext [2]byte
		if _, err := io.ReadFull(r, ext[:]); err != nil {
			return 0, nil, err
		}
		n = int(binary.BigEndian.Uint16(ext[:]))
	case 127:
		return 0, nil, fmt.Errorf("unexpected 64-bit payload length")
	}
	var maskKey [4]byte
	if masked {
		if _, err := io.ReadFull(r, maskKey[:]); err != nil {
			return 0, nil, err
		}
	}
	payload := make([]byte, n)
	if _, err := io.ReadFull(r, payload); err != nil {
		return 0, nil, err
	}
	if masked {
		for i := range payload {
			payload[i] ^= maskKey[i%4]
		}
	}
	return opcode, payload, nil
}

func TestViewerProxyAgainstRealGuestGate(t *testing.T) {
	upstream := os.Getenv("TS_PLUG_TEST_UPSTREAM")
	if upstream == "" {
		t.Skip("set TS_PLUG_TEST_UPSTREAM to exercise a live guest viewer gate")
	}
	viewerHost := os.Getenv("TS_PLUG_TEST_VIEWER_HOST")
	ownerLogin := os.Getenv("TS_PLUG_TEST_OWNER_LOGIN")
	wrongLogin := os.Getenv("TS_PLUG_TEST_WRONG_LOGIN")
	if viewerHost == "" || ownerLogin == "" || wrongLogin == "" {
		t.Fatal("TS_PLUG_TEST_VIEWER_HOST, TS_PLUG_TEST_OWNER_LOGIN, and TS_PLUG_TEST_WRONG_LOGIN are required")
	}
	viewerOrigin := "https://" + viewerHost
	phoneHost := strings.Replace(viewerHost, "-browser.", ".", 1)
	phoneOrigin := "https://" + phoneHost

	prevNodeUsers := nodeUsers
	prevRespTimeout := *flagResponseHeaderTimeout
	nodeUsers = nodeUserPolicy{}
	*flagResponseHeaderTimeout = 0
	t.Cleanup(func() {
		nodeUsers = prevNodeUsers
		*flagResponseHeaderTimeout = prevRespTimeout
	})

	ownerWhoIs := func(context.Context, string) (*apitype.WhoIsResponse, error) {
		return &apitype.WhoIsResponse{
			Node: &tailcfg.Node{Name: "pixel-owner.example.ts.net."},
			UserProfile: &tailcfg.UserProfile{
				LoginName:     ownerLogin,
				DisplayName:   "Owner",
				ProfilePicURL: "https://example.invalid/owner.png",
			},
		}, nil
	}

	if os.Getenv("TS_PLUG_TEST_EXPECT_BLOCKED") == "1" {
		p := startTestHTTPSProxyToUpstream(t, upstream, ownerWhoIs)
		c := &http.Client{
			Transport: &http.Transport{
				TLSClientConfig: &tls.Config{RootCAs: p.pool, NextProtos: []string{"http/1.1"}},
			},
		}
		defer c.CloseIdleConnections()
		req, err := http.NewRequest(http.MethodGet, p.url+"/", nil)
		if err != nil {
			t.Fatal(err)
		}
		req.Host = viewerHost
		req.Header.Set("Sec-Fetch-Site", "none")
		resp, err := c.Do(req)
		if err != nil {
			t.Fatal(err)
		}
		defer resp.Body.Close()
		if resp.StatusCode != http.StatusBadGateway {
			t.Fatalf("blocked sibling viewer status = %d, want 502", resp.StatusCode)
		}
		return
	}

	strippedHeaders := []string{
		"cookie",
		"authorization",
		"selkies-authorization",
		"proxy-authorization",
		"tailscale-user-login",
		"tailscale-user-name",
		"tailscale-user-profile-pic",
		"tailscale-node-name",
		"tailscale-node-tags",
		"tailscale-node-user",
		"x-forwarded-for",
		"x-forwarded-proto",
		"x-forwarded-host",
		"forwarded",
	}

	checkSecurityHeaders := func(t *testing.T, h http.Header, label string) {
		t.Helper()
		for k, want := range map[string]string{
			"Content-Security-Policy":      "frame-ancestors 'none'",
			"X-Frame-Options":              "DENY",
			"Referrer-Policy":              "no-referrer",
			"X-Content-Type-Options":       "nosniff",
			"Cross-Origin-Resource-Policy": "same-origin",
			"Cross-Origin-Opener-Policy":   "same-origin",
		} {
			if got := h.Get(k); got != want {
				t.Errorf("%s %s = %q, want %q", label, k, got, want)
			}
		}
		for _, bad := range []string{"Set-Cookie", "WWW-Authenticate"} {
			if got := h.Values(bad); len(got) != 0 {
				t.Errorf("%s leaked %s: %q", label, bad, got)
			}
		}
	}

	doHTTP := func(t *testing.T, p *testHTTPSProxy, proto, path, host, origin, secFetchSite string) (*http.Response, []byte) {
		t.Helper()
		tr := &http.Transport{
			TLSClientConfig: &tls.Config{
				RootCAs:    p.pool,
				NextProtos: []string{proto},
			},
			ForceAttemptHTTP2: proto == "h2",
		}
		c := &http.Client{Transport: tr}
		defer c.CloseIdleConnections()

		req, err := http.NewRequest(http.MethodGet, p.url+path, nil)
		if err != nil {
			t.Fatal(err)
		}
		req.Host = host
		req.Header.Set("Tailscale-User-Login", ownerLogin)
		req.Header.Set("Tailscale-Node-Tags", "")
		req.Header.Set("Cookie", "t3_session=forged-secret")
		req.Header.Set("Authorization", "Bearer forged-token")
		req.Header.Set("Selkies-Authorization", "Bearer forged-selkies")
		req.Header.Set("X-Forwarded-Proto", "http")
		req.Header.Set("X-Forwarded-For", "203.0.113.9")
		req.Header.Set("Forwarded", "for=203.0.113.9;proto=http")
		if proto == "http/1.1" {
			req.Header.Set("Connection", "Tailscale-User-Login, Tailscale-Node-Tags, X-Forwarded-Proto")
		}
		if origin != "" {
			req.Header.Set("Origin", origin)
		}
		if secFetchSite != "" {
			req.Header.Set("Sec-Fetch-Site", secFetchSite)
		}
		resp, err := c.Do(req)
		if err != nil {
			t.Fatal(err)
		}
		body, err := io.ReadAll(resp.Body)
		resp.Body.Close()
		if err != nil {
			t.Fatal(err)
		}
		return resp, body
	}

	doWS := func(t *testing.T, p *testHTTPSProxy, host, origin string, includeOrigin bool, sendText string) (int, http.Header, []string) {
		t.Helper()
		conn, err := tls.Dial("tcp", p.addr, &tls.Config{
			RootCAs:    p.pool,
			NextProtos: []string{"http/1.1"},
		})
		if err != nil {
			t.Fatal(err)
		}
		defer conn.Close()
		conn.SetDeadline(time.Now().Add(5 * time.Second))

		key := base64.StdEncoding.EncodeToString([]byte("real-gate-ws-key"))
		lines := []string{
			"GET /api/websockets HTTP/1.1",
			"Host: " + host,
			"Upgrade: websocket",
			"Connection: Upgrade, Tailscale-User-Login, Tailscale-Node-Tags, X-Forwarded-Proto",
			"Sec-WebSocket-Key: " + key,
			"Sec-WebSocket-Version: 13",
			"Sec-Fetch-Site: same-origin",
			"Tailscale-User-Login: " + ownerLogin,
			"Tailscale-Node-Tags: ",
			"Cookie: t3_session=forged-secret",
			"Authorization: Bearer forged-token",
			"Selkies-Authorization: Bearer forged-selkies",
			"X-Forwarded-Proto: http",
			"X-Forwarded-For: 203.0.113.9",
			"Forwarded: for=203.0.113.9;proto=http",
		}
		if includeOrigin {
			lines = append(lines, "Origin: "+origin)
		}
		lines = append(lines, "", "")
		if _, err := io.WriteString(conn, strings.Join(lines, "\r\n")); err != nil {
			t.Fatal(err)
		}

		br := bufio.NewReader(conn)
		upResp, err := http.ReadResponse(br, &http.Request{Method: http.MethodGet})
		if err != nil {
			t.Fatal(err)
		}
		var frames []string
		if upResp.StatusCode == http.StatusSwitchingProtocols {
			if got, want := upResp.Header.Get("Sec-WebSocket-Accept"), wsAcceptKey(key); got != want {
				t.Fatalf("Sec-WebSocket-Accept = %q, want %q", got, want)
			}
			_, connected, err := readViewerWSFrame(br)
			if err != nil {
				t.Fatal(err)
			}
			frames = append(frames, string(connected))
			if err := writeWSFrame(conn, 0x1, []byte(sendText), true); err != nil {
				t.Fatal(err)
			}
			op, reply, err := readViewerWSFrame(br)
			if err != nil {
				t.Fatal(err)
			}
			if op != 0x1 {
				t.Fatalf("ws reply opcode = %d, want 1", op)
			}
			frames = append(frames, string(reply))
		}
		return upResp.StatusCode, upResp.Header, frames
	}

	t.Run("owner_http2_http1_and_ws", func(t *testing.T) {
		p := startTestHTTPSProxyToUpstream(t, upstream, ownerWhoIs)

		for _, tc := range []struct {
			name  string
			proto string
			path  string
			site  string
		}{
			{name: "h2_root", proto: "h2", path: "/", site: "none"},
			{name: "h2_status", proto: "h2", path: "/api/status", site: "same-origin"},
			{name: "h1_status", proto: "http/1.1", path: "/api/status", site: "same-origin"},
		} {
			t.Run(tc.name, func(t *testing.T) {
				resp, body := doHTTP(t, p, tc.proto, tc.path, viewerHost, "", tc.site)
				if resp.StatusCode != http.StatusOK {
					t.Fatalf("status = %d, want 200 (body=%q)", resp.StatusCode, body)
				}
				if tc.proto == "h2" && resp.ProtoMajor != 2 {
					t.Fatalf("proto = %s, want HTTP/2", resp.Proto)
				}
				checkSecurityHeaders(t, resp.Header, tc.name)
				var echoed struct {
					Method  string              `json:"method"`
					Path    string              `json:"path"`
					Headers map[string][]string `json:"headers"`
				}
				if err := json.Unmarshal(body, &echoed); err != nil {
					t.Fatalf("unmarshal upstream echo: %v (%q)", err, body)
				}
				if got := echoed.Headers["host"]; len(got) != 1 || got[0] != viewerHost {
					t.Errorf("upstream Host = %q, want [%q]", got, viewerHost)
				}
				for _, bad := range strippedHeaders {
					if _, leaked := echoed.Headers[bad]; leaked {
						t.Errorf("upstream saw stripped header %q: %q", bad, echoed.Headers[bad])
					}
				}
			})
		}

		t.Run("ws_upgrade", func(t *testing.T) {
			code, hdrs, frames := doWS(t, p, viewerHost, viewerOrigin, true, "hello-real-gate")
			if code != http.StatusSwitchingProtocols {
				t.Fatalf("ws status = %d, want 101", code)
			}
			for _, bad := range []string{"Set-Cookie", "WWW-Authenticate"} {
				if got := hdrs.Values(bad); len(got) != 0 {
					t.Errorf("ws leaked %s: %q", bad, got)
				}
			}
			var meta struct {
				Path    string              `json:"path"`
				Headers map[string][]string `json:"headers"`
			}
			if err := json.Unmarshal([]byte(frames[0]), &meta); err != nil {
				t.Fatalf("unmarshal ws meta: %v (%q)", err, frames[0])
			}
			if meta.Path != "/api/websockets" {
				t.Errorf("ws path = %q, want /api/websockets", meta.Path)
			}
			if got := meta.Headers["host"]; len(got) != 1 || got[0] != viewerHost {
				t.Errorf("ws upstream Host = %q, want [%q]", got, viewerHost)
			}
			for _, bad := range strippedHeaders {
				if _, leaked := meta.Headers[bad]; leaked {
					t.Errorf("ws upstream saw stripped header %q: %q", bad, meta.Headers[bad])
				}
			}
			if frames[1] != "echo:hello-real-gate" {
				t.Errorf("ws echo = %q, want %q", frames[1], "echo:hello-real-gate")
			}
		})
	})

	identityDenials := []struct {
		name  string
		whois whoisFunc
	}{
		{
			name: "wrong_member_untagged",
			whois: func(context.Context, string) (*apitype.WhoIsResponse, error) {
				return &apitype.WhoIsResponse{
					Node: &tailcfg.Node{Name: "pixel-other.example.ts.net."},
					UserProfile: &tailcfg.UserProfile{
						LoginName:   wrongLogin,
						DisplayName: "Other",
					},
				}, nil
			},
		},
		{
			name: "tagged_node_with_owner_profile",
			whois: func(context.Context, string) (*apitype.WhoIsResponse, error) {
				return &apitype.WhoIsResponse{
					Node: &tailcfg.Node{
						Name: "wright-casey.example.ts.net.",
						Tags: []string{"tag:moot-wright", "tag:moot-homestead"},
					},
					UserProfile: &tailcfg.UserProfile{
						LoginName:   ownerLogin,
						DisplayName: "Tagged",
					},
				}, nil
			},
		},
		{
			name: "whois_error",
			whois: func(context.Context, string) (*apitype.WhoIsResponse, error) {
				return nil, io.EOF
			},
		},
	}

	for _, tc := range identityDenials {
		t.Run("deny_"+tc.name, func(t *testing.T) {
			p := startTestHTTPSProxyToUpstream(t, upstream, tc.whois)
			resp, _ := doHTTP(t, p, "http/1.1", "/", viewerHost, "", "none")
			if resp.StatusCode != http.StatusForbidden {
				t.Fatalf("HTTP status = %d, want 403", resp.StatusCode)
			}
			checkSecurityHeaders(t, resp.Header, tc.name+"/http")
			wsCode, wsHdrs, _ := doWS(t, p, viewerHost, viewerOrigin, true, "denied")
			if wsCode != http.StatusForbidden {
				t.Fatalf("WS status = %d, want 403", wsCode)
			}
			checkSecurityHeaders(t, wsHdrs, tc.name+"/ws")
		})
	}

	t.Run("deny_owner_bad_host_and_origin", func(t *testing.T) {
		p := startTestHTTPSProxyToUpstream(t, upstream, ownerWhoIs)
		for _, tc := range []struct {
			name          string
			host          string
			origin        string
			includeOrigin bool
		}{
			{name: "phone_host", host: phoneHost, origin: viewerOrigin, includeOrigin: true},
			{name: "host_with_port", host: viewerHost + ":443", origin: viewerOrigin, includeOrigin: true},
			{name: "phone_origin", host: viewerHost, origin: phoneOrigin, includeOrigin: true},
			{name: "evil_origin", host: viewerHost, origin: "https://evil.example", includeOrigin: true},
			{name: "missing_ws_origin", host: viewerHost, origin: "", includeOrigin: false},
		} {
			t.Run(tc.name, func(t *testing.T) {
				if tc.includeOrigin {
					resp, _ := doHTTP(t, p, "http/1.1", "/api/status", tc.host, tc.origin, "same-origin")
					if resp.StatusCode != http.StatusForbidden {
						t.Fatalf("HTTP status = %d, want 403", resp.StatusCode)
					}
					checkSecurityHeaders(t, resp.Header, tc.name+"/http")
				}
				wsCode, wsHdrs, _ := doWS(t, p, tc.host, tc.origin, tc.includeOrigin, "denied")
				if wsCode != http.StatusForbidden {
					t.Fatalf("WS status = %d, want 403", wsCode)
				}
				checkSecurityHeaders(t, wsHdrs, tc.name+"/ws")
			})
		}
	})
}
