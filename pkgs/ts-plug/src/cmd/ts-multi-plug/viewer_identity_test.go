package main

import (
	"bufio"
	"context"
	"crypto/tls"
	"encoding/base64"
	"encoding/json"
	"flag"
	"fmt"
	"io"
	"net"
	"net/http"
	"strings"
	"sync"
	"testing"
	"time"

	"tailscale.com/client/tailscale/apitype"
	"tailscale.com/tailcfg"
)

func startTestHTTPSProxyWithWhoIs(t *testing.T, upstreamHandler http.Handler, whois whoisFunc) *testHTTPSProxy {
	t.Helper()

	upstreamLn, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	upstreamSrv := &http.Server{Handler: upstreamHandler}
	go upstreamSrv.Serve(upstreamLn)
	t.Cleanup(func() { upstreamSrv.Close() })

	portMap := NewPortMapFlag(443, 8080)
	if err := portMap.Set("443:" + upstreamLn.Addr().String()); err != nil {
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
