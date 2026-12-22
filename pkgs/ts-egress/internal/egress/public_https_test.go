package egress

import (
	"context"
	"crypto/tls"
	"crypto/x509"
	"errors"
	"io"
	"net"
	"net/http"
	"net/http/httptest"
	"net/netip"
	"strings"
	"sync/atomic"
	"testing"
	"time"

	"golang.org/x/net/dns/dnsmessage"

	"github.com/ramblurr/nixcfg/pkgs/ts-egress/internal/policy"
)

const (
	pilotSwampSecret = "swamp-api-secret-value"
	pilotHTTPGrant   = `{
		"http": [
			{
				"hosts": ["swamp.example"],
				"ports": [443],
				"methods": ["GET"],
				"paths": ["/api/whoami"],
				"credentials": [
					{
						"name": "SWAMP_API_KEY",
						"secret": "literal:` + pilotSwampSecret + `",
						"inject": {"header": "X-Api-Key", "format": "{secret}"}
					}
				]
			}
		],
		"dns": {"allow": "rules"}
	}`
	pilotWildcardGrant = `{
		"tls": [{"hosts": ["*"], "ports": [443]}],
		"deny": {
			"cidrs": [
				"0.0.0.0/8",
				"10.0.0.0/8",
				"100.64.0.0/10",
				"127.0.0.0/8",
				"169.254.0.0/16",
				"172.16.0.0/12",
				"192.168.0.0/16",
				"198.18.0.0/15",
				"224.0.0.0/4",
				"240.0.0.0/4",
				"203.0.113.206/32",
				"2001:db8:e3ac::/48",
				"64:ff9b::/96",
				"64:ff9b:1::/48",
				"2002::/16"
			],
			"hosts": [
				"*.home.example",
				"*.work.example",
				"nix-cache.moot.example",
				"*.home.arpa",
				"*.in-addr.arpa",
				"*.ip6.arpa",
				"*.tailnet.example",
				"*.local",
				"*.internal"
			]
		},
		"dns": {"allow": "rules"}
	}`
)

// fakeDualResolver answers A and AAAA queries from records and counts calls.
func fakeDualResolver(t *testing.T, records map[string]netip.Addr) (string, *atomic.Int32) {
	t.Helper()
	pc, err := net.ListenPacket("udp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { pc.Close() })
	ln, err := net.Listen("tcp", pc.LocalAddr().String())
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { ln.Close() })
	var calls atomic.Int32
	respond := func(msg []byte) []byte {
		calls.Add(1)
		var p dnsmessage.Parser
		h, _ := p.Start(msg)
		q, _ := p.Question()
		b := dnsmessage.NewBuilder(nil, dnsmessage.Header{ID: h.ID, Response: true})
		_ = b.StartQuestions()
		_ = b.Question(q)
		_ = b.StartAnswers()
		if addr, ok := records[q.Name.String()]; ok {
			hdr := dnsmessage.ResourceHeader{Name: q.Name, Class: dnsmessage.ClassINET, TTL: 60}
			if addr.Is4() && q.Type == dnsmessage.TypeA {
				_ = b.AResource(hdr, dnsmessage.AResource{A: addr.As4()})
			}
			if addr.Is6() && q.Type == dnsmessage.TypeAAAA {
				_ = b.AAAAResource(hdr, dnsmessage.AAAAResource{AAAA: addr.As16()})
			}
		}
		resp, _ := b.Finish()
		return resp
	}
	go func() {
		buf := make([]byte, 1500)
		for {
			n, from, err := pc.ReadFrom(buf)
			if err != nil {
				return
			}
			_, _ = pc.WriteTo(respond(buf[:n]), from)
		}
	}()
	go func() {
		for {
			c, err := ln.Accept()
			if err != nil {
				return
			}
			go func() {
				defer c.Close()
				for {
					msg, err := readTCPMsg(c)
					if err != nil || writeTCPMsg(c, respond(msg)) != nil {
						return
					}
				}
			}()
		}
	}()
	return pc.LocalAddr().String(), &calls
}

func runPipeTCP(t *testing.T, s *Server, dst string, fn func(net.Conn)) {
	t.Helper()
	ap := netip.MustParseAddrPort(dst)
	client, server := net.Pipe()
	done := make(chan struct{})
	go func() {
		defer close(done)
		s.handleTCP(context.Background(), addrConn{
			Conn:   server,
			local:  net.TCPAddrFromAddrPort(ap),
			remote: &net.TCPAddr{IP: net.ParseIP("100.100.1.1"), Port: 42000},
		})
	}()
	fn(client)
	_ = client.Close()
	<-done
}

func newNamedTLSServer(t *testing.T, host string, h http.Handler) (*httptest.Server, *x509.CertPool) {
	t.Helper()
	leaves, roots := testCA(t)
	cert, err := leaves.For(host)
	if err != nil {
		t.Fatal(err)
	}
	srv := httptest.NewUnstartedServer(h)
	srv.TLS = &tls.Config{Certificates: []tls.Certificate{*cert}}
	srv.StartTLS()
	t.Cleanup(srv.Close)
	return srv, roots
}

func TestPublicHTTPSRuntimeAllowAndAudit(t *testing.T) {
	upstream, roots := newNamedTLSServer(t, "public.example.org", http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		_, _ = io.WriteString(w, "public-ok")
	}))

	s, ab := newServer(whoWith(pilotHTTPGrant, pilotWildcardGrant), "127.0.0.1:1")
	var dialed string
	s.Dial = func(*Caller) DialFunc {
		return func(ctx context.Context, network, address string) (net.Conn, error) {
			dialed = address
			return (&net.Dialer{}).DialContext(ctx, network, upstream.Listener.Addr().String())
		}
	}

	runPipeTCP(t, s, "140.82.112.3:443", func(c net.Conn) {
		_ = c.SetDeadline(time.Now().Add(5 * time.Second))
		tr := &http.Transport{
			DialContext:     func(context.Context, string, string) (net.Conn, error) { return c, nil },
			TLSClientConfig: &tls.Config{ServerName: "public.example.org", RootCAs: roots},
		}
		defer tr.CloseIdleConnections()
		res, err := (&http.Client{Transport: tr}).Get("https://public.example.org/check")
		if err != nil {
			t.Fatalf("public GET failed: %v", err)
		}
		body, _ := io.ReadAll(res.Body)
		res.Body.Close()
		if string(body) != "public-ok" {
			t.Fatalf("body = %q, want public-ok", body)
		}
	})

	if dialed != "public.example.org:443" {
		t.Fatalf("dialed = %q, want public.example.org:443", dialed)
	}
	lines := ab.lines(t)
	if len(lines) != 1 {
		t.Fatalf("audit lines = %d, want 1", len(lines))
	}
	if lines[0]["verdict"] != "passthrough" || lines[0]["sni"] != "public.example.org" || lines[0]["rule"] != "g1.tls0" {
		t.Fatalf("audit = %v", lines[0])
	}
}

func TestPublicHTTPSRuntimeDNSRebindBlockedByDialControl(t *testing.T) {
	cases := []struct {
		name   string
		host   string
		target netip.Addr
		reason policy.Reason
	}{
		{"this-network 0/8", "rebind-zero.example", netip.MustParseAddr("0.1.2.3"), policy.ReasonFloor},
		{"lan ipv4", "rebind-lan.example", netip.MustParseAddr("10.9.4.10"), policy.ReasonDenyCIDR},
		{"loopback ipv4", "rebind-lo.example", netip.MustParseAddr("127.0.0.1"), policy.ReasonFloor},
		{"metadata ipv4", "rebind-meta.example", netip.MustParseAddr("169.254.169.254"), policy.ReasonFloor},
		{"tailnet ipv4", "rebind-ts.example", netip.MustParseAddr("100.73.219.1"), policy.ReasonFloor},
		{"benchmarking 198.18/15", "rebind-bench.example", netip.MustParseAddr("198.18.0.1"), policy.ReasonDenyCIDR},
		{"multicast 224/4", "rebind-mcast.example", netip.MustParseAddr("224.0.0.1"), policy.ReasonFloor},
		{"reserved 240/4", "rebind-rsvd.example", netip.MustParseAddr("240.0.0.1"), policy.ReasonDenyCIDR},
		{"household wan ipv4", "rebind-wan.example", netip.MustParseAddr("203.0.113.206"), policy.ReasonDenyCIDR},
		{"household ipv6", "rebind-v6.example", netip.MustParseAddr("2001:db8:e3ac:4::1"), policy.ReasonDenyCIDR},
		{"nat64 ipv6", "rebind-nat64.example", netip.MustParseAddr("64:ff9b::10.9.4.10"), policy.ReasonDenyCIDR},
	}

	records := make(map[string]netip.Addr, len(cases))
	for _, tc := range cases {
		records[tc.host+"."] = tc.target
	}
	resolver, _ := fakeDualResolver(t, records)

	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			s, ab := newServer(whoWith(pilotWildcardGrant), resolver)
			// Do not override s.Dial: exercise real outboundDialer + Floor.DialControl.
			runPipeTCP(t, s, "140.82.112.3:443", func(c net.Conn) {
				_ = c.SetDeadline(time.Now().Add(3 * time.Second))
				err := tls.Client(c, &tls.Config{ServerName: tc.host}).Handshake()
				if err == nil {
					t.Fatalf("rebound TLS handshake to %s (%s) unexpectedly succeeded", tc.host, tc.target)
				}
			})
			lines := ab.lines(t)
			if len(lines) != 1 {
				t.Fatalf("audit lines = %d, want 1: %v", len(lines), lines)
			}
			if lines[0]["verdict"] != "deny" || lines[0]["reason"] != string(tc.reason) || lines[0]["sni"] != tc.host {
				t.Fatalf("audit = %v, want deny/%s for %s", lines[0], tc.reason, tc.host)
			}
		})
	}
}

func TestPublicHTTPSRuntimeHTTPPrecedenceAndSecretScrub(t *testing.T) {
	var upstreamHits atomic.Int32
	upstream, upstreamRoots := newNamedTLSServer(t, "swamp.example", http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		upstreamHits.Add(1)
		w.Header().Set("X-Echo-Key", r.Header.Get("X-Api-Key"))
		_, _ = io.WriteString(w, "seen="+r.Header.Get("X-Api-Key"))
	}))

	leaves, tenantRoots := testCA(t)

	s, ab := newServer(whoWith(pilotHTTPGrant, pilotWildcardGrant), "127.0.0.1:1")
	s.Decrypter = &HTTPDecrypter{
		Leaves:  leaves,
		Secrets: fakeSecrets{},
		RootCAs: upstreamRoots,
		Audit:   s.Audit,
	}
	s.Dial = func(*Caller) DialFunc {
		return func(ctx context.Context, network, _ string) (net.Conn, error) {
			return (&net.Dialer{}).DialContext(ctx, network, upstream.Listener.Addr().String())
		}
	}

	doReq := func(method, path string, withPlaceholder bool) (*http.Response, string) {
		t.Helper()
		var res *http.Response
		var body string
		runPipeTCP(t, s, "140.82.112.3:443", func(c net.Conn) {
			_ = c.SetDeadline(time.Now().Add(5 * time.Second))
			tr := &http.Transport{
				DialContext:     func(context.Context, string, string) (net.Conn, error) { return c, nil },
				TLSClientConfig: &tls.Config{ServerName: "swamp.example", RootCAs: tenantRoots},
			}
			defer tr.CloseIdleConnections()
			req, _ := http.NewRequest(method, "https://swamp.example"+path, nil)
			if withPlaceholder {
				req.Header.Set("X-Api-Key", policy.PlaceholderPrefix+"SWAMP_API_KEY")
			}
			var err error
			res, err = (&http.Client{Transport: tr}).Do(req)
			if err != nil {
				t.Fatalf("%s %s: %v", method, path, err)
			}
			b, _ := io.ReadAll(res.Body)
			res.Body.Close()
			body = string(b)
		})
		return res, body
	}

	// Allowed GET /api/whoami injects the secret and scrubs echoed response headers.
	res, body := doReq("GET", "/api/whoami", true)
	if res.StatusCode != http.StatusOK || body != "seen="+pilotSwampSecret {
		t.Fatalf("allowed request got status=%d body=%q", res.StatusCode, body)
	}
	if got := res.Header.Get("X-Echo-Key"); got != policy.PlaceholderPrefix+"SWAMP_API_KEY" {
		t.Fatalf("echoed header was not scrubbed: %q", got)
	}

	// Disallowed method and path on the same host are still refused with 403 despite wildcard tls.
	for _, tc := range []struct {
		method, path string
	}{
		{"POST", "/api/whoami"},
		{"GET", "/api/other"},
	} {
		res, _ := doReq(tc.method, tc.path, false)
		if res.StatusCode != http.StatusForbidden {
			t.Fatalf("%s %s status = %d, want 403", tc.method, tc.path, res.StatusCode)
		}
	}
	if upstreamHits.Load() != 1 {
		t.Fatalf("upstream saw %d requests, want 1", upstreamHits.Load())
	}
	if strings.Contains(ab.buf.String(), pilotSwampSecret) {
		t.Fatal("secret leaked into audit log")
	}
}

func TestPublicHTTPSRuntimeDNSExclusions(t *testing.T) {
	resolver, calls := fakeDualResolver(t, map[string]netip.Addr{
		"shop.example.org.":       netip.MustParseAddr("140.82.112.3"),
		"dav.home.example.":       netip.MustParseAddr("10.9.4.17"),
		"10.4.9.10.in-addr.arpa.": netip.MustParseAddr("10.9.4.10"),
	})
	s, ab := newServer(whoWith(pilotWildcardGrant), resolver)

	ask := func(name string) dnsmessage.Message {
		t.Helper()
		client, server := net.Pipe()
		defer client.Close()
		done := make(chan struct{})
		go func() {
			defer close(done)
			s.handleTCP(context.Background(), addrConn{
				Conn:   server,
				local:  &net.TCPAddr{IP: net.ParseIP("1.1.1.1"), Port: 53},
				remote: &net.TCPAddr{IP: net.ParseIP("100.100.1.1"), Port: 42001},
			})
		}()
		_ = client.SetDeadline(time.Now().Add(3 * time.Second))
		if err := writeTCPMsg(client, query(t, name)); err != nil {
			t.Fatal(err)
		}
		resp, err := readTCPMsg(client)
		if err != nil {
			t.Fatal(err)
		}
		_ = client.Close()
		<-done
		var m dnsmessage.Message
		if err := m.Unpack(resp); err != nil {
			t.Fatal(err)
		}
		return m
	}

	if m := ask("shop.example.org."); m.Header.RCode != dnsmessage.RCodeSuccess {
		t.Fatalf("public DNS rcode = %v, want NOERROR", m.Header.RCode)
	}
	if calls.Load() != 1 {
		t.Fatalf("upstream calls after public query = %d, want 1", calls.Load())
	}

	for _, denied := range []string{
		"dav.home.example.",
		"hooks.work.example.",
		"nix-cache.moot.example.",
		"10.4.9.10.in-addr.arpa.",
		"moot-broker.tailnet.example.",
	} {
		if m := ask(denied); m.Header.RCode != dnsmessage.RCodeRefused {
			t.Errorf("%s: rcode = %v, want REFUSED", denied, m.Header.RCode)
		}
	}
	if calls.Load() != 1 {
		t.Fatalf("denied DNS queries reached upstream resolver: calls = %d", calls.Load())
	}
	var denyHostCount int
	for _, l := range ab.lines(t) {
		if l["verdict"] == "deny" && l["reason"] == string(policy.ReasonDenyHost) {
			denyHostCount++
		}
	}
	if denyHostCount != 5 {
		t.Fatalf("deny-host DNS audit count = %d, want 5", denyHostCount)
	}
}

func TestPublicHTTPSRuntimeFailClosed(t *testing.T) {
	for name, tc := range map[string]struct {
		who    WhoIser
		reason policy.Reason
	}{
		"whois error":   {&fakeWho{err: errors.New("whois down")}, policy.ReasonNoIdentity},
		"no caps":       {whoWith(), policy.ReasonNoCaps},
		"invalid grant": {whoWith(pilotWildcardGrant, `{"tls":[{"hosts":["*"],"ports":[443],"bad":true}]}`), policy.ReasonBadPolicy},
	} {
		t.Run(name, func(t *testing.T) {
			var dialed atomic.Int32
			s, ab := newServer(tc.who, "127.0.0.1:1")
			s.Dial = func(*Caller) DialFunc {
				return func(context.Context, string, string) (net.Conn, error) {
					dialed.Add(1)
					return nil, errors.New("should not dial")
				}
			}
			runPipeTCP(t, s, "140.82.112.3:443", func(c net.Conn) {
				_ = c.SetDeadline(time.Now().Add(2 * time.Second))
				_ = tls.Client(c, &tls.Config{ServerName: "public.example.org"}).Handshake()
			})
			if dialed.Load() != 0 {
				t.Fatalf("fail-closed case dialed upstream %d times", dialed.Load())
			}
			lines := ab.lines(t)
			if len(lines) != 1 || lines[0]["verdict"] != "deny" || lines[0]["reason"] != string(tc.reason) {
				t.Fatalf("audit = %v, want deny/%s", lines, tc.reason)
			}
		})
	}
}
