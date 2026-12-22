package main

import (
	"bufio"
	"context"
	"crypto/ecdsa"
	"crypto/elliptic"
	"crypto/rand"
	"crypto/tls"
	"crypto/x509"
	"crypto/x509/pkix"
	"io"
	"math/big"
	"net"
	"net/http"
	"net/http/httptest"
	"net/netip"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"sync"
	"sync/atomic"
	"testing"
	"time"
)

func TestParsePeerHTTPS(t *testing.T) {
	for _, tc := range []struct {
		name, listen string
		ok           bool
	}{
		{"", "", true},
		{"app.example.ts.net", "unix:/run/app/peer.sock", true},
		{"app.example.ts.net", "", false},
		{"", "unix:/run/app/peer.sock", false},
		{"app.example.ts.net", "127.0.0.1:8080", false},
		{"app.example.ts.net", "unix:relative.sock", true}, // listenLocal refuses it at start
		{"app", "unix:/run/app/peer.sock", false},
		{"app.example.ts.net.", "unix:/run/app/peer.sock", false},
		{"app.example.ts.net:443", "unix:/run/app/peer.sock", false},
		{"https://app.example.ts.net", "unix:/run/app/peer.sock", false},
		{"100.64.0.1", "unix:/run/app/peer.sock", false},
	} {
		err := parsePeerHTTPS(tc.name, tc.listen)
		if (err == nil) != tc.ok {
			t.Errorf("parsePeerHTTPS(%q, %q) = %v, want ok=%v", tc.name, tc.listen, err, tc.ok)
		}
	}
}

// certFor returns a self-signed certificate for name and a pool that
// trusts it.
func certFor(t *testing.T, name string) (tls.Certificate, *x509.CertPool) {
	t.Helper()
	priv, err := ecdsa.GenerateKey(elliptic.P256(), rand.Reader)
	if err != nil {
		t.Fatal(err)
	}
	tmpl := &x509.Certificate{
		SerialNumber:          big.NewInt(1),
		Subject:               pkix.Name{CommonName: name},
		NotBefore:             time.Now().Add(-time.Hour),
		NotAfter:              time.Now().Add(time.Hour),
		KeyUsage:              x509.KeyUsageDigitalSignature | x509.KeyUsageCertSign,
		ExtKeyUsage:           []x509.ExtKeyUsage{x509.ExtKeyUsageServerAuth},
		BasicConstraintsValid: true,
		IsCA:                  true,
		DNSNames:              []string{name},
	}
	der, err := x509.CreateCertificate(rand.Reader, tmpl, tmpl, &priv.PublicKey, priv)
	if err != nil {
		t.Fatal(err)
	}
	leaf, err := x509.ParseCertificate(der)
	if err != nil {
		t.Fatal(err)
	}
	pool := x509.NewCertPool()
	pool.AddCert(leaf)
	return tls.Certificate{Certificate: [][]byte{der}, PrivateKey: priv, Leaf: leaf}, pool
}

// rawRequest writes req to the socket as is and returns the response.
func rawRequest(t *testing.T, socket, req string) (int, string) {
	t.Helper()
	conn, err := net.Dial("unix", socket)
	if err != nil {
		t.Fatal(err)
	}
	defer conn.Close()
	if _, err := io.WriteString(conn, req); err != nil {
		t.Fatal(err)
	}
	resp, err := http.ReadResponse(bufio.NewReader(conn), nil)
	if err != nil {
		t.Fatal(err)
	}
	defer resp.Body.Close()
	body, _ := io.ReadAll(resp.Body)
	return resp.StatusCode, string(body)
}

// hindsightPOST is the request @ramblurr/hindsight's node:http client
// writes to its socket: origin-form, Host localhost, Connection close.
func hindsightPOST(path, host, body string) string {
	return "POST " + path + " HTTP/1.1\r\n" +
		"Content-Type: application/json\r\n" +
		"Host: " + host + "\r\n" +
		"Connection: close\r\n" +
		"Content-Length: " + strconv.Itoa(len(body)) + "\r\n\r\n" + body
}

// onlyTo reports whether every dial went to dst. The transport keeps
// connections to the peer, so a request need not dial.
func onlyTo(dials []netip.AddrPort, dst netip.AddrPort) bool {
	return !slices.ContainsFunc(dials, func(d netip.AddrPort) bool { return d != dst })
}

type seenRequest struct {
	method, uri, host, sni, body string
	header                       http.Header
}

// tlsPeer serves HTTPS on a tailnet node's port 443 and records what
// reaches it.
type tlsPeer struct {
	accepted atomic.Int32
	mu       sync.Mutex
	seen     []seenRequest
}

func (p *tlsPeer) requests() []seenRequest {
	p.mu.Lock()
	defer p.mu.Unlock()
	return slices.Clone(p.seen)
}

func serveTLSPeer(t *testing.T, ln net.Listener, getCert func(*tls.ClientHelloInfo) (*tls.Certificate, error)) *tlsPeer {
	t.Helper()
	p := &tlsPeer{}
	counted := &countingListener{Listener: ln, n: &p.accepted}
	srv := &http.Server{
		Handler: http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
			body, _ := io.ReadAll(r.Body)
			p.mu.Lock()
			p.seen = append(p.seen, seenRequest{r.Method, r.RequestURI, r.Host, r.TLS.ServerName, string(body), r.Header.Clone()})
			p.mu.Unlock()
			w.Header().Set("Content-Type", "application/json")
			io.WriteString(w, `{"results":[]}`)
		}),
		TLSConfig: &tls.Config{GetCertificate: getCert},
	}
	go srv.ServeTLS(counted, "", "")
	t.Cleanup(func() { srv.Close() })
	return p
}

type countingListener struct {
	net.Listener
	n *atomic.Int32
}

func (l *countingListener) Accept() (net.Conn, error) {
	c, err := l.Listener.Accept()
	if err == nil {
		l.n.Add(1)
	}
	return c, err
}

// A -peer-https-listen socket sends a client's origin-form request to one
// netmap peer over verified TLS, and never dials anything else.
func TestPeerHTTPS(t *testing.T) {
	ctx, cancel := context.WithTimeout(context.Background(), 2*time.Minute)
	defer cancel()
	controlURL := startControl(t, nil).HTTPTestServer.URL

	plug, _ := startNode(t, ctx, controlURL, "plug")
	lc, err := plug.LocalClient()
	if err != nil {
		t.Fatal(err)
	}
	peer, peerIP := startNode(t, ctx, controlURL, "memory")
	other, otherIP := startNode(t, ctx, controlURL, "other")
	waitForPeer(t, ctx, lc, peerIP)
	waitForPeer(t, ctx, lc, otherIP)

	st, err := lc.Status(ctx)
	if err != nil {
		t.Fatal(err)
	}
	suffix := st.CurrentTailnet.MagicDNSSuffix
	peerName, otherName := "memory."+suffix, "other."+suffix

	// roots trusts both certificates, so the one for otherName fails only
	// on its name.
	peerCert, roots := certFor(t, peerName)
	wrongNameCert, _ := certFor(t, otherName)
	roots.AddCert(wrongNameCert.Leaf)

	var presentWrongName atomic.Bool
	peerLn, err := peer.Listen("tcp", ":443")
	if err != nil {
		t.Fatal(err)
	}
	memory := serveTLSPeer(t, peerLn, func(*tls.ClientHelloInfo) (*tls.Certificate, error) {
		if presentWrongName.Load() {
			return &wrongNameCert, nil
		}
		return &peerCert, nil
	})
	otherLn, err := other.Listen("tcp", ":443")
	if err != nil {
		t.Fatal(err)
	}
	otherPeer := serveTLSPeer(t, otherLn, func(*tls.ClientHelloInfo) (*tls.Certificate, error) {
		return &wrongNameCert, nil
	})

	var lanConns atomic.Int32
	lan := httptest.NewUnstartedServer(http.HandlerFunc(func(http.ResponseWriter, *http.Request) {}))
	lan.Config.ConnState = func(_ net.Conn, s http.ConnState) {
		if s == http.StateNew {
			lanConns.Add(1)
		}
	}
	lan.Start()
	defer lan.Close()

	netstack, err := newNetstackDial(plug)
	if err != nil {
		t.Fatal(err)
	}
	var dialsMu sync.Mutex
	var dials []netip.AddrPort
	dial := func(ctx context.Context, network string, dst netip.AddrPort) (net.Conn, error) {
		dialsMu.Lock()
		dials = append(dials, dst)
		dialsMu.Unlock()
		return netstack(ctx, network, dst)
	}
	takeDials := func() []netip.AddrPort {
		dialsMu.Lock()
		defer dialsMu.Unlock()
		out := dials
		dials = nil
		return out
	}

	failed := make(chan error, 1)
	start := func(name string, roots *x509.CertPool) string {
		socket := filepath.Join(t.TempDir(), "peer.sock")
		p := &peerHTTPS{name: name, status: lc.Status, dial: dial, roots: roots}
		if err := startPeerHTTPS(p, "unix:"+socket, func(err error) {
			select {
			case failed <- err:
			default:
			}
		}); err != nil {
			t.Fatal(err)
		}
		return socket
	}
	socket := start(peerName, roots)
	recall := "/v1/default/banks/mycroft-casey/memories/recall"
	peerAt443 := netip.AddrPortFrom(peerIP, 443)

	t.Run("the Hindsight client's request reaches the peer over TLS", func(t *testing.T) {
		body := `{"query":"tea","budget":"low"}`
		code, got := rawRequest(t, socket, hindsightPOST(recall, "localhost", body))
		if code != http.StatusOK || got != `{"results":[]}` {
			t.Fatalf("response = %d %q", code, got)
		}
		seen := memory.requests()
		if len(seen) != 1 {
			t.Fatalf("peer saw %d requests, want 1", len(seen))
		}
		r := seen[0]
		if r.method != "POST" || r.uri != recall || r.host != peerName || r.sni != peerName || r.body != body {
			t.Errorf("peer saw %s %s Host=%q SNI=%q body=%q", r.method, r.uri, r.host, r.sni, r.body)
		}
		if ct := r.header.Get("Content-Type"); ct != "application/json" {
			t.Errorf("Content-Type = %q", ct)
		}
		if d := takeDials(); !slices.Equal(d, []netip.AddrPort{peerAt443}) {
			t.Errorf("dials = %v, want only %v", d, peerAt443)
		}
	})

	t.Run("other destinations are refused before any dial", func(t *testing.T) {
		before := len(memory.requests())
		for _, req := range []string{
			"POST http://" + lan.Listener.Addr().String() + recall + " HTTP/1.1\r\nHost: localhost\r\nContent-Length: 0\r\n\r\n",
			"POST https://" + otherName + recall + " HTTP/1.1\r\nHost: localhost\r\nContent-Length: 0\r\n\r\n",
			"POST https://" + peerName + recall + " HTTP/1.1\r\nHost: localhost\r\nContent-Length: 0\r\n\r\n",
			"GET http://" + netip.AddrPortFrom(otherIP, 443).String() + "/ HTTP/1.1\r\nHost: localhost\r\n\r\n",
			"CONNECT " + otherName + ":443 HTTP/1.1\r\nHost: " + otherName + ":443\r\n\r\n",
			"CONNECT " + peerName + ":443 HTTP/1.1\r\nHost: " + peerName + ":443\r\n\r\n",
			"CONNECT " + lan.Listener.Addr().String() + " HTTP/1.1\r\nHost: " + lan.Listener.Addr().String() + "\r\n\r\n",
		} {
			if code, _ := rawRequest(t, socket, req); code != http.StatusBadRequest {
				t.Errorf("%q = %d, want 400", strings.SplitN(req, "\r\n", 2)[0], code)
			}
		}
		// net/http answers OPTIONS * itself.
		if code, _ := rawRequest(t, socket, "OPTIONS * HTTP/1.1\r\nHost: localhost\r\n\r\n"); code != http.StatusOK {
			t.Errorf("OPTIONS * = %d, want net/http's 200", code)
		}
		if d := takeDials(); len(d) != 0 {
			t.Errorf("refused requests dialed %v", d)
		}

		// A Host header naming another destination changes nothing.
		for _, host := range []string{otherName, lan.Listener.Addr().String()} {
			if code, _ := rawRequest(t, socket, hindsightPOST(recall, host, "{}")); code != http.StatusOK {
				t.Errorf("Host %s = %d, want 200 from the peer", host, code)
			}
		}
		if d := takeDials(); !onlyTo(d, peerAt443) {
			t.Errorf("dials = %v, want only %v", d, peerAt443)
		}
		seen := memory.requests()[before:]
		if len(seen) != 2 || seen[0].host != peerName || seen[1].host != peerName {
			t.Errorf("peer saw %+v", seen)
		}
		if n := otherPeer.accepted.Load(); n != 0 {
			t.Errorf("other peer accepted %d connections", n)
		}
		if n := lanConns.Load(); n != 0 {
			t.Errorf("LAN server accepted %d connections", n)
		}
	})

	t.Run("an unverified peer gets no request", func(t *testing.T) {
		before := len(memory.requests())
		untrusted := start(peerName, x509.NewCertPool())
		if code, _ := rawRequest(t, untrusted, hindsightPOST(recall, "localhost", "{}")); code != http.StatusBadGateway {
			t.Errorf("untrusted certificate = %d, want 502", code)
		}
		// A new listener, so no pooled connection skips the handshake.
		presentWrongName.Store(true)
		code, _ := rawRequest(t, start(peerName, roots), hindsightPOST(recall, "localhost", "{}"))
		presentWrongName.Store(false)
		if code != http.StatusBadGateway {
			t.Errorf("certificate for %s = %d, want 502", otherName, code)
		}
		if d := takeDials(); !slices.Equal(d, []netip.AddrPort{peerAt443, peerAt443}) {
			t.Errorf("dials = %v, want %v twice", d, peerAt443)
		}
		if seen := memory.requests()[before:]; len(seen) != 0 {
			t.Errorf("peer saw %+v", seen)
		}
	})

	t.Run("a peer missing from the netmap fails closed", func(t *testing.T) {
		for _, name := range []string{"absent." + suffix, "localhost.localdomain"} {
			absent := start(name, roots)
			if code, _ := rawRequest(t, absent, hindsightPOST(recall, "localhost", "{}")); code != http.StatusBadGateway {
				t.Errorf("%s = %d, want 502", name, code)
			}
		}
		if d := takeDials(); len(d) != 0 {
			t.Errorf("missing peer dialed %v", d)
		}
		if n := lanConns.Load(); n != 0 {
			t.Errorf("LAN server accepted %d connections", n)
		}
	})

	select {
	case err := <-failed:
		t.Fatalf("listener failed: %v", err)
	default:
	}
}
