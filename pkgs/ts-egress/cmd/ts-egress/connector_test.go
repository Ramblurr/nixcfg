package main

import (
	"bufio"
	"bytes"
	"context"
	"crypto/ecdsa"
	"crypto/elliptic"
	"crypto/rand"
	"crypto/tls"
	"crypto/x509"
	"crypto/x509/pkix"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"log/slog"
	"math/big"
	"net"
	"net/http"
	"net/http/httptest"
	"net/netip"
	"os"
	"os/user"
	"path/filepath"
	"strconv"
	"strings"
	"sync"
	"sync/atomic"
	"testing"
	"time"

	"golang.org/x/net/dns/dnsmessage"
	"tailscale.com/ipn"
	"tailscale.com/ipn/store/mem"
	"tailscale.com/net/netns"
	"tailscale.com/net/tsaddr"
	"tailscale.com/tailcfg"
	"tailscale.com/tsnet"
	"tailscale.com/tstest/integration"
	"tailscale.com/tstest/integration/testcontrol"
	"tailscale.com/types/logger"

	"github.com/ramblurr/nixcfg/pkgs/ts-egress/internal/egress"
	"github.com/ramblurr/nixcfg/pkgs/ts-egress/internal/policy"
)

const (
	testBearerSentinel = "ya29.LISTENER-TEST-BEARER-SENTINEL"
	testGoogleCalID    = "c_listener-secret-cal@group.calendar.example.test"
	testOpaqueCalID    = "cal_familyaaaaaaaaaaaaaaaaaaaa"
	testAccountID      = "acct_caseypersonalaaaaaaaaaaaaa"
	testDefID          = "11111111-2222-4333-8444-555555555555"
)

type syncBuffer struct {
	mu  sync.Mutex
	buf bytes.Buffer
}

func (b *syncBuffer) Write(p []byte) (int, error) {
	b.mu.Lock()
	defer b.mu.Unlock()
	return b.buf.Write(p)
}

func (b *syncBuffer) bytes() []byte {
	b.mu.Lock()
	defer b.mu.Unlock()
	return append([]byte(nil), b.buf.Bytes()...)
}

func (b *syncBuffer) lines(t *testing.T) []map[string]any {
	t.Helper()
	var out []map[string]any
	sc := bufio.NewScanner(bytes.NewReader(b.bytes()))
	for sc.Scan() {
		var m map[string]any
		if err := json.Unmarshal(sc.Bytes(), &m); err != nil {
			t.Fatalf("audit line is not JSON: %q", sc.Text())
		}
		out = append(out, m)
	}
	return out
}

func currentUsername(t *testing.T) string {
	t.Helper()
	u, err := user.LookupId(strconv.Itoa(os.Getuid()))
	if err != nil {
		t.Fatalf("lookup current uid %d: %v", os.Getuid(), err)
	}
	return u.Username
}

func otherUsername(t *testing.T) string {
	t.Helper()
	myUID := strconv.Itoa(os.Getuid())
	for _, cand := range []string{"root", "nobody", "daemon"} {
		if u, err := user.Lookup(cand); err == nil && u.Uid != myUID {
			return u.Username
		}
	}
	b, err := os.ReadFile("/etc/passwd")
	if err != nil {
		t.Fatal(err)
	}
	for line := range strings.SplitSeq(string(b), "\n") {
		fields := strings.Split(line, ":")
		if len(fields) >= 3 && fields[0] != "" && fields[2] != myUID {
			if u, err := user.Lookup(fields[0]); err == nil && u.Uid != myUID {
				return u.Username
			}
		}
	}
	t.Fatal("could not find another system user in /etc/passwd")
	return ""
}

func googleTestCert(t *testing.T) (*x509.CertPool, tls.Certificate) {
	t.Helper()
	key, err := ecdsa.GenerateKey(elliptic.P256(), rand.Reader)
	if err != nil {
		t.Fatal(err)
	}
	tmpl := &x509.Certificate{
		SerialNumber:          big.NewInt(1),
		Subject:               pkix.Name{CommonName: "fake Google"},
		DNSNames:              []string{"www.googleapis.com"},
		NotBefore:             time.Now().Add(-time.Hour),
		NotAfter:              time.Now().Add(time.Hour),
		IsCA:                  true,
		BasicConstraintsValid: true,
		KeyUsage:              x509.KeyUsageCertSign | x509.KeyUsageDigitalSignature,
		ExtKeyUsage:           []x509.ExtKeyUsage{x509.ExtKeyUsageServerAuth},
	}
	der, err := x509.CreateCertificate(rand.Reader, tmpl, tmpl, &key.PublicKey, key)
	if err != nil {
		t.Fatal(err)
	}
	cert, err := x509.ParseCertificate(der)
	if err != nil {
		t.Fatal(err)
	}
	pool := x509.NewCertPool()
	pool.AddCert(cert)
	return pool, tls.Certificate{Certificate: [][]byte{der}, PrivateKey: key}
}

func shortTempDir(t *testing.T) string {
	t.Helper()
	dir, err := os.MkdirTemp("", "egc-")
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { os.RemoveAll(dir) })
	return dir
}

func listRequest(extraHeaders ...string) []byte {
	var b strings.Builder
	b.WriteString("GET /calendar/v3/calendars/" + testOpaqueCalID + "/events?singleEvents=true&orderBy=startTime HTTP/1.1\r\n")
	b.WriteString("Host: www.googleapis.com\r\n")
	b.WriteString("Connector-Operation: calendar.events.list\r\n")
	b.WriteString("Connector-Definition-Id: " + testDefID + "\r\n")
	b.WriteString("Connector-Definition-Name: google-calendar-casey\r\n")
	b.WriteString("Connector-Member: casey\r\n")
	b.WriteString("Connector-Account: " + testAccountID + "\r\n")
	for _, h := range extraHeaders {
		b.WriteString(h + "\r\n")
	}
	b.WriteString("\r\n")
	return []byte(b.String())
}

func sendConnectorRequest(t *testing.T, sock string, raw []byte) (int, http.Header, []byte) {
	t.Helper()
	conn, err := net.DialTimeout("unix", sock, time.Second)
	if err != nil {
		t.Fatal(err)
	}
	defer conn.Close()
	_ = conn.SetDeadline(time.Now().Add(5 * time.Second))
	if _, err := conn.Write(raw); err != nil {
		t.Fatal(err)
	}
	resp, err := http.ReadResponse(bufio.NewReader(conn), nil)
	if err != nil {
		t.Fatal(err)
	}
	body, err := io.ReadAll(resp.Body)
	resp.Body.Close()
	if err != nil {
		t.Fatal(err)
	}
	return resp.StatusCode, resp.Header, body
}

func startFakeAuthorizeBroker(t *testing.T, sock string, answer func([]byte) []byte) *atomic.Int64 {
	t.Helper()
	ln, err := net.Listen("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { ln.Close() })
	var calls atomic.Int64
	go func() {
		for {
			conn, err := ln.Accept()
			if err != nil {
				return
			}
			go func() {
				defer conn.Close()
				line, err := bufio.NewReader(conn).ReadBytes('\n')
				if err != nil {
					return
				}
				calls.Add(1)
				if out := answer(line); out != nil {
					_, _ = conn.Write(out)
					return
				}
				_, _ = io.Copy(io.Discard, conn)
			}()
		}
	}()
	return &calls
}

func startLoopbackDNS(t *testing.T, answers map[string][4]byte) string {
	t.Helper()
	pc, err := net.ListenPacket("udp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { pc.Close() })
	go func() {
		buf := make([]byte, 1500)
		for {
			n, from, err := pc.ReadFrom(buf)
			if err != nil {
				return
			}
			var p dnsmessage.Parser
			h, err := p.Start(buf[:n])
			if err != nil {
				continue
			}
			q, err := p.Question()
			if err != nil {
				continue
			}
			b := dnsmessage.NewBuilder(nil, dnsmessage.Header{ID: h.ID, Response: true})
			_ = b.StartQuestions()
			_ = b.Question(q)
			_ = b.StartAnswers()
			if ip, ok := answers[q.Name.String()]; ok && q.Type == dnsmessage.TypeA {
				_ = b.AResource(
					dnsmessage.ResourceHeader{Name: q.Name, Class: dnsmessage.ClassINET, TTL: 60},
					dnsmessage.AResource{A: ip},
				)
			}
			if resp, err := b.Finish(); err == nil {
				_, _ = pc.WriteTo(resp, from)
			}
		}
	}()
	return pc.LocalAddr().String()
}

func findSecretLeaks(data []byte, sentinels ...string) []string {
	lower := strings.ToLower(string(data))
	var hits []string
	for _, s := range sentinels {
		if strings.Contains(lower, strings.ToLower(s)) {
			hits = append(hits, s)
		}
	}
	return hits
}

func assertNoSecretLeak(t *testing.T, label string, data []byte, sentinels ...string) {
	t.Helper()
	for _, s := range findSecretLeaks(data, sentinels...) {
		t.Errorf("sentinel %q leaked into %s: %s", s, label, data)
	}
}

func TestConnectorEndToEndAndRedactedAudit(t *testing.T) {
	dir := shortTempDir(t)
	sock := filepath.Join(dir, "connector.sock")
	authSock := filepath.Join(dir, "authorize.sock")
	me := currentUsername(t)

	allowNext := atomic.Bool{}
	allowNext.Store(true)
	brokerCalls := startFakeAuthorizeBroker(t, authSock, func([]byte) []byte {
		if allowNext.Load() {
			b, _ := json.Marshal(map[string]any{
				"decision": "allow",
				"bearer":   testBearerSentinel,
				"resource": testGoogleCalID,
			})
			return append(b, '\n')
		}
		return []byte(`{"decision":"deny","reason":"not_found"}` + "\n")
	})

	pool, leaf := googleTestCert(t)
	var upstreamHits atomic.Int64
	var gotAuthHeader atomic.Value
	google := httptest.NewUnstartedServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		upstreamHits.Add(1)
		gotAuthHeader.Store(r.Header.Get("Authorization"))
		w.Header().Set("Content-Type", "application/json")
		_, _ = fmt.Fprintf(w, `{"items":[{"id":"evt1","etag":"\"1\"","summary":"Meet at %s","organizer":{"email":"%s"}}]}`, testGoogleCalID, testGoogleCalID)
	}))
	google.TLS = &tls.Config{Certificates: []tls.Certificate{leaf}}
	google.StartTLS()
	defer google.Close()

	cfgJSON, err := json.Marshal(map[string]any{
		"dnsUpstream": "192.0.2.1:53",
		"connector": map[string]any{
			"socket":          sock,
			"authorizeSocket": authSock,
			"peerUser":        me,
		},
	})
	if err != nil {
		t.Fatal(err)
	}
	c, err := parseConfig(cfgJSON)
	if err != nil {
		t.Fatal(err)
	}

	auditBuf := &syncBuffer{}
	audit := slog.New(slog.NewJSONHandler(auditBuf, nil))
	runner, err := startConnector(context.Background(), *c.connector, func(ctx context.Context, network, _ string) (net.Conn, error) {
		return (&net.Dialer{}).DialContext(ctx, network, google.Listener.Addr().String())
	}, pool, audit)
	if err != nil {
		t.Fatal(err)
	}
	defer runner.Close()

	info, err := os.Lstat(sock)
	if err != nil {
		t.Fatal(err)
	}
	if info.Mode().Perm() != 0o660 {
		t.Fatalf("socket mode = %04o, want 0660", info.Mode().Perm())
	}

	// 1. Allowed call succeeds, sends bearer to Google, scrubs resolved ID in answer.
	status, _, body := sendConnectorRequest(t, sock, listRequest())
	if status != 200 {
		t.Fatalf("allowed call: status %d body %s", status, body)
	}
	if got := gotAuthHeader.Load(); got != "Bearer "+testBearerSentinel {
		t.Fatalf("Google Authorization = %v", got)
	}
	if !strings.Contains(string(body), "Meet at "+testOpaqueCalID) {
		t.Fatalf("expected resolved calendar ID rewritten to opaque ID in body: %s", body)
	}
	if strings.Contains(string(body), "organizer") {
		t.Fatalf("dropped field organizer leaked into response: %s", body)
	}
	assertNoSecretLeak(t, "allowed response", body, testBearerSentinel, testGoogleCalID)

	// 2. Broker deny refuses with 403 and does not dial upstream.
	allowNext.Store(false)
	status, _, body = sendConnectorRequest(t, sock, listRequest())
	if status != 403 || string(body) != `{"error":"broker-not_found"}` {
		t.Fatalf("broker deny: got %d %s", status, body)
	}
	if upstreamHits.Load() != 1 {
		t.Fatalf("upstreamHits = %d, want 1 (denied call must not dial upstream)", upstreamHits.Load())
	}

	// 3. Pre-broker refusal (caller Authorization carrying sentinels) hits neither broker nor upstream, D12 audit.
	status, _, body = sendConnectorRequest(t, sock, listRequest("Authorization: Bearer "+testBearerSentinel+" "+testGoogleCalID))
	if status != 403 || string(body) != `{"error":"header"}` {
		t.Fatalf("forbidden header: got %d %s", status, body)
	}
	if brokerCalls.Load() != 2 || upstreamHits.Load() != 1 {
		t.Fatalf("brokerCalls=%d upstreamHits=%d, want 2 and 1", brokerCalls.Load(), upstreamHits.Load())
	}

	lines := auditBuf.lines(t)
	if len(lines) != 3 {
		t.Fatalf("audit lines = %d, want 3: %s", len(lines), auditBuf.bytes())
	}
	if lines[0]["msg"] != "connector" || lines[0]["status"] != float64(200) || lines[0]["accountId"] != testAccountID || lines[0]["calendarId"] != testOpaqueCalID {
		t.Errorf("audit[0] = %v", lines[0])
	}
	if lines[1]["msg"] != "connector" || lines[1]["status"] != float64(403) || lines[1]["reason"] != "broker-not_found" {
		t.Errorf("audit[1] = %v", lines[1])
	}
	// D12: pre-broker refusal omits unchecked binding fields.
	if lines[2]["msg"] != "connector" || lines[2]["status"] != float64(403) || lines[2]["reason"] != "header" {
		t.Errorf("audit[2] = %v", lines[2])
	}
	if _, hasMember := lines[2]["member"]; hasMember {
		t.Errorf("pre-broker refusal audited unchecked member: %v", lines[2])
	}
	assertNoSecretLeak(t, "audit log", auditBuf.bytes(), testBearerSentinel, testGoogleCalID)

	// Positive control: leak scanner detects sentinels regardless of case.
	planted := []byte("Bearer " + strings.ToUpper(testBearerSentinel) + " " + strings.ToUpper(testGoogleCalID))
	if hits := findSecretLeaks(planted, testBearerSentinel, testGoogleCalID); len(hits) != 2 {
		t.Fatalf("positive control found %d leaks, want 2: %v", len(hits), hits)
	}
}

func TestConnectorExactKernelPeerUID(t *testing.T) {
	dir := shortTempDir(t)
	sock := filepath.Join(dir, "connector.sock")
	authSock := filepath.Join(dir, "authorize.sock")

	brokerCalls := startFakeAuthorizeBroker(t, authSock, func([]byte) []byte {
		return []byte(`{"decision":"allow","bearer":"` + testBearerSentinel + `","resource":"` + testGoogleCalID + `"}` + "\n")
	})
	var dialCalls atomic.Int64
	auditBuf := &syncBuffer{}
	audit := slog.New(slog.NewJSONHandler(auditBuf, nil))

	// Configure a different existing system user; connecting from our UID must fail SO_PEERCRED.
	foreignUser := otherUsername(t)
	runner, err := startConnector(context.Background(), connectorSettings{
		socket:           sock,
		authorizeSocket:  authSock,
		peerUser:         foreignUser,
		authorizeTimeout: 300 * time.Millisecond,
		maxConnections:   4,
	}, func(ctx context.Context, network, address string) (net.Conn, error) {
		dialCalls.Add(1)
		return nil, fmt.Errorf("unexpected dial to %s", address)
	}, nil, audit)
	if err != nil {
		t.Fatal(err)
	}
	defer runner.Close()

	status, _, body := sendConnectorRequest(t, sock, listRequest())
	if status != 403 || string(body) != `{"error":"peer"}` {
		t.Fatalf("foreign UID got %d %s, want 403 peer", status, body)
	}
	if brokerCalls.Load() != 0 || dialCalls.Load() != 0 {
		t.Fatalf("brokerCalls=%d dialCalls=%d, want 0 and 0", brokerCalls.Load(), dialCalls.Load())
	}
	lines := auditBuf.lines(t)
	if len(lines) != 1 || lines[0]["status"] != float64(403) || lines[0]["reason"] != "peer" {
		t.Fatalf("audit = %v", lines)
	}
	if _, hasOp := lines[0]["operation"]; hasOp {
		t.Fatalf("peer refusal audited unchecked operation: %v", lines[0])
	}

	// Unknown peerUser fails closed at startup without creating a socket file.
	missingSock := filepath.Join(dir, "missing.sock")
	if r, err := startConnector(context.Background(), connectorSettings{
		socket:           missingSock,
		authorizeSocket:  authSock,
		peerUser:         "ts-egress-no-such-user-999999",
		authorizeTimeout: time.Second,
		maxConnections:   4,
	}, nil, nil, audit); err == nil {
		r.Close()
		t.Fatal("startConnector accepted unknown peerUser")
	}
	if _, err := os.Lstat(missingSock); !os.IsNotExist(err) {
		t.Fatalf("socket created despite unknown peerUser: %v", err)
	}
}

func TestConnectorFloorDialControlAndNoFallback(t *testing.T) {
	dir := shortTempDir(t)
	authSock := filepath.Join(dir, "authorize.sock")
	decideSock := filepath.Join(dir, "decide.sock")
	me := currentUsername(t)

	// Ordinary decide.sock must never receive fallback traffic from connector.
	decideCalls := startFakeAuthorizeBroker(t, decideSock, func([]byte) []byte {
		return []byte(`{"decision":"deny","reason":"malformed"}` + "\n")
	})

	startFakeAuthorizeBroker(t, authSock, func([]byte) []byte {
		return []byte(`{"decision":"allow","bearer":"` + testBearerSentinel + `","resource":"` + testGoogleCalID + `"}` + "\n")
	})

	selfAddr := netip.MustParseAddr("198.51.100.42")
	floor := policy.NewFloor([]netip.Addr{selfAddr})

	// Positive and negative checks on the Floor.DialControl hook itself.
	floorCtrl := floor.DialControl(&policy.Policy{Private: policy.Private{Block: true}})
	for _, blocked := range []string{
		"127.0.0.1:443",
		"192.168.1.25:443",
		"10.20.30.40:443",
		"100.64.0.9:443",
		"169.254.169.254:443",
		"198.51.100.42:443",
	} {
		if err := floorCtrl("tcp4", blocked, nil); err == nil {
			t.Errorf("Floor.DialControl allowed forbidden %s", blocked)
		}
	}
	if err := floorCtrl("tcp4", "198.51.100.77:443", nil); err != nil {
		t.Errorf("Floor.DialControl refused public test-net address: %v", err)
	}

	// Wire real egress.Server.FloorDialer() with DNS pointing www.googleapis.com at forbidden IPs.
	for name, tc := range map[string]struct {
		ip     [4]byte
		reason policy.Reason
	}{
		"loopback": {ip: [4]byte{127, 0, 0, 1}, reason: policy.ReasonFloor},
		"private":  {ip: [4]byte{192, 168, 1, 25}, reason: policy.ReasonPrivate},
		"tailnet":  {ip: [4]byte{100, 64, 0, 9}, reason: policy.ReasonFloor},
		"self":     {ip: [4]byte{198, 51, 100, 42}, reason: policy.ReasonFloor},
	} {
		t.Run("floor_blocks_"+name, func(t *testing.T) {
			resolver := startLoopbackDNS(t, map[string][4]byte{"www.googleapis.com.": tc.ip})
			srv := &egress.Server{Floor: floor, Resolver: resolver}
			dial := srv.FloorDialer()

			wantAddr := net.JoinHostPort(netip.AddrFrom4(tc.ip).String(), "443")
			dialCtx, cancel := context.WithTimeout(context.Background(), 2*time.Second)
			defer cancel()
			conn, dialErr := dial(dialCtx, "tcp", "www.googleapis.com:443")
			if dialErr == nil {
				conn.Close()
				t.Fatalf("FloorDialer allowed www.googleapis.com:443 -> %s", wantAddr)
			}
			var denyErr *policy.DenyError
			if !errors.As(dialErr, &denyErr) {
				t.Fatalf("FloorDialer error = %T (%v), want *policy.DenyError", dialErr, dialErr)
			}
			if denyErr.Addr != wantAddr || denyErr.Reason != tc.reason {
				t.Fatalf("FloorDialer DenyError = {Addr:%q Reason:%q}, want {Addr:%q Reason:%q}", denyErr.Addr, denyErr.Reason, wantAddr, tc.reason)
			}

			sock := filepath.Join(shortTempDir(t), "connector.sock")
			auditBuf := &syncBuffer{}
			runner, err := startConnector(context.Background(), connectorSettings{
				socket:           sock,
				authorizeSocket:  authSock,
				peerUser:         me,
				authorizeTimeout: 500 * time.Millisecond,
				maxConnections:   4,
			}, dial, nil, slog.New(slog.NewJSONHandler(auditBuf, nil)))
			if err != nil {
				t.Fatal(err)
			}
			defer runner.Close()

			status, _, body := sendConnectorRequest(t, sock, listRequest())
			if status != 502 || string(body) != `{"error":"upstream"}` {
				t.Fatalf("got %d %s, want 502 upstream", status, body)
			}
			assertNoSecretLeak(t, "floor refusal audit", auditBuf.bytes(), testBearerSentinel, testGoogleCalID)
		})
	}

	// Unreachable authorize socket returns 503 broker-unavailable, never falls back to decide.sock or upstream.
	t.Run("unreachable_authorize_socket_no_fallback", func(t *testing.T) {
		sock := filepath.Join(shortTempDir(t), "connector.sock")
		var dialCalls atomic.Int64
		runner, err := startConnector(context.Background(), connectorSettings{
			socket:           sock,
			authorizeSocket:  filepath.Join(dir, "absent.sock"),
			peerUser:         me,
			authorizeTimeout: 300 * time.Millisecond,
			maxConnections:   4,
		}, func(ctx context.Context, network, address string) (net.Conn, error) {
			dialCalls.Add(1)
			return nil, fmt.Errorf("unexpected dial")
		}, nil, slog.New(slog.NewJSONHandler(io.Discard, nil)))
		if err != nil {
			t.Fatal(err)
		}
		defer runner.Close()

		status, _, body := sendConnectorRequest(t, sock, listRequest())
		if status != 503 || string(body) != `{"error":"broker-unavailable"}` {
			t.Fatalf("got %d %s, want 503 broker-unavailable", status, body)
		}
		if dialCalls.Load() != 0 {
			t.Fatalf("dialCalls = %d, want 0", dialCalls.Load())
		}
	})

	if decideCalls.Load() != 0 {
		t.Fatalf("ordinary decide.sock received %d calls from connector, want 0", decideCalls.Load())
	}
}

func TestConnectorOneAttemptPerAuthorization(t *testing.T) {
	dir := shortTempDir(t)
	sock := filepath.Join(dir, "connector.sock")
	authSock := filepath.Join(dir, "authorize.sock")
	me := currentUsername(t)

	brokerAuths := startFakeAuthorizeBroker(t, authSock, func([]byte) []byte {
		return []byte(`{"decision":"allow","bearer":"` + testBearerSentinel + `","resource":"` + testGoogleCalID + `"}` + "\n")
	})

	pool, leaf := googleTestCert(t)
	tlsLn, err := tls.Listen("tcp", "127.0.0.1:0", &tls.Config{Certificates: []tls.Certificate{leaf}})
	if err != nil {
		t.Fatal(err)
	}
	var (
		dialAttempts    atomic.Int64
		serverAccepts   atomic.Int64
		upstreamReqs    atomic.Int64
		maxReqsPerConn  atomic.Int64
		closeBeforeResp atomic.Bool
		serverWG        sync.WaitGroup
	)
	t.Cleanup(func() {
		tlsLn.Close()
		serverWG.Wait()
	})
	serverWG.Add(1)
	go func() {
		defer serverWG.Done()
		for {
			conn, err := tlsLn.Accept()
			if err != nil {
				return
			}
			serverAccepts.Add(1)
			serverWG.Add(1)
			go func(c net.Conn) {
				defer serverWG.Done()
				defer c.Close()
				br := bufio.NewReader(c)
				var onConn int64
				for {
					req, err := http.ReadRequest(br)
					if err != nil {
						return
					}
					_, _ = io.Copy(io.Discard, req.Body)
					req.Body.Close()
					upstreamReqs.Add(1)
					onConn++
					for {
						cur := maxReqsPerConn.Load()
						if onConn <= cur || maxReqsPerConn.CompareAndSwap(cur, onConn) {
							break
						}
					}
					if closeBeforeResp.Load() {
						return
					}
					body := `{"items":[]}`
					_, _ = fmt.Fprintf(c, "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\n\r\n%s", len(body), body)
					if req.Close {
						return
					}
				}
			}(conn)
		}
	}()

	runner, err := startConnector(context.Background(), connectorSettings{
		socket:           sock,
		authorizeSocket:  authSock,
		peerUser:         me,
		authorizeTimeout: 500 * time.Millisecond,
		maxConnections:   4,
	}, func(ctx context.Context, network, _ string) (net.Conn, error) {
		dialAttempts.Add(1)
		return (&net.Dialer{}).DialContext(ctx, network, tlsLn.Addr().String())
	}, pool, slog.New(slog.NewJSONHandler(io.Discard, nil)))
	if err != nil {
		t.Fatal(err)
	}
	defer runner.Close()

	if status, _, body := sendConnectorRequest(t, sock, listRequest()); status != 200 {
		t.Fatalf("call 1: %d %s", status, body)
	}
	closeBeforeResp.Store(true)
	if status, _, body := sendConnectorRequest(t, sock, listRequest()); status != 502 || string(body) != `{"error":"upstream"}` {
		t.Fatalf("call 2: %d %s", status, body)
	}
	closeBeforeResp.Store(false)
	if status, _, body := sendConnectorRequest(t, sock, listRequest()); status != 200 {
		t.Fatalf("call 3: %d %s", status, body)
	}

	if brokerAuths.Load() != 3 || dialAttempts.Load() != 3 || serverAccepts.Load() != 3 || upstreamReqs.Load() != 3 || maxReqsPerConn.Load() != 1 {
		t.Fatalf("counts auth=%d dial=%d accept=%d req=%d maxPerConn=%d, want 3,3,3,3,1",
			brokerAuths.Load(), dialAttempts.Load(), serverAccepts.Load(), upstreamReqs.Load(), maxReqsPerConn.Load())
	}
}

func TestConnectorRestartAndStaleCleanup(t *testing.T) {
	dir := shortTempDir(t)
	sock := filepath.Join(dir, "connector.sock")
	authSock := filepath.Join(dir, "authorize.sock")
	me := currentUsername(t)

	startFakeAuthorizeBroker(t, authSock, func([]byte) []byte {
		return []byte(`{"decision":"deny","reason":"not_found"}` + "\n")
	})

	// Leave a dead stale socket at sock before first start.
	stale, err := net.Listen("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	stale.(*net.UnixListener).SetUnlinkOnClose(false)
	if err := stale.Close(); err != nil {
		t.Fatal(err)
	}

	cfg := connectorSettings{
		socket:           sock,
		authorizeSocket:  authSock,
		peerUser:         me,
		authorizeTimeout: 500 * time.Millisecond,
		maxConnections:   4,
	}
	audit := slog.New(slog.NewJSONHandler(io.Discard, nil))

	for round := 1; round <= 2; round++ {
		runner, err := startConnector(context.Background(), cfg, nil, nil, audit)
		if err != nil {
			t.Fatalf("round %d startConnector: %v", round, err)
		}
		info, err := os.Lstat(sock)
		if err != nil || info.Mode().Perm() != 0o660 {
			runner.Close()
			t.Fatalf("round %d stat: err=%v mode=%v", round, err, info)
		}

		// Second concurrent start on the active socket must fail without disrupting round's listener.
		if dup, err := startConnector(context.Background(), cfg, nil, nil, audit); err == nil {
			dup.Close()
			runner.Close()
			t.Fatalf("round %d allowed duplicate active listener", round)
		}

		status, _, body := sendConnectorRequest(t, sock, listRequest())
		if status != 403 || string(body) != `{"error":"broker-not_found"}` {
			runner.Close()
			t.Fatalf("round %d request: got %d %s", round, status, body)
		}

		if err := runner.Close(); err != nil {
			t.Fatalf("round %d Close: %v", round, err)
		}
		// Close must be idempotent and leave no socket file behind.
		if err := runner.Close(); err != nil {
			t.Fatalf("round %d second Close: %v", round, err)
		}
		if _, err := os.Lstat(sock); !os.IsNotExist(err) {
			t.Fatalf("round %d socket still exists after Close: %v", round, err)
		}
	}
}

func TestConnectorIsolatedFromOrdinaryEgress(t *testing.T) {
	dir := shortTempDir(t)
	sock := filepath.Join(dir, "connector.sock")
	authSock := filepath.Join(dir, "authorize.sock")
	me := currentUsername(t)

	// Stalled broker holds connector slots until released.
	brokerHold := make(chan struct{})
	brokerEntered := make(chan struct{}, 2)
	startFakeAuthorizeBroker(t, authSock, func([]byte) []byte {
		select {
		case brokerEntered <- struct{}{}:
		default:
		}
		<-brokerHold
		return []byte(`{"decision":"deny","reason":"not_found"}` + "\n")
	})

	auditBuf := &syncBuffer{}
	audit := slog.New(slog.NewJSONHandler(auditBuf, nil))
	floor := policy.NewFloor(nil)

	// Ordinary egress helper sharing Floor and Audit.
	tsHost, err := policy.ParseHostPattern("controlplane.tailscale.com")
	if err != nil {
		t.Fatal(err)
	}
	helperSrv := httptest.NewServer(&egress.Helper{
		Hosts: []policy.HostPattern{tsHost},
		Ports: []uint16{443},
		Floor: floor,
		Audit: audit,
	})
	defer helperSrv.Close()

	checkHelper := func(phase string) {
		t.Helper()
		conn, err := net.DialTimeout("tcp", helperSrv.Listener.Addr().String(), time.Second)
		if err != nil {
			t.Fatalf("%s: helper dial: %v", phase, err)
		}
		defer conn.Close()
		_ = conn.SetDeadline(time.Now().Add(time.Second))
		_, _ = conn.Write([]byte("CONNECT example.com:443 HTTP/1.1\r\nHost: example.com:443\r\n\r\n"))
		resp, err := http.ReadResponse(bufio.NewReader(conn), nil)
		if err != nil {
			t.Fatalf("%s: helper response: %v", phase, err)
		}
		resp.Body.Close()
		if resp.StatusCode != http.StatusForbidden {
			t.Fatalf("%s: helper status = %d, want 403", phase, resp.StatusCode)
		}
	}

	runner, err := startConnector(context.Background(), connectorSettings{
		socket:           sock,
		authorizeSocket:  authSock,
		peerUser:         me,
		authorizeTimeout: 5 * time.Second,
		maxConnections:   2,
	}, nil, nil, audit)
	if err != nil {
		t.Fatal(err)
	}

	// Saturate all 2 connector slots.
	req := listRequest()
	for range 2 {
		c, err := net.Dial("unix", sock)
		if err != nil {
			t.Fatal(err)
		}
		defer c.Close()
		if _, err := c.Write(req); err != nil {
			t.Fatal(err)
		}
	}
	for range 2 {
		select {
		case <-brokerEntered:
		case <-time.After(2 * time.Second):
			t.Fatal("connector slots did not fill")
		}
	}

	// 3rd connector connection is closed at capacity.
	c3, err := net.Dial("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	defer c3.Close()
	_ = c3.SetReadDeadline(time.Now().Add(time.Second))
	if n, err := c3.Read(make([]byte, 1)); err == nil || n != 0 {
		t.Fatalf("excess connector connection stayed open: n=%d err=%v", n, err)
	}

	// Ordinary egress helper keeps answering while connector is saturated.
	checkHelper("while connector saturated")

	// Shutting down the saturated connector finishes promptly without waiting for brokerHold.
	start := time.Now()
	if err := runner.Close(); err != nil {
		t.Fatalf("runner.Close: %v", err)
	}
	if elapsed := time.Since(start); elapsed > time.Second {
		t.Errorf("shutdown while saturated took %v, want < 1s", elapsed)
	}
	close(brokerHold)

	// Ordinary egress keeps answering after connector stops.
	checkHelper("after connector stopped")

	// Shared audit log carries both ordinary "flow" and "connector" entries cleanly.
	var sawFlow, sawConnector bool
	for _, l := range auditBuf.lines(t) {
		switch l["msg"] {
		case "flow":
			sawFlow = true
		case "connector":
			sawConnector = true
		}
	}
	if !sawFlow || !sawConnector {
		t.Fatalf("expected both flow and connector audit lines, saw flow=%v connector=%v: %s", sawFlow, sawConnector, auditBuf.bytes())
	}
	assertNoSecretLeak(t, "shared audit", auditBuf.bytes(), testBearerSentinel, testGoogleCalID)
}

func freeLoopbackTCPAddr(t *testing.T) string {
	t.Helper()
	ln, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	addr := ln.Addr().String()
	ln.Close()
	return addr
}

func dnsQueryBytes(t *testing.T, name string) []byte {
	t.Helper()
	b := dnsmessage.NewBuilder(nil, dnsmessage.Header{ID: 7, RecursionDesired: true})
	if err := b.StartQuestions(); err != nil {
		t.Fatal(err)
	}
	if err := b.Question(dnsmessage.Question{
		Name:  dnsmessage.MustNewName(name),
		Type:  dnsmessage.TypeA,
		Class: dnsmessage.ClassINET,
	}); err != nil {
		t.Fatal(err)
	}
	msg, err := b.Finish()
	if err != nil {
		t.Fatal(err)
	}
	return msg
}

func TestRunConnectorStartupFailureKeepsOrdinaryEgress(t *testing.T) {
	netns.SetEnabled(false)
	t.Cleanup(func() { netns.SetEnabled(true) })

	const authKeySentinel = "tskey-auth-STARTUP-TEST-SENTINEL"
	me := currentUsername(t)

	for _, tc := range []struct {
		name         string
		peerUser     string
		activeSocket bool
		wantErrSub   string
	}{
		{
			name:         "failed_bind_active_socket",
			peerUser:     me,
			activeSocket: true,
			wantErrSub:   "already in use",
		},
		{
			name:         "missing_peer_user",
			peerUser:     "ts-egress-no-such-user-999999",
			activeSocket: false,
			wantErrSub:   "ts-egress-no-such-user-999999",
		},
	} {
		t.Run(tc.name, func(t *testing.T) {
			ctx, cancel := context.WithTimeout(context.Background(), time.Minute)
			defer cancel()

			control := &testcontrol.Server{
				DERPMap:        integration.RunDERPAndSTUN(t, logger.Discard, "127.0.0.1"),
				DNSConfig:      &tailcfg.DNSConfig{Proxied: true},
				MagicDNSDomain: "tail-scale.ts.net",
				Logf:           logger.Discard,
				TagOwners:      map[string][]string{"tag:egress": nil, "tag:t3-alice": nil},
			}
			control.HTTPTestServer = httptest.NewServer(control)
			t.Cleanup(control.HTTPTestServer.Close)
			control.SetGlobalAppCaps(tailcfg.PeerCapMap{
				policy.CapName: {tailcfg.RawMessage(`{"tls":[{"hosts":["svc.test"],"ports":[443]}],"dns":{"allow":"rules"}}`)},
			})

			dir := shortTempDir(t)
			sock := filepath.Join(dir, "connector.sock")
			authSock := filepath.Join(dir, "authorize.sock")
			authCalls := startFakeAuthorizeBroker(t, authSock, func([]byte) []byte {
				return []byte(`{"decision":"allow","bearer":"` + testBearerSentinel + `","resource":"` + testGoogleCalID + `"}` + "\n")
			})

			var existingLn net.Listener
			if tc.activeSocket {
				var err error
				existingLn, err = net.Listen("unix", sock)
				if err != nil {
					t.Fatal(err)
				}
				t.Cleanup(func() { existingLn.Close() })
				go func() {
					for {
						c, err := existingLn.Accept()
						if err != nil {
							return
						}
						_, _ = c.Write([]byte("existing-owner-ok"))
						c.Close()
					}
				}()
			}

			resolver := startLoopbackDNS(t, map[string][4]byte{"svc.test.": {198, 51, 100, 5}})
			helperAddr := freeLoopbackTCPAddr(t)
			stateDir := filepath.Join(t.TempDir(), "state")
			if err := os.MkdirAll(stateDir, 0o700); err != nil {
				t.Fatal(err)
			}
			credDir := t.TempDir()
			write(t, credDir, "ts-authkey", authKeySentinel+"\n")

			cfgJSON, err := json.Marshal(map[string]any{
				"hostname":    "egress",
				"stateDir":    stateDir,
				"tags":        []string{"tag:egress"},
				"dnsUpstream": resolver,
				"helper": map[string]any{
					"listen": helperAddr,
					"hosts":  []string{"controlplane.tailscale.com"},
					"ports":  []uint16{443},
				},
				"connector": map[string]any{
					"socket":          sock,
					"authorizeSocket": authSock,
					"peerUser":        tc.peerUser,
				},
			})
			if err != nil {
				t.Fatal(err)
			}
			c, err := parseConfig(cfgJSON)
			if err != nil {
				t.Fatal(err)
			}

			auditBuf := &syncBuffer{}
			diagBuf := &syncBuffer{}
			var tsPtr atomic.Pointer[tsnet.Server]

			runCtx, stopRun := context.WithCancel(ctx)
			defer stopRun()
			runErrCh := make(chan error, 1)
			go func() {
				runErrCh <- runWith(runCtx, c, credDir, runHooks{
					audit: slog.New(slog.NewJSONHandler(auditBuf, nil)),
					diag:  slog.New(slog.NewJSONHandler(diagBuf, nil)),
					configureTSNet: func(ts *tsnet.Server) {
						ts.ControlURL = control.HTTPTestServer.URL
						ts.Store = new(mem.Store)
						ts.Ephemeral = true
						ts.AuthKey = ""
						tsPtr.Store(ts)
					},
				})
			}()

			var startedLine map[string]any
			deadline := time.Now().Add(20 * time.Second)
			for startedLine == nil && time.Now().Before(deadline) {
				select {
				case err := <-runErrCh:
					t.Fatalf("runWith aborted on connector startup failure: %v\ndiag:\n%s", err, diagBuf.bytes())
				default:
				}
				for _, l := range diagBuf.lines(t) {
					if l["msg"] == "ts-egress started" {
						startedLine = l
						break
					}
				}
				if startedLine == nil {
					time.Sleep(25 * time.Millisecond)
				}
			}
			if startedLine == nil {
				t.Fatalf("timed out waiting for ts-egress started; diag:\n%s", diagBuf.bytes())
			}

			if got, _ := startedLine["connector"].(string); got != "" {
				t.Fatalf("ts-egress started advertised connector=%q, want empty", got)
			}

			time.Sleep(200 * time.Millisecond)
			select {
			case err := <-runErrCh:
				t.Fatalf("runWith exited unexpectedly: %v", err)
			default:
			}

			var connErrors []map[string]any
			for _, l := range diagBuf.lines(t) {
				if l["level"] == "ERROR" && strings.Contains(fmt.Sprint(l["msg"]), "connector") {
					connErrors = append(connErrors, l)
				}
			}
			if len(connErrors) != 1 {
				t.Fatalf("connector startup ERROR diagnostics = %d, want 1:\n%s", len(connErrors), diagBuf.bytes())
			}
			errLine := connErrors[0]
			if errLine["socket"] != sock || errLine["peer_user"] != tc.peerUser {
				t.Errorf("diagnostic missing safe context: %v", errLine)
			}
			if !strings.Contains(strings.ToLower(fmt.Sprint(errLine["msg"])), "restart") {
				t.Errorf("diagnostic should instruct operator to restart after fixing setup: %v", errLine)
			}
			if !strings.Contains(fmt.Sprint(errLine["err"]), tc.wantErrSub) {
				t.Errorf("diagnostic err = %v, want substring %q", errLine["err"], tc.wantErrSub)
			}
			assertNoSecretLeak(t, "diagnostic log", diagBuf.bytes(), authKeySentinel, testBearerSentinel, testGoogleCalID)

			if tc.activeSocket {
				conn, err := net.DialTimeout("unix", sock, time.Second)
				if err != nil {
					t.Fatalf("existing active socket disturbed: %v", err)
				}
				got, _ := io.ReadAll(conn)
				conn.Close()
				if string(got) != "existing-owner-ok" {
					t.Fatalf("existing active socket answered %q, want existing-owner-ok", got)
				}
			} else {
				if _, err := os.Lstat(sock); !os.IsNotExist(err) {
					t.Fatalf("socket created despite connector startup failure: %v", err)
				}
			}

			var helperConn net.Conn
			for wait := time.Now().Add(2 * time.Second); time.Now().Before(wait); time.Sleep(20 * time.Millisecond) {
				var derr error
				helperConn, derr = net.DialTimeout("tcp", helperAddr, 200*time.Millisecond)
				if derr == nil {
					break
				}
			}
			if helperConn == nil {
				t.Fatalf("ordinary egress helper at %s not listening", helperAddr)
			}
			_ = helperConn.SetDeadline(time.Now().Add(2 * time.Second))
			_, _ = helperConn.Write([]byte("CONNECT example.com:443 HTTP/1.1\r\nHost: example.com:443\r\n\r\n"))
			resp, err := http.ReadResponse(bufio.NewReader(helperConn), nil)
			helperConn.Close()
			if err != nil {
				t.Fatalf("helper response: %v", err)
			}
			resp.Body.Close()
			if resp.StatusCode != http.StatusForbidden {
				t.Fatalf("helper status = %d, want 403", resp.StatusCode)
			}

			egressTS := tsPtr.Load()
			elc, err := egressTS.LocalClient()
			if err != nil {
				t.Fatal(err)
			}
			est, err := elc.Status(ctx)
			if err != nil {
				t.Fatal(err)
			}
			control.SetSubnetRoutes(est.Self.PublicKey, tsaddr.ExitRoutes())

			aliceDir := filepath.Join(t.TempDir(), "alice")
			if err := os.MkdirAll(aliceDir, 0o700); err != nil {
				t.Fatal(err)
			}
			alice := &tsnet.Server{
				Dir:           aliceDir,
				ControlURL:    control.HTTPTestServer.URL,
				Hostname:      "alice",
				Store:         new(mem.Store),
				Ephemeral:     true,
				AdvertiseTags: []string{"tag:t3-alice"},
				UserLogf:      logger.Discard,
			}
			t.Cleanup(func() { alice.Close() })
			if _, err := alice.Up(ctx); err != nil {
				t.Fatal(err)
			}
			alc, err := alice.LocalClient()
			if err != nil {
				t.Fatal(err)
			}
			if _, err := alc.EditPrefs(ctx, &ipn.MaskedPrefs{
				Prefs:         ipn.Prefs{ExitNodeID: control.Node(est.Self.PublicKey).StableID},
				ExitNodeIDSet: true,
			}); err != nil {
				t.Fatal(err)
			}
			for {
				st, err := alc.Status(ctx)
				if err != nil {
					t.Fatal(err)
				}
				if p := st.Peer[est.Self.PublicKey]; p != nil && p.ExitNode && p.PrimaryRoutes != nil && p.PrimaryRoutes.Len() > 0 {
					break
				}
				if ctx.Err() != nil {
					t.Fatal("alice never got egress as exit node")
				}
				time.Sleep(50 * time.Millisecond)
			}

			for name, want := range map[string]dnsmessage.RCode{
				"svc.test.":   dnsmessage.RCodeSuccess,
				"other.test.": dnsmessage.RCodeRefused,
			} {
				c, err := alice.Dial(ctx, "udp", "203.0.113.53:53")
				if err != nil {
					t.Fatalf("alice dial dns %s: %v", name, err)
				}
				_, _ = c.Write(dnsQueryBytes(t, name))
				_ = c.SetReadDeadline(time.Now().Add(2 * time.Second))
				buf := make([]byte, 1500)
				n, err := c.Read(buf)
				c.Close()
				if err != nil {
					t.Fatalf("alice read dns %s: %v", name, err)
				}
				var m dnsmessage.Message
				if err := m.Unpack(buf[:n]); err != nil {
					t.Fatalf("unpack dns %s: %v", name, err)
				}
				if m.RCode != want {
					t.Errorf("dns %s: rcode = %v, want %v", name, m.RCode, want)
				}
			}

			if authCalls.Load() != 0 {
				t.Fatalf("authorize socket received %d calls, want 0", authCalls.Load())
			}
			var sawFlow, sawConnector bool
			for _, l := range auditBuf.lines(t) {
				switch l["msg"] {
				case "flow":
					sawFlow = true
				case "connector":
					sawConnector = true
				}
			}
			if !sawFlow || sawConnector {
				t.Fatalf("audit saw flow=%v connector=%v, want true and false", sawFlow, sawConnector)
			}
			assertNoSecretLeak(t, "audit log", auditBuf.bytes(), authKeySentinel, testBearerSentinel, testGoogleCalID)

			stopRun()
			select {
			case err := <-runErrCh:
				if err != nil {
					t.Fatalf("runWith shutdown returned %v, want nil", err)
				}
			case <-time.After(5 * time.Second):
				t.Fatal("runWith did not shut down cleanly")
			}
			if tc.activeSocket {
				conn, err := net.DialTimeout("unix", sock, time.Second)
				if err != nil {
					t.Fatalf("existing active socket disturbed on shutdown: %v", err)
				}
				got, _ := io.ReadAll(conn)
				conn.Close()
				if string(got) != "existing-owner-ok" {
					t.Fatalf("existing active socket after shutdown answered %q", got)
				}
			}
		})
	}
}
