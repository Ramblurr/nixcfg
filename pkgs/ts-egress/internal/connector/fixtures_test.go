package connector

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
	"flag"
	"fmt"
	"io"
	"log/slog"
	"math/big"
	"net"
	"net/http"
	"net/http/httptest"
	"net/url"
	"os"
	"path/filepath"
	"reflect"
	"slices"
	"strings"
	"sync"
	"testing"
	"time"
)

// The suites come from the transport-cases fixture suite of the contract;
// testdata/contracts mirrors the layout of its contracts directory.
var contractsDir = flag.String("contracts", "testdata/contracts", "contracts directory holding fixtures/ and transport-cases/")

const swampUser = "household-swamp"

type world struct {
	Links map[string]struct {
		Sub string `json:"sub"`
	} `json:"links"`
	Calendars        map[string]string `json:"calendars"`
	ForeignCalendars []string          `json:"foreignCalendars"`
	Tokens           map[string]struct {
		Bearer string `json:"bearer"`
	} `json:"tokens"`
}

// sentinels returns every bearer and Google calendar ID of the world.
func (w *world) sentinels() (bearers, calendars []string) {
	for _, t := range w.Tokens {
		bearers = append(bearers, t.Bearer)
	}
	for _, c := range w.Calendars {
		calendars = append(calendars, c)
	}
	return bearers, append(calendars, w.ForeignCalendars...)
}

func loadWorld(t *testing.T) *world {
	t.Helper()
	var w world
	for _, p := range []string{"fixtures/world.json", "transport-cases/fixtures/world.json"} {
		b, err := os.ReadFile(filepath.Join(*contractsDir, p))
		if err != nil {
			t.Fatal(err)
		}
		if err := json.Unmarshal(b, &w); err != nil {
			t.Fatal(err)
		}
	}
	return &w
}

type upstreamSpec struct {
	Status  int               `json:"status"`
	Headers map[string]string `json:"headers"`
	JSON    json.RawMessage   `json:"json"`
	Text    json.RawMessage   `json:"text"`
	Error   string            `json:"error"`
}

type responseSpec struct {
	Status  int               `json:"status"`
	Headers map[string]string `json:"headers"`
	JSON    json.RawMessage   `json:"json"`
}

// egressInput is one request on the connector socket, with the broker's and
// Google's behavior for it.
type egressInput struct {
	Step    string `json:"step"`
	Peer    string `json:"peer"`
	Request struct {
		Method  string          `json:"method"`
		Target  string          `json:"target"`
		Headers [][2]string     `json:"headers"`
		Body    json.RawMessage `json:"body"`
	} `json:"request"`
	Broker   json.RawMessage `json:"broker"`
	Upstream *upstreamSpec   `json:"upstream"`
}

type egressExpect struct {
	Authorize json.RawMessage `json:"authorize"`
	Outbound  json.RawMessage `json:"outbound"`
	Response  responseSpec    `json:"response"`
	Audit     map[string]any  `json:"audit"`
}

type fixtureCase struct {
	Case   string       `json:"case"`
	Input  egressInput  `json:"input"`
	Expect egressExpect `json:"expect"`
}

// chainCase is a sequence of egress steps, each checked on its own.
type chainCase struct {
	Case  string `json:"case"`
	Input struct {
		Steps []egressInput `json:"steps"`
	} `json:"input"`
	Expect []egressExpect `json:"expect"`
}

func loadCases[C any](t *testing.T, suite string) []C {
	t.Helper()
	b, err := os.ReadFile(filepath.Join(*contractsDir, "transport-cases/fixtures", suite+".json"))
	if err != nil {
		t.Fatal(err)
	}
	var cs []C
	if err := json.Unmarshal(b, &cs); err != nil {
		t.Fatal(err)
	}
	if len(cs) == 0 {
		t.Fatalf("%s: no cases", suite)
	}
	return cs
}

// expandBytes returns the bytes a fixture describes: a string, or a list of
// strings, {repeat, count} and {hex} parts.
func expandBytes(t *testing.T, raw json.RawMessage) []byte {
	t.Helper()
	if isNull(raw) {
		return nil
	}
	var s string
	if json.Unmarshal(raw, &s) == nil {
		return []byte(s)
	}
	var parts []json.RawMessage
	if err := json.Unmarshal(raw, &parts); err != nil {
		t.Fatalf("bytes: %s", raw)
	}
	var out bytes.Buffer
	for _, p := range parts {
		var part struct {
			Repeat *string `json:"repeat"`
			Count  int     `json:"count"`
			Hex    *string `json:"hex"`
		}
		switch {
		case json.Unmarshal(p, &s) == nil:
			out.WriteString(s)
		case json.Unmarshal(p, &part) == nil && part.Repeat != nil:
			out.WriteString(strings.Repeat(*part.Repeat, part.Count))
		case part.Hex != nil:
			var b byte
			for i := 0; i+1 < len(*part.Hex); i += 2 {
				fmt.Sscanf((*part.Hex)[i:i+2], "%02x", &b)
				out.WriteByte(b)
			}
		default:
			t.Fatalf("bytes part: %s", p)
		}
	}
	return out.Bytes()
}

func isNull(raw json.RawMessage) bool {
	return len(raw) == 0 || string(raw) == "null"
}

func decode(t *testing.T, b []byte) any {
	t.Helper()
	var v any
	if err := json.Unmarshal(b, &v); err != nil {
		t.Fatalf("decoding %q: %v", b, err)
	}
	return v
}

// seen is what the fake broker and the fake Google observed in one case.
type seen struct {
	mu        sync.Mutex
	authorize []byte
	outbound  map[string]any
	rawURI    string
}

// fakeBroker serves the authorization socket for one case. answer returns
// the bytes to write for the line it read, or nil to never answer.
func fakeBroker(t *testing.T, s *seen, answer func(line []byte) []byte) string {
	t.Helper()
	sock := filepath.Join(t.TempDir(), "authorize.sock")
	ln, err := net.Listen("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { ln.Close() })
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
				s.mu.Lock()
				s.authorize = line
				s.mu.Unlock()
				if a := answer(line); a != nil {
					conn.Write(a)
					return
				}
				io.Copy(io.Discard, conn)
			}()
		}
	}()
	return sock
}

// fakeGoogle is a loopback HTTPS server that records the request and
// answers as up says.
func fakeGoogle(t *testing.T, s *seen, up *upstreamSpec, body []byte) *httptest.Server {
	t.Helper()
	srv := httptest.NewUnstartedServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		reqBody, _ := io.ReadAll(r.Body)
		var segs []any
		for _, seg := range strings.Split(strings.TrimPrefix(r.URL.EscapedPath(), "/"), "/") {
			v, err := url.PathUnescape(seg)
			if err != nil {
				t.Errorf("outbound segment %q: %v", seg, err)
			}
			segs = append(segs, v)
		}
		query := map[string]any{}
		for k, vs := range r.URL.Query() {
			query[k] = vs[0]
		}
		headers := map[string]any{}
		for k, vs := range r.Header {
			if k == "Content-Length" || (k == "Connection" && len(vs) == 1 && vs[0] == "close") {
				continue
			}
			headers[strings.ToLower(k)] = strings.Join(vs, ",")
		}
		var j any
		if len(reqBody) > 0 {
			j = decode(t, reqBody)
		}
		s.mu.Lock()
		s.rawURI = r.RequestURI
		s.outbound = map[string]any{"method": r.Method, "host": r.Host, "path": segs, "query": query, "headers": headers, "json": j}
		s.mu.Unlock()
		for k, v := range up.Headers {
			w.Header()[k] = []string{v}
		}
		w.WriteHeader(up.Status)
		w.Write(body)
	}))
	srv.TLS = &tls.Config{Certificates: []tls.Certificate{googleCert().leaf}}
	srv.StartTLS()
	t.Cleanup(srv.Close)
	return srv
}

// googleCert is a CA and a leaf for www.googleapis.com, made once.
var googleCert = sync.OnceValue(func() struct {
	pool *x509.CertPool
	leaf tls.Certificate
} {
	key, _ := ecdsa.GenerateKey(elliptic.P256(), rand.Reader)
	tmpl := &x509.Certificate{
		SerialNumber:          big.NewInt(1),
		Subject:               pkix.Name{CommonName: "fake Google"},
		DNSNames:              []string{googleHost},
		NotBefore:             time.Now().Add(-time.Hour),
		NotAfter:              time.Now().Add(time.Hour),
		IsCA:                  true,
		BasicConstraintsValid: true,
		KeyUsage:              x509.KeyUsageCertSign | x509.KeyUsageDigitalSignature,
		ExtKeyUsage:           []x509.ExtKeyUsage{x509.ExtKeyUsageServerAuth},
	}
	der, err := x509.CreateCertificate(rand.Reader, tmpl, tmpl, &key.PublicKey, key)
	if err != nil {
		panic(err)
	}
	cert, _ := x509.ParseCertificate(der)
	pool := x509.NewCertPool()
	pool.AddCert(cert)
	return struct {
		pool *x509.CertPool
		leaf tls.Certificate
	}{pool, tls.Certificate{Certificate: [][]byte{der}, PrivateKey: key}}
})

type result struct {
	status    int
	headers   http.Header
	body      []byte
	authorize []byte
	outbound  map[string]any
	rawURI    string
	audit     map[string]any
	auditRaw  []byte
}

type harness struct {
	peer     string
	head     []byte
	body     []byte
	answer   func(line []byte) []byte
	upstream *upstreamSpec
	upBody   []byte
}

// run sends one request through a Connector on a real Unix socket, with a
// fake broker on another and a fake Google on loopback HTTPS.
func (h harness) run(t *testing.T) result {
	t.Helper()
	s := &seen{}
	var audit bytes.Buffer
	c := &Connector{
		Peer:             func(net.Conn) bool { return h.peer == swampUser },
		AuthorizeSocket:  fakeBroker(t, s, h.answer),
		AuthorizeTimeout: 300 * time.Millisecond,
		Audit:            slog.New(slog.NewJSONHandler(&audit, nil)),
	}
	if up := h.upstream; up != nil {
		srv := fakeGoogle(t, s, up, h.upBody)
		c.RootCAs = googleCert().pool
		c.Dial = func(ctx context.Context, network, address string) (net.Conn, error) {
			if up.Error != "" {
				return nil, errors.New("connection refused")
			}
			return (&net.Dialer{}).DialContext(ctx, network, srv.Listener.Addr().String())
		}
	}
	sock := filepath.Join(t.TempDir(), "connector.sock")
	ln, err := net.Listen("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	defer ln.Close()
	done := make(chan struct{})
	go func() {
		defer close(done)
		conn, err := ln.Accept()
		if err == nil {
			c.ServeConn(context.Background(), conn)
		}
	}()
	conn, err := net.Dial("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	defer conn.Close()
	go conn.Write(append(h.head, h.body...))
	resp, err := http.ReadResponse(bufio.NewReader(conn), nil)
	if err != nil {
		t.Fatal(err)
	}
	body, _ := io.ReadAll(resp.Body)
	conn.Close()
	<-done
	r := result{status: resp.StatusCode, headers: resp.Header, body: body, auditRaw: audit.Bytes()}
	s.mu.Lock()
	r.authorize, r.outbound, r.rawURI = s.authorize, s.outbound, s.rawURI
	s.mu.Unlock()
	lines := bytes.Split(bytes.TrimSpace(audit.Bytes()), []byte("\n"))
	if len(lines) != 1 {
		t.Fatalf("want one audit line, got %q", audit.Bytes())
	}
	r.audit = decode(t, lines[0]).(map[string]any)
	for _, k := range []string{"time", "level", "msg"} {
		delete(r.audit, k)
	}
	return r
}

func requestHead(method, target string, headers [][2]string, body []byte) []byte {
	var b bytes.Buffer
	fmt.Fprintf(&b, "%s %s HTTP/1.1\r\n", method, target)
	framed := false
	for _, h := range headers {
		fmt.Fprintf(&b, "%s: %s\r\n", h[0], h[1])
		switch strings.ToLower(h[0]) {
		case "content-length", "transfer-encoding":
			framed = true
		}
	}
	if body != nil && !framed {
		fmt.Fprintf(&b, "Content-Length: %d\r\n", len(body))
	}
	b.WriteString("\r\n")
	return b.Bytes()
}

// brokerAnswer returns the fake broker's behavior for a case. A "world"
// case is allowed with the world's bearer and calendar, or denied with the
// reason the case expects: the decision itself is ts-broker's and is
// covered by the authorize suite there.
func brokerAnswer(t *testing.T, w *world, in *egressInput, want *egressExpect) func([]byte) []byte {
	var spec struct {
		Answer json.RawMessage `json:"answer"`
		Raw    *string         `json:"raw"`
		None   *string         `json:"none"`
	}
	if !isNull(in.Broker) && string(in.Broker) != `"world"` {
		if err := json.Unmarshal(in.Broker, &spec); err != nil {
			t.Fatalf("broker: %s", in.Broker)
		}
	}
	return func(line []byte) []byte {
		switch {
		case spec.None != nil:
			return nil
		case spec.Raw != nil:
			return []byte(*spec.Raw)
		case spec.Answer != nil:
			return append(spec.Answer, '\n')
		}
		var req authorizeRequest
		if err := json.Unmarshal(line, &req); err != nil {
			t.Errorf("authorize line: %v", err)
		}
		var errResp struct {
			Error string `json:"error"`
		}
		_ = json.Unmarshal(want.Response.JSON, &errResp)
		a := map[string]any{"decision": "deny", "reason": "not_found"}
		if reason, ok := strings.CutPrefix(errResp.Error, "broker-"); ok {
			a["reason"] = reason
		} else {
			a = map[string]any{
				"decision": "allow",
				"bearer":   w.Tokens[w.Links[req.AccountID].Sub].Bearer,
				"resource": nil,
			}
			if req.CalendarID != nil {
				a["resource"] = w.Calendars[*req.CalendarID]
			}
		}
		b, _ := json.Marshal(a)
		return append(b, '\n')
	}
}

func runSuite(t *testing.T, suite string) {
	w := loadWorld(t)
	for _, fc := range loadCases[fixtureCase](t, suite) {
		t.Run(fc.Case, func(t *testing.T) {
			t.Parallel()
			egressStep(t, w, &fc.Input, &fc.Expect)
		})
	}
}

func egressStep(t *testing.T, w *world, in *egressInput, want *egressExpect) {
	t.Helper()
	req := in.Request
	body := expandBytes(t, req.Body)
	h := harness{
		peer:     in.Peer,
		head:     requestHead(req.Method, req.Target, req.Headers, body),
		body:     body,
		answer:   brokerAnswer(t, w, in, want),
		upstream: in.Upstream,
	}
	if up := in.Upstream; up != nil {
		h.upBody = expandBytes(t, up.Text)
		if !isNull(up.JSON) {
			h.upBody = up.JSON
		}
	}
	r := h.run(t)
	checkCase(t, in, want, r)
	bearers, calendars := w.sentinels()
	setupAnswer := strings.Contains(req.Target, "/users/me/calendarList") && r.status/100 == 2
	scanLeaks(t, r, bearers, calendars, setupAnswer)
}

func checkCase(t *testing.T, in *egressInput, want *egressExpect, r result) {
	t.Helper()
	if isNull(want.Authorize) != (r.authorize == nil) {
		t.Errorf("authorize: want %s, broker got %q", want.Authorize, r.authorize)
	} else if r.authorize != nil && !reflect.DeepEqual(decode(t, want.Authorize), decode(t, r.authorize)) {
		t.Errorf("authorize line:\n got %s\nwant %s", r.authorize, want.Authorize)
	}
	unreachable := in.Upstream != nil && in.Upstream.Error != ""
	switch {
	case unreachable:
		// The fixture records the request ts-egress tried to send; no
		// Google saw it.
		if r.outbound != nil {
			t.Errorf("Google reached: %v", r.outbound)
		}
	case isNull(want.Outbound) != (r.outbound == nil):
		t.Errorf("outbound: want %s, Google got %v", want.Outbound, r.outbound)
	case r.outbound != nil:
		got, _ := json.Marshal(r.outbound)
		if !reflect.DeepEqual(decode(t, want.Outbound), decode(t, got)) {
			t.Errorf("outbound:\n got %s\nwant %s", got, want.Outbound)
		}
	}
	if r.status != want.Response.Status {
		t.Errorf("status %d, want %d (body %s)", r.status, want.Response.Status, r.body)
	}
	for k := range r.headers {
		switch k {
		case "Content-Type", "Etag", "Content-Length", "Connection":
		default:
			t.Errorf("unexpected header %s", k)
		}
	}
	gotHeaders := map[string]string{"content-type": r.headers.Get("Content-Type")}
	if e := r.headers.Values("Etag"); len(e) > 0 {
		gotHeaders["etag"] = strings.Join(e, ",")
	}
	if !reflect.DeepEqual(gotHeaders, want.Response.Headers) {
		t.Errorf("headers %v, want %v", gotHeaders, want.Response.Headers)
	}
	if !reflect.DeepEqual(decode(t, r.body), decode(t, want.Response.JSON)) {
		t.Errorf("body:\n got %s\nwant %s", r.body, want.Response.JSON)
	}
	wantAudit, _ := json.Marshal(want.Audit)
	if !reflect.DeepEqual(r.audit, decode(t, wantAudit)) {
		t.Errorf("audit:\n got %v\nwant %v", r.audit, want.Audit)
	}
}

// scanLeaks fails when a bearer or a Google calendar ID reaches the broker
// line, the audit or the answer to Swamp. A successful setup answer may carry
// raw IDs in items[].id and items[].summary only; the rest of it, headers
// included, is also scanned for every ID that page lists.
func scanLeaks(t *testing.T, r result, bearers, calendars []string, setupAnswer bool) {
	t.Helper()
	var reply bytes.Buffer
	r.headers.Write(&reply)
	reply.Write(r.body)
	channels := map[string][]byte{"authorize line": r.authorize, "audit": r.auditRaw, "answer": reply.Bytes()}
	ids := calendars
	if setupAnswer {
		var page struct {
			Items []map[string]any `json:"items"`
		}
		var rest map[string]any
		if json.Unmarshal(r.body, &page) != nil || json.Unmarshal(r.body, &rest) != nil {
			t.Fatalf("setup answer: %s", r.body)
		}
		ids = slices.Clone(calendars)
		for _, item := range page.Items {
			if id, ok := item["id"].(string); ok {
				ids = append(ids, id)
			}
			delete(item, "id")
			delete(item, "summary")
		}
		rest["items"] = page.Items
		var outside bytes.Buffer
		r.headers.Write(&outside)
		json.NewEncoder(&outside).Encode(rest)
		channels["answer outside items[].id and summary"] = outside.Bytes()
	}
	for name, b := range channels {
		lower := strings.ToLower(string(b))
		for _, s := range bearers {
			if strings.Contains(lower, strings.ToLower(s)) {
				t.Errorf("bearer in %s", name)
			}
		}
		if name == "answer" && setupAnswer {
			continue
		}
		for _, s := range ids {
			if strings.Contains(lower, strings.ToLower(s)) {
				t.Errorf("Google calendar ID %s in %s", s, name)
			}
		}
	}
}

func TestEgressRequestSuite(t *testing.T) { runSuite(t, "egress-request") }

func TestEgressForwardSuite(t *testing.T) { runSuite(t, "egress-forward") }

func TestEventChainSuite(t *testing.T) {
	w := loadWorld(t)
	for _, cc := range loadCases[chainCase](t, "event-chain") {
		t.Run(cc.Case, func(t *testing.T) {
			t.Parallel()
			if len(cc.Input.Steps) != len(cc.Expect) {
				t.Fatalf("%d steps, %d expectations", len(cc.Input.Steps), len(cc.Expect))
			}
			for i := range cc.Input.Steps {
				if step := cc.Input.Steps[i].Step; step != "egress" {
					t.Fatalf("step %d is %q; only egress steps run here", i+1, step)
				}
				t.Run(fmt.Sprint("step ", i+1), func(t *testing.T) {
					egressStep(t, w, &cc.Input.Steps[i], &cc.Expect[i])
				})
			}
		})
	}
}
