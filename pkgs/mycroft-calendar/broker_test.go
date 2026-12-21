package main

import (
	"bufio"
	"bytes"
	"cmp"
	"context"
	"encoding/json"
	"io"
	"log"
	"net"
	"net/http"
	"net/url"
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"sync"
	"testing"
	"time"
)

const (
	origin = "https://calendar.test"
	login  = "viki@passkey"
)

type clock struct {
	mu sync.Mutex
	t  time.Time
}

func (c *clock) now() time.Time {
	c.mu.Lock()
	defer c.mu.Unlock()
	return c.t
}

func (c *clock) advance(d time.Duration) {
	c.mu.Lock()
	defer c.mu.Unlock()
	c.t = c.t.Add(d)
}

// harness runs the broker on real Unix sockets against fakeGoogle and keeps
// a transcript of everything the broker said to browsers, the agent and the
// log.
type harness struct {
	t            *testing.T
	google       *fakeGoogle
	clock        *clock
	cfg          config
	runDir       string
	cookie       string
	browserLogin string
	stop         func()
	mu           sync.Mutex
	browser      strings.Builder
	agent        strings.Builder
	logs         bytes.Buffer
	states       []string // OAuth states seen in authorization URLs
}

func newHarness(t *testing.T) *harness {
	g := newFakeGoogle(t)
	runDir, err := os.MkdirTemp("", "mc")
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { os.RemoveAll(runDir) })
	h := &harness{
		t: t, google: g, runDir: runDir,
		clock: &clock{t: time.Date(2026, 12, 21, 9, 0, 0, 0, time.UTC)},
	}
	h.cfg = config{
		origin:   origin,
		login:    login,
		stateDir: filepath.Join(t.TempDir(), "state"),
		client:   &client{id: clientID, secret: clientSecret, redirect: origin + "/oauth/callback"},
		google:   g.endpoints(),
		http:     g.srv.Client(),
		now:      h.clock.now,
	}
	if err := os.Mkdir(h.cfg.stateDir, 0o755); err != nil {
		t.Fatal(err)
	}
	log.SetOutput(&lockedWriter{h: h})
	t.Cleanup(func() {
		h.stop()
		log.SetOutput(os.Stderr)
		h.checkTranscript()
	})
	h.start()
	return h
}

type lockedWriter struct{ h *harness }

func (w *lockedWriter) Write(p []byte) (int, error) {
	w.h.mu.Lock()
	defer w.h.mu.Unlock()
	return w.h.logs.Write(p)
}

func (h *harness) start() {
	b, err := newBroker(h.cfg)
	if err != nil {
		h.t.Fatal(err)
	}
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan error, 1)
	go func() { done <- b.serve(ctx, h.runDir) }()
	h.stop = func() {
		cancel()
		if err := <-done; err != nil {
			h.t.Errorf("serve: %v", err)
		}
	}
	for range 200 {
		if _, err := os.Stat(filepath.Join(h.runDir, "agent.sock")); err == nil {
			return
		}
		time.Sleep(5 * time.Millisecond)
	}
	h.t.Fatal("sockets never appeared")
}

func (h *harness) restart() {
	h.stop()
	h.start()
}

// checkTranscript fails when a credential, OAuth state or raw calendar ID
// reached any output.
func (h *harness) checkTranscript() {
	h.mu.Lock()
	defer h.mu.Unlock()
	all := h.browser.String() + h.agent.String() + h.logs.String()
	for _, bad := range []string{sentinel, "CALID", h.google.srv.URL} {
		if strings.Contains(all, bad) {
			h.t.Errorf("output leaked %q", bad)
		}
	}
	quiet := h.agent.String() + h.logs.String()
	for _, s := range h.states {
		if strings.Contains(quiet, s) {
			h.t.Error("OAuth state reached the agent or the log")
		}
	}
}

type browserReq struct {
	method, path string
	form         url.Values
	header       http.Header
	cookie       *string // overrides the harness session
	noCSRF       bool
}

type response struct {
	status   int
	location string
	body     string
}

var csrfField = regexp.MustCompile(`name="csrf" value="([^"]+)"`)

func (h *harness) do(br browserReq) response {
	h.t.Helper()
	c := &http.Client{
		Transport: &http.Transport{DialContext: func(ctx context.Context, _, _ string) (net.Conn, error) {
			return (&net.Dialer{}).DialContext(ctx, "unix", filepath.Join(h.runDir, "browser.sock"))
		}},
		CheckRedirect: func(*http.Request, []*http.Request) error { return http.ErrUseLastResponse },
	}
	if h.cookie == "" && br.cookie == nil && br.method == http.MethodPost {
		h.do(browserReq{path: "/"})
	}
	cookie := h.cookie
	if br.cookie != nil {
		cookie = *br.cookie
	}
	method := cmp.Or(br.method, http.MethodGet)
	var body io.Reader
	if method == http.MethodPost {
		form := url.Values{}
		for k, v := range br.form {
			form[k] = v
		}
		if !br.noCSRF && !form.Has("csrf") {
			form.Set("csrf", h.csrfFor(cookie))
		}
		body = strings.NewReader(form.Encode())
	}
	req, err := http.NewRequest(method, "http://localhost"+br.path, body)
	if err != nil {
		h.t.Fatal(err)
	}
	req.Header.Set("Tailscale-User-Login", cmp.Or(h.browserLogin, login))
	req.Header.Set("X-Forwarded-Host", "calendar.test")
	req.Header.Set("X-Forwarded-Proto", "https")
	if method == http.MethodPost {
		req.Header.Set("Origin", origin)
		req.Header.Set("Content-Type", "application/x-www-form-urlencoded")
	}
	for k, v := range br.header {
		req.Header[k] = v
	}
	if cookie != "" {
		req.AddCookie(&http.Cookie{Name: sessionCookie, Value: cookie})
	}
	resp, err := c.Do(req)
	if err != nil {
		h.t.Fatal(err)
	}
	defer resp.Body.Close()
	raw, _ := io.ReadAll(resp.Body)
	if strings.Contains(string(raw), "<form") && resp.Header.Get("Referrer-Policy") != "same-origin" {
		h.t.Error("form pages must preserve Origin for same-origin submissions")
	}
	if br.cookie == nil {
		for _, ck := range resp.Cookies() {
			if ck.Name == sessionCookie {
				if !ck.Secure || !ck.HttpOnly || ck.SameSite != http.SameSiteLaxMode || ck.Path != "/" {
					h.t.Errorf("session cookie attributes: %+v", ck)
				}
				h.cookie = ck.Value
			}
		}
	}
	h.mu.Lock()
	resp.Header.Write(&h.browser)
	h.browser.Write(raw)
	h.mu.Unlock()
	return response{resp.StatusCode, resp.Header.Get("Location"), string(raw)}
}

// csrfFor loads the start page as the given session and returns its form
// token.
func (h *harness) csrfFor(cookie string) string {
	p := h.do(browserReq{path: "/", cookie: &cookie})
	m := csrfField.FindStringSubmatch(p.body)
	if m == nil {
		return ""
	}
	return m[1]
}

func (h *harness) rpc(req string) map[string]any {
	h.t.Helper()
	conn, err := net.Dial("unix", filepath.Join(h.runDir, "agent.sock"))
	if err != nil {
		h.t.Fatal(err)
	}
	defer conn.Close()
	if _, err := io.WriteString(conn, req+"\n"); err != nil {
		h.t.Fatal(err)
	}
	line, err := bufio.NewReader(conn).ReadString('\n')
	if err != nil {
		h.t.Fatal(err)
	}
	h.mu.Lock()
	h.agent.WriteString(line)
	h.mu.Unlock()
	var out map[string]any
	if err := json.Unmarshal([]byte(line), &out); err != nil {
		h.t.Fatalf("reply %q: %v", line, err)
	}
	return out
}

func (h *harness) status() string {
	h.t.Helper()
	return h.method("status", "{}")["status"].(string)
}

func (h *harness) method(name, args string) map[string]any {
	h.t.Helper()
	return h.rpc(`{"method":"` + name + `","args":` + args + `}`)
}

func wantReply(t *testing.T, got map[string]any, want string) {
	t.Helper()
	var w map[string]any
	if err := json.Unmarshal([]byte(want), &w); err != nil {
		t.Fatal(err)
	}
	raw, _ := json.Marshal(got)
	normal, _ := json.Marshal(w)
	if string(raw) != string(normal) {
		t.Errorf("reply %s, want %s", raw, want)
	}
}

// beginConsent claims the pending flow in this session and returns the
// authorization URL the browser was sent to.
func (h *harness) beginConsent() *url.URL {
	h.t.Helper()
	p := h.do(browserReq{method: "POST", path: "/connect"})
	u, err := url.Parse(p.location)
	if p.status != http.StatusSeeOther || err != nil || !strings.HasPrefix(p.location, "https://accounts.example/o/oauth2/v2/auth?") {
		h.t.Fatalf("connect: %d %q", p.status, p.location)
	}
	h.states = append(h.states, u.Query().Get("state"))
	return u
}

func (h *harness) callback(auth *url.URL, code string) response {
	q := url.Values{"state": {auth.Query().Get("state")}, "code": {code}, "scope": {scopeEvents}}
	return h.do(browserReq{path: "/oauth/callback?" + q.Encode()})
}

var choiceField = regexp.MustCompile(`value="([^"]+)" required> ([^<]+)</label>`)

// connect runs the whole consent and picks the named calendar.
func (h *harness) connect(name string) {
	h.t.Helper()
	wantReply(h.t, h.method("authorize", "{}"), `{"status":"pending"}`)
	h.chooseCalendar(name)
}

func (h *harness) chooseCalendar(name string) {
	h.t.Helper()
	auth := h.beginConsent()
	code := h.google.consent(auth.Query().Get("code_challenge"))
	if p := h.callback(auth, code); p.status != http.StatusSeeOther || p.location != "/" {
		h.t.Fatalf("callback: %d %q", p.status, p.location)
	}
	home := h.do(browserReq{path: "/"})
	for _, m := range choiceField.FindAllStringSubmatch(home.body, -1) {
		if m[2] == name {
			if p := h.do(browserReq{method: "POST", path: "/choose", form: url.Values{"calendar": {m[1]}}}); p.status != http.StatusSeeOther {
				h.t.Fatalf("choose: %d", p.status)
			}
			return
		}
	}
	h.t.Fatalf("calendar %q not offered in %s", name, home.body)
}

func fileMode(t *testing.T, path string) os.FileMode {
	t.Helper()
	fi, err := os.Stat(path)
	if err != nil {
		t.Fatal(err)
	}
	return fi.Mode().Perm()
}

func TestBrowserOnlyMember(t *testing.T) {
	h := newHarness(t)
	h.cfg.browserLogin = "other@passkey"
	h.restart()
	status := func(want string) {
		t.Helper()
		p := h.do(browserReq{path: "/status"})
		if p.status != 200 || strings.TrimSpace(p.body) != `{"status":"`+want+`"}` {
			t.Fatalf("status: %d %q", p.status, p.body)
		}
	}
	h.browserLogin = "unknown"
	if h.do(browserReq{path: "/status"}).status != 403 {
		t.Fatal("unknown login")
	}
	h.browserLogin = h.cfg.browserLogin
	h.google.set(func(f *fakeGoogle) { f.scope = scopeCalendar })
	status("disconnected")
	if h.beginConsent().Query().Get("scope") != scopeCalendar {
		t.Fatal("browser-only flow requested more than calendar list access")
	}
	h.chooseCalendar("Family &lt;Kids&gt;")
	status("connected")
	h.restart()
	status("connected")
	if h.status() != "disconnected" {
		t.Fatal("agent acquired browser member's grant")
	}
	h.browserLogin = login
	status("disconnected")
	h.method("authorize", "{}")
	status("pending")
	h.browserLogin = h.cfg.browserLogin
	status("connected")
	if p := h.do(browserReq{method: "POST", path: "/disconnect"}); p.status != 303 {
		t.Fatalf("disconnect: %d", p.status)
	}
	status("disconnected")
	if h.status() != "pending" {
		t.Fatal("browser reset another member's pending consent")
	}
}

func TestConsentFlow(t *testing.T) {
	h := newHarness(t)
	if m := fileMode(t, filepath.Join(h.runDir, "browser.sock")); m != 0o600 {
		t.Errorf("browser.sock mode %o", m)
	}
	if m := fileMode(t, filepath.Join(h.runDir, "agent.sock")); m != 0o660 {
		t.Errorf("agent.sock mode %o", m)
	}
	if s := h.status(); s != "disconnected" {
		t.Fatalf("status %s", s)
	}
	if p := h.do(browserReq{path: "/"}); !strings.Contains(p.body, "Ask Mycroft to connect") || strings.Contains(p.body, "<form") {
		t.Errorf("idle page offered a form: %s", p.body)
	}
	wantReply(t, h.method("authorize", "{}"), `{"status":"pending"}`)
	if s := h.status(); s != "pending" {
		t.Fatalf("status %s", s)
	}
	if p := h.do(browserReq{path: "/"}); !strings.Contains(p.body, `action="/connect"`) {
		t.Fatalf("no connect form: %s", p.body)
	}
	auth := h.beginConsent()
	q := auth.Query()
	for k, want := range map[string]string{
		"client_id":             clientID,
		"redirect_uri":          origin + "/oauth/callback",
		"response_type":         "code",
		"code_challenge_method": "S256",
		"access_type":           "offline",
		"prompt":                "consent",
		"scope":                 scopeEvents + " " + scopeCalendar,
	} {
		if q.Get(k) != want {
			t.Errorf("auth %s = %q, want %q", k, q.Get(k), want)
		}
	}
	if len(q.Get("state")) < 43 || len(q.Get("code_challenge")) != 43 {
		t.Errorf("weak state or challenge: %v", q)
	}

	code := h.google.consent(q.Get("code_challenge"))
	if p := h.callback(auth, code); p.status != http.StatusSeeOther || p.location != "/" {
		t.Fatalf("callback: %d %q", p.status, p.location)
	}
	if p := h.callback(auth, code); p.status != http.StatusBadRequest {
		t.Errorf("replayed callback while choosing: %d", p.status)
	}
	home := h.do(browserReq{path: "/"})
	if !strings.Contains(home.body, "Family &lt;Kids&gt;") || !strings.Contains(home.body, "viki@example.com") {
		t.Fatalf("chooser: %s", home.body)
	}
	if s := h.status(); s != "pending" {
		t.Errorf("status while choosing %s", s)
	}
	if p := h.do(browserReq{method: "POST", path: "/choose", form: url.Values{"calendar": {familyCal}}}); p.status != http.StatusBadRequest {
		t.Errorf("raw calendar ID accepted as a choice: %d", p.status)
	}
	var handle string
	for _, m := range choiceField.FindAllStringSubmatch(home.body, -1) {
		if m[2] == "Family &lt;Kids&gt;" {
			handle = m[1]
		}
	}
	if p := h.do(browserReq{method: "POST", path: "/choose", form: url.Values{"calendar": {handle}}}); p.status != http.StatusSeeOther {
		t.Fatalf("choose: %d", p.status)
	}

	if s := h.status(); s != "connected" {
		t.Fatalf("status %s", s)
	}
	if p := h.do(browserReq{path: "/"}); !strings.Contains(p.body, "<strong>Family &lt;Kids&gt;</strong>") {
		t.Errorf("connected page: %s", p.body)
	}
	if m := fileMode(t, h.cfg.stateDir); m != 0o700 {
		t.Errorf("state dir mode %o", m)
	}
	if m := fileMode(t, filepath.Join(h.cfg.stateDir, grantFile)); m != 0o600 {
		t.Errorf("grant mode %o", m)
	}

	if p := h.callback(auth, code); p.status != http.StatusBadRequest {
		t.Errorf("replayed callback: %d", p.status)
	}
	wantReply(t, h.method("authorize", "{}"), `{"status":"connected"}`)
	if s := h.status(); s != "connected" {
		t.Errorf("replay or authorize changed status to %s", s)
	}
}

func TestConsentInterrupted(t *testing.T) {
	t.Run("denied", func(t *testing.T) {
		h := newHarness(t)
		h.method("authorize", "{}")
		auth := h.beginConsent()
		q := url.Values{"state": {auth.Query().Get("state")}, "error": {"access_denied"}}
		if p := h.do(browserReq{path: "/oauth/callback?" + q.Encode()}); p.location != "/" {
			t.Fatalf("denied callback: %d %q", p.status, p.location)
		}
		if s := h.status(); s != "failed" {
			t.Errorf("status %s", s)
		}
		if p := h.do(browserReq{path: "/"}); !strings.Contains(p.body, "was not connected") {
			t.Errorf("failed page: %s", p.body)
		}
		wantReply(t, h.method("authorize", "{}"), `{"status":"pending"}`)
	})

	t.Run("a second tab cannot restart consent during exchange", func(t *testing.T) {
		h := newHarness(t)
		h.method("authorize", "{}")
		auth := h.beginConsent()
		h.google.set(func(f *fakeGoogle) {
			f.beforeToken = func() {
				if p := h.do(browserReq{method: "POST", path: "/connect"}); p.location != "/" {
					t.Error("second tab started another exchange")
				}
			}
		})
		h.callback(auth, h.google.consent(auth.Query().Get("code_challenge")))
		if p := h.do(browserReq{path: "/"}); !strings.Contains(p.body, "/choose") {
			t.Error("first exchange lost its calendar choices")
		}
	})

	t.Run("retried consent voids the earlier state", func(t *testing.T) {
		h := newHarness(t)
		h.method("authorize", "{}")
		first := h.beginConsent()
		second := h.beginConsent()
		if p := h.callback(first, h.google.consent(first.Query().Get("code_challenge"))); p.status != http.StatusBadRequest {
			t.Errorf("stale state accepted: %d", p.status)
		}
		if p := h.callback(second, h.google.consent(second.Query().Get("code_challenge"))); p.location != "/" {
			t.Errorf("current state refused: %d", p.status)
		}
	})

	t.Run("expired", func(t *testing.T) {
		h := newHarness(t)
		h.method("authorize", "{}")
		auth := h.beginConsent()
		h.clock.advance(pendingFor + time.Second)
		if s := h.status(); s != "disconnected" {
			t.Errorf("status %s", s)
		}
		if p := h.callback(auth, h.google.consent(auth.Query().Get("code_challenge"))); p.status != http.StatusBadRequest {
			t.Errorf("expired callback: %d", p.status)
		}
	})

	t.Run("restart clears pending", func(t *testing.T) {
		h := newHarness(t)
		h.method("authorize", "{}")
		auth := h.beginConsent()
		h.restart()
		if s := h.status(); s != "disconnected" {
			t.Errorf("status %s", s)
		}
		if p := h.callback(auth, h.google.consent(auth.Query().Get("code_challenge"))); p.status != http.StatusBadRequest {
			t.Errorf("callback after restart: %d", p.status)
		}
	})

	t.Run("other browser session", func(t *testing.T) {
		h := newHarness(t)
		h.method("authorize", "{}")
		stranger := strings.Repeat("x", 43)
		strangerForm := h.csrfFor(stranger)
		auth := h.beginConsent()
		other := ""
		p := h.do(browserReq{path: "/", cookie: &other})
		if !strings.Contains(p.body, "started in another browser") {
			t.Errorf("second browser page: %s", p.body)
		}
		q := url.Values{"state": {auth.Query().Get("state")}, "code": {h.google.consent(auth.Query().Get("code_challenge"))}}
		if p := h.do(browserReq{path: "/oauth/callback?" + q.Encode(), cookie: &stranger}); p.status != http.StatusBadRequest {
			t.Errorf("callback from another session: %d", p.status)
		}
		if p := h.do(browserReq{method: "POST", path: "/connect", cookie: &stranger, form: url.Values{"csrf": {strangerForm}}}); p.location != "/" {
			t.Errorf("another session claimed the flow: %d %q", p.status, p.location)
		}
		if p := h.callback(auth, h.google.consent(auth.Query().Get("code_challenge"))); p.location != "/" {
			t.Errorf("owner's callback refused: %d", p.status)
		}
	})

	t.Run("missing calendar scope", func(t *testing.T) {
		h := newHarness(t)
		h.google.set(func(g *fakeGoogle) { g.scope = scopeEvents })
		h.method("authorize", "{}")
		auth := h.beginConsent()
		h.callback(auth, h.google.consent(auth.Query().Get("code_challenge")))
		if s := h.status(); s != "failed" {
			t.Errorf("status %s", s)
		}
		waitFor(t, func() bool {
			h.google.mu.Lock()
			defer h.google.mu.Unlock()
			return len(h.google.revoked) == 1
		})
	})

	t.Run("disconnect invalidates pending", func(t *testing.T) {
		h := newHarness(t)
		h.method("authorize", "{}")
		h.do(browserReq{path: "/"})
		csrf := h.csrfFor(h.cookie)
		auth := h.beginConsent()
		wantReply(t, h.method("disconnect", "{}"), `{"status":"disconnected"}`)
		if p := h.callback(auth, h.google.consent(auth.Query().Get("code_challenge"))); p.status != http.StatusBadRequest {
			t.Errorf("callback after disconnect: %d", p.status)
		}
		if p := h.do(browserReq{method: "POST", path: "/connect", form: url.Values{"csrf": {csrf}}}); p.location != "/" {
			t.Errorf("open form after disconnect went to %d %q", p.status, p.location)
		}
	})
}

func waitFor(t *testing.T, cond func() bool) {
	t.Helper()
	for range 200 {
		if cond() {
			return
		}
		time.Sleep(5 * time.Millisecond)
	}
	t.Fatal("condition never held")
}

func TestBrowserGuards(t *testing.T) {
	h := newHarness(t)
	h.method("authorize", "{}")
	for name, header := range map[string]http.Header{
		"no host":      {"X-Forwarded-Host": {}},
		"wrong host":   {"X-Forwarded-Host": {"other.test"}},
		"two hosts":    {"X-Forwarded-Host": {"calendar.test", "other.test"}},
		"wrong scheme": {"X-Forwarded-Proto": {"http"}},
		"no login":     {"Tailscale-User-Login": {}},
		"wrong login":  {"Tailscale-User-Login": {"casey@passkey"}},
		"two logins":   {"Tailscale-User-Login": {login, login}},
		"login prefix": {"Tailscale-User-Login": {login + "x"}},
	} {
		if p := h.do(browserReq{path: "/", header: header}); p.status != http.StatusForbidden || strings.Contains(p.body, "csrf") {
			t.Errorf("%s: %d", name, p.status)
		}
	}
	csrf := h.csrfFor(h.cookie)
	stranger := strings.Repeat("y", 43)
	for name, br := range map[string]browserReq{
		"no origin":     {method: "POST", path: "/connect", header: http.Header{"Origin": {}}},
		"wrong origin":  {method: "POST", path: "/connect", header: http.Header{"Origin": {"https://evil.test"}}},
		"no token":      {method: "POST", path: "/connect", noCSRF: true},
		"no cookie":     {method: "POST", path: "/connect", form: url.Values{"csrf": {csrf}}, cookie: new(string)},
		"foreign token": {method: "POST", path: "/connect", form: url.Values{"csrf": {csrf}}, cookie: &stranger},
	} {
		if p := h.do(br); p.status != http.StatusForbidden {
			t.Errorf("%s: %d", name, p.status)
		}
	}
	h.restart()
	h.method("authorize", "{}")
	if p := h.do(browserReq{method: "POST", path: "/connect", form: url.Values{"csrf": {csrf}}}); p.status != http.StatusForbidden {
		t.Errorf("form token survived a restart: %d", p.status)
	}
	if s := h.status(); s != "pending" {
		t.Errorf("rejected posts changed status to %s", s)
	}
}

// TestWrongHost drives the handler directly, since an HTTP client always
// sends the URL's host.
func TestWrongHost(t *testing.T) {
	h := newHarness(t)
	b, err := newBroker(h.cfg)
	if err != nil {
		t.Fatal(err)
	}
	req, _ := http.NewRequest("GET", "http://evil.test/", nil)
	req.Header.Set("Tailscale-User-Login", login)
	req.Header.Set("X-Forwarded-Host", "calendar.test")
	req.Header.Set("X-Forwarded-Proto", "https")
	rec := &recorder{header: http.Header{}}
	b.browserHandler().ServeHTTP(rec, req)
	if rec.status != http.StatusForbidden {
		t.Errorf("wrong host: %d", rec.status)
	}
}

type recorder struct {
	header http.Header
	status int
}

func (r *recorder) Header() http.Header         { return r.header }
func (r *recorder) Write(p []byte) (int, error) { return len(p), nil }
func (r *recorder) WriteHeader(s int)           { r.status = s }

func TestEvents(t *testing.T) {
	h := newHarness(t)
	h.connect("Family &lt;Kids&gt;")

	wantReply(t, h.method("list", `{"timeMin":"2026-12-21T00:00:00+01:00","timeMax":"2027-01-20T00:00:00+01:00"}`),
		`{"events":[`+
			`{"id":"evt1","etag":"\"1\"","summary":"Swim class","start":"2026-12-22T16:00:00+01:00","end":"2026-12-22T17:00:00+01:00","description":"Bring towels","location":"Pool"},`+
			`{"id":"evt2","etag":"\"2\"","summary":"Holiday","start":"2026-12-24","end":"2026-12-27"}`+
			`],"truncated":false}`)
	h.google.set(func(g *fakeGoogle) { g.morePages = true })
	if got := h.method("list", `{"timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-22T00:00:00Z"}`); got["truncated"] != true {
		t.Errorf("more pages not reported: %v", got)
	}

	wantReply(t, h.method("get", `{"id":"evt2"}`),
		`{"event":{"id":"evt2","etag":"\"2\"","summary":"Holiday","start":"2026-12-24","end":"2026-12-27"}}`)
	wantReply(t, h.method("get", `{"id":"private1"}`), `{"error":"not_found"}`)

	created := h.method("create", `{"summary":"Dentist","start":"2027-01-05T10:00:00+01:00","end":"2027-01-05T11:00:00+01:00","location":"Main St"}`)
	ev, _ := created["event"].(map[string]any)
	if ev["summary"] != "Dentist" || ev["start"] != "2027-01-05T10:00:00+01:00" || ev["location"] != "Main St" || ev["id"] == "" {
		t.Errorf("create: %v", created)
	}

	updated := h.method("update", `{"id":"evt1","etag":"\"1\"","changes":{"summary":"Swim gala","description":""}}`)
	ev, _ = updated["event"].(map[string]any)
	if ev["summary"] != "Swim gala" || ev["description"] != nil || ev["location"] != "Pool" || ev["etag"] == `"1"` {
		t.Errorf("update: %v", updated)
	}
	stored := h.google.event(familyCal, "evt1")
	if stored["colorId"] != "5" || stored["attendees"] == nil || stored["location"] != "Pool" {
		t.Errorf("patch lost unrelated fields: %v", stored)
	}
	wantReply(t, h.method("update", `{"id":"evt1","etag":"\"1\"","changes":{"summary":"Stale"}}`), `{"error":"conflict"}`)
	if s := h.google.event(familyCal, "evt1")["summary"]; s != "Swim gala" {
		t.Errorf("stale update applied: %v", s)
	}

	etag := stored["etag"].(string)
	etagJSON, _ := json.Marshal(etag)
	got := h.method("update", `{"id":"evt1","etag":`+string(etagJSON)+`,"changes":{"start":"2026-12-22","end":"2026-12-23"}}`)
	if ev, _ := got["event"].(map[string]any); ev["start"] != "2026-12-22" || ev["end"] != "2026-12-23" {
		t.Errorf("switch to all-day: %v", got)
	}
	if start := h.google.event(familyCal, "evt1")["start"]; start.(map[string]any)["timeZone"] != "Europe/Vienna" {
		t.Errorf("patch dropped start.timeZone: %v", start)
	}

	var patches []apiCall
	for _, c := range h.google.recorded() {
		if c.Calendar != familyCal {
			t.Errorf("%s touched calendar %s", c.Method, c.Calendar)
		}
		if c.Method == "PATCH" {
			patches = append(patches, c)
		}
	}
	want := []apiCall{
		{"PATCH", familyCal, `"1"`, map[string]any{"summary": "Swim gala", "description": ""}},
		{"PATCH", familyCal, `"1"`, map[string]any{"summary": "Stale"}},
		{"PATCH", familyCal, etag, map[string]any{
			"start": map[string]any{"date": "2026-12-22", "dateTime": nil},
			"end":   map[string]any{"date": "2026-12-23", "dateTime": nil},
		}},
	}
	gotJSON, _ := json.Marshal(patches)
	wantJSON, _ := json.Marshal(want)
	if string(gotJSON) != string(wantJSON) {
		t.Errorf("patches sent\n got %s\nwant %s", gotJSON, wantJSON)
	}
}

func TestGrantLifecycle(t *testing.T) {
	h := newHarness(t)
	h.connect("viki@example.com")
	list := `{"timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-28T00:00:00Z"}`
	if got := h.method("list", list); got["events"] == nil {
		t.Fatalf("list: %v", got)
	}
	h.method("list", list)
	if h.google.count(&h.google.refreshes) != 1 {
		t.Errorf("refreshes %d, want 1 while the access token lives", h.google.refreshes)
	}
	h.clock.advance(2 * time.Hour)
	h.method("list", list)
	if h.google.count(&h.google.refreshes) != 2 {
		t.Errorf("refreshes %d, want 2 after expiry", h.google.refreshes)
	}

	h.restart()
	if s := h.status(); s != "connected" {
		t.Fatalf("status after restart %s", s)
	}
	if got := h.method("list", list); got["events"] == nil {
		t.Errorf("list after restart: %v", got)
	}

	h.google.set(func(g *fakeGoogle) { g.failRevoke = true })
	wantReply(t, h.method("disconnect", "{}"), `{"error":"unavailable"}`)
	if s := h.status(); s != "connected" {
		t.Errorf("failed revoke changed status to %s", s)
	}
	h.google.set(func(g *fakeGoogle) { g.failRevoke = false })
	wantReply(t, h.method("disconnect", "{}"), `{"status":"disconnected"}`)
	h.google.set(func(g *fakeGoogle) {
		if len(g.revoked) != 1 || g.revoked[0] != g.issued[0] {
			t.Errorf("revoked %d tokens", len(g.revoked))
		}
	})
	if _, err := os.Stat(filepath.Join(h.cfg.stateDir, grantFile)); !os.IsNotExist(err) {
		t.Errorf("grant file remains: %v", err)
	}
	wantReply(t, h.method("list", list), `{"error":"not_connected"}`)
	wantReply(t, h.method("disconnect", "{}"), `{"status":"disconnected"}`)
	h.restart()
	if s := h.status(); s != "disconnected" {
		t.Errorf("status after restart %s", s)
	}
}

func TestReconnectRequired(t *testing.T) {
	h := newHarness(t)
	h.connect("viki@example.com")
	h.google.mu.Lock()
	clear(h.google.refresh)
	h.google.mu.Unlock()
	wantReply(t, h.method("get", `{"id":"evt1"}`), `{"error":"not_connected"}`)
	if s := h.status(); s != "reconnect_required" {
		t.Errorf("status %s", s)
	}
	h.restart()
	if s := h.status(); s != "reconnect_required" {
		t.Errorf("status after restart %s", s)
	}
	if p := h.do(browserReq{path: "/"}); !strings.Contains(p.body, "no longer accepts") {
		t.Errorf("reconnect page: %s", p.body)
	}
	h.connect("Family &lt;Kids&gt;")
	if s := h.status(); s != "connected" {
		t.Errorf("status after reconnect %s", s)
	}
}

func TestAgentProtocol(t *testing.T) {
	h := newHarness(t)
	h.connect("Family &lt;Kids&gt;")
	long := strings.Repeat("a", 513)
	for _, req := range []string{
		`{"method":"status"}`,
		`{"args":{}}`,
		`{"method":"status","args":{},"extra":1}`,
		`{"Method":"status","args":{}}`,
		`{"method":"status","method":"status","args":{}}`,
		`{"method":"status","args":{"x":1}}`,
		`{"method":"status","args":[]}`,
		`{"method":"status","args":null}`,
		`{"method":"status","args":{}} {}`,
		`{"method":"delete","args":{"id":"evt1"}}`,
		`{"method":1,"args":{}}`,
		`not json`,
		`{"method":"list","args":{"timeMin":"2026-12-21T00:00:00","timeMax":"2026-12-22T00:00:00"}}`,
		`{"method":"list","args":{"timeMin":"2026-12-22T00:00:00Z","timeMax":"2026-12-21T00:00:00Z"}}`,
		`{"method":"list","args":{"timeMin":"2026-12-01T00:00:00Z","timeMax":"2027-01-02T00:00:01Z"}}`,
		`{"method":"list","args":{"timeMin":"2026-12-21","timeMax":"2026-12-22"}}`,
		`{"method":"get","args":{"id":"../calendarList"}}`,
		`{"method":"get","args":{"id":"evt1?alt=media"}}`,
		`{"method":"get","args":{"id":""}}`,
		`{"method":"create","args":{"summary":"","start":"2026-12-22","end":"2026-12-23"}}`,
		`{"method":"create","args":{"summary":"` + long + `","start":"2026-12-22","end":"2026-12-23"}}`,
		`{"method":"create","args":{"summary":"a\nb","start":"2026-12-22","end":"2026-12-23"}}`,
		`{"method":"create","args":{"summary":"x","start":"2026-12-22","end":"2026-12-22T10:00:00Z"}}`,
		`{"method":"create","args":{"summary":"x","start":"2026-12-23","end":"2026-12-22"}}`,
		`{"method":"create","args":{"summary":"x","start":"2026-12-22"}}`,
		`{"method":"create","args":{"summary":"x","start":"2026-12-22","end":"2026-12-23","attendees":[]}}`,
		`{"method":"create","args":{"summary":"x","start":"2026-12-22","end":"2026-12-23","location":null}}`,
		`{"method":"update","args":{"id":"evt1","etag":"*","changes":{"summary":"x"}}}`,
		`{"method":"update","args":{"id":"evt1","etag":"\"1\",\"2\"","changes":{"summary":"x"}}}`,
		`{"method":"update","args":{"id":"evt1","etag":"\"1\"","changes":{}}}`,
		`{"method":"update","args":{"id":"evt1","etag":"\"1\"\r\nX: y","changes":{"summary":"x"}}}`,
		`{"method":"update","args":{"id":"evt1","etag":"\"1\"","changes":{"start":"2026-12-22"}}}`,
		`{"method":"update","args":{"id":"evt1","changes":{"summary":"x"}}}`,
		`{"method":"update","args":{"id":"evt1","etag":"\"1\"","changes":{"calendarId":"x"}}}`,
	} {
		got := h.rpc(req)
		if got["error"] != "invalid_request" {
			t.Errorf("%s: %v", req, got)
		}
	}
	if got := h.rpc(`{"method":"list","args":{"timeMin":"2026-12-01T00:00:00Z","timeMax":"2027-01-01T00:00:00Z"}}`); got["events"] == nil {
		t.Errorf("a 31-day window was refused: %v", got)
	}
	if len(h.google.recorded()) != 1 {
		t.Errorf("invalid requests reached Google: %d calls", len(h.google.calls))
	}

	conn, err := net.Dial("unix", filepath.Join(h.runDir, "agent.sock"))
	if err != nil {
		t.Fatal(err)
	}
	defer conn.Close()
	go io.Copy(conn, io.LimitReader(neverNewline{}, maxRequest+10))
	line, _ := bufio.NewReader(conn).ReadString('\n')
	if line != `{"error":"invalid_request"}`+"\n" {
		t.Errorf("oversized request: %q", line)
	}
}

type neverNewline struct{}

func (neverNewline) Read(p []byte) (int, error) {
	for i := range p {
		p[i] = ' '
	}
	return len(p), nil
}

func TestUnconfigured(t *testing.T) {
	h := newHarness(t)
	h.stop()
	h.cfg.client = nil
	h.start()
	wantReply(t, h.method("status", "{}"), `{"status":"unconfigured"}`)
	wantReply(t, h.method("authorize", "{}"), `{"status":"unconfigured"}`)
	wantReply(t, h.method("get", `{"id":"evt1"}`), `{"error":"not_connected"}`)
	if p := h.do(browserReq{path: "/"}); !strings.Contains(p.body, "not set up") {
		t.Errorf("page: %s", p.body)
	}
}

func TestConfigFromEnv(t *testing.T) {
	creds := t.TempDir()
	for _, name := range []string{"STATE_DIRECTORY", "RUNTIME_DIRECTORY"} {
		t.Setenv(name, t.TempDir())
	}
	t.Setenv("CREDENTIALS_DIRECTORY", creds)
	t.Setenv("CALENDAR_LOGIN", login)
	t.Setenv("CALENDAR_ORIGIN", "https://calendar.test")

	write := func(redirect string) {
		raw, _ := json.Marshal(map[string]any{"web": map[string]any{
			"client_id": clientID, "client_secret": clientSecret,
			"redirect_uris": []string{redirect},
			"auth_uri":      "https://evil.test/auth", "token_uri": "https://evil.test/token",
		}})
		if err := os.WriteFile(filepath.Join(creds, "google-client.json"), raw, 0o600); err != nil {
			t.Fatal(err)
		}
	}

	cfg, err := configFromEnv()
	if err != nil || cfg.client != nil {
		t.Errorf("missing credentials: client %v, err %v", cfg.client, err)
	}
	write("https://calendar.test/other")
	if cfg, _ := configFromEnv(); cfg.client != nil {
		t.Error("accepted a client without the exact redirect")
	}
	write("https://calendar.test/oauth/callback")
	cfg, err = configFromEnv()
	if err != nil || cfg.client == nil || cfg.client.redirect != "https://calendar.test/oauth/callback" {
		t.Fatalf("valid client: %v %v", cfg.client, err)
	}
	if cfg.google != googleEndpoints {
		t.Error("credential file endpoints were used")
	}
	for _, bad := range []string{"http://calendar.test", "https://calendar.test/path", "https://calendar.test?x=1", ""} {
		t.Setenv("CALENDAR_ORIGIN", bad)
		if _, err := configFromEnv(); err == nil {
			t.Errorf("origin %q accepted", bad)
		}
	}
	t.Setenv("CALENDAR_ORIGIN", "https://calendar.test/")
	t.Setenv("CALENDAR_LOGIN", "")
	if _, err := configFromEnv(); err == nil {
		t.Error("empty login accepted")
	}
}
