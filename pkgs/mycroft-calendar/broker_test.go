package main

import (
	"bufio"
	"bytes"
	"cmp"
	"context"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"io"
	"log"
	"net"
	"net/http"
	"net/url"
	"os"
	"path/filepath"
	"regexp"
	"slices"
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
	runDir, err := os.MkdirTemp("", "mc")
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { os.RemoveAll(runDir) })
	return newHarnessIn(t, runDir)
}

// newHarnessIn serves the sockets in runDir, which must be short enough for
// a Unix socket path.
func newHarnessIn(t *testing.T, runDir string) *harness {
	g := newFakeGoogle(t)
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
	b, err := newBroker(h.cfg, agentMember)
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
	return h.rpcAt("agent.sock", req)
}

func (h *harness) rpcAt(socket, req string) map[string]any {
	h.t.Helper()
	conn, err := net.Dial("unix", filepath.Join(h.runDir, socket))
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

func (h *harness) dev(name, args string) map[string]any {
	h.t.Helper()
	return h.rpcAt("dev.sock", `{"method":"`+name+`","args":`+args+`}`)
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

// Picker labels as the page shows them. The two calendars named
// "Family <Kids>" are numbered.
const (
	primary = "viki@example.com"
	family  = "Family &lt;Kids&gt; (1 of 2)"
	twin    = "Family &lt;Kids&gt; (2 of 2)"
	school  = "School"
)

var (
	pickerField = regexp.MustCompile(`name="picker" value="([^"]+)"`)
	optionField = regexp.MustCompile(`<legend>([^<]*)</legend>\n<p>[^<]*</p>\n<label><input type="radio" name="(c\d+)"`)
	calendarRE  = regexp.MustCompile(`^cal_[A-Za-z0-9_-]{22}$`)
)

type pickerPage struct {
	token, csrf string
	fields      map[string]string // label -> form field
	body        string
}

// picker reads the calendar picker on the start page.
func (h *harness) picker() pickerPage {
	h.t.Helper()
	home := h.do(browserReq{path: "/"})
	m := pickerField.FindStringSubmatch(home.body)
	if m == nil {
		h.t.Fatalf("no picker: %s", home.body)
	}
	p := pickerPage{token: m[1], csrf: csrfField.FindStringSubmatch(home.body)[1], fields: map[string]string{}, body: home.body}
	for _, o := range optionField.FindAllStringSubmatch(home.body, -1) {
		p.fields[o[1]] = o[2]
	}
	return p
}

// form answers every option of p, off unless choices names it, as the
// browser would submit the page it loaded.
func (h *harness) form(p pickerPage, choices map[string]access) url.Values {
	h.t.Helper()
	form := url.Values{"picker": {p.token}, "csrf": {p.csrf}}
	for label, f := range p.fields {
		form.Set(f, string(cmp.Or(choices[label], accessOff)))
	}
	for label := range choices {
		if _, ok := p.fields[label]; !ok {
			h.t.Fatalf("calendar %q not offered in %s", label, p.body)
		}
	}
	return form
}

func (h *harness) submit(form url.Values) response {
	h.t.Helper()
	return h.do(browserReq{method: "POST", path: "/choose", form: form})
}

// consent runs Google's consent from this browser and saves choices.
func (h *harness) consent(choices map[string]access) {
	h.t.Helper()
	auth := h.beginConsent()
	code := h.google.consent(auth.Query().Get("code_challenge"))
	if p := h.callback(auth, code); p.status != http.StatusSeeOther || p.location != "/" {
		h.t.Fatalf("callback: %d %q", p.status, p.location)
	}
	if p := h.submit(h.form(h.picker(), choices)); p.status != http.StatusSeeOther {
		h.t.Fatalf("choose: %d %s", p.status, p.body)
	}
}

// connect has the agent ask, then consents in the browser.
func (h *harness) connect(choices map[string]access) {
	h.t.Helper()
	wantReply(h.t, h.method("authorize", "{}"), `{"status":"pending"}`)
	h.consent(choices)
}

// reconfigure opens the picker on the connected page.
func (h *harness) reconfigure() pickerPage {
	h.t.Helper()
	if p := h.do(browserReq{method: "POST", path: "/calendars"}); p.status != http.StatusSeeOther {
		h.t.Fatalf("change calendars: %d %s", p.status, p.body)
	}
	return h.picker()
}

type cal struct {
	ID     string `json:"calendarId"`
	Name   string `json:"name"`
	Access string `json:"access"`
}

// calendarsAt returns the calendars the agent behind socket sees.
func (h *harness) calendarsAt(socket string) []cal {
	h.t.Helper()
	raw, _ := json.Marshal(h.rpcAt(socket, `{"method":"calendars","args":{}}`)["calendars"])
	var out []cal
	if err := json.Unmarshal(raw, &out); err != nil {
		h.t.Fatal(err)
	}
	for _, c := range out {
		if !calendarRE.MatchString(c.ID) {
			h.t.Errorf("calendar ID %q", c.ID)
		}
	}
	return out
}

func (h *harness) calendars() []cal { return h.calendarsAt("agent.sock") }

func fileMode(t *testing.T, path string) os.FileMode {
	t.Helper()
	fi, err := os.Stat(path)
	if err != nil {
		t.Fatal(err)
	}
	return fi.Mode().Perm()
}

func (h *harness) memberDir(login string) string {
	id := sha256.Sum256([]byte(login))
	return filepath.Join(h.cfg.stateDir, "browser-"+hex.EncodeToString(id[:]))
}

// writeGrant stores raw as the persisted grant in dir, with a refresh token
// the fake accepts.
func (h *harness) writeGrant(dir, raw string) string {
	h.t.Helper()
	var tok string
	h.google.set(func(f *fakeGoogle) {
		tok = f.next("refresh")
		f.refresh[tok] = true
	})
	if err := os.MkdirAll(dir, 0o700); err != nil {
		h.t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(dir, grantFile), []byte(strings.ReplaceAll(raw, "TOKEN", tok)), 0o600); err != nil {
		h.t.Fatal(err)
	}
	return tok
}

func TestBrowserOnlyMember(t *testing.T) {
	h := newHarness(t)
	h.cfg.browserLogin = "other@passkey"
	h.restart()
	if _, err := os.Stat(filepath.Join(h.runDir, "dev.sock")); !os.IsNotExist(err) {
		t.Fatal("dev socket without CALENDAR_DEV_SOCKET")
	}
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
	h.consent(map[string]access{family: accessWrite})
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
	stranger := strings.Repeat("x", 43)
	strangerCSRF := h.csrfFor(stranger)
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
	if n := h.google.count(&h.google.listCalls); n != 2 {
		t.Errorf("calendar list pages fetched %d, want 2", n)
	}
	p := h.picker()
	if want := []string{primary, family, twin, school}; len(p.fields) != len(want) ||
		!slices.IsSorted([]int{strings.Index(p.body, primary), strings.Index(p.body, family), strings.Index(p.body, twin), strings.Index(p.body, school)}) {
		t.Errorf("picker offered %v, want in order %v", p.fields, want)
	}
	if strings.Contains(p.body, "Boss") {
		t.Error("picker offered a free/busy calendar")
	}

	checked := regexp.MustCompile(`value="(\w+)" checked`).FindAllStringSubmatch(p.body, -1)
	if len(checked) != 4 || slices.ContainsFunc(checked, func(m []string) bool { return m[1] != "off" }) {
		t.Errorf("picker did not default every calendar to off: %v", checked)
	}
	if n := strings.Count(p.body, `value="write"`); n != 2 {
		t.Errorf("write offered for %d calendars, want the owned and the writable one", n)
	}
	if s := h.status(); s != "pending" {
		t.Errorf("status while choosing %s", s)
	}

	valid := h.form(p, map[string]access{family: accessWrite, school: accessRead})
	for name, br := range map[string]browserReq{
		"raw calendar ID": {form: with(valid, p.fields[family], familyCal)},
		"reader to write": {form: with(valid, p.fields[school], "write")},
		"missing answer":  {form: without(valid, p.fields[twin])},
		"twice answered":  {form: mergeValues(valid, url.Values{p.fields[twin]: {"off"}})},
		"extra field":     {form: with(valid, "c99", "read")},
	} {
		if r := h.submit(br.form); r.status != http.StatusBadRequest {
			t.Errorf("%s: %d", name, r.status)
		}
	}
	for name, br := range map[string]browserReq{
		"wrong picker":  {method: "POST", path: "/choose", form: with(valid, "picker", strings.Repeat("z", 43))},
		"other session": {method: "POST", path: "/choose", form: with(valid, "csrf", strangerCSRF), cookie: &stranger},
	} {
		if r := h.do(br); r.status != http.StatusConflict || !strings.Contains(r.body, "out of date") {
			t.Errorf("%s: %d", name, r.status)
		}
	}
	if s := h.status(); s != "pending" {
		t.Fatalf("refused choices changed status to %s", s)
	}
	if r := h.submit(valid); r.status != http.StatusSeeOther {
		t.Fatalf("choose: %d", r.status)
	}
	if r := h.submit(valid); r.status != http.StatusConflict {
		t.Errorf("picker accepted twice: %d", r.status)
	}

	if s := h.status(); s != "connected" {
		t.Fatalf("status %s", s)
	}
	home := h.do(browserReq{path: "/"})
	for _, want := range []string{"<strong>Family &lt;Kids&gt;</strong>: read and edit", "<strong>School</strong>: read only", `action="/calendars"`} {
		if !strings.Contains(home.body, want) {
			t.Errorf("connected page lacks %q: %s", want, home.body)
		}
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

// TestFreeBusyOnly checks the broker's own role filter, in case Google lists
// a calendar whose events the member may not read.
func TestFreeBusyOnly(t *testing.T) {
	h := newHarness(t)
	h.google.set(func(f *fakeGoogle) { f.allRoles = true })
	h.method("authorize", "{}")
	auth := h.beginConsent()
	h.callback(auth, h.google.consent(auth.Query().Get("code_challenge")))
	if p := h.picker(); strings.Contains(p.body, "Boss") || len(p.fields) != 4 {
		t.Errorf("picker offered %v", p.fields)
	}
}

func with(v url.Values, key, value string) url.Values {
	out := mergeValues(v, nil)
	out.Set(key, value)
	return out
}

func without(v url.Values, key string) url.Values {
	out := mergeValues(v, nil)
	out.Del(key)
	return out
}

func mergeValues(a, b url.Values) url.Values {
	out := url.Values{}
	for _, v := range []url.Values{a, b} {
		for k, vs := range v {
			out[k] = append(out[k], vs...)
		}
	}
	return out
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

	t.Run("expired picker revokes the unused grant", func(t *testing.T) {
		h := newHarness(t)
		h.method("authorize", "{}")
		auth := h.beginConsent()
		h.callback(auth, h.google.consent(auth.Query().Get("code_challenge")))
		form := h.form(h.picker(), map[string]access{family: accessRead})
		h.clock.advance(pendingFor + time.Second)
		if r := h.submit(form); r.status != http.StatusConflict {
			t.Errorf("expired picker: %d", r.status)
		}
		waitFor(t, func() bool { return len(h.revoked()) == 1 })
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
		waitFor(t, func() bool { return len(h.revoked()) == 1 })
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

func (h *harness) revoked() []string {
	var out []string
	h.google.set(func(f *fakeGoogle) { out = slices.Clone(f.revoked) })
	return out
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
	for _, path := range []string{"/connect", "/choose", "/calendars", "/calendars/cancel"} {
		for name, br := range map[string]browserReq{
			"no origin":     {method: "POST", path: path, header: http.Header{"Origin": {}}},
			"wrong origin":  {method: "POST", path: path, header: http.Header{"Origin": {"https://evil.test"}}},
			"no token":      {method: "POST", path: path, noCSRF: true},
			"no cookie":     {method: "POST", path: path, form: url.Values{"csrf": {csrf}}, cookie: new(string)},
			"foreign token": {method: "POST", path: path, form: url.Values{"csrf": {csrf}}, cookie: &stranger},
		} {
			if p := h.do(br); p.status != http.StatusForbidden {
				t.Errorf("%s %s: %d", path, name, p.status)
			}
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
	b, err := newBroker(h.cfg, agentMember)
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
	wantReply(t, h.method("calendars", "{}"), `{"error":"not_connected"}`)
	unknown := "cal_" + strings.Repeat("A", 22)
	wantReply(t, h.method("get", `{"calendarId":"`+unknown+`","id":"evt1"}`), `{"error":"not_connected"}`)
	h.connect(map[string]access{family: accessWrite, school: accessRead})

	cals := h.calendars()
	if len(cals) != 2 || cals[0].Name != "Family <Kids>" || cals[0].Access != "write" ||
		cals[1].Name != "School" || cals[1].Access != "read" || cals[0].ID == cals[1].ID {
		t.Fatalf("calendars: %+v", cals)
	}
	fam, sch := cals[0].ID, cals[1].ID

	wantReply(t, h.method("list", `{"calendarId":"`+fam+`","timeMin":"2026-12-21T00:00:00+01:00","timeMax":"2027-01-20T00:00:00+01:00"}`),
		`{"events":[`+
			`{"calendarId":"`+fam+`","id":"evt1","etag":"\"1\"","summary":"Swim class","start":"2026-12-22T16:00:00+01:00","end":"2026-12-22T17:00:00+01:00","description":"Bring towels","location":"Pool"},`+
			`{"calendarId":"`+fam+`","id":"evt2","etag":"\"2\"","summary":"Holiday","start":"2026-12-24","end":"2026-12-27"}`+
			`],"truncated":false}`)
	wantReply(t, h.method("list", `{"calendarId":"`+sch+`","timeMin":"2027-01-01T00:00:00Z","timeMax":"2027-01-20T00:00:00Z"}`),
		`{"events":[{"calendarId":"`+sch+`","id":"term1","etag":"\"4\"","summary":"Term starts","start":"2027-01-07","end":"2027-01-08"}],"truncated":false}`)
	h.google.set(func(g *fakeGoogle) { g.morePages = true })
	if got := h.method("list", `{"calendarId":"`+fam+`","timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-22T00:00:00Z"}`); got["truncated"] != true {
		t.Errorf("more pages not reported: %v", got)
	}

	wantReply(t, h.method("get", `{"calendarId":"`+fam+`","id":"evt2"}`),
		`{"event":{"calendarId":"`+fam+`","id":"evt2","etag":"\"2\"","summary":"Holiday","start":"2026-12-24","end":"2026-12-27"}}`)
	wantReply(t, h.method("get", `{"calendarId":"`+fam+`","id":"private1"}`), `{"error":"not_found"}`)
	wantReply(t, h.method("get", `{"calendarId":"`+unknown+`","id":"private1"}`), `{"error":"forbidden"}`)

	created := h.method("create", `{"calendarId":"`+fam+`","summary":"Dentist","start":"2027-01-05T10:00:00+01:00","end":"2027-01-05T11:00:00+01:00","location":"Main St"}`)
	ev, _ := created["event"].(map[string]any)
	if ev["calendarId"] != fam || ev["summary"] != "Dentist" || ev["start"] != "2027-01-05T10:00:00+01:00" || ev["location"] != "Main St" || ev["id"] == "" {
		t.Errorf("create: %v", created)
	}
	wantReply(t, h.method("create", `{"calendarId":"`+sch+`","summary":"Party","start":"2027-01-05","end":"2027-01-06"}`), `{"error":"forbidden"}`)
	wantReply(t, h.method("update", `{"calendarId":"`+sch+`","id":"term1","etag":"\"4\"","changes":{"summary":"x"}}`), `{"error":"forbidden"}`)

	updated := h.method("update", `{"calendarId":"`+fam+`","id":"evt1","etag":"\"1\"","changes":{"summary":"Swim gala","description":""}}`)
	ev, _ = updated["event"].(map[string]any)
	if ev["calendarId"] != fam || ev["summary"] != "Swim gala" || ev["description"] != nil || ev["location"] != "Pool" || ev["etag"] == `"1"` {
		t.Errorf("update: %v", updated)
	}
	stored := h.google.event(familyCal, "evt1")
	if stored["colorId"] != "5" || stored["attendees"] == nil || stored["location"] != "Pool" {
		t.Errorf("patch lost unrelated fields: %v", stored)
	}
	wantReply(t, h.method("update", `{"calendarId":"`+fam+`","id":"evt1","etag":"\"1\"","changes":{"summary":"Stale"}}`), `{"error":"conflict"}`)
	if s := h.google.event(familyCal, "evt1")["summary"]; s != "Swim gala" {
		t.Errorf("stale update applied: %v", s)
	}

	etag := stored["etag"].(string)
	etagJSON, _ := json.Marshal(etag)
	got := h.method("update", `{"calendarId":"`+fam+`","id":"evt1","etag":`+string(etagJSON)+`,"changes":{"start":"2026-12-22","end":"2026-12-23"}}`)
	if ev, _ := got["event"].(map[string]any); ev["start"] != "2026-12-22" || ev["end"] != "2026-12-23" {
		t.Errorf("switch to all-day: %v", got)
	}
	if start := h.google.event(familyCal, "evt1")["start"]; start.(map[string]any)["timeZone"] != "Europe/Vienna" {
		t.Errorf("patch dropped start.timeZone: %v", start)
	}

	var patches []apiCall
	for _, c := range h.google.recorded() {
		if c.Calendar != familyCal && (c.Calendar != schoolCal || c.Method != "GET") {
			t.Errorf("%s reached calendar %s", c.Method, c.Calendar)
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

func TestReconfigure(t *testing.T) {
	h := newHarness(t)
	h.connect(map[string]access{family: accessWrite})
	before := h.calendars()
	issued := func() int {
		var n int
		h.google.set(func(f *fakeGoogle) { n = len(f.issued) })
		return n
	}()

	stale := h.reconfigure()
	p := h.reconfigure()
	if strings.Count(p.body, `value="write" checked`) != 1 || strings.Count(p.body, `value="off" checked`) != 3 {
		t.Errorf("picker does not show the current choice: %s", p.body)
	}
	if r := h.submit(h.form(stale, map[string]access{twin: accessRead})); r.status != http.StatusConflict {
		t.Errorf("superseded picker accepted: %d", r.status)
	}
	if r := h.submit(h.form(p, map[string]access{family: accessRead, school: accessRead})); r.status != http.StatusSeeOther {
		t.Fatalf("save: %d %s", r.status, r.body)
	}
	after := h.calendars()
	if len(after) != 2 || after[0].ID != before[0].ID || after[0].Access != "read" || after[1].Name != "School" {
		t.Errorf("calendars after change: %+v, before %+v", after, before)
	}
	h.google.set(func(f *fakeGoogle) {
		if len(f.issued) != issued || len(f.codes) != 0 {
			t.Error("changing calendars went through consent")
		}
	})
	wantReply(t, h.method("create", `{"calendarId":"`+before[0].ID+`","summary":"x","start":"2027-01-05","end":"2027-01-06"}`), `{"error":"forbidden"}`)

	h.restart()
	if got := h.calendars(); !slices.Equal(got, after) {
		t.Errorf("calendars changed across restart: %+v, want %+v", got, after)
	}

	t.Run("cancel", func(t *testing.T) {
		p := h.reconfigure()
		if r := h.do(browserReq{method: "POST", path: "/calendars/cancel"}); r.status != http.StatusSeeOther {
			t.Fatalf("cancel: %d", r.status)
		}
		if r := h.submit(h.form(p, nil)); r.status != http.StatusConflict {
			t.Errorf("cancelled picker accepted: %d", r.status)
		}
		if home := h.do(browserReq{path: "/"}); !strings.Contains(home.body, "Change calendars") {
			t.Errorf("cancel did not return to the connected page: %s", home.body)
		}
	})

	t.Run("none", func(t *testing.T) {
		if r := h.submit(h.form(h.reconfigure(), nil)); r.status != http.StatusSeeOther {
			t.Fatalf("save: %d", r.status)
		}
		wantReply(t, h.method("calendars", "{}"), `{"calendars":[]}`)
		wantReply(t, h.method("status", "{}"), `{"status":"connected"}`)
		if home := h.do(browserReq{path: "/"}); !strings.Contains(home.body, "cannot see any of your calendars") {
			t.Errorf("connected page: %s", home.body)
		}
		wantReply(t, h.method("get", `{"calendarId":"`+before[0].ID+`","id":"evt1"}`), `{"error":"forbidden"}`)
	})

	t.Run("disconnect voids the picker", func(t *testing.T) {
		p := h.reconfigure()
		wantReply(t, h.method("disconnect", "{}"), `{"status":"disconnected"}`)
		if r := h.submit(h.form(p, map[string]access{family: accessWrite})); r.status != http.StatusConflict {
			t.Errorf("picker survived disconnect: %d", r.status)
		}
		if r := h.do(browserReq{method: "POST", path: "/calendars", form: url.Values{"csrf": {p.csrf}}}); r.location != "/" {
			t.Errorf("change calendars while disconnected: %d", r.status)
		}
		wantReply(t, h.method("status", "{}"), `{"status":"disconnected"}`)
	})
}

func TestConcurrentChanges(t *testing.T) {
	h := newHarness(t)
	h.connect(map[string]access{family: accessWrite})
	id := h.calendars()[0].ID
	list := `{"calendarId":"` + id + `","timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-28T00:00:00Z"}`
	var wg sync.WaitGroup
	for range 3 {
		wg.Go(func() {
			for range 10 {
				if got := h.method("list", list); got["events"] == nil {
					t.Errorf("list during a change: %v", got)
				}
			}
		})
	}
	for i := range 6 {
		a := accessRead
		if i%2 == 0 {
			a = accessWrite
		}
		if r := h.submit(h.form(h.reconfigure(), map[string]access{family: a})); r.status != http.StatusSeeOther {
			t.Errorf("save: %d", r.status)
		}
	}
	wg.Wait()
	if got := h.calendars(); len(got) != 1 || got[0].ID != id || got[0].Access != "read" {
		t.Errorf("calendars: %+v", got)
	}
}

func TestGrantLifecycle(t *testing.T) {
	h := newHarness(t)
	h.connect(map[string]access{primary: accessWrite})
	id := h.calendars()[0].ID
	list := `{"calendarId":"` + id + `","timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-28T00:00:00Z"}`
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
	wantReply(t, h.method("calendars", "{}"), `{"error":"not_connected"}`)
	wantReply(t, h.method("disconnect", "{}"), `{"status":"disconnected"}`)
	h.restart()
	if s := h.status(); s != "disconnected" {
		t.Errorf("status after restart %s", s)
	}

	h.connect(map[string]access{primary: accessWrite})
	if again := h.calendars()[0].ID; again == id {
		t.Error("a new connection reused the old calendar IDs")
	}
}

func TestReconnectRequired(t *testing.T) {
	h := newHarness(t)
	h.connect(map[string]access{primary: accessWrite})
	id := h.calendars()[0].ID
	h.google.set(func(f *fakeGoogle) { clear(f.refresh) })
	wantReply(t, h.method("get", `{"calendarId":"`+id+`","id":"evt1"}`), `{"error":"not_connected"}`)
	if s := h.status(); s != "reconnect_required" {
		t.Errorf("status %s", s)
	}
	wantReply(t, h.method("calendars", "{}"), `{"error":"not_connected"}`)
	h.restart()
	if s := h.status(); s != "reconnect_required" {
		t.Errorf("status after restart %s", s)
	}
	if p := h.do(browserReq{path: "/"}); !strings.Contains(p.body, "no longer accepts") {
		t.Errorf("reconnect page: %s", p.body)
	}

	h.method("authorize", "{}")
	auth := h.beginConsent()
	h.callback(auth, h.google.consent(auth.Query().Get("code_challenge")))
	h.clock.advance(pendingFor + time.Second)
	if s := h.status(); s != "reconnect_required" {
		t.Errorf("status after abandoned consent %s", s)
	}
	h.connect(map[string]access{primary: accessWrite, family: accessRead})
	if s := h.status(); s != "connected" {
		t.Errorf("status after reconnect %s", s)
	}
	if got := h.calendars(); len(got) != 2 || got[0].ID == id {
		t.Errorf("fresh consent reused the previous account's ID: %+v", got)
	}
	wantReply(t, h.method("get", `{"calendarId":"`+id+`","id":"evt1"}`), `{"error":"forbidden"}`)
	if r := h.revoked(); len(r) != 0 {
		t.Errorf("revoked %d tokens while a grant was stored", len(r))
	}
}

func TestCalendarSummaryMatchingRawID(t *testing.T) {
	calendarList = append(calendarList, map[string]any{"id": "private@example.org", "summary": "private@example.org", "accessRole": "reader"})
	t.Cleanup(func() { calendarList = calendarList[:len(calendarList)-1] })
	h := newHarness(t)
	h.connect(map[string]access{"Untitled calendar": accessRead})
	if got := h.calendars(); len(got) != 1 || got[0].Name == "private@example.org" {
		t.Errorf("expected a selected calendar without the raw ID, got %+v", got)
	}
}

func TestLegacyGrant(t *testing.T) {
	h := newHarness(t)
	h.writeGrant(h.cfg.stateDir, `{"refresh_token":"TOKEN","calendar_id":"`+familyCal+`","calendar_name":"Family <Kids>"}`)
	h.restart()
	cals := h.calendars()
	if len(cals) != 1 || cals[0].Name != "Family <Kids>" || cals[0].Access != "write" {
		t.Fatalf("migrated calendars: %+v", cals)
	}
	id := cals[0].ID
	wantReply(t, h.method("list", `{"timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-28T00:00:00Z"}`), `{"error":"invalid_request"}`)
	if got := h.method("list", `{"calendarId":"`+id+`","timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-28T00:00:00Z"}`); got["events"] == nil {
		t.Errorf("list: %v", got)
	}
	raw, _ := os.ReadFile(filepath.Join(h.cfg.stateDir, grantFile))
	if !strings.Contains(string(raw), `"version":2`) || strings.Contains(string(raw), `"calendar_id"`) {
		t.Errorf("grant not migrated on disk: %s", raw)
	}
	h.restart()
	if got := h.calendars(); len(got) != 1 || got[0].ID != id {
		t.Errorf("calendar ID changed across restart: %+v", got)
	}
	if p := h.reconfigure(); !strings.Contains(p.body, `value="write" checked`) {
		t.Errorf("migrated choice not shown: %s", p.body)
	}

	t.Run("role dropped to reader", func(t *testing.T) {
		h := newHarness(t)
		h.writeGrant(h.cfg.stateDir, `{"refresh_token":"TOKEN","calendar_id":"`+schoolCal+`","calendar_name":"School"}`)
		h.restart()
		id := h.calendars()[0].ID
		wantReply(t, h.method("create", `{"calendarId":"`+id+`","summary":"x","start":"2027-01-05","end":"2027-01-06"}`), `{"error":"forbidden"}`)
		p := h.reconfigure()
		if !strings.Contains(p.body, `value="read" checked`) || strings.Contains(p.body, `value="write" checked`) {
			t.Errorf("picker offered more than the reader role: %s", p.body)
		}
	})

	t.Run("name was the raw ID", func(t *testing.T) {
		h := newHarness(t)
		h.writeGrant(h.cfg.stateDir, `{"refresh_token":"TOKEN","calendar_id":"`+familyCal+`","calendar_name":"`+familyCal+`"}`)
		h.restart()
		if cals := h.calendars(); len(cals) != 1 || cals[0].Name != "" {
			t.Errorf("calendars: %+v", cals)
		}
	})
}

const casey = "Ramblurr@github"

// devHarness runs the broker with Casey's dev socket.
func devHarness(t *testing.T) *harness {
	h := newHarness(t)
	h.cfg.browserLogin = casey
	h.cfg.devSocket = filepath.Join(h.runDir, "dev.sock")
	h.restart()
	h.browserLogin = casey
	return h
}

func TestDevMember(t *testing.T) {
	t.Run("legacy test grant needs new consent", func(t *testing.T) {
		h := newHarness(t)
		h.writeGrant(h.memberDir(casey), `{"refresh_token":"TOKEN","calendar_id":"`+familyCal+`","calendar_name":"Family <Kids>"}`)
		h.cfg.browserLogin = casey
		h.cfg.devSocket = filepath.Join(h.runDir, "dev.sock")
		h.restart()
		h.browserLogin = casey
		if m := fileMode(t, h.cfg.devSocket); m != 0o600 {
			t.Errorf("dev.sock mode %o", m)
		}
		wantReply(t, h.dev("status", "{}"), `{"status":"reconnect_required"}`)
		wantReply(t, h.dev("calendars", "{}"), `{"error":"not_connected"}`)
		wantReply(t, h.dev("list", `{"calendarId":"cal_`+strings.Repeat("A", 22)+`","timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-28T00:00:00Z"}`), `{"error":"not_connected"}`)
		if n := h.google.count(&h.google.refreshes); n != 0 {
			t.Errorf("the list-only token was used %d times", n)
		}
		if s := h.status(); s != "disconnected" {
			t.Errorf("Viki's agent sees %s", s)
		}

		home := h.do(browserReq{path: "/"})
		if !strings.Contains(home.body, "Connect Google Calendar to Mycroft Dev") {
			t.Fatalf("Casey's page: %s", home.body)
		}
		if scope := h.beginConsent().Query().Get("scope"); scope != scopeEvents+" "+scopeCalendar {
			t.Errorf("dev consent scope %q", scope)
		}
		h.consent(map[string]access{family: accessWrite, school: accessRead})
		wantReply(t, h.dev("status", "{}"), `{"status":"connected"}`)
		cals := h.calendarsAt("dev.sock")
		if len(cals) != 2 {
			t.Fatalf("dev calendars: %+v", cals)
		}
		if got := h.dev("list", `{"calendarId":"`+cals[0].ID+`","timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-28T00:00:00Z"}`); got["events"] == nil {
			t.Errorf("dev list: %v", got)
		}
		if r := h.revoked(); len(r) != 0 {
			t.Errorf("revoked %v, the old token's revocation would end the new grant", r)
		}
		h.google.set(func(f *fakeGoogle) {
			if f.calls[0].Calendar != familyCal {
				t.Errorf("dev list reached %s", f.calls[0].Calendar)
			}
		})

		if s := h.status(); s != "disconnected" {
			t.Errorf("Viki's agent sees %s after Casey connected", s)
		}
		wantReply(t, h.method("get", `{"calendarId":"`+cals[0].ID+`","id":"evt1"}`), `{"error":"not_connected"}`)
		h.browserLogin = login
		if p := h.do(browserReq{path: "/"}); !strings.Contains(p.body, "Ask Mycroft to connect") {
			t.Errorf("Viki's page: %s", p.body)
		}

		h.connect(map[string]access{family: accessWrite})
		viki := h.calendars()[0].ID
		if viki == cals[0].ID {
			t.Error("two members share a calendar ID")
		}
		wantReply(t, h.dev("get", `{"calendarId":"`+viki+`","id":"evt1"}`), `{"error":"forbidden"}`)
		wantReply(t, h.method("get", `{"calendarId":"`+cals[0].ID+`","id":"evt1"}`), `{"error":"forbidden"}`)

		h.browserLogin = casey
		if p := h.do(browserReq{method: "POST", path: "/disconnect"}); p.status != http.StatusSeeOther {
			t.Fatalf("disconnect: %d", p.status)
		}
		wantReply(t, h.dev("status", "{}"), `{"status":"disconnected"}`)
		wantReply(t, h.method("status", "{}"), `{"status":"connected"}`)
	})

	t.Run("dev agent asks", func(t *testing.T) {
		h := devHarness(t)
		wantReply(t, h.dev("status", "{}"), `{"status":"disconnected"}`)
		wantReply(t, h.dev("authorize", "{}"), `{"status":"pending"}`)
		if s := h.status(); s != "disconnected" {
			t.Errorf("Viki's agent sees %s", s)
		}
		h.consent(map[string]access{primary: accessWrite})
		wantReply(t, h.dev("authorize", "{}"), `{"status":"connected"}`)
		id := h.calendarsAt("dev.sock")[0].ID
		created := h.dev("create", `{"calendarId":"`+id+`","summary":"Test","start":"2027-01-05","end":"2027-01-06"}`)
		if ev, _ := created["event"].(map[string]any); ev["calendarId"] != id {
			t.Errorf("dev create: %v", created)
		}
		if p := h.do(browserReq{path: "/"}); !strings.Contains(p.body, `action="/disconnect"`) || !strings.Contains(p.body, `action="/calendars"`) {
			t.Errorf("Casey's connected page: %s", p.body)
		}
	})
}

func TestAgentProtocol(t *testing.T) {
	h := newHarness(t)
	h.connect(map[string]access{family: accessWrite})
	id := h.calendars()[0].ID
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
		`{"method":"calendars","args":{"x":1}}`,
		`{"method":"delete","args":{"calendarId":"CAL","id":"evt1"}}`,
		`{"method":1,"args":{}}`,
		`not json`,
		`{"method":"list","args":{"timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-22T00:00:00Z"}}`,
		`{"method":"list","args":{"calendarId":"","timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-22T00:00:00Z"}}`,
		`{"method":"list","args":{"calendarId":null,"timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-22T00:00:00Z"}}`,
		`{"method":"list","args":{"calendarId":1,"timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-22T00:00:00Z"}}`,
		`{"method":"list","args":{"calendarId":"` + familyCal + `","timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-22T00:00:00Z"}}`,
		`{"method":"list","args":{"calendarId":"../x","timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-22T00:00:00Z"}}`,
		`{"method":"list","args":{"calendarId":"` + strings.Repeat("a", 129) + `","timeMin":"2026-12-21T00:00:00Z","timeMax":"2026-12-22T00:00:00Z"}}`,
		`{"method":"list","args":{"calendarId":"CAL","timeMin":"2026-12-21T00:00:00","timeMax":"2026-12-22T00:00:00"}}`,
		`{"method":"list","args":{"calendarId":"CAL","timeMin":"2026-12-22T00:00:00Z","timeMax":"2026-12-21T00:00:00Z"}}`,
		`{"method":"list","args":{"calendarId":"CAL","timeMin":"2026-12-01T00:00:00Z","timeMax":"2027-01-02T00:00:01Z"}}`,
		`{"method":"list","args":{"calendarId":"CAL","timeMin":"2026-12-21","timeMax":"2026-12-22"}}`,
		`{"method":"get","args":{"id":"evt1"}}`,
		`{"method":"get","args":{"calendarId":"CAL","id":"../calendarList"}}`,
		`{"method":"get","args":{"calendarId":"CAL","id":"evt1?alt=media"}}`,
		`{"method":"get","args":{"calendarId":"CAL","id":""}}`,
		`{"method":"create","args":{"summary":"x","start":"2026-12-22","end":"2026-12-23"}}`,
		`{"method":"create","args":{"calendarId":"CAL","summary":"","start":"2026-12-22","end":"2026-12-23"}}`,
		`{"method":"create","args":{"calendarId":"CAL","summary":"` + long + `","start":"2026-12-22","end":"2026-12-23"}}`,
		`{"method":"create","args":{"calendarId":"CAL","summary":"a\nb","start":"2026-12-22","end":"2026-12-23"}}`,
		`{"method":"create","args":{"calendarId":"CAL","summary":"x","start":"2026-12-22","end":"2026-12-22T10:00:00Z"}}`,
		`{"method":"create","args":{"calendarId":"CAL","summary":"x","start":"2026-12-23","end":"2026-12-22"}}`,
		`{"method":"create","args":{"calendarId":"CAL","summary":"x","start":"2026-12-22"}}`,
		`{"method":"create","args":{"calendarId":"CAL","summary":"x","start":"2026-12-22","end":"2026-12-23","attendees":[]}}`,
		`{"method":"create","args":{"calendarId":"CAL","summary":"x","start":"2026-12-22","end":"2026-12-23","location":null}}`,
		`{"method":"update","args":{"id":"evt1","etag":"\"1\"","changes":{"summary":"x"}}}`,
		`{"method":"update","args":{"calendarId":"CAL","id":"evt1","etag":"*","changes":{"summary":"x"}}}`,
		`{"method":"update","args":{"calendarId":"CAL","id":"evt1","etag":"\"1\",\"2\"","changes":{"summary":"x"}}}`,
		`{"method":"update","args":{"calendarId":"CAL","id":"evt1","etag":"\"1\"","changes":{}}}`,
		`{"method":"update","args":{"calendarId":"CAL","id":"evt1","etag":"\"1\"\r\nX: y","changes":{"summary":"x"}}}`,
		`{"method":"update","args":{"calendarId":"CAL","id":"evt1","etag":"\"1\"","changes":{"start":"2026-12-22"}}}`,
		`{"method":"update","args":{"calendarId":"CAL","id":"evt1","changes":{"summary":"x"}}}`,
		`{"method":"update","args":{"calendarId":"CAL","id":"evt1","etag":"\"1\"","changes":{"calendarId":"x"}}}`,
	} {
		req = strings.ReplaceAll(req, "CAL", id)
		if got := h.rpc(req); got["error"] != "invalid_request" {
			t.Errorf("%s: %v", req, got)
		}
	}
	if got := h.rpc(`{"method":"list","args":{"calendarId":"` + id + `","timeMin":"2026-12-01T00:00:00Z","timeMax":"2027-01-01T00:00:00Z"}}`); got["events"] == nil {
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
	wantReply(t, h.method("calendars", "{}"), `{"error":"not_connected"}`)
	wantReply(t, h.method("get", `{"calendarId":"cal_x","id":"evt1"}`), `{"error":"not_connected"}`)
	if p := h.do(browserReq{path: "/"}); !strings.Contains(p.body, "not set up") {
		t.Errorf("page: %s", p.body)
	}
}

func TestConfigFromEnv(t *testing.T) {
	creds := t.TempDir()
	runDir := t.TempDir()
	t.Setenv("STATE_DIRECTORY", t.TempDir())
	t.Setenv("RUNTIME_DIRECTORY", runDir)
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

	dev := filepath.Join(runDir, "dev.sock")
	t.Setenv("CALENDAR_DEV_SOCKET", dev)
	if _, err := configFromEnv(); err == nil {
		t.Error("dev socket accepted without a browser member")
	}
	t.Setenv("CALENDAR_BROWSER_LOGIN", casey)
	if cfg, err := configFromEnv(); err != nil || cfg.devSocket != dev {
		t.Errorf("dev socket: %q %v", cfg.devSocket, err)
	}
	for _, bad := range []string{"dev.sock", filepath.Join(runDir, "agent.sock"), filepath.Join(runDir, "browser.sock"),
		filepath.Join(runDir, "sub", "dev.sock"), filepath.Join(t.TempDir(), "dev.sock"), filepath.Join(runDir, "dev"), runDir + "/./dev.sock"} {
		t.Setenv("CALENDAR_DEV_SOCKET", bad)
		if _, err := configFromEnv(); err == nil {
			t.Errorf("dev socket %q accepted", bad)
		}
	}
	t.Setenv("CALENDAR_DEV_SOCKET", "")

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
