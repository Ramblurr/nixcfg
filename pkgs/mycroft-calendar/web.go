package main

import (
	"context"
	"crypto/hmac"
	"crypto/sha256"
	"crypto/subtle"
	"encoding/base64"
	"encoding/json"
	"errors"
	"html/template"
	"log"
	"net/http"
	"net/url"
	"slices"
	"strings"
	"time"
)

const sessionCookie = "__Host-mycroft-calendar"

const pageCSS = `:root{color-scheme:light dark;font-family:system-ui,sans-serif;line-height:1.5;accent-color:light-dark(#0b57d0,#a8c7fa)}
body{margin:0;padding:1.5rem}
main{max-width:32rem;margin-inline:auto}
fieldset{border:1px solid;border-radius:.5rem;padding:.5rem 1rem;margin:0 0 1.5rem}
legend{font-weight:600;padding-inline:.25rem;overflow-wrap:anywhere}
fieldset p{margin:0}
label{display:flex;gap:.75rem;align-items:center;min-height:48px}
input[type=radio]{inline-size:1.25rem;block-size:1.25rem;margin:0}
li{overflow-wrap:anywhere}
form{margin-block:1rem}
button{font:inherit;font-size:max(1rem,1em);min-height:48px;padding:.75rem 1.25rem;border-radius:.5rem}
:focus-visible{outline:3px solid;outline-offset:2px}`

var page = template.Must(template.New("page").Parse(`<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<meta name="color-scheme" content="light dark">
<title>Google Calendar for {{.Agent}}</title>
<style>` + pageCSS + `</style>
</head>
<body>
<main>
<h1>Google Calendar</h1>
{{- if eq .Kind "connect"}}
{{- if .Failed}}
<p>Google Calendar was not connected.</p>
{{- end}}
{{- if eq .Member "test"}}
<p>Test Google Calendar sign-in for Mycroft Dev. This test requests your calendar list, not access to events.</p>
{{- else if eq .Member "dev"}}
<p>Connect Google Calendar to Mycroft Dev. Google will ask you to sign in and allow access to your calendars. Afterwards you choose which calendars Mycroft Dev may read or edit.</p>
{{- else}}
<p>Mycroft asked to connect your Google Calendar. Google will ask you to sign in and allow access. Afterwards you choose which calendars Mycroft may read or edit.</p>
{{- end}}
<form method="post" action="/connect">
<input type="hidden" name="csrf" value="{{.CSRF}}">
<button type="submit">Continue to Google</button>
</form>
{{- else if eq .Kind "choose"}}
<p>Choose what {{.Agent}} may do with each calendar. {{.Agent}} cannot see calendars you leave off.</p>
<form method="post" action="/choose">
<input type="hidden" name="csrf" value="{{.CSRF}}">
<input type="hidden" name="picker" value="{{.Picker}}">
{{- range .Options}}
<fieldset>
<legend>{{.Label}}</legend>
<p>{{.Detail}}</p>
<label><input type="radio" name="{{.Field}}" value="off"{{if eq .Current "off"}} checked{{end}}> Off</label>
<label><input type="radio" name="{{.Field}}" value="read"{{if eq .Current "read"}} checked{{end}}> Read events</label>
{{- if .Writable}}
<label><input type="radio" name="{{.Field}}" value="write"{{if eq .Current "write"}} checked{{end}}> Read and edit events</label>
{{- end}}
</fieldset>
{{- end}}
{{- if .More}}
<p>Your account has more calendars than this page can show.</p>
{{- end}}
<button type="submit">Save</button>
</form>
{{- if .Editing}}
<form method="post" action="/calendars/cancel">
<input type="hidden" name="csrf" value="{{.CSRF}}">
<button type="submit">Cancel</button>
</form>
{{- end}}
{{- else if eq .Kind "connected"}}
{{- if eq .Member "test"}}
<p>Connected for this test. Return to Mycroft Dev to check the card.</p>
{{- end}}
{{- if .Calendars}}
<p>{{.Agent}} can use these calendars:</p>
<ul>
{{- range .Calendars}}
<li><strong>{{.Name}}</strong>: {{.Access}}</li>
{{- end}}
</ul>
{{- else}}
<p>Connected. {{.Agent}} cannot see any of your calendars.</p>
{{- end}}
<form method="post" action="/calendars">
<input type="hidden" name="csrf" value="{{.CSRF}}">
<button type="submit">Change calendars</button>
</form>
{{- if eq .Member "agent"}}
<p>To disconnect, ask Mycroft.</p>
{{- else}}
<form method="post" action="/disconnect">
<input type="hidden" name="csrf" value="{{.CSRF}}">
<button type="submit">Disconnect</button>
</form>
{{- end}}
{{- else if eq .Kind "elsewhere"}}
<p>This connection was started in another browser. Finish there or try again here after 15 minutes.</p>
{{- else if eq .Kind "reconnect"}}
<p>Google no longer accepts Mycroft's connection. Ask Mycroft to connect Google Calendar again, then reload this page.</p>
{{- else if eq .Kind "failed"}}
<p>Google Calendar was not connected. Ask Mycroft to try again, then reload this page.</p>
{{- else if eq .Kind "unconfigured"}}
<p>Google Calendar is not set up on this server yet.</p>
{{- else if eq .Kind "invalid"}}
<p>This link has expired or was already used.</p>
<p><a href="/">Start page</a></p>
{{- else if eq .Kind "stale"}}
<p>These calendar choices are out of date, so nothing was saved.</p>
<p><a href="/">Start page</a></p>
{{- else if eq .Kind "unlisted"}}
<p>Your calendars could not be loaded from Google. Try again later.</p>
<p><a href="/">Start page</a></p>
{{- else}}
<p>Ask Mycroft to connect your Google Calendar, then reload this page.</p>
{{- end}}
</main>
</body>
</html>
`))

type pageData struct {
	Member    string // agent, test or dev
	Agent     string
	Kind      string
	CSRF      string
	Failed    bool
	Picker    string
	Options   []pageOption
	More      bool
	Editing   bool
	Calendars []shownCalendar
}

type shownCalendar struct{ Name, Access string }

func (b *broker) pageData(kind string) pageData {
	d := pageData{Member: "agent", Agent: "Mycroft", Kind: kind}
	switch b.kind {
	case browserTest:
		d.Member, d.Agent = "test", "Mycroft Dev"
	case devMember:
		d.Member, d.Agent = "dev", "Mycroft Dev"
	}
	return d
}

func (b *broker) browserHandler() http.Handler {
	sum := sha256.Sum256([]byte(pageCSS))
	authOrigin := ""
	if u, err := url.Parse(b.cfg.google.auth); err == nil {
		authOrigin = u.Scheme + "://" + u.Host
	}
	csp := "default-src 'none'; style-src 'sha256-" + base64.StdEncoding.EncodeToString(sum[:]) +
		"'; form-action 'self' " + authOrigin + "; frame-ancestors 'none'; base-uri 'none'"
	host := b.cfg.origin[len("https://"):]

	mux := http.NewServeMux()
	mux.HandleFunc("GET /{$}", b.home)
	mux.HandleFunc("GET /status", func(w http.ResponseWriter, r *http.Request) {
		w.Header().Set("Content-Type", "application/json")
		json.NewEncoder(w).Encode(map[string]string{"status": b.status()})
	})
	if b.browserStarts() {
		mux.HandleFunc("POST /disconnect", func(w http.ResponseWriter, r *http.Request) {
			if _, err := b.disconnect(r.Context()); err != nil {
				http.Error(w, "Could not disconnect. Please try again.", http.StatusBadGateway)
				return
			}
			seeHome(w, r)
		})
	}
	mux.HandleFunc("POST /connect", b.connect)
	mux.HandleFunc("GET /oauth/callback", b.callback)
	mux.HandleFunc("POST /choose", b.choose)
	mux.HandleFunc("POST /calendars", b.editCalendars)
	mux.HandleFunc("POST /calendars/cancel", b.cancelEdit)

	return http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		h := w.Header()
		h.Set("Content-Security-Policy", csp)
		h.Set("Referrer-Policy", "no-referrer")
		if r.URL.Path == "/" {
			// Chrome needs a non-null Origin for the consent and calendar forms.
			h.Set("Referrer-Policy", "same-origin")
		}
		h.Set("X-Content-Type-Options", "nosniff")
		h.Set("X-Frame-Options", "DENY")
		h.Set("Cross-Origin-Opener-Policy", "same-origin")
		h.Set("Cross-Origin-Resource-Policy", "same-origin")
		h.Set("Cache-Control", "no-store")
		// Serve rewrites Host to localhost for Unix upstreams and replaces these headers.
		if r.Host != "localhost" ||
			!slices.Equal(r.Header.Values("X-Forwarded-Host"), []string{host}) ||
			!slices.Equal(r.Header.Values("X-Forwarded-Proto"), []string{"https"}) ||
			!slices.Equal(r.Header.Values("Tailscale-User-Login"), []string{b.cfg.login}) {
			http.Error(w, "Forbidden", http.StatusForbidden)
			return
		}
		if r.Method == http.MethodPost {
			r.Body = http.MaxBytesReader(w, r.Body, 64<<10)
			if session(r) == "" || r.Header.Get("Origin") != b.cfg.origin || r.ParseForm() != nil ||
				!hmac.Equal([]byte(r.PostForm.Get("csrf")), []byte(b.csrf(session(r)))) {
				http.Error(w, "Forbidden", http.StatusForbidden)
				return
			}
		}
		mux.ServeHTTP(w, r)
	})
}

// session returns the browser's session ID, or "" without a valid cookie.
func session(r *http.Request) string {
	c, err := r.Cookie(sessionCookie)
	if err != nil || len(c.Value) != 43 {
		return ""
	}
	return c.Value
}

// csrf derives the form token for a session. Without a session no token
// matches.
func (b *broker) csrf(sid string) string {
	if sid == "" {
		return "\x00"
	}
	mac := hmac.New(sha256.New, b.key)
	mac.Write([]byte(sid))
	return base64.RawURLEncoding.EncodeToString(mac.Sum(nil))
}

func render(w http.ResponseWriter, status int, d pageData) {
	w.Header().Set("Content-Type", "text/html; charset=utf-8")
	w.WriteHeader(status)
	if err := page.Execute(w, d); err != nil {
		log.Print("rendering a page failed")
	}
}

func (b *broker) home(w http.ResponseWriter, r *http.Request) {
	sid := session(r)
	if sid == "" {
		sid = randomToken()
		http.SetCookie(w, &http.Cookie{
			Name: sessionCookie, Value: sid, Path: "/",
			Secure: true, HttpOnly: true, SameSite: http.SameSiteLaxMode,
		})
	}
	b.mu.Lock()
	d := b.homeLocked(sid)
	b.mu.Unlock()
	d.CSRF = b.csrf(sid)
	render(w, http.StatusOK, d)
}

func (b *broker) homeLocked(sid string) pageData {
	f := b.currentFlow()
	switch {
	case b.cfg.client == nil:
		return b.pageData("unconfigured")
	case f != nil && f.session != "" && f.session != sid:
		return b.pageData("elsewhere")
	case f != nil && f.picker != nil:
		return b.chooser(f.picker)
	case f != nil || (b.browserStarts() && !b.usable(b.grant)):
		d := b.pageData("connect")
		d.Failed = b.failed
		return d
	case b.grant != nil && !b.usable(b.grant):
		return b.pageData("reconnect")
	case b.grant != nil:
		if p := b.editFor(sid); p != nil {
			return b.chooser(p)
		}
		d := b.pageData("connected")
		for _, s := range b.grant.Calendars {
			a := "read only"
			if s.Access == accessWrite {
				a = "read and edit"
			}
			d.Calendars = append(d.Calendars, shownCalendar{calendarLabel(s.Name), a})
		}
		return d
	case b.failed:
		return b.pageData("failed")
	}
	return b.pageData("idle")
}

func (b *broker) chooser(p *picker) pageData {
	d := b.pageData("choose")
	d.Picker, d.Options, d.More, d.Editing = p.token, p.view(), p.more, p.base != nil
	return d
}

// editFor returns the session's picker for the current grant, dropping an
// expired one. Every change of grant clears b.edit. Callers hold mu.
func (b *broker) editFor(sid string) *picker {
	p := b.edit
	if p == nil {
		return nil
	}
	if !b.cfg.now().Before(p.expires) {
		b.edit = nil
		return nil
	}
	if p.session != sid {
		return nil
	}
	return p
}

// activePicker returns the picker this session may submit. Callers hold mu.
func (b *broker) activePicker(sid string) *picker {
	if f := b.currentFlow(); f != nil {
		if f.picker != nil && f.session == sid {
			return f.picker
		}
		return nil
	}
	return b.editFor(sid)
}

func seeHome(w http.ResponseWriter, r *http.Request) {
	http.Redirect(w, r, "/", http.StatusSeeOther)
}

// connect claims the pending flow for this browser session and sends it to
// Google. Posting again from the same session restarts consent with fresh
// state, which voids the earlier state.
func (b *broker) connect(w http.ResponseWriter, r *http.Request) {
	sid := session(r)
	b.mu.Lock()
	f := b.currentFlow()
	if f == nil && b.browserStarts() && b.cfg.client != nil && !b.usable(b.grant) {
		f = b.startFlow()
	}
	if f == nil || (f.session != "" && (f.session != sid || f.state == "")) {
		b.mu.Unlock()
		seeHome(w, r)
		return
	}
	f.session, f.state, f.verifier = sid, randomToken(), randomToken()
	target := b.authURL(f.state, f.verifier)
	b.mu.Unlock()
	http.Redirect(w, r, target, http.StatusSeeOther)
}

// callback consumes the state once, exchanges the code and offers the
// member's calendars.
func (b *broker) callback(w http.ResponseWriter, r *http.Request) {
	q := r.URL.Query()
	sid := session(r)
	b.mu.Lock()
	f := b.currentFlow()
	if sid == "" || f == nil || f.session != sid || f.state == "" ||
		subtle.ConstantTimeCompare([]byte(q.Get("state")), []byte(f.state)) != 1 {
		b.mu.Unlock()
		render(w, http.StatusBadRequest, b.pageData("invalid"))
		return
	}
	verifier := f.verifier
	f.state, f.verifier = "", ""
	code := q.Get("code")
	if q.Has("error") || code == "" {
		b.flow, b.failed = nil, true
		b.mu.Unlock()
		log.Print("google consent was not given")
		seeHome(w, r)
		return
	}
	b.mu.Unlock()

	ctx, cancel := context.WithTimeout(r.Context(), 30*time.Second)
	defer cancel()
	tr, err := b.exchange(ctx, code, verifier)
	var opts []option
	var more bool
	if err == nil {
		opts, more, err = b.calendarList(ctx, tr.AccessToken)
	}

	b.mu.Lock()
	defer b.mu.Unlock()
	if b.flow != f {
		if tr.RefreshToken != "" {
			b.discard(tr.RefreshToken)
		}
		seeHome(w, r)
		return
	}
	if err != nil || len(opts) == 0 {
		if tr.RefreshToken != "" {
			b.discard(tr.RefreshToken)
		}
		b.flow, b.failed = nil, true
		log.Print("connecting google calendar failed")
		seeHome(w, r)
		return
	}
	f.refresh = tr.RefreshToken
	f.events = slices.Contains(strings.Fields(tr.Scope), scopeEvents)
	f.picker = newPicker(sid, opts, more, nil, b.cfg.now())
	f.expires = f.picker.expires
	seeHome(w, r)
}

// choose stores the calendars the member picked, either for a new grant or
// for the grant the picker was opened on. Replacing a grant leaves its old
// token unrevoked: Google would revoke the new one with it.
func (b *broker) choose(w http.ResponseWriter, r *http.Request) {
	sid := session(r)
	b.mu.Lock()
	defer b.mu.Unlock()
	p := b.activePicker(sid)
	if p == nil || subtle.ConstantTimeCompare([]byte(r.PostForm.Get("picker")), []byte(p.token)) != 1 {
		render(w, http.StatusConflict, b.pageData("stale"))
		return
	}
	sel, ok := p.choices(r.PostForm)
	if !ok {
		render(w, http.StatusBadRequest, b.pageData("invalid"))
		return
	}
	var g grant
	if p.base != nil {
		g = *p.base
		g.Calendars = sel
	} else {
		g = grant{Version: grantVersion, Refresh: b.flow.refresh, Events: b.flow.events, Key: randomToken(), Calendars: sel}
		if b.grant != nil {
			g.Key = b.grant.Key // keep calendar IDs across reconnects
		}
	}
	if b.publish(&g) != nil {
		log.Print("saving the grant failed")
		http.Error(w, "Could not save the connection. Try again.", http.StatusInternalServerError)
		return
	}
	log.Print("google calendar selection saved")
	seeHome(w, r)
}

// editCalendars opens a picker on the current grant, without new consent.
func (b *broker) editCalendars(w http.ResponseWriter, r *http.Request) {
	sid := session(r)
	b.mu.Lock()
	g := b.grant
	ok := b.cfg.client != nil && b.currentFlow() == nil && b.usable(g)
	b.mu.Unlock()
	if !ok {
		seeHome(w, r)
		return
	}
	ctx, cancel := context.WithTimeout(r.Context(), 30*time.Second)
	defer cancel()
	access, err := b.accessToken(ctx, g)
	var opts []option
	var more bool
	if err == nil {
		opts, more, err = b.calendarList(ctx, access)
	}
	if errors.Is(err, errNotConnected) {
		seeHome(w, r)
		return
	}
	if err != nil {
		render(w, http.StatusBadGateway, b.pageData("unlisted"))
		return
	}
	b.mu.Lock()
	defer b.mu.Unlock()
	if b.grant == g && b.currentFlow() == nil {
		b.edit = newPicker(sid, opts, more, g, b.cfg.now())
	}
	seeHome(w, r)
}

func (b *broker) cancelEdit(w http.ResponseWriter, r *http.Request) {
	b.mu.Lock()
	if b.editFor(session(r)) != nil {
		b.edit = nil
	}
	b.mu.Unlock()
	seeHome(w, r)
}
