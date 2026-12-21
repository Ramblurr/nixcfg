package main

import (
	"context"
	"crypto/hmac"
	"crypto/sha256"
	"crypto/subtle"
	"encoding/base64"
	"encoding/json"
	"html/template"
	"log"
	"net/http"
	"net/url"
	"slices"
	"sort"
	"time"
)

const sessionCookie = "__Host-mycroft-calendar"

const pageCSS = `:root{color-scheme:light dark;font-family:system-ui,sans-serif;line-height:1.5;accent-color:light-dark(#0b57d0,#a8c7fa)}
body{margin:0;padding:1.5rem}
main{max-width:32rem;margin-inline:auto}
fieldset{border:1px solid;border-radius:.5rem;padding:.5rem 1rem;margin:0 0 1.5rem}
legend{font-weight:600;padding-inline:.25rem}
label{display:flex;gap:.75rem;align-items:center;min-height:48px}
input[type=radio]{inline-size:1.25rem;block-size:1.25rem;margin:0}
button{font:inherit;font-size:max(1rem,1em);min-height:48px;padding:.75rem 1.25rem;border-radius:.5rem}
:focus-visible{outline:3px solid;outline-offset:2px}`

var page = template.Must(template.New("page").Parse(`<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<meta name="color-scheme" content="light dark">
<title>Google Calendar for Mycroft</title>
<style>` + pageCSS + `</style>
</head>
<body>
<main>
<h1>Google Calendar</h1>
{{- if eq .Kind "connect"}}
{{- if .BrowserOnly}}
<p>Test Google Calendar sign-in for Mycroft Dev. Choose one calendar after signing in. This test does not give a chat agent access to events.</p>
{{- else}}
<p>Mycroft asked to connect your Google Calendar. Google will ask you to sign in and allow access. Afterwards you choose the one calendar Mycroft may use.</p>
{{- end}}
<form method="post" action="/connect">
<input type="hidden" name="csrf" value="{{.CSRF}}">
<button type="submit">Continue to Google</button>
</form>
{{- else if eq .Kind "choose"}}
<form method="post" action="/choose">
<input type="hidden" name="csrf" value="{{.CSRF}}">
<fieldset>
<legend>Choose the calendar Mycroft may use</legend>
{{- range .Calendars}}
<label><input type="radio" name="calendar" value="{{.Handle}}" required> {{.Name}}</label>
{{- end}}
</fieldset>
<button type="submit">Use this calendar</button>
</form>
{{- else if eq .Kind "connected"}}
{{- if .BrowserOnly}}
<p>Connected to <strong>{{.Name}}</strong> for this test. Return to Mycroft Dev to check the card.</p>
<form method="post" action="/disconnect">
<input type="hidden" name="csrf" value="{{.CSRF}}">
<button type="submit">Disconnect test account</button>
</form>
{{- else}}
<p>Connected. Mycroft can read and edit events in <strong>{{.Name}}</strong>.</p>
<p>To disconnect, ask Mycroft.</p>
{{- end}}
{{- else if eq .Kind "elsewhere"}}
<p>This connection was started in another browser. To start over here, ask Mycroft to connect Google Calendar again.</p>
{{- else if eq .Kind "reconnect"}}
<p>Google no longer accepts Mycroft's connection. Ask Mycroft to connect Google Calendar again, then reload this page.</p>
{{- else if eq .Kind "failed"}}
<p>Google Calendar was not connected. Ask Mycroft to try again, then reload this page.</p>
{{- else if eq .Kind "unconfigured"}}
<p>Google Calendar is not set up on this server yet.</p>
{{- else if eq .Kind "invalid"}}
<p>This link has expired or was already used.</p>
<p><a href="/">Start page</a></p>
{{- else}}
<p>Ask Mycroft to connect your Google Calendar, then reload this page.</p>
{{- end}}
</main>
</body>
</html>
`))

type pageData struct {
	BrowserOnly bool
	Kind        string
	CSRF        string
	Name        string
	Calendars   []choice
}

type choice struct{ Handle, Name string }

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
	if b.cfg.login == b.cfg.browserLogin {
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
			r.Body = http.MaxBytesReader(w, r.Body, 4<<10)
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
	d := pageData{CSRF: b.csrf(sid), BrowserOnly: b.cfg.login == b.cfg.browserLogin}
	b.mu.Lock()
	f := b.currentFlow()
	switch {
	case b.cfg.client == nil:
		d.Kind = "unconfigured"
	case f != nil && f.session != "" && f.session != sid:
		d.Kind = "elsewhere"
	case f != nil && f.refresh != "":
		d.Kind = "choose"
		for h, c := range f.calendars {
			d.Calendars = append(d.Calendars, choice{h, c.name})
		}
		sort.Slice(d.Calendars, func(i, j int) bool { return d.Calendars[i].Name < d.Calendars[j].Name })
	case f != nil:
		d.Kind = "connect"
	case d.BrowserOnly && (b.grant == nil || b.grant.Reconnect):
		d.Kind = "connect"
	case b.grant != nil && b.grant.Reconnect:
		d.Kind = "reconnect"
	case b.grant != nil:
		d.Kind, d.Name = "connected", b.grant.Name
	case b.failed:
		d.Kind = "failed"
	default:
		d.Kind = "idle"
	}
	b.mu.Unlock()
	render(w, http.StatusOK, d)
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
	if f == nil && b.cfg.login == b.cfg.browserLogin && b.cfg.client != nil && (b.grant == nil || b.grant.Reconnect) {
		f = &flow{expires: b.cfg.now().Add(pendingFor)}
		b.flow = f
		b.failed = false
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
// member's writable calendars.
func (b *broker) callback(w http.ResponseWriter, r *http.Request) {
	q := r.URL.Query()
	sid := session(r)
	b.mu.Lock()
	f := b.currentFlow()
	if sid == "" || f == nil || f.session != sid || f.state == "" ||
		subtle.ConstantTimeCompare([]byte(q.Get("state")), []byte(f.state)) != 1 {
		b.mu.Unlock()
		render(w, http.StatusBadRequest, pageData{Kind: "invalid"})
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
	var cals []calendar
	if err == nil {
		cals, err = b.writableCalendars(ctx, tr.AccessToken)
	}

	b.mu.Lock()
	defer b.mu.Unlock()
	if b.flow != f {
		if tr.RefreshToken != "" {
			b.revokeLater(tr.RefreshToken)
		}
		seeHome(w, r)
		return
	}
	if err != nil || len(cals) == 0 {
		if tr.RefreshToken != "" {
			b.revokeLater(tr.RefreshToken)
		}
		b.flow, b.failed = nil, true
		log.Print("connecting google calendar failed")
		seeHome(w, r)
		return
	}
	f.refresh = tr.RefreshToken
	f.calendars = map[string]calendar{}
	for _, c := range cals {
		f.calendars[randomToken()] = c
	}
	f.expires = b.cfg.now().Add(pendingFor)
	seeHome(w, r)
}

// choose stores the grant for the calendar the member picked.
func (b *broker) choose(w http.ResponseWriter, r *http.Request) {
	sid := session(r)
	b.mu.Lock()
	defer b.mu.Unlock()
	f := b.currentFlow()
	if f == nil || f.session != sid || f.refresh == "" {
		seeHome(w, r)
		return
	}
	c, ok := f.calendars[r.PostForm.Get("calendar")]
	if !ok {
		render(w, http.StatusBadRequest, pageData{Kind: "invalid"})
		return
	}
	g := &grant{Refresh: f.refresh, Calendar: c.id, Name: c.name}
	if b.saveGrant(g) != nil {
		log.Print("saving the grant failed")
		http.Error(w, "Could not save the connection. Try again.", http.StatusInternalServerError)
		return
	}
	b.grant, b.flow, b.failed, b.access = g, nil, false, ""
	log.Print("google calendar connected")
	seeHome(w, r)
}
