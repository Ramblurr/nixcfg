package main

import (
	"encoding/json"
	"fmt"
	"net/http"
	"net/http/httptest"
	"slices"
	"sort"
	"strconv"
	"strings"
	"sync"
	"testing"
)

// Every credential the fake issues carries this marker, so a transcript scan
// proves none reached a page, reply or log.
const (
	sentinel     = "SENTINEL"
	clientID     = "client-id.apps.example"
	clientSecret = sentinel + "-client-secret"
	familyCal    = "CALID-family@group.calendar.example"
	twinCal      = "CALID-zfamily@group.calendar.example" // same name as familyCal
	schoolCal    = "CALID-school@group.calendar.example"
	busyCal      = "CALID-boss@example.com"
	primaryCal   = "CALID-viki@example.com"
)

// calendarList is the account's calendar list, in Google's order.
var calendarList = []map[string]any{
	{"id": busyCal, "summary": "Boss", "accessRole": "freeBusyReader"},
	{"id": familyCal, "summary": "Family <Kids>", "accessRole": "writer"},
	{"id": schoolCal, "summary": "School", "summaryOverride": "School", "accessRole": "reader"},
	{"id": twinCal, "summary": "Family <Kids>", "accessRole": "reader"},
	{"id": primaryCal, "summary": "viki@example.com", "accessRole": "owner", "primary": true},
}

var roleRank = map[string]int{"freeBusyReader": 0, "reader": 1, "writer": 2, "owner": 3}

type apiCall struct {
	Method, Calendar, IfMatch string
	Body                      map[string]any
}

// fakeGoogle implements the slice of Google OAuth and Calendar the broker
// uses, and checks every request the way Google would.
type fakeGoogle struct {
	beforeToken func()
	t           *testing.T
	srv         *httptest.Server

	mu         sync.Mutex
	n          int
	codes      map[string]string // code -> PKCE challenge
	refresh    map[string]bool
	access     map[string]bool
	issued     []string // refresh tokens in issue order
	revoked    []string
	refreshes  int
	scope      string
	failRevoke bool
	morePages  bool
	pageSize   int
	allRoles   bool // ignore minAccessRole, as a misbehaving list would
	listCalls  int
	calls      []apiCall
	calendars  map[string]map[string]map[string]any // calendar -> id -> event
}

func newFakeGoogle(t *testing.T) *fakeGoogle {
	f := &fakeGoogle{
		t:        t,
		codes:    map[string]string{},
		refresh:  map[string]bool{},
		access:   map[string]bool{},
		scope:    scopeEvents + " " + scopeCalendar,
		pageSize: 2,
		calendars: map[string]map[string]map[string]any{
			familyCal: {
				"evt1": {
					"id": "evt1", "etag": `"1"`, "status": "confirmed",
					"summary": "Swim class", "description": "Bring towels", "location": "Pool",
					"start":     map[string]any{"dateTime": "2026-12-22T16:00:00+01:00", "timeZone": "Europe/Vienna"},
					"end":       map[string]any{"dateTime": "2026-12-22T17:00:00+01:00", "timeZone": "Europe/Vienna"},
					"attendees": []any{map[string]any{"email": "coach@example.com"}},
					"colorId":   "5",
				},
				"evt2": {
					"id": "evt2", "etag": `"2"`, "status": "confirmed", "summary": "Holiday",
					"start": map[string]any{"date": "2026-12-24"}, "end": map[string]any{"date": "2026-12-27"},
				},
			},
			schoolCal: {
				"term1": {
					"id": "term1", "etag": `"4"`, "status": "confirmed", "summary": "Term starts",
					"start": map[string]any{"date": "2027-01-07"}, "end": map[string]any{"date": "2027-01-08"},
				},
			},
			twinCal: {},
			primaryCal: {
				"private1": {
					"id": "private1", "etag": `"3"`, "status": "confirmed", "summary": "Not shared",
					"start": map[string]any{"date": "2026-12-23"}, "end": map[string]any{"date": "2026-12-24"},
				},
			},
		},
	}
	mux := http.NewServeMux()
	mux.HandleFunc("POST /token", f.token)
	mux.HandleFunc("POST /revoke", f.revoke)
	mux.HandleFunc("GET /calendar/v3/users/me/calendarList", f.calendarList)
	mux.HandleFunc("GET /calendar/v3/calendars/{cal}/events", f.list)
	mux.HandleFunc("POST /calendar/v3/calendars/{cal}/events", f.create)
	mux.HandleFunc("GET /calendar/v3/calendars/{cal}/events/{id}", f.get)
	mux.HandleFunc("PATCH /calendar/v3/calendars/{cal}/events/{id}", f.patch)
	f.srv = httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		f.mu.Lock()
		defer f.mu.Unlock()
		mux.ServeHTTP(w, r)
	}))
	t.Cleanup(f.srv.Close)
	return f
}

// set runs fn with the fake locked, for tests that read or change its state.
func (f *fakeGoogle) set(fn func(*fakeGoogle)) {
	f.mu.Lock()
	defer f.mu.Unlock()
	fn(f)
}

func (f *fakeGoogle) count(n *int) int {
	f.mu.Lock()
	defer f.mu.Unlock()
	return *n
}

func (f *fakeGoogle) recorded() []apiCall {
	f.mu.Lock()
	defer f.mu.Unlock()
	return slices.Clone(f.calls)
}

// event returns a deep copy of a stored event.
func (f *fakeGoogle) event(cal, id string) map[string]any {
	f.mu.Lock()
	raw, _ := json.Marshal(f.calendars[cal][id])
	f.mu.Unlock()
	var out map[string]any
	json.Unmarshal(raw, &out)
	return out
}

func (f *fakeGoogle) endpoints() endpoints {
	return endpoints{
		auth:   "https://accounts.example/o/oauth2/v2/auth",
		token:  f.srv.URL + "/token",
		revoke: f.srv.URL + "/revoke",
		api:    f.srv.URL + "/calendar/v3",
	}
}

func (f *fakeGoogle) next(kind string) string {
	f.n++
	return fmt.Sprintf("%s-%s-%d", sentinel, kind, f.n)
}

// consent plays the member approving on Google's page: it issues a code
// bound to the PKCE challenge from the authorization URL.
func (f *fakeGoogle) consent(challenge string) string {
	f.mu.Lock()
	defer f.mu.Unlock()
	code := f.next("code")
	f.codes[code] = challenge
	return code
}

func reply(w http.ResponseWriter, status int, v any) {
	w.Header().Set("Content-Type", "application/json")
	w.WriteHeader(status)
	json.NewEncoder(w).Encode(v)
}

func (f *fakeGoogle) token(w http.ResponseWriter, r *http.Request) {
	if f.beforeToken != nil {
		f.beforeToken()
	}
	if r.URL.RawQuery != "" || r.ParseForm() != nil ||
		r.PostForm.Get("client_id") != clientID || r.PostForm.Get("client_secret") != clientSecret {
		reply(w, 401, map[string]string{"error": "invalid_client"})
		return
	}
	switch r.PostForm.Get("grant_type") {
	case "authorization_code":
		code := r.PostForm.Get("code")
		challenge, ok := f.codes[code]
		delete(f.codes, code)
		if !ok || challengeFor(r.PostForm.Get("code_verifier")) != challenge ||
			r.PostForm.Get("redirect_uri") != "https://calendar.test/oauth/callback" {
			reply(w, 400, map[string]string{"error": "invalid_grant"})
			return
		}
		rt, at := f.next("refresh"), f.next("access")
		f.refresh[rt], f.access[at] = true, true
		f.issued = append(f.issued, rt)
		reply(w, 200, map[string]any{"access_token": at, "refresh_token": rt, "expires_in": 3600, "scope": f.scope, "token_type": "Bearer"})
	case "refresh_token":
		if !f.refresh[r.PostForm.Get("refresh_token")] {
			reply(w, 400, map[string]string{"error": "invalid_grant", "error_description": "Token has been expired or revoked " + sentinel})
			return
		}
		f.refreshes++
		at := f.next("access")
		f.access[at] = true
		reply(w, 200, map[string]any{"access_token": at, "expires_in": 3600, "scope": f.scope, "token_type": "Bearer"})
	default:
		reply(w, 400, map[string]string{"error": "unsupported_grant_type"})
	}
}

func (f *fakeGoogle) revoke(w http.ResponseWriter, r *http.Request) {
	if f.failRevoke {
		reply(w, 503, map[string]string{"error": "backend " + sentinel})
		return
	}
	if r.URL.RawQuery != "" || r.ParseForm() != nil {
		reply(w, 400, map[string]string{"error": "invalid_request"})
		return
	}
	tok := r.PostForm.Get("token")
	if !f.refresh[tok] {
		reply(w, 400, map[string]string{"error": "invalid_token"})
		return
	}
	delete(f.refresh, tok)
	f.revoked = append(f.revoked, tok)
	reply(w, 200, map[string]string{})
}

// authorized checks the bearer token and that no token rides in the query.
func (f *fakeGoogle) authorized(w http.ResponseWriter, r *http.Request) bool {
	at, ok := strings.CutPrefix(r.Header.Get("Authorization"), "Bearer ")
	if !ok || !f.access[at] || strings.Contains(r.URL.RawQuery, sentinel) {
		reply(w, 401, map[string]any{"error": map[string]any{"code": 401, "message": "Invalid Credentials " + sentinel}})
		return false
	}
	return true
}

// calendarList pages through the account's calendars at or above
// minAccessRole, pageSize at a time.
func (f *fakeGoogle) calendarList(w http.ResponseWriter, r *http.Request) {
	if !f.authorized(w, r) {
		return
	}
	f.listCalls++
	q := r.URL.Query()
	minRank, ok := roleRank[q.Get("minAccessRole")]
	if !ok {
		reply(w, 400, nil)
		return
	}
	var items []any
	for _, c := range calendarList {
		if f.allRoles || roleRank[c["accessRole"].(string)] >= minRank {
			items = append(items, c)
		}
	}
	start, _ := strconv.Atoi(q.Get("pageToken"))
	end := min(start+f.pageSize, len(items))
	out := map[string]any{"items": items[start:end]}
	if end < len(items) {
		out["nextPageToken"] = strconv.Itoa(end)
	}
	reply(w, 200, out)
}

// writable mirrors Google refusing writes to a calendar the account may only
// read.
func writable(cal string) bool {
	for _, c := range calendarList {
		if c["id"] == cal {
			return roleRank[c["accessRole"].(string)] >= roleRank["writer"]
		}
	}
	return false
}

func (f *fakeGoogle) record(r *http.Request, body map[string]any) {
	f.calls = append(f.calls, apiCall{r.Method, r.PathValue("cal"), r.Header.Get("If-Match"), body})
}

func (f *fakeGoogle) list(w http.ResponseWriter, r *http.Request) {
	if !f.authorized(w, r) {
		return
	}
	f.record(r, nil)
	q := r.URL.Query()
	if q.Get("singleEvents") != "true" || q.Get("orderBy") != "startTime" || q.Get("timeMin") == "" || q.Get("timeMax") == "" {
		reply(w, 400, nil)
		return
	}
	cal := f.calendars[r.PathValue("cal")]
	var ids []string
	for id := range cal {
		ids = append(ids, id)
	}
	sort.Strings(ids)
	items := []any{}
	for _, id := range ids {
		items = append(items, cal[id])
	}
	out := map[string]any{"items": items}
	if f.morePages {
		out["nextPageToken"] = "page2"
	}
	reply(w, 200, out)
}

func (f *fakeGoogle) get(w http.ResponseWriter, r *http.Request) {
	if !f.authorized(w, r) {
		return
	}
	f.record(r, nil)
	ev, ok := f.calendars[r.PathValue("cal")][r.PathValue("id")]
	if !ok {
		reply(w, 404, map[string]any{"error": map[string]any{"message": "Not Found " + sentinel}})
		return
	}
	reply(w, 200, ev)
}

func decodeBody(r *http.Request) map[string]any {
	var body map[string]any
	if r.Header.Get("Content-Type") != "application/json" || json.NewDecoder(r.Body).Decode(&body) != nil {
		return nil
	}
	return body
}

func (f *fakeGoogle) create(w http.ResponseWriter, r *http.Request) {
	if !f.authorized(w, r) {
		return
	}
	body := decodeBody(r)
	f.record(r, body)
	if !writable(r.PathValue("cal")) {
		reply(w, 403, map[string]any{"error": map[string]any{"message": "Forbidden " + sentinel}})
		return
	}
	if body == nil || body["summary"] == nil {
		reply(w, 400, nil)
		return
	}
	f.n++
	id := fmt.Sprintf("new%d", f.n)
	body["id"], body["etag"], body["status"] = id, fmt.Sprintf(`"%d"`, f.n), "confirmed"
	f.calendars[r.PathValue("cal")][id] = body
	reply(w, 200, body)
}

// patch applies Google's PATCH semantics: named fields replace, nested
// objects merge, null deletes, and If-Match must name the current etag.
func (f *fakeGoogle) patch(w http.ResponseWriter, r *http.Request) {
	if !f.authorized(w, r) {
		return
	}
	body := decodeBody(r)
	f.record(r, body)
	ev, ok := f.calendars[r.PathValue("cal")][r.PathValue("id")]
	switch {
	case !ok:
		reply(w, 404, nil)
		return
	case !writable(r.PathValue("cal")):
		reply(w, 403, nil)
		return
	case r.Header.Get("If-Match") != ev["etag"]:
		reply(w, 412, map[string]any{"error": map[string]any{"message": "Precondition Failed " + sentinel}})
		return
	case body == nil:
		reply(w, 400, nil)
		return
	}
	merge(ev, body)
	f.n++
	ev["etag"] = fmt.Sprintf(`"%d"`, f.n)
	reply(w, 200, ev)
}

func merge(dst, src map[string]any) {
	for k, v := range src {
		sub, isMap := v.(map[string]any)
		cur, curMap := dst[k].(map[string]any)
		switch {
		case v == nil:
			delete(dst, k)
		case isMap && curMap:
			merge(cur, sub)
		default:
			dst[k] = v
		}
	}
}
