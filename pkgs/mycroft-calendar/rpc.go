package main

import (
	"bufio"
	"bytes"
	"cmp"
	"context"
	"encoding/json"
	"errors"
	"io"
	"log"
	"net"
	"net/url"
	"regexp"
	"slices"
	"strings"
	"time"
	"unicode/utf8"
)

const (
	maxRequest   = 64 << 10
	maxReply     = 1 << 20
	maxEvents    = 100
	maxSpan      = 31 * 24 * time.Hour
	agentTimeout = 40 * time.Second // the client gives up at 45s
	agentSlots   = 4
)

type rpcError string

func (e rpcError) Error() string { return string(e) }

const (
	errInvalid      rpcError = "invalid_request"
	errNotConnected rpcError = "not_connected"
	errConflict     rpcError = "conflict"
	errNotFound     rpcError = "not_found"
	errForbidden    rpcError = "forbidden"
	errUnavailable  rpcError = "unavailable"
)

var idChars = regexp.MustCompile(`^[A-Za-z0-9_-]+$`)

func idOK(s string) bool { return len(s) <= 1024 && idChars.MatchString(s) }

func (b *broker) serveAgent(ln net.Listener) error {
	slots := make(chan struct{}, agentSlots)
	for {
		conn, err := ln.Accept()
		if err != nil {
			if errors.Is(err, net.ErrClosed) {
				return nil
			}
			return err
		}
		slots <- struct{}{}
		go func() {
			defer func() { <-slots }()
			b.handleAgent(conn)
		}()
	}
}

func (b *broker) handleAgent(conn net.Conn) {
	defer conn.Close()
	conn.SetDeadline(time.Now().Add(agentTimeout))
	ctx, cancel := context.WithTimeout(context.Background(), agentTimeout-5*time.Second)
	defer cancel()
	line, err := bufio.NewReader(io.LimitReader(conn, maxRequest+1)).ReadBytes('\n')
	var reply any
	if err != nil || len(line) > maxRequest {
		reply = map[string]string{"error": string(errInvalid)}
	} else {
		reply = b.call(ctx, line[:len(line)-1])
	}
	out, err := json.Marshal(reply)
	if err != nil || len(out) >= maxReply {
		out, _ = json.Marshal(map[string]string{"error": string(errUnavailable)})
	}
	if _, err := conn.Write(append(out, '\n')); err != nil {
		log.Print("agent reply not delivered")
	}
}

func (b *broker) call(ctx context.Context, raw []byte) any {
	reply, err := b.dispatch(ctx, raw)
	var re rpcError
	if errors.As(err, &re) {
		return map[string]string{"error": string(re)}
	}
	if err != nil {
		return map[string]string{"error": string(errUnavailable)}
	}
	return reply
}

func (b *broker) dispatch(ctx context.Context, raw []byte) (any, error) {
	req, err := fields(raw, "method", "args")
	if err != nil {
		return nil, err
	}
	method, err := str(req, "method", true)
	if err != nil || req["args"] == nil {
		return nil, errInvalid
	}
	args := req["args"]
	switch *method {
	case "status", "authorize", "disconnect":
		if _, err := fields(args); err != nil {
			return nil, err
		}
		var s string
		switch *method {
		case "status":
			s = b.status()
		case "authorize":
			s = b.authorize()
		default:
			if s, err = b.disconnect(ctx); err != nil {
				return nil, err
			}
		}
		return map[string]string{"status": s}, nil
	case "calendars":
		if _, err := fields(args); err != nil {
			return nil, err
		}
		return b.calendars()
	case "list":
		return b.list(ctx, args)
	case "get":
		return b.get(ctx, args)
	case "create":
		return b.create(ctx, args)
	case "update":
		return b.update(ctx, args)
	}
	return nil, errInvalid
}

// fields parses a JSON object whose keys must be exact members of allowed,
// with no duplicates, no nulls and nothing after it.
func fields(raw []byte, allowed ...string) (map[string]json.RawMessage, error) {
	dec := json.NewDecoder(bytes.NewReader(raw))
	if tok, err := dec.Token(); err != nil || tok != json.Delim('{') {
		return nil, errInvalid
	}
	out := map[string]json.RawMessage{}
	for dec.More() {
		tok, err := dec.Token()
		key, ok := tok.(string)
		if err != nil || !ok || out[key] != nil || !slices.Contains(allowed, key) {
			return nil, errInvalid
		}
		var val json.RawMessage
		if dec.Decode(&val) != nil || string(val) == "null" {
			return nil, errInvalid
		}
		out[key] = val
	}
	if _, err := dec.Token(); err != nil {
		return nil, errInvalid
	}
	if _, err := dec.Token(); err != io.EOF {
		return nil, errInvalid
	}
	return out, nil
}

// str reads a string member, nil when absent and not required.
func str(m map[string]json.RawMessage, key string, required bool) (*string, error) {
	raw, ok := m[key]
	if !ok {
		if required {
			return nil, errInvalid
		}
		return nil, nil
	}
	var s string
	if json.Unmarshal(raw, &s) != nil || !utf8.ValidString(s) {
		return nil, errInvalid
	}
	return &s, nil
}

func textOK(s string, min, max int, newlines bool) bool {
	n := utf8.RuneCountInString(s)
	return n >= min && n <= max && (newlines || !strings.ContainsAny(s, "\r\n"))
}

func etagOK(s string) bool {
	if len(s) < 3 || len(s) > 256 || s[0] != '"' || s[len(s)-1] != '"' {
		return false
	}
	for i := 1; i < len(s)-1; i++ {
		if s[i] < 0x21 || s[i] == '"' || s[i] > 0x7e {
			return false
		}
	}
	return true
}

// when is a validated start/end pair: both dates or both timestamps.
type when struct {
	start, end string
	allDay     bool
}

func parseWhen(start, end string) (when, error) {
	if s, err := time.Parse(time.DateOnly, start); err == nil {
		e, err := time.Parse(time.DateOnly, end)
		if err != nil || !e.After(s) {
			return when{}, errInvalid
		}
		return when{start, end, true}, nil
	}
	s, err1 := parseTimestamp(start)
	e, err2 := parseTimestamp(end)
	if err1 != nil || err2 != nil || !e.After(s) {
		return when{}, errInvalid
	}
	return when{start, end, false}, nil
}

// parseTimestamp accepts RFC 3339 with an explicit offset or Z.
func parseTimestamp(s string) (time.Time, error) {
	t, err := time.Parse(time.RFC3339Nano, s)
	if err != nil || len(s) < len("2006-01-02T15:04:05Z") || s[10] != 'T' {
		return time.Time{}, errInvalid
	}
	return t, nil
}

// googleTime renders one event time. For a patch the other form is nulled so
// an event can switch between timed and all-day.
func googleTime(v string, allDay, patch bool) map[string]any {
	m := map[string]any{}
	set, other := "dateTime", "date"
	if allDay {
		set, other = other, set
	}
	m[set] = v
	if patch {
		m[other] = nil
	}
	return m
}

type event struct {
	CalendarID  string `json:"calendarId"`
	ID          string `json:"id"`
	ETag        string `json:"etag"`
	Summary     string `json:"summary"`
	Start       string `json:"start"`
	End         string `json:"end"`
	Description string `json:"description,omitempty"`
	Location    string `json:"location,omitempty"`
}

type googleEvent struct {
	ID          string `json:"id"`
	ETag        string `json:"etag"`
	Status      string `json:"status"`
	Summary     string `json:"summary"`
	Description string `json:"description"`
	Location    string `json:"location"`
	Start       struct {
		Date     string `json:"date"`
		DateTime string `json:"dateTime"`
	} `json:"start"`
	End struct {
		Date     string `json:"date"`
		DateTime string `json:"dateTime"`
	} `json:"end"`
}

// toEvent maps a Google event of the given calendar, or reports false for
// one the contract cannot carry.
func (g googleEvent) toEvent(calendarID string) (event, bool) {
	e := event{
		CalendarID:  calendarID,
		ID:          g.ID,
		ETag:        g.ETag,
		Summary:     g.Summary,
		Start:       cmp.Or(g.Start.DateTime, g.Start.Date),
		End:         cmp.Or(g.End.DateTime, g.End.Date),
		Description: g.Description,
		Location:    g.Location,
	}
	ok := g.Status != "cancelled" && idOK(e.ID) && etagOK(e.ETag) && e.Start != "" && e.End != ""
	return e, ok
}

func (b *broker) list(ctx context.Context, raw json.RawMessage) (any, error) {
	args, err := fields(raw, "calendarId", "timeMin", "timeMax")
	if err != nil {
		return nil, err
	}
	minS, err1 := str(args, "timeMin", true)
	maxS, err2 := str(args, "timeMax", true)
	if err1 != nil || err2 != nil {
		return nil, errInvalid
	}
	lo, err1 := parseTimestamp(*minS)
	hi, err2 := parseTimestamp(*maxS)
	if err1 != nil || err2 != nil || !hi.After(lo) || hi.Sub(lo) > maxSpan {
		return nil, errInvalid
	}
	t, err := b.target(args, false)
	if err != nil {
		return nil, err
	}
	var page struct {
		Items         []googleEvent `json:"items"`
		NextPageToken string        `json:"nextPageToken"`
	}
	q := url.Values{
		"timeMin":      {*minS},
		"timeMax":      {*maxS},
		"singleEvents": {"true"},
		"orderBy":      {"startTime"},
		"maxResults":   {"100"},
	}
	if err := t.call(ctx, "GET", "", q, "", nil, &page); err != nil {
		return nil, err
	}
	truncated := page.NextPageToken != "" || len(page.Items) > maxEvents
	events := []event{}
	size := 64
	for _, g := range page.Items[:min(len(page.Items), maxEvents)] {
		e, ok := g.toEvent(t.id)
		if !ok {
			truncated = true
			continue
		}
		raw, _ := json.Marshal(e)
		if size += len(raw) + 1; size >= maxReply {
			truncated = true
			break
		}
		events = append(events, e)
	}
	return map[string]any{"events": events, "truncated": truncated}, nil
}

func (b *broker) get(ctx context.Context, raw json.RawMessage) (any, error) {
	args, err := fields(raw, "calendarId", "id")
	if err != nil {
		return nil, err
	}
	id, err := str(args, "id", true)
	if err != nil || !idOK(*id) {
		return nil, errInvalid
	}
	t, err := b.target(args, false)
	if err != nil {
		return nil, err
	}
	g := new(googleEvent)
	return t.eventReply(g, t.call(ctx, "GET", "/"+*id, nil, "", nil, g))
}

// eventReply wraps the Google event filled in by call.
func (t target) eventReply(g *googleEvent, err error) (any, error) {
	if err != nil {
		return nil, err
	}
	e, ok := g.toEvent(t.id)
	if !ok {
		if g.Status == "cancelled" {
			return nil, errNotFound
		}
		return nil, errUnavailable
	}
	return map[string]event{"event": e}, nil
}

// eventFields validates the writable fields present in m into a Google
// payload.
func eventFields(m map[string]json.RawMessage, patch bool) (map[string]any, error) {
	body := map[string]any{}
	limits := []struct {
		key      string
		min, max int
		newlines bool
	}{
		{"summary", 1, 512, false},
		{"location", 0, 1024, false},
		{"description", 0, 4096, true},
	}
	for _, l := range limits {
		v, err := str(m, l.key, !patch && l.key == "summary")
		if err != nil || (v != nil && !textOK(*v, l.min, l.max, l.newlines)) {
			return nil, errInvalid
		}
		if v != nil {
			body[l.key] = *v
		}
	}
	start, err1 := str(m, "start", !patch)
	end, err2 := str(m, "end", !patch)
	if err1 != nil || err2 != nil || (start == nil) != (end == nil) {
		return nil, errInvalid
	}
	if start != nil {
		w, err := parseWhen(*start, *end)
		if err != nil {
			return nil, err
		}
		body["start"] = googleTime(w.start, w.allDay, patch)
		body["end"] = googleTime(w.end, w.allDay, patch)
	}
	return body, nil
}

func (b *broker) create(ctx context.Context, raw json.RawMessage) (any, error) {
	args, err := fields(raw, "calendarId", "summary", "start", "end", "description", "location")
	if err != nil {
		return nil, err
	}
	body, err := eventFields(args, false)
	if err != nil {
		return nil, err
	}
	t, err := b.target(args, true)
	if err != nil {
		return nil, err
	}
	g := new(googleEvent)
	return t.eventReply(g, t.call(ctx, "POST", "", nil, "", body, g))
}

func (b *broker) update(ctx context.Context, raw json.RawMessage) (any, error) {
	args, err := fields(raw, "calendarId", "id", "etag", "changes")
	if err != nil {
		return nil, err
	}
	id, err1 := str(args, "id", true)
	etag, err2 := str(args, "etag", true)
	if err1 != nil || err2 != nil || !idOK(*id) || !etagOK(*etag) || args["changes"] == nil {
		return nil, errInvalid
	}
	changes, err := fields(args["changes"], "summary", "start", "end", "description", "location")
	if err != nil || len(changes) == 0 {
		return nil, errInvalid
	}
	body, err := eventFields(changes, true)
	if err != nil {
		return nil, err
	}
	t, err := b.target(args, true)
	if err != nil {
		return nil, err
	}
	g := new(googleEvent)
	return t.eventReply(g, t.call(ctx, "PATCH", "/"+*id, nil, *etag, body, g))
}

type calendarReply struct {
	CalendarID string `json:"calendarId"`
	Name       string `json:"name"`
	Access     access `json:"access"`
}

// calendars lists the calendars the member selected.
func (b *broker) calendars() (any, error) {
	g := b.usableGrant()
	if g == nil {
		return nil, errNotConnected
	}
	out := []calendarReply{}
	for _, s := range g.Calendars {
		out = append(out, calendarReply{g.calendarID(s.GoogleID), s.Name, s.Access})
	}
	return map[string]any{"calendars": out}, nil
}

// target is one selected calendar an event operation acts on.
type target struct {
	b        *broker
	g        *grant
	id       string
	googleID string
}

// target resolves the calendarId argument against the member's selection.
// write requires the member to have chosen write access.
func (b *broker) target(args map[string]json.RawMessage, write bool) (target, error) {
	id, err := str(args, "calendarId", true)
	if err != nil || !calendarIDChars.MatchString(*id) {
		return target{}, errInvalid
	}
	g := b.usableGrant()
	if g == nil {
		return target{}, errNotConnected
	}
	s, ok := g.lookup(*id)
	if !ok || (write && s.Access != accessWrite) {
		return target{}, errForbidden
	}
	return target{b, g, *id, s.GoogleID}, nil
}

func (t target) call(ctx context.Context, method, path string, query url.Values, etag string, payload, out any) error {
	return t.b.calendarCall(ctx, t.g, t.googleID, method, path, query, etag, payload, out)
}
