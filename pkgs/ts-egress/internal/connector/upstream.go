package connector

import (
	"bytes"
	"context"
	"encoding/json"
	"io"
	"maps"
	"net/http"
	"net/url"
	"regexp"
	"slices"
	"strings"
)

const maxResponseBody = 1 << 20

// Upstream and projection outcomes, each a 502 to Swamp except provider,
// which keeps Google's status.
const (
	failUpstream = "upstream"
	failRedirect = "upstream-redirect"
	failBody     = "upstream-body"
	failSecret   = "secret-in-response"
	failShape    = "upstream-shape"
	failUnsafe   = "upstream-unsafe"
	failProvider = "provider"
)

var accessRoles = map[string]bool{"owner": true, "writer": true, "reader": true, "freeBusyReader": true}

// outbound builds the one request Google gets for c: the operation's path
// with the resolved calendar ID as a single escaped segment, the decoded
// query encoded anew, and no header from Swamp but If-Match.
func outbound(ctx context.Context, c *call, g grant) *http.Request {
	segs := make([]string, len(c.op.path))
	escaped := make([]string, len(c.op.path))
	for i, s := range c.op.path {
		switch s {
		case segCalendar:
			s = g.resource
		case segEvent:
			s = c.event
		}
		segs[i], escaped[i] = s, url.PathEscape(s)
	}
	q := url.Values{}
	for _, kv := range c.query {
		q.Set(kv[0], kv[1])
	}
	var body io.Reader
	if c.op.body {
		body = bytes.NewReader(c.body)
	}
	req, _ := http.NewRequestWithContext(ctx, c.op.method, "https://"+googleHost+"/", body)
	req.URL.Path = "/" + strings.Join(segs, "/")
	req.URL.RawPath = "/" + strings.Join(escaped, "/")
	req.URL.RawQuery = q.Encode()
	req.Header = http.Header{
		"Authorization": {"Bearer " + g.bearer},
		"User-Agent":    {""},
	}
	if c.op.body {
		req.Header["Content-Type"] = []string{"application/json"}
	}
	if c.op.ifMatch {
		req.Header["If-Match"] = []string{c.ifMatch}
	}
	return req
}

type reply struct {
	status   int
	upstream int
	reason   string
	etag     string
	body     []byte
}

func refused(status, upstream int, reason string) reply {
	return reply{status: status, upstream: upstream, reason: reason}
}

// forward sends c to Google and answers Swamp through the closed projection
// of D8. Checks run in the order D8 gives.
func forward(rt http.RoundTripper, req *http.Request, c *call, g grant) reply {
	resp, err := rt.RoundTrip(req)
	if err != nil {
		return refused(502, 0, failUpstream)
	}
	defer resp.Body.Close()
	status := resp.StatusCode
	if 300 <= status && status <= 399 {
		return refused(502, status, failRedirect)
	}
	raw, err := io.ReadAll(io.LimitReader(resp.Body, maxResponseBody+1))
	switch {
	case err != nil:
		return refused(502, status, failUpstream)
	case len(raw) > maxResponseBody:
		return refused(502, status, failBody)
	}
	var decoded any
	dec := json.NewDecoder(bytes.NewReader(raw))
	dec.UseNumber()
	isJSON := dec.Decode(&decoded) == nil && dec.Decode(new(any)) == io.EOF
	if bytes.Contains(raw, []byte(g.bearer)) || headersCarry(resp.Header, g.bearer) ||
		headersCarry(resp.Trailer, g.bearer) || (isJSON && jsonCarries(decoded, g.bearer)) {
		return refused(502, status, failSecret)
	}
	if status < 200 || status > 299 {
		return refused(status, status, failProvider)
	}
	if !isJSON {
		return refused(502, status, failShape)
	}
	answer, guard, reason := project(c, g, decoded)
	if reason != "" {
		return refused(502, status, reason)
	}
	etags := resp.Header.Values("Etag")
	if len(etags) > 1 || len(etags) == 1 && (!etagHeaderRE.MatchString(etags[0]) || guard(etags[0])) {
		return refused(502, status, failUnsafe)
	}
	r := reply{status: status, upstream: status, body: answer}
	if len(etags) == 1 {
		r.etag = etags[0]
	}
	return r
}

func headersCarry(h http.Header, secret string) bool {
	for k, vs := range h {
		if strings.Contains(k, secret) {
			return true
		}
		for _, v := range vs {
			if strings.Contains(v, secret) {
				return true
			}
		}
	}
	return false
}

func jsonCarries(v any, secret string) bool {
	switch v := v.(type) {
	case string:
		return strings.Contains(v, secret)
	case []any:
		for _, x := range v {
			if jsonCarries(x, secret) {
				return true
			}
		}
	case map[string]any:
		for k, x := range v {
			if strings.Contains(k, secret) || jsonCarries(x, secret) {
				return true
			}
		}
	}
	return false
}

type refusal string

// projector applies the closed projection. guard reports a string that
// holds a Google calendar ID it must not carry: the resolved one on an
// event answer, any ID of the page on a setup answer.
type projector struct {
	guard    func(string) bool
	resolved *regexp.Regexp
	opaque   string
}

// project returns the JSON Swamp gets, and the guard the ETag header must
// pass, or a refusal reason.
func project(c *call, g grant, v any) (out []byte, guard func(string) bool, reason string) {
	defer func() {
		switch r := recover().(type) {
		case nil:
		case refusal:
			out, guard, reason = nil, nil, string(r)
		default:
			panic(r)
		}
	}()
	p := &projector{opaque: c.calendar}
	var answer map[string]any
	switch c.op.name {
	case "calendar.calendarList.list":
		answer = p.calendarList(v)
	case "calendar.events.list":
		p.resolve(g.resource)
		answer = p.fields(v, map[string]func(any) any{"items": p.list(p.event), "nextPageToken": p.cursor})
	default:
		p.resolve(g.resource)
		answer = p.event(v).(map[string]any)
	}
	var buf bytes.Buffer
	enc := json.NewEncoder(&buf)
	enc.SetEscapeHTML(false)
	if err := enc.Encode(answer); err != nil {
		panic(refusal(failShape))
	}
	return bytes.TrimSuffix(buf.Bytes(), []byte("\n")), p.guard, ""
}

func (p *projector) resolve(resource string) {
	p.resolved = regexp.MustCompile("(?i)" + regexp.QuoteMeta(resource))
	p.guard = p.resolved.MatchString
}

// calendarList keeps each entry's raw Google ID and summary, and refuses a
// cursor or ETag that holds any ID of the page.
func (p *projector) calendarList(v any) map[string]any {
	var ids []string
	entry := func(v any) any {
		return p.fields(v, map[string]func(any) any{
			"id": func(v any) any {
				s := str(v)
				if !text(s, 1, 1024) {
					panic(refusal(failUnsafe))
				}
				ids = append(ids, strings.ToLower(s))
				return s
			},
			"summary": func(v any) any { return str(v) },
			"accessRole": func(v any) any {
				if s := str(v); accessRoles[s] {
					return s
				}
				panic(refusal(failShape))
			},
		})
	}
	m := p.fields(v, map[string]func(any) any{"items": p.list(entry)})
	p.guard = func(s string) bool {
		s = strings.ToLower(s)
		return slices.ContainsFunc(ids, func(id string) bool { return strings.Contains(s, id) })
	}
	if t, ok := object(v)["nextPageToken"]; ok {
		m["nextPageToken"] = p.cursor(t)
	}
	return m
}

func (p *projector) event(v any) any {
	when := func(v any) any {
		return p.fields(v, map[string]func(any) any{"date": p.prose, "dateTime": p.prose, "timeZone": p.prose})
	}
	return p.fields(v, map[string]func(any) any{
		"id":          p.checked(eventIDRE.MatchString),
		"etag":        p.checked(strongETagRE.MatchString),
		"status":      p.prose,
		"summary":     p.prose,
		"description": p.prose,
		"location":    p.prose,
		"start":       when,
		"end":         when,
	})
}

// fields keeps only the keys of spec, each through its rule. A key that is
// present goes through its rule even when null, which no rule accepts, so
// null is refused, never read as absent.
func (p *projector) fields(v any, spec map[string]func(any) any) map[string]any {
	m := object(v)
	out := map[string]any{}
	for _, k := range slices.Sorted(maps.Keys(spec)) {
		if x, ok := m[k]; ok {
			out[k] = spec[k](x)
		}
	}
	return out
}

func (p *projector) list(item func(any) any) func(any) any {
	return func(v any) any {
		xs, ok := v.([]any)
		if !ok {
			panic(refusal(failShape))
		}
		out := make([]any, len(xs))
		for i, x := range xs {
			out[i] = item(x)
		}
		return out
	}
}

func (p *projector) checked(ok func(string) bool) func(any) any {
	return func(v any) any {
		s := str(v)
		if !ok(s) || p.guard(s) {
			panic(refusal(failUnsafe))
		}
		return s
	}
}

func (p *projector) cursor(v any) any { return p.checked(pageToken)(v) }

// prose replaces the resolved calendar ID in text a person wrote with the
// opaque ID, in any letter case.
func (p *projector) prose(v any) any {
	return p.resolved.ReplaceAllLiteralString(str(v), p.opaque)
}

func object(v any) map[string]any {
	m, ok := v.(map[string]any)
	if !ok {
		panic(refusal(failShape))
	}
	return m
}

func str(v any) string {
	s, ok := v.(string)
	if !ok {
		panic(refusal(failShape))
	}
	return s
}
