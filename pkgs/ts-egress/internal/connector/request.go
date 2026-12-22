package connector

import (
	"bufio"
	"bytes"
	"encoding/json"
	"errors"
	"io"
	"regexp"
	"strconv"
	"strings"
	"time"
	"unicode"
	"unicode/utf8"

	"golang.org/x/net/http/httpguts"
)

const (
	googleHost     = "www.googleapis.com"
	maxHead        = 32 << 10
	maxRequestBody = 64 << 10
	maxPageToken   = 2048
)

// Refusal reasons on the connector socket, in the contract's check order.
const (
	refusePeer      = "peer"
	refuseOperation = "operation"
	refuseHeader    = "header"
	refuseMethod    = "method"
	refuseHost      = "host"
	refusePath      = "path"
	refuseBinding   = "binding"
	refuseSetup     = "setup"
	refuseQuery     = "query"
	refuseBody      = "body"
	refuseIfMatch   = "if-match"
)

const (
	segCalendar = "{cal}"
	segEvent    = "{event}"
)

type operation struct {
	name    string
	method  string
	path    []string
	query   map[string]func(string) bool
	access  string
	body    bool
	ifMatch bool
}

func (o *operation) setup() bool { return o.access == "setup" }

var operations = map[string]*operation{
	"calendar.calendarList.list": {
		method: "GET",
		path:   []string{"calendar", "v3", "users", "me", "calendarList"},
		query:  map[string]func(string) bool{"maxResults": maxResults(250), "pageToken": pageToken, "showHidden": equals("true")},
		access: "setup",
	},
	"calendar.events.list": {
		method: "GET",
		path:   []string{"calendar", "v3", "calendars", segCalendar, "events"},
		query: map[string]func(string) bool{
			"timeMin":      validRFC3339,
			"timeMax":      validRFC3339,
			"singleEvents": equals("true"),
			"orderBy":      equals("startTime"),
			"maxResults":   maxResults(2500),
			"pageToken":    pageToken,
		},
		access: "read",
	},
	"calendar.events.get": {
		method: "GET",
		path:   []string{"calendar", "v3", "calendars", segCalendar, "events", segEvent},
		query:  map[string]func(string) bool{},
		access: "read",
	},
	"calendar.events.insert": {
		method: "POST",
		path:   []string{"calendar", "v3", "calendars", segCalendar, "events"},
		query:  map[string]func(string) bool{"sendUpdates": equals("none")},
		access: "edit",
		body:   true,
	},
	"calendar.events.patch": {
		method:  "PATCH",
		path:    []string{"calendar", "v3", "calendars", segCalendar, "events", segEvent},
		query:   map[string]func(string) bool{"sendUpdates": equals("none")},
		access:  "edit",
		body:    true,
		ifMatch: true,
	},
}

func init() {
	for name, op := range operations {
		op.name = name
	}
}

var allowedHeaders = map[string]bool{
	"connector-operation": true, "connector-definition-id": true, "connector-definition-name": true,
	"connector-member": true, "connector-account": true, "connector-setup": true,
	"content-type": true, "if-match": true, "accept": true,
	"host": true, "content-length": true, "connection": true, "user-agent": true, "accept-encoding": true,
}

var (
	memberRE         = regexp.MustCompile(`^[a-z][a-z0-9-]{0,31}$`)
	accountRE        = regexp.MustCompile(`^acct_[a-z2-7]{20,32}$`)
	calendarRE       = regexp.MustCompile(`^cal_[a-z2-7]{20,32}$`)
	setupRE          = regexp.MustCompile(`^stp_[a-z2-7]{20,32}$`)
	uuidRE           = regexp.MustCompile(`^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$`)
	definitionNameRE = regexp.MustCompile(`^[a-z][a-z0-9-]{0,63}$`)
	eventIDRE        = regexp.MustCompile(`^[A-Za-z0-9_]{1,1000}$`)
	strongETagRE     = regexp.MustCompile(`^"[\x21\x23-\x7e]{1,254}"$`)
	etagHeaderRE     = regexp.MustCompile(`^(W/)?"[\x21\x23-\x7e]{1,254}"$`)
	rfc3339          = regexp.MustCompile(`^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(\.\d{1,9})?(Z|[+-]([01]\d|2[0-3]):[0-5]\d)$`)
	maxResultsRE     = regexp.MustCompile(`^[1-9][0-9]{0,3}$`)
)

func equals(want string) func(string) bool {
	return func(s string) bool { return s == want }
}

func validRFC3339(s string) bool {
	if !rfc3339.MatchString(s) {
		return false
	}
	_, err := time.Parse(time.RFC3339Nano, s)
	return err == nil
}

func maxResults(limit int) func(string) bool {
	return func(s string) bool {
		n, err := strconv.Atoi(s)
		return maxResultsRE.MatchString(s) && err == nil && n <= limit
	}
}

// pageToken is the D3 rule for a cursor in either direction.
func pageToken(s string) bool {
	return s != "" && len(s) <= maxPageToken && utf8.ValidString(s) &&
		!strings.ContainsFunc(s, func(r rune) bool { return unicode.Is(unicode.Cc, r) })
}

// text reports whether s has lo to hi characters and no control or format
// character.
func text(s string, lo, hi int) bool {
	n := utf8.RuneCountInString(s)
	return lo <= n && n <= hi && utf8.ValidString(s) &&
		!strings.ContainsFunc(s, func(r rune) bool { return unicode.In(r, unicode.Cc, unicode.Cf) })
}

type definition struct {
	ID   string `json:"id"`
	Name string `json:"name"`
}

// call is a request that passed every check on the connector socket.
type call struct {
	op         *operation
	definition definition
	member     string
	account    string
	calendar   string
	event      string
	setup      string
	query      [][2]string
	ifMatch    string
	body       []byte
}

type head struct {
	method, target string
	fields         [][2]string
}

func (h *head) get(name string) (string, bool) {
	for _, f := range h.fields {
		if f[0] == name {
			return f[1], true
		}
	}
	return "", false
}

var errMalformed = errors.New("malformed request head")

// readHead reads an HTTP/1.1 request line and header section. Names are
// lower-cased. The target is everything between the first and the last
// space, so a raw space in it is left for the path and query checks.
func readHead(br *bufio.Reader) (*head, error) {
	budget := maxHead
	line, err := readLine(br, &budget)
	if err != nil {
		return nil, err
	}
	first, last := strings.IndexByte(line, ' '), strings.LastIndexByte(line, ' ')
	if first <= 0 || last == first || line[last+1:] != "HTTP/1.1" {
		return nil, errMalformed
	}
	h := &head{method: line[:first], target: line[first+1 : last]}
	for {
		line, err := readLine(br, &budget)
		if err != nil {
			return nil, err
		}
		if line == "" {
			return h, nil
		}
		name, value, ok := strings.Cut(line, ":")
		if !ok || !httpguts.ValidHeaderFieldName(name) {
			return nil, errMalformed
		}
		value = strings.Trim(value, " \t")
		if !httpguts.ValidHeaderFieldValue(value) {
			return nil, errMalformed
		}
		h.fields = append(h.fields, [2]string{strings.ToLower(name), value})
	}
}

func readLine(br *bufio.Reader, budget *int) (string, error) {
	b, err := br.ReadSlice('\n')
	*budget -= len(b)
	switch {
	case errors.Is(err, bufio.ErrBufferFull) || *budget < 0:
		return "", errMalformed
	case err != nil:
		return "", err
	}
	line, ok := bytes.CutSuffix(b, []byte("\r\n"))
	if !ok {
		return "", errMalformed
	}
	return string(line), nil
}

// check runs the contract's checks in order and reads a body operation's
// body from br. It returns the call, or the refusal reason.
func (h *head) check(br io.Reader) (*call, string) {
	name, _ := h.get("connector-operation")
	op := operations[name]
	if op == nil {
		return nil, refuseOperation
	}
	seen := map[string]bool{}
	for _, f := range h.fields {
		if !allowedHeaders[f[0]] || seen[f[0]] {
			return nil, refuseHeader
		}
		seen[f[0]] = true
	}
	if h.method != op.method {
		return nil, refuseMethod
	}
	if host, _ := h.get("host"); host != googleHost {
		return nil, refuseHost
	}
	rawPath, rawQuery, _ := strings.Cut(h.target, "?")
	c := &call{op: op}
	if !c.bindPath(rawPath) {
		return nil, refusePath
	}
	c.definition.ID, _ = h.get("connector-definition-id")
	c.definition.Name, _ = h.get("connector-definition-name")
	c.member, _ = h.get("connector-member")
	c.account, _ = h.get("connector-account")
	if !uuidRE.MatchString(c.definition.ID) || !definitionNameRE.MatchString(c.definition.Name) ||
		!memberRE.MatchString(c.member) || !accountRE.MatchString(c.account) {
		return nil, refuseBinding
	}
	setup, hasSetup := h.get("connector-setup")
	if op.setup() != hasSetup || (hasSetup && !setupRE.MatchString(setup)) {
		return nil, refuseSetup
	}
	c.setup = setup
	var ok bool
	if c.query, ok = parseQuery(op, rawQuery); !ok {
		return nil, refuseQuery
	}
	if c.body, ok = h.readBody(op, br); !ok {
		return nil, refuseBody
	}
	ifMatch, hasIfMatch := h.get("if-match")
	if op.ifMatch != hasIfMatch || (hasIfMatch && !strongETagRE.MatchString(ifMatch)) {
		return nil, refuseIfMatch
	}
	c.ifMatch = ifMatch
	return c, ""
}

func (c *call) bindPath(p string) bool {
	if !strings.HasPrefix(p, "/") || strings.ContainsAny(p, `%\`) {
		return false
	}
	segs := strings.Split(p[1:], "/")
	if len(segs) != len(c.op.path) {
		return false
	}
	for i, want := range c.op.path {
		got := segs[i]
		switch want {
		case segCalendar:
			if !calendarRE.MatchString(got) {
				return false
			}
			c.calendar = got
		case segEvent:
			if !eventIDRE.MatchString(got) {
				return false
			}
			c.event = got
		default:
			if want != got {
				return false
			}
		}
	}
	return true
}

// parseQuery decodes the query as form data (D3, D4). Each key must be one
// of the operation's, at most once, with a value its rule allows.
func parseQuery(op *operation, raw string) ([][2]string, bool) {
	if strings.Contains(raw, ";") {
		return nil, false
	}
	var out [][2]string
	seen := map[string]bool{}
	for pair := range strings.SplitSeq(raw, "&") {
		if pair == "" {
			continue
		}
		rk, rv, hasValue := strings.Cut(pair, "=")
		k, kok := formDecode(rk)
		v, vok := formDecode(rv)
		rule := op.query[k]
		if !hasValue || !kok || !vok || rule == nil || seen[k] || !rule(v) {
			return nil, false
		}
		seen[k] = true
		out = append(out, [2]string{k, v})
	}
	return out, true
}

func formDecode(s string) (string, bool) {
	b := make([]byte, 0, len(s))
	for i := 0; i < len(s); i++ {
		switch c := s[i]; {
		case c == '+':
			b = append(b, ' ')
		case c == '%':
			if i+2 >= len(s) || !isHex(s[i+1]) || !isHex(s[i+2]) {
				return "", false
			}
			n, _ := strconv.ParseUint(s[i+1:i+3], 16, 8)
			b = append(b, byte(n))
			i += 2
		case c >= 0x21 && c <= 0x7e:
			b = append(b, c)
		default:
			return "", false
		}
	}
	return string(b), utf8.Valid(b)
}

func isHex(c byte) bool {
	return '0' <= c && c <= '9' || 'a' <= c && c <= 'f' || 'A' <= c && c <= 'F'
}

// readBody returns a body operation's JSON body, or checks that any other
// operation carries none. Content-Length is the only framing.
func (h *head) readBody(op *operation, br io.Reader) ([]byte, bool) {
	contentType, hasType := h.get("content-type")
	length, hasLength := h.get("content-length")
	if !op.body {
		return nil, !hasType && (!hasLength || length == "0")
	}
	n, err := strconv.Atoi(length)
	if contentType != "application/json" || !hasLength || err != nil ||
		strconv.Itoa(n) != length || n < 1 || n > maxRequestBody {
		return nil, false
	}
	body := make([]byte, n)
	if _, err := io.ReadFull(br, body); err != nil || !json.Valid(body) {
		return nil, false
	}
	return body, true
}
