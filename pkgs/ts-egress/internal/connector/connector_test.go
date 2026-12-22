package connector

import (
	"encoding/json"
	"fmt"
	"net"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

const (
	testBearer   = "ya29.FIXTURE-sub1-SENTINEL"
	testCalendar = "cal_familyaaaaaaaaaaaaaaaaaaaa"
)

func binding(op string) [][2]string {
	return [][2]string{
		{"Host", "www.googleapis.com"},
		{"Connector-Operation", op},
		{"Connector-Definition-Id", "11111111-2222-4333-8444-555555555555"},
		{"Connector-Definition-Name", "google-calendar-casey"},
		{"Connector-Member", "casey"},
		{"Connector-Account", "acct_caseypersonalaaaaaaaaaaaaa"},
	}
}

func allow(resource any) func([]byte) []byte {
	return func([]byte) []byte {
		b, _ := json.Marshal(map[string]any{"decision": "allow", "bearer": testBearer, "resource": resource})
		return append(b, '\n')
	}
}

func googleOK() *upstreamSpec {
	return &upstreamSpec{Status: 200, Headers: map[string]string{"Content-Type": "application/json"}}
}

// The resolved Google ID is one escaped path segment and the query is
// encoded anew, so the bytes Google receives are exactly these.
func TestOutboundTargetIsEncodedAnew(t *testing.T) {
	r := harness{
		peer: swampUser,
		head: requestHead("GET",
			"/calendar/v3/calendars/"+testCalendar+"/events?timeMin=2026-12-22T00:00:00%2B01:00&timeMax=2026-12-29T00:00:00Z&singleEvents=true&orderBy=startTime",
			binding("calendar.events.list"), nil),
		answer:   allow("addressbook#contacts/x?y@group.v.calendar.example.test"),
		upstream: googleOK(),
		upBody:   []byte(`{"items":[]}`),
	}.run(t)
	want := "/calendar/v3/calendars/addressbook%23contacts%2Fx%3Fy@group.v.calendar.example.test/events" +
		"?orderBy=startTime&singleEvents=true&timeMax=2026-12-29T00%3A00%3A00Z&timeMin=2026-12-22T00%3A00%3A00%2B01%3A00"
	if r.rawURI != want {
		t.Errorf("Google got %s\n           want %s", r.rawURI, want)
	}
	if r.status != 200 {
		t.Errorf("status %d: %s", r.status, r.body)
	}
}

// A cursor of punctuation and non-ASCII text reaches Google as the decoded
// value, and Google's next cursor comes back to Swamp unchanged.
func TestCursorRoundTrip(t *testing.T) {
	cursor := `a+b/c=d&e;f?g#h%i é✓ "q" \ ~`
	next := `n+e/x=t&é✓"\~`
	nextJSON, _ := json.Marshal(map[string]any{"items": []any{}, "nextPageToken": next})
	r := harness{
		peer: swampUser,
		head: requestHead("GET",
			"/calendar/v3/calendars/"+testCalendar+"/events?pageToken="+formEncode(cursor),
			binding("calendar.events.list"), nil),
		answer:   allow("c_casey-family@group.calendar.example.test"),
		upstream: googleOK(),
		upBody:   nextJSON,
	}.run(t)
	if got := r.outbound["query"].(map[string]any)["pageToken"]; got != cursor {
		t.Errorf("Google got pageToken %q, want %q", got, cursor)
	}
	var answer struct {
		NextPageToken string `json:"nextPageToken"`
	}
	if err := json.Unmarshal(r.body, &answer); err != nil || answer.NextPageToken != next {
		t.Errorf("Swamp got %s, want nextPageToken %q", r.body, next)
	}
}

func formEncode(s string) string {
	var b strings.Builder
	for _, c := range []byte(s) {
		switch {
		case c == ' ':
			b.WriteByte('+')
		case 'a' <= c && c <= 'z', 'A' <= c && c <= 'Z', '0' <= c && c <= '9':
			b.WriteByte(c)
		default:
			fmt.Fprintf(&b, "%%%02X", c)
		}
	}
	return b.String()
}

// A setup cursor or ETag that holds a listed ID in another letter case is
// refused, whichever side Google capitalised.
func TestSetupGuardFoldsCase(t *testing.T) {
	headers := append(binding("calendar.calendarList.list"), [2]string{"Connector-Setup", "stp_caseypersonalopenaaaaaaaa"})
	page := func(token, etag string) result {
		up := googleOK()
		up.Headers["ETag"] = etag
		b, _ := json.Marshal(map[string]any{
			"items":         []any{map[string]any{"id": "C_Mixed-Case@Group.Calendar.Example.Test", "summary": "Club", "accessRole": "owner"}},
			"nextPageToken": token,
		})
		return harness{
			peer:     swampUser,
			head:     requestHead("GET", "/calendar/v3/users/me/calendarList", headers, nil),
			answer:   allow(nil),
			upstream: up,
			upBody:   b,
		}.run(t)
	}
	for _, tc := range []struct{ token, etag string }{
		{"p2-c_mixed-case@group.calendar.example.test", `"1"`},
		{"p2", `"c_mixed-case@group.calendar.example.test"`},
	} {
		if r := page(tc.token, tc.etag); r.status != 502 || string(r.body) != `{"error":"upstream-unsafe"}` {
			t.Errorf("token %q etag %s: got %d %s", tc.token, tc.etag, r.status, r.body)
		}
	}
	if r := page("p2", `"1"`); r.status != 200 {
		t.Errorf("clean page: got %d %s", r.status, r.body)
	}
}

// D4: a semicolon refuses the query even inside an opaque cursor.
func TestSemicolonInCursor(t *testing.T) {
	r := harness{
		peer: swampUser,
		head: requestHead("GET", "/calendar/v3/calendars/"+testCalendar+"/events?pageToken=abc;def",
			binding("calendar.events.list"), nil),
	}.run(t)
	if r.status != 403 || string(r.body) != `{"error":"query"}` || r.authorize != nil {
		t.Errorf("got %d %s, broker asked: %v", r.status, r.body, r.authorize != nil)
	}
}

// PeerUID reads the kernel's peer credentials of a real Unix socket.
func TestPeerUID(t *testing.T) {
	sock := filepath.Join(t.TempDir(), "peer.sock")
	ln, err := net.Listen("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	defer ln.Close()
	client, err := net.Dial("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	defer client.Close()
	server, err := ln.Accept()
	if err != nil {
		t.Fatal(err)
	}
	defer server.Close()
	uid := uint32(os.Getuid())
	if !PeerUID(uid)(server) {
		t.Error("own uid refused")
	}
	if PeerUID(uid + 1)(server) {
		t.Error("another uid admitted")
	}
	tcp, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	defer tcp.Close()
	go net.Dial("tcp", tcp.Addr().String())
	tc, err := tcp.Accept()
	if err != nil {
		t.Fatal(err)
	}
	defer tc.Close()
	if PeerUID(uid)(tc) {
		t.Error("a TCP peer admitted")
	}
}

// A Connector with no Peer check refuses everyone.
func TestUntrustedByDefault(t *testing.T) {
	reply, cl := (&Connector{}).handle(t.Context(), nil)
	if reply.reason != refusePeer || cl != nil {
		t.Errorf("zero Connector answered %+v", reply)
	}
}
