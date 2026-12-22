package connector

import (
	"bufio"
	"context"
	"crypto/tls"
	"encoding/json"
	"fmt"
	"io"
	"net"
	"net/http"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"sync"
	"sync/atomic"
	"testing"
	"time"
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

func TestNoUpstreamReuseOrRetry(t *testing.T) {
	type callSpec struct {
		name     string
		method   string
		target   string
		headers  [][2]string
		body     []byte
		respBody string
	}
	listCall := callSpec{
		name:     "GET",
		method:   "GET",
		target:   "/calendar/v3/calendars/" + testCalendar + "/events?timeMin=2026-12-22T00:00:00Z&timeMax=2026-12-29T00:00:00Z",
		headers:  binding("calendar.events.list"),
		respBody: `{"items":[]}`,
	}
	cases := []callSpec{
		listCall,
		{
			name:   "POST",
			method: "POST",
			target: "/calendar/v3/calendars/" + testCalendar + "/events?sendUpdates=none",
			headers: append(binding("calendar.events.insert"),
				[2]string{"Content-Type", "application/json"}),
			body:     []byte(`{"summary":"Lunch"}`),
			respBody: `{"id":"evt0001abc","etag":"\"1\"","summary":"Lunch"}`,
		},
		{
			name:   "PATCH",
			method: "PATCH",
			target: "/calendar/v3/calendars/" + testCalendar + "/events/evt0001abc?sendUpdates=none",
			headers: append(binding("calendar.events.patch"),
				[2]string{"Content-Type", "application/json"},
				[2]string{"If-Match", `"1"`}),
			body:     []byte(`{"summary":"Dinner"}`),
			respBody: `{"id":"evt0001abc","etag":"\"2\"","summary":"Dinner"}`,
		},
	}

	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			var (
				brokerAuths     atomic.Int64
				dialAttempts    atomic.Int64
				serverAccepts   atomic.Int64
				upstreamReqs    atomic.Int64
				maxReqsPerConn  atomic.Int64
				closeBeforeResp atomic.Bool
				respBody        atomic.Value
			)
			respBody.Store(listCall.respBody)

			brokerSock := filepath.Join(t.TempDir(), "authorize.sock")
			brokerLn, err := net.Listen("unix", brokerSock)
			if err != nil {
				t.Fatal(err)
			}
			t.Cleanup(func() { brokerLn.Close() })
			go func() {
				for {
					conn, err := brokerLn.Accept()
					if err != nil {
						return
					}
					go func() {
						defer conn.Close()
						if _, err := bufio.NewReader(conn).ReadBytes('\n'); err != nil {
							return
						}
						brokerAuths.Add(1)
						conn.Write(allow("c_casey-family@group.calendar.example.test")(nil))
					}()
				}
			}()

			tlsLn, err := tls.Listen("tcp", "127.0.0.1:0", &tls.Config{
				Certificates: []tls.Certificate{googleCert().leaf},
			})
			if err != nil {
				t.Fatal(err)
			}
			var (
				serverWG  sync.WaitGroup
				connsMu   sync.Mutex
				openConns = map[net.Conn]struct{}{}
			)
			t.Cleanup(func() {
				tlsLn.Close()
				connsMu.Lock()
				for conn := range openConns {
					conn.Close()
				}
				connsMu.Unlock()
				serverWG.Wait()
			})
			serverWG.Add(1)
			go func() {
				defer serverWG.Done()
				for {
					conn, err := tlsLn.Accept()
					if err != nil {
						return
					}
					serverAccepts.Add(1)
					connsMu.Lock()
					openConns[conn] = struct{}{}
					connsMu.Unlock()
					serverWG.Add(1)
					go func(c net.Conn) {
						defer serverWG.Done()
						defer func() {
							connsMu.Lock()
							delete(openConns, c)
							connsMu.Unlock()
							c.Close()
						}()
						br := bufio.NewReader(c)
						var onThisConn int64
						for {
							req, err := http.ReadRequest(br)
							if err != nil {
								return
							}
							_, _ = io.Copy(io.Discard, req.Body)
							req.Body.Close()
							upstreamReqs.Add(1)
							onThisConn++
							for {
								cur := maxReqsPerConn.Load()
								if onThisConn <= cur || maxReqsPerConn.CompareAndSwap(cur, onThisConn) {
									break
								}
							}
							if closeBeforeResp.Load() {
								return
							}
							body := respBody.Load().(string)
							fmt.Fprintf(c, "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\n\r\n%s", len(body), body)
							if req.Close {
								return
							}
						}
					}(conn)
				}
			}()

			connectorSock := filepath.Join(t.TempDir(), "connector.sock")
			connectorLn, err := net.Listen("unix", connectorSock)
			if err != nil {
				t.Fatal(err)
			}
			c := &Connector{
				Peer:             func(net.Conn) bool { return true },
				AuthorizeSocket:  brokerSock,
				AuthorizeTimeout: 300 * time.Millisecond,
				RootCAs:          googleCert().pool,
				Dial: func(ctx context.Context, network, address string) (net.Conn, error) {
					dialAttempts.Add(1)
					return (&net.Dialer{}).DialContext(ctx, network, tlsLn.Addr().String())
				},
			}
			ctx, cancel := context.WithCancel(context.Background())
			serveDone := make(chan struct{})
			go func() {
				defer close(serveDone)
				_ = c.Serve(ctx, connectorLn)
			}()
			t.Cleanup(func() {
				cancel()
				connectorLn.Close()
				<-serveDone
			})

			send := func(spec callSpec) (int, []byte) {
				t.Helper()
				conn, err := net.Dial("unix", connectorSock)
				if err != nil {
					t.Fatal(err)
				}
				defer conn.Close()
				raw := append(requestHead(spec.method, spec.target, spec.headers, spec.body), spec.body...)
				if _, err := conn.Write(raw); err != nil {
					t.Fatal(err)
				}
				resp, err := http.ReadResponse(bufio.NewReader(conn), nil)
				if err != nil {
					t.Fatal(err)
				}
				body, _ := io.ReadAll(resp.Body)
				resp.Body.Close()
				return resp.StatusCode, body
			}

			checkCounts := func(step string, want int64) {
				t.Helper()
				if got := brokerAuths.Load(); got != want {
					t.Errorf("%s: broker authorizations = %d, want %d", step, got, want)
				}
				if got := upstreamReqs.Load(); got != want {
					t.Errorf("%s: upstream requests = %d, want %d", step, got, want)
				}
				if got := dialAttempts.Load(); got != want {
					t.Errorf("%s: dial attempts = %d, want %d", step, got, want)
				}
				if got := serverAccepts.Load(); got != want {
					t.Errorf("%s: server accepts = %d, want %d", step, got, want)
				}
				if got := maxReqsPerConn.Load(); got != 1 {
					t.Errorf("%s: max requests on one upstream connection = %d, want 1", step, got)
				}
			}

			closeBeforeResp.Store(false)
			respBody.Store(listCall.respBody)
			if status, body := send(listCall); status != 200 {
				t.Fatalf("call 1: got %d %s, want 200", status, body)
			}
			checkCounts("after call 1", 1)

			closeBeforeResp.Store(true)
			if status, body := send(tc); status != 502 || string(body) != `{"error":"upstream"}` {
				t.Fatalf("call 2: got %d %s, want 502 upstream", status, body)
			}
			checkCounts("after call 2", 2)

			closeBeforeResp.Store(false)
			respBody.Store(tc.respBody)
			if status, body := send(tc); status != 200 {
				t.Fatalf("call 3: got %d %s, want 200", status, body)
			}
			checkCounts("after call 3", 3)
		})
	}
}

func TestRejectLiteralPlaceholders(t *testing.T) {
	cases := []struct {
		name    string
		method  string
		target  string
		headers [][2]string
		body    []byte
	}{
		{
			name:    "list literal cal",
			method:  "GET",
			target:  "/calendar/v3/calendars/{cal}/events",
			headers: binding("calendar.events.list"),
		},
		{
			name:   "insert literal cal",
			method: "POST",
			target: "/calendar/v3/calendars/{cal}/events?sendUpdates=none",
			headers: append(binding("calendar.events.insert"),
				[2]string{"Content-Type", "application/json"}),
			body: []byte(`{"summary":"Lunch"}`),
		},
		{
			name:    "get literal cal",
			method:  "GET",
			target:  "/calendar/v3/calendars/{cal}/events/evt0001abc",
			headers: binding("calendar.events.get"),
		},
		{
			name:    "get literal event",
			method:  "GET",
			target:  "/calendar/v3/calendars/" + testCalendar + "/events/{event}",
			headers: binding("calendar.events.get"),
		},
		{
			name:    "get literal cal and event",
			method:  "GET",
			target:  "/calendar/v3/calendars/{cal}/events/{event}",
			headers: binding("calendar.events.get"),
		},
		{
			name:   "patch literal cal",
			method: "PATCH",
			target: "/calendar/v3/calendars/{cal}/events/evt0001abc?sendUpdates=none",
			headers: append(binding("calendar.events.patch"),
				[2]string{"Content-Type", "application/json"},
				[2]string{"If-Match", `"1"`}),
			body: []byte(`{"summary":"Dinner"}`),
		},
		{
			name:   "patch literal event",
			method: "PATCH",
			target: "/calendar/v3/calendars/" + testCalendar + "/events/{event}?sendUpdates=none",
			headers: append(binding("calendar.events.patch"),
				[2]string{"Content-Type", "application/json"},
				[2]string{"If-Match", `"1"`}),
			body: []byte(`{"summary":"Dinner"}`),
		},
	}
	wantAudit := map[string]any{"status": float64(403), "reason": "path"}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			r := harness{
				peer:     swampUser,
				head:     requestHead(tc.method, tc.target, tc.headers, tc.body),
				body:     tc.body,
				answer:   allow("c_casey-family@group.calendar.example.test"),
				upstream: googleOK(),
				upBody:   []byte(`{"items":[]}`),
			}.run(t)
			if r.status != 403 || string(r.body) != `{"error":"path"}` {
				t.Errorf("got %d %s, want 403 path", r.status, r.body)
			}
			if r.authorize != nil {
				t.Errorf("broker was called with %s", r.authorize)
			}
			if r.outbound != nil {
				t.Errorf("upstream was called with %v", r.outbound)
			}
			if !reflect.DeepEqual(r.audit, wantAudit) {
				t.Errorf("audit = %v, want %v", r.audit, wantAudit)
			}
		})
	}
}

func TestRFC3339Validation(t *testing.T) {
	invalid := []string{
		"2026-02-30T00:00:00Z",
		"2026-02-29T00:00:00Z",
		"1900-02-29T00:00:00Z",
		"2026-04-31T00:00:00Z",
		"2026-13-01T00:00:00Z",
		"2026-00-01T00:00:00Z",
		"2026-01-00T00:00:00Z",
		"2026-12-22T24:00:00Z",
		"2026-12-22T25:00:00Z",
		"2026-12-22T00:60:00Z",
		"2026-12-22T00:00:60Z",
		"2026-12-22T00:00:00%2B24:00",
		"2026-12-22T00:00:00%2B25:00",
		"2026-12-22T00:00:00-24:00",
		"2026-12-22T00:00:00%2B01:60",
		"2026-12-22T00:00:00-01:60",
		"2026-12-22t00:00:00Z",
		"2026-12-22T00:00:00z",
		"2026-12-22T00:00:00.Z",
		"2026-12-22T00:00:00.1234567890Z",
	}
	wantAudit := map[string]any{"status": float64(403), "reason": "query"}
	for _, param := range []string{"timeMin", "timeMax"} {
		for _, val := range invalid {
			t.Run("reject_"+param+"_"+val, func(t *testing.T) {
				r := harness{
					peer: swampUser,
					head: requestHead("GET",
						"/calendar/v3/calendars/"+testCalendar+"/events?"+param+"="+val,
						binding("calendar.events.list"), nil),
					answer:   allow("c_casey-family@group.calendar.example.test"),
					upstream: googleOK(),
					upBody:   []byte(`{"items":[]}`),
				}.run(t)
				if r.status != 403 || string(r.body) != `{"error":"query"}` {
					t.Errorf("got %d %s, want 403 query", r.status, r.body)
				}
				if r.authorize != nil {
					t.Errorf("broker was called with %s", r.authorize)
				}
				if r.outbound != nil {
					t.Errorf("upstream was called with %v", r.outbound)
				}
				if !reflect.DeepEqual(r.audit, wantAudit) {
					t.Errorf("audit = %v, want %v", r.audit, wantAudit)
				}
			})
		}
	}

	valid := []string{
		"2024-02-29T00:00:00Z",
		"2000-02-29T23:59:59.999999999Z",
		"2026-12-22T00:00:00%2B01:00",
		"2026-12-22T00:00:00-00:00",
		"2026-12-22T00:00:00%2B23:59",
	}
	for _, val := range valid {
		t.Run("accept_"+val, func(t *testing.T) {
			r := harness{
				peer: swampUser,
				head: requestHead("GET",
					"/calendar/v3/calendars/"+testCalendar+"/events?timeMin="+val+"&timeMax="+val,
					binding("calendar.events.list"), nil),
				answer:   allow("c_casey-family@group.calendar.example.test"),
				upstream: googleOK(),
				upBody:   []byte(`{"items":[]}`),
			}.run(t)
			if r.status != 200 {
				t.Errorf("got %d %s, want 200", r.status, r.body)
			}
		})
	}
}

func TestListenPermissionsAndLifecycle(t *testing.T) {
	t.Run("binds 0660 and unlinks on close", func(t *testing.T) {
		sock := filepath.Join(t.TempDir(), "connector.sock")
		ln, err := Listen(sock)
		if err != nil {
			t.Fatal(err)
		}
		info, err := os.Lstat(sock)
		if err != nil {
			t.Fatal(err)
		}
		if info.Mode().Type() != os.ModeSocket {
			t.Fatalf("mode type = %v, want socket", info.Mode().Type())
		}
		if got := info.Mode().Perm(); got != 0o660 {
			t.Fatalf("perm = %04o, want 0660", got)
		}
		if err := ln.Close(); err != nil {
			t.Fatal(err)
		}
		if _, err := os.Lstat(sock); !os.IsNotExist(err) {
			t.Fatalf("socket still exists after close: %v", err)
		}
	})

	t.Run("replaces stale dead socket", func(t *testing.T) {
		sock := filepath.Join(t.TempDir(), "stale.sock")
		old, err := net.Listen("unix", sock)
		if err != nil {
			t.Fatal(err)
		}
		old.(*net.UnixListener).SetUnlinkOnClose(false)
		if err := old.Close(); err != nil {
			t.Fatal(err)
		}
		if _, err := os.Lstat(sock); err != nil {
			t.Fatalf("stale socket missing before test: %v", err)
		}
		ln, err := Listen(sock)
		if err != nil {
			t.Fatalf("Listen on stale socket failed: %v", err)
		}
		defer ln.Close()
		info, err := os.Lstat(sock)
		if err != nil {
			t.Fatal(err)
		}
		if got := info.Mode().Perm(); got != 0o660 {
			t.Fatalf("perm = %04o, want 0660", got)
		}
	})

	t.Run("refuses active socket without disturbing it", func(t *testing.T) {
		sock := filepath.Join(t.TempDir(), "active.sock")
		first, err := Listen(sock)
		if err != nil {
			t.Fatal(err)
		}
		defer first.Close()
		accepted := make(chan struct{}, 2)
		go func() {
			for {
				c, err := first.Accept()
				if err != nil {
					return
				}
				c.Close()
				accepted <- struct{}{}
			}
		}()

		if second, err := Listen(sock); err == nil {
			second.Close()
			t.Fatal("Listen replaced an active socket")
		}
		c, err := net.DialTimeout("unix", sock, time.Second)
		if err != nil {
			t.Fatalf("original active socket broke after refused Listen: %v", err)
		}
		c.Close()
		select {
		case <-accepted:
		case <-time.After(time.Second):
			t.Fatal("original listener stopped accepting")
		}
	})

	t.Run("refuses non-socket paths", func(t *testing.T) {
		dir := t.TempDir()
		regular := filepath.Join(dir, "regular")
		if err := os.WriteFile(regular, []byte("keep"), 0o600); err != nil {
			t.Fatal(err)
		}
		subdir := filepath.Join(dir, "subdir")
		if err := os.Mkdir(subdir, 0o700); err != nil {
			t.Fatal(err)
		}
		link := filepath.Join(dir, "link")
		if err := os.Symlink(regular, link); err != nil {
			t.Fatal(err)
		}
		for name, p := range map[string]string{
			"regular file":   regular,
			"directory":      subdir,
			"symlink":        link,
			"relative path":  "connector.sock",
			"trailing slash": dir + "/",
		} {
			t.Run(name, func(t *testing.T) {
				if ln, err := Listen(p); err == nil {
					ln.Close()
					t.Fatalf("Listen(%q) succeeded, want error", p)
				}
			})
		}
		b, err := os.ReadFile(regular)
		if err != nil || string(b) != "keep" {
			t.Fatalf("regular file was modified: %q %v", b, err)
		}
	})
}

func TestNilDialerFailsClosed(t *testing.T) {
	brokerSock := filepath.Join(t.TempDir(), "authorize.sock")
	brokerLn, err := net.Listen("unix", brokerSock)
	if err != nil {
		t.Fatal(err)
	}
	defer brokerLn.Close()
	go func() {
		for {
			conn, err := brokerLn.Accept()
			if err != nil {
				return
			}
			go func() {
				defer conn.Close()
				if _, err := bufio.NewReader(conn).ReadBytes('\n'); err != nil {
					return
				}
				conn.Write(allow("c_casey-family@group.calendar.example.test")(nil))
			}()
		}
	}()

	sock := filepath.Join(t.TempDir(), "connector.sock")
	ln, err := Listen(sock)
	if err != nil {
		t.Fatal(err)
	}
	defer ln.Close()

	c := &Connector{
		Peer:             func(net.Conn) bool { return true },
		AuthorizeSocket:  brokerSock,
		AuthorizeTimeout: 300 * time.Millisecond,
	}
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan struct{})
	go func() {
		defer close(done)
		_ = c.Serve(ctx, ln)
	}()
	defer func() {
		cancel()
		<-done
	}()

	conn, err := net.Dial("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	defer conn.Close()
	req := requestHead("GET", "/calendar/v3/calendars/"+testCalendar+"/events", binding("calendar.events.list"), nil)
	if _, err := conn.Write(req); err != nil {
		t.Fatal(err)
	}
	resp, err := http.ReadResponse(bufio.NewReader(conn), nil)
	if err != nil {
		t.Fatal(err)
	}
	body, _ := io.ReadAll(resp.Body)
	resp.Body.Close()
	if resp.StatusCode != 502 || string(body) != `{"error":"upstream"}` {
		t.Fatalf("got %d %s, want 502 upstream when Dial is nil", resp.StatusCode, body)
	}
}

func TestServeMaxConnectionsAndShutdown(t *testing.T) {
	var brokerCalls atomic.Int64
	brokerHold := make(chan struct{})
	brokerEntered := make(chan struct{}, 2)

	brokerSock := filepath.Join(t.TempDir(), "authorize.sock")
	brokerLn, err := net.Listen("unix", brokerSock)
	if err != nil {
		t.Fatal(err)
	}
	defer brokerLn.Close()
	go func() {
		for {
			conn, err := brokerLn.Accept()
			if err != nil {
				return
			}
			go func() {
				defer conn.Close()
				if _, err := bufio.NewReader(conn).ReadBytes('\n'); err != nil {
					return
				}
				brokerCalls.Add(1)
				select {
				case brokerEntered <- struct{}{}:
				default:
				}
				<-brokerHold
				conn.Write([]byte(`{"decision":"deny","reason":"not_found"}` + "\n"))
			}()
		}
	}()

	sock := filepath.Join(t.TempDir(), "connector.sock")
	ln, err := Listen(sock)
	if err != nil {
		t.Fatal(err)
	}

	c := &Connector{
		Peer:             func(net.Conn) bool { return true },
		AuthorizeSocket:  brokerSock,
		AuthorizeTimeout: 5 * time.Second,
		MaxConnections:   2,
	}
	ctx, cancel := context.WithCancel(context.Background())
	serveErr := make(chan error, 1)
	go func() {
		serveErr <- c.Serve(ctx, ln)
	}()

	reqBytes := requestHead("GET", "/calendar/v3/calendars/"+testCalendar+"/events", binding("calendar.events.list"), nil)
	openHeld := func() net.Conn {
		conn, err := net.Dial("unix", sock)
		if err != nil {
			t.Fatal(err)
		}
		if _, err := conn.Write(reqBytes); err != nil {
			t.Fatal(err)
		}
		return conn
	}

	c1 := openHeld()
	defer c1.Close()
	c2 := openHeld()
	defer c2.Close()
	for range 2 {
		select {
		case <-brokerEntered:
		case <-time.After(2 * time.Second):
			t.Fatal("held connections did not reach broker")
		}
	}

	// Third connection exceeds MaxConnections and must close immediately.
	c3, err := net.Dial("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	defer c3.Close()
	_ = c3.SetReadDeadline(time.Now().Add(time.Second))
	buf := make([]byte, 1)
	if n, err := c3.Read(buf); err == nil || n != 0 {
		t.Fatalf("3rd connection was not closed at limit: n=%d err=%v", n, err)
	}
	if got := brokerCalls.Load(); got != 2 {
		t.Fatalf("brokerCalls = %d, want 2 (3rd connection must not reach broker)", got)
	}

	// Release held connections, close client sockets so linger finishes, and
	// verify a slot opens for the next request.
	close(brokerHold)
	for _, conn := range []net.Conn{c1, c2} {
		resp, err := http.ReadResponse(bufio.NewReader(conn), nil)
		if err != nil {
			t.Fatal(err)
		}
		_, _ = io.Copy(io.Discard, resp.Body)
		resp.Body.Close()
		conn.Close()
		if resp.StatusCode != 403 {
			t.Fatalf("held connection status = %d, want 403", resp.StatusCode)
		}
	}

	var gotAfterFree int
	deadline := time.Now().Add(2 * time.Second)
	for time.Now().Before(deadline) {
		c4, err := net.Dial("unix", sock)
		if err != nil {
			t.Fatal(err)
		}
		_, werr := c4.Write(reqBytes)
		resp, rerr := http.ReadResponse(bufio.NewReader(c4), nil)
		c4.Close()
		if werr == nil && rerr == nil {
			resp.Body.Close()
			gotAfterFree = resp.StatusCode
			break
		}
		time.Sleep(10 * time.Millisecond)
	}
	if gotAfterFree != 403 {
		t.Fatalf("after slot freed: status = %d, want 403", gotAfterFree)
	}

	// Hold a silent client (waiting for headers) and verify ctx cancel shuts down promptly.
	silent, err := net.Dial("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	defer silent.Close()
	start := time.Now()
	cancel()
	select {
	case err := <-serveErr:
		if err != nil {
			t.Fatalf("Serve returned %v on cancel, want nil", err)
		}
	case <-time.After(2 * time.Second):
		t.Fatal("Serve did not shut down promptly with a silent client")
	}
	if elapsed := time.Since(start); elapsed > time.Second {
		t.Errorf("shutdown took %v, want < 1s", elapsed)
	}
	if _, err := os.Lstat(sock); !os.IsNotExist(err) {
		t.Fatalf("socket not unlinked after shutdown: %v", err)
	}
}
