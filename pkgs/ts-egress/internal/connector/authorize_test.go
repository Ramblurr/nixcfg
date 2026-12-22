package connector

import (
	"bufio"
	"bytes"
	"context"
	"crypto/tls"
	"encoding/json"
	"fmt"
	"io"
	"log/slog"
	"net"
	"net/http"
	"path/filepath"
	"strings"
	"sync"
	"sync/atomic"
	"testing"
	"time"
)

type deadlineRun struct {
	ctx      context.Context
	timeout  time.Duration
	now      func() time.Time
	op       string
	target   string
	headers  [][2]string
	upBody   string
	onBroker func(conn net.Conn, done <-chan struct{})
}

type deadlineResult struct {
	status        int
	body          []byte
	audit         map[string]any
	auditRaw      []byte
	brokerCalls   int64
	dialCalls     int64
	upstreamCalls int64
}

func runDeadlineCase(t *testing.T, cfg deadlineRun) deadlineResult {
	t.Helper()

	var (
		brokerCalls   atomic.Int64
		dialCalls     atomic.Int64
		upstreamCalls atomic.Int64
	)

	stopBroker := make(chan struct{})
	var brokerWG sync.WaitGroup
	brokerSock := filepath.Join(t.TempDir(), "authorize.sock")
	brokerLn, err := net.Listen("unix", brokerSock)
	if err != nil {
		t.Fatal(err)
	}

	brokerWG.Add(1)
	go func() {
		defer brokerWG.Done()
		for {
			conn, err := brokerLn.Accept()
			if err != nil {
				return
			}
			brokerWG.Add(1)
			go func(c net.Conn) {
				defer brokerWG.Done()
				defer c.Close()
				if _, err := bufio.NewReader(c).ReadBytes('\n'); err != nil {
					return
				}
				brokerCalls.Add(1)
				cfg.onBroker(c, stopBroker)
			}(conn)
		}
	}()

	tlsLn, err := tls.Listen("tcp", "127.0.0.1:0", &tls.Config{
		Certificates: []tls.Certificate{googleCert().leaf},
	})
	if err != nil {
		t.Fatal(err)
	}
	var upWG sync.WaitGroup
	upWG.Add(1)
	go func() {
		defer upWG.Done()
		for {
			conn, err := tlsLn.Accept()
			if err != nil {
				return
			}
			upWG.Add(1)
			go func(c net.Conn) {
				defer upWG.Done()
				defer c.Close()
				req, err := http.ReadRequest(bufio.NewReader(c))
				if err != nil {
					return
				}
				_, _ = io.Copy(io.Discard, req.Body)
				req.Body.Close()
				upstreamCalls.Add(1)
				body := cfg.upBody
				if body == "" {
					body = `{"items":[]}`
				}
				fmt.Fprintf(c, "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\n\r\n%s", len(body), body)
			}(conn)
		}
	}()

	t.Cleanup(func() {
		close(stopBroker)
		brokerLn.Close()
		brokerWG.Wait()
		tlsLn.Close()
		upWG.Wait()
	})

	var audit bytes.Buffer
	c := &Connector{
		Peer:             func(net.Conn) bool { return true },
		AuthorizeSocket:  brokerSock,
		AuthorizeTimeout: cfg.timeout,
		RootCAs:          googleCert().pool,
		Audit:            slog.New(slog.NewJSONHandler(&audit, nil)),
		now:              cfg.now,
		Dial: func(ctx context.Context, network, address string) (net.Conn, error) {
			dialCalls.Add(1)
			return (&net.Dialer{}).DialContext(ctx, network, tlsLn.Addr().String())
		},
	}

	sock := filepath.Join(t.TempDir(), "connector.sock")
	ln, err := net.Listen("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	defer ln.Close()

	reqCtx := cfg.ctx
	if reqCtx == nil {
		reqCtx = context.Background()
	}
	done := make(chan struct{})
	go func() {
		defer close(done)
		conn, err := ln.Accept()
		if err == nil {
			c.ServeConn(reqCtx, conn)
		}
	}()

	conn, err := net.Dial("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	defer conn.Close()

	op := cfg.op
	if op == "" {
		op = "calendar.events.list"
	}
	target := cfg.target
	if target == "" {
		target = "/calendar/v3/calendars/" + testCalendar + "/events?timeMin=2026-12-22T00:00:00Z&timeMax=2026-12-29T00:00:00Z"
	}
	headers := cfg.headers
	if headers == nil {
		headers = binding(op)
	}
	if _, err := conn.Write(requestHead("GET", target, headers, nil)); err != nil {
		t.Fatal(err)
	}
	resp, err := http.ReadResponse(bufio.NewReader(conn), nil)
	if err != nil {
		t.Fatal(err)
	}
	body, err := io.ReadAll(resp.Body)
	resp.Body.Close()
	if err != nil {
		t.Fatal(err)
	}
	conn.Close()
	<-done

	lines := bytes.Split(bytes.TrimSpace(audit.Bytes()), []byte("\n"))
	if len(lines) != 1 {
		t.Fatalf("want one audit line, got %q", audit.Bytes())
	}
	auditObj := decode(t, lines[0]).(map[string]any)
	for _, k := range []string{"time", "level", "msg"} {
		delete(auditObj, k)
	}
	return deadlineResult{
		status:        resp.StatusCode,
		body:          body,
		audit:         auditObj,
		auditRaw:      audit.Bytes(),
		brokerCalls:   brokerCalls.Load(),
		dialCalls:     dialCalls.Load(),
		upstreamCalls: upstreamCalls.Load(),
	}
}

func assertNoAuthorizeLeak(t *testing.T, r deadlineResult, secrets ...string) {
	t.Helper()
	bodyLower := strings.ToLower(string(r.body))
	auditLower := strings.ToLower(string(r.auditRaw))
	for _, s := range secrets {
		ls := strings.ToLower(s)
		if strings.Contains(bodyLower, ls) {
			t.Errorf("secret %q leaked in response body", s)
		}
		if strings.Contains(auditLower, ls) {
			t.Errorf("secret %q leaked in audit line", s)
		}
	}
}

func assertUnavailableNoUpstream(t *testing.T, r deadlineResult) {
	t.Helper()
	if r.status != 503 || string(r.body) != `{"error":"broker-unavailable"}` {
		t.Errorf("got %d %s, want 503 broker-unavailable", r.status, r.body)
	}
	if r.dialCalls != 0 {
		t.Errorf("dialCalls = %d, want 0", r.dialCalls)
	}
	if r.upstreamCalls != 0 {
		t.Errorf("upstreamCalls = %d, want 0", r.upstreamCalls)
	}
	if r.audit["status"] != float64(503) || r.audit["reason"] != "broker-unavailable" || r.audit["upstream"] != nil {
		t.Errorf("unexpected audit: %v", r.audit)
	}
}

func TestAuthorizeDeadlineRealSocket(t *testing.T) {
	const resolvedCal = "c_casey-family@group.calendar.example.test"
	validAllow := allow(resolvedCal)(nil)
	partialNoNewline := bytes.TrimSuffix(validAllow, []byte("\n"))
	validDeny := []byte(`{"decision":"deny","reason":"not_found"}` + "\n")

	t.Run("on-time positive control", func(t *testing.T) {
		r := runDeadlineCase(t, deadlineRun{
			timeout: 300 * time.Millisecond,
			onBroker: func(conn net.Conn, _ <-chan struct{}) {
				_, _ = conn.Write(validAllow)
			},
		})
		if r.status != 200 || string(r.body) != `{"items":[]}` {
			t.Fatalf("got %d %s, want 200 empty items", r.status, r.body)
		}
		if r.brokerCalls != 1 || r.dialCalls != 1 || r.upstreamCalls != 1 {
			t.Errorf("counts broker=%d dial=%d upstream=%d, want 1/1/1", r.brokerCalls, r.dialCalls, r.upstreamCalls)
		}
		if r.audit["status"] != float64(200) || r.audit["upstream"] != float64(200) || r.audit["reason"] != nil {
			t.Errorf("unexpected audit: %v", r.audit)
		}
		assertNoAuthorizeLeak(t, r, testBearer, resolvedCal)
	})

	t.Run("partial frame held open past deadline", func(t *testing.T) {
		r := runDeadlineCase(t, deadlineRun{
			timeout: 60 * time.Millisecond,
			onBroker: func(conn net.Conn, done <-chan struct{}) {
				_, _ = conn.Write(partialNoNewline)
				<-done
			},
		})
		assertUnavailableNoUpstream(t, r)
		if r.brokerCalls != 1 {
			t.Errorf("brokerCalls = %d, want 1", r.brokerCalls)
		}
		assertNoAuthorizeLeak(t, r, testBearer, resolvedCal)
	})

	t.Run("partial frame closed without newline", func(t *testing.T) {
		r := runDeadlineCase(t, deadlineRun{
			timeout: 300 * time.Millisecond,
			onBroker: func(conn net.Conn, _ <-chan struct{}) {
				_, _ = conn.Write(partialNoNewline)
			},
		})
		assertUnavailableNoUpstream(t, r)
		if r.brokerCalls != 1 {
			t.Errorf("brokerCalls = %d, want 1", r.brokerCalls)
		}
		assertNoAuthorizeLeak(t, r, testBearer, resolvedCal)
	})

	t.Run("partial frame completed after deadline", func(t *testing.T) {
		r := runDeadlineCase(t, deadlineRun{
			timeout: 50 * time.Millisecond,
			onBroker: func(conn net.Conn, done <-chan struct{}) {
				_, _ = conn.Write(partialNoNewline)
				select {
				case <-time.After(120 * time.Millisecond):
					_, _ = conn.Write([]byte("\n"))
				case <-done:
				}
			},
		})
		assertUnavailableNoUpstream(t, r)
		if r.brokerCalls != 1 {
			t.Errorf("brokerCalls = %d, want 1", r.brokerCalls)
		}
		assertNoAuthorizeLeak(t, r, testBearer, resolvedCal)
	})

	t.Run("late valid allow response", func(t *testing.T) {
		r := runDeadlineCase(t, deadlineRun{
			timeout: 50 * time.Millisecond,
			onBroker: func(conn net.Conn, done <-chan struct{}) {
				select {
				case <-time.After(120 * time.Millisecond):
					_, _ = conn.Write(validAllow)
				case <-done:
				}
			},
		})
		assertUnavailableNoUpstream(t, r)
		if r.brokerCalls != 1 {
			t.Errorf("brokerCalls = %d, want 1", r.brokerCalls)
		}
		assertNoAuthorizeLeak(t, r, testBearer, resolvedCal)
	})

	t.Run("late valid deny response", func(t *testing.T) {
		r := runDeadlineCase(t, deadlineRun{
			timeout: 50 * time.Millisecond,
			onBroker: func(conn net.Conn, done <-chan struct{}) {
				select {
				case <-time.After(120 * time.Millisecond):
					_, _ = conn.Write(validDeny)
				case <-done:
				}
			},
		})
		assertUnavailableNoUpstream(t, r)
		if r.brokerCalls != 1 {
			t.Errorf("brokerCalls = %d, want 1", r.brokerCalls)
		}
	})

	t.Run("non-positive timeout fails closed before broker", func(t *testing.T) {
		r := runDeadlineCase(t, deadlineRun{
			timeout: -time.Millisecond,
			onBroker: func(conn net.Conn, _ <-chan struct{}) {
				_, _ = conn.Write(validAllow)
			},
		})
		assertUnavailableNoUpstream(t, r)
		if r.brokerCalls != 0 {
			t.Errorf("brokerCalls = %d, want 0", r.brokerCalls)
		}
	})
}

func TestAuthorizeDeadlineDeterministicBoundary(t *testing.T) {
	const (
		budget      = 30 * time.Second
		resolvedCal = "c_casey-family@group.calendar.example.test"
	)
	validAllow := allow(resolvedCal)(nil)
	setupAllow := allow(nil)(nil)
	validDeny := []byte(`{"decision":"deny","reason":"not_found"}` + "\n")
	setupHeaders := append(binding("calendar.calendarList.list"), [2]string{"Connector-Setup", "stp_caseypersonalopenaaaaaaaa"})
	setupBody, _ := json.Marshal(map[string]any{
		"items": []any{map[string]any{"id": resolvedCal, "summary": "Family", "accessRole": "owner"}},
	})

	stepClock := func(base time.Time, after time.Duration, onSecond func()) func() time.Time {
		var calls atomic.Int32
		return func() time.Time {
			if calls.Add(1) == 1 {
				return base
			}
			if onSecond != nil {
				onSecond()
			}
			return base.Add(after)
		}
	}

	t.Run("allow 1ns before deadline succeeds", func(t *testing.T) {
		base := time.Now()
		r := runDeadlineCase(t, deadlineRun{
			timeout: budget,
			now:     stepClock(base, budget-time.Nanosecond, nil),
			onBroker: func(conn net.Conn, _ <-chan struct{}) {
				_, _ = conn.Write(validAllow)
			},
		})
		if r.status != 200 || string(r.body) != `{"items":[]}` {
			t.Fatalf("got %d %s, want 200", r.status, r.body)
		}
		if r.brokerCalls != 1 || r.dialCalls != 1 || r.upstreamCalls != 1 {
			t.Errorf("counts broker=%d dial=%d upstream=%d, want 1/1/1", r.brokerCalls, r.dialCalls, r.upstreamCalls)
		}
	})

	for _, tc := range []struct {
		name    string
		elapsed time.Duration
	}{
		{"allow at exact deadline rejected", budget},
		{"allow 1ns after deadline rejected", budget + time.Nanosecond},
	} {
		t.Run(tc.name, func(t *testing.T) {
			base := time.Now()
			r := runDeadlineCase(t, deadlineRun{
				timeout: budget,
				now:     stepClock(base, tc.elapsed, nil),
				onBroker: func(conn net.Conn, _ <-chan struct{}) {
					_, _ = conn.Write(validAllow)
				},
			})
			assertUnavailableNoUpstream(t, r)
			if r.brokerCalls != 1 {
				t.Errorf("brokerCalls = %d, want 1", r.brokerCalls)
			}
			assertNoAuthorizeLeak(t, r, testBearer, resolvedCal)
		})
	}

	t.Run("setup allow 1ns before deadline succeeds", func(t *testing.T) {
		base := time.Now()
		r := runDeadlineCase(t, deadlineRun{
			timeout: budget,
			now:     stepClock(base, budget-time.Nanosecond, nil),
			op:      "calendar.calendarList.list",
			target:  "/calendar/v3/users/me/calendarList",
			headers: setupHeaders,
			upBody:  string(setupBody),
			onBroker: func(conn net.Conn, _ <-chan struct{}) {
				_, _ = conn.Write(setupAllow)
			},
		})
		if r.status != 200 {
			t.Fatalf("got %d %s, want 200", r.status, r.body)
		}
		if r.brokerCalls != 1 || r.dialCalls != 1 || r.upstreamCalls != 1 {
			t.Errorf("counts broker=%d dial=%d upstream=%d, want 1/1/1", r.brokerCalls, r.dialCalls, r.upstreamCalls)
		}
	})

	t.Run("setup allow at exact deadline rejected", func(t *testing.T) {
		base := time.Now()
		r := runDeadlineCase(t, deadlineRun{
			timeout: budget,
			now:     stepClock(base, budget, nil),
			op:      "calendar.calendarList.list",
			target:  "/calendar/v3/users/me/calendarList",
			headers: setupHeaders,
			upBody:  string(setupBody),
			onBroker: func(conn net.Conn, _ <-chan struct{}) {
				_, _ = conn.Write(setupAllow)
			},
		})
		assertUnavailableNoUpstream(t, r)
		if r.brokerCalls != 1 {
			t.Errorf("brokerCalls = %d, want 1", r.brokerCalls)
		}
		assertNoAuthorizeLeak(t, r, testBearer, resolvedCal)
	})

	t.Run("deny 1ns before deadline preserves broker reason", func(t *testing.T) {
		base := time.Now()
		r := runDeadlineCase(t, deadlineRun{
			timeout: budget,
			now:     stepClock(base, budget-time.Nanosecond, nil),
			onBroker: func(conn net.Conn, _ <-chan struct{}) {
				_, _ = conn.Write(validDeny)
			},
		})
		if r.status != 403 || string(r.body) != `{"error":"broker-not_found"}` {
			t.Fatalf("got %d %s, want 403 broker-not_found", r.status, r.body)
		}
		if r.brokerCalls != 1 || r.dialCalls != 0 || r.upstreamCalls != 0 {
			t.Errorf("counts broker=%d dial=%d upstream=%d, want 1/0/0", r.brokerCalls, r.dialCalls, r.upstreamCalls)
		}
	})

	t.Run("deny at exact deadline becomes broker-unavailable", func(t *testing.T) {
		base := time.Now()
		r := runDeadlineCase(t, deadlineRun{
			timeout: budget,
			now:     stepClock(base, budget, nil),
			onBroker: func(conn net.Conn, _ <-chan struct{}) {
				_, _ = conn.Write(validDeny)
			},
		})
		assertUnavailableNoUpstream(t, r)
		if r.brokerCalls != 1 {
			t.Errorf("brokerCalls = %d, want 1", r.brokerCalls)
		}
	})

	t.Run("parent context cancelled after read rejected", func(t *testing.T) {
		base := time.Now()
		ctx, cancel := context.WithCancel(context.Background())
		defer cancel()
		r := runDeadlineCase(t, deadlineRun{
			ctx:     ctx,
			timeout: budget,
			now:     stepClock(base, time.Millisecond, cancel),
			onBroker: func(conn net.Conn, _ <-chan struct{}) {
				_, _ = conn.Write(validAllow)
			},
		})
		assertUnavailableNoUpstream(t, r)
		if r.brokerCalls != 1 {
			t.Errorf("brokerCalls = %d, want 1", r.brokerCalls)
		}
		assertNoAuthorizeLeak(t, r, testBearer, resolvedCal)
	})

	t.Run("tighter parent deadline enforced at boundary", func(t *testing.T) {
		const parentBudget = 10 * time.Second
		t.Run("1ns before parent deadline succeeds", func(t *testing.T) {
			base := time.Now()
			ctx, cancel := context.WithDeadline(context.Background(), base.Add(parentBudget))
			defer cancel()
			r := runDeadlineCase(t, deadlineRun{
				ctx:     ctx,
				timeout: budget,
				now:     stepClock(base, parentBudget-time.Nanosecond, nil),
				onBroker: func(conn net.Conn, _ <-chan struct{}) {
					_, _ = conn.Write(validAllow)
				},
			})
			if r.status != 200 || r.upstreamCalls != 1 {
				t.Fatalf("got %d upstream=%d, want 200 upstream=1", r.status, r.upstreamCalls)
			}
		})
		t.Run("at parent deadline rejected", func(t *testing.T) {
			base := time.Now()
			ctx, cancel := context.WithDeadline(context.Background(), base.Add(parentBudget))
			defer cancel()
			r := runDeadlineCase(t, deadlineRun{
				ctx:     ctx,
				timeout: budget,
				now:     stepClock(base, parentBudget, nil),
				onBroker: func(conn net.Conn, _ <-chan struct{}) {
					_, _ = conn.Write(validAllow)
				},
			})
			assertUnavailableNoUpstream(t, r)
			if r.brokerCalls != 1 {
				t.Errorf("brokerCalls = %d, want 1", r.brokerCalls)
			}
			assertNoAuthorizeLeak(t, r, testBearer, resolvedCal)
		})
	})
}
