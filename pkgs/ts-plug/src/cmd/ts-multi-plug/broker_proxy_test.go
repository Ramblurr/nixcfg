package main

import (
	"bufio"
	"bytes"
	"context"
	"crypto/tls"
	"encoding/json"
	"io"
	"net"
	"net/http"
	"net/url"
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"testing"
	"time"

	"tailscale.com/client/tailscale/apitype"
	"tailscale.com/tailcfg"
)

func startTestUnixHTTPSProxy(t *testing.T, socketPath, login string, headerTimeout time.Duration) *testHTTPSProxy {
	t.Helper()

	prevTimeout := *flagResponseHeaderTimeout
	*flagResponseHeaderTimeout = headerTimeout
	t.Cleanup(func() { *flagResponseHeaderTimeout = prevTimeout })

	portMap := NewPortMapFlag(443, 8080)
	if err := portMap.Set("443:unix:" + socketPath); err != nil {
		t.Fatal(err)
	}
	whois := func(context.Context, string) (*apitype.WhoIsResponse, error) {
		return &apitype.WhoIsResponse{
			Node:        &tailcfg.Node{Name: "phone.tail-scale.ts.net."},
			UserProfile: &tailcfg.UserProfile{LoginName: login},
		}, nil
	}
	proxy := createReverseProxy(portMap, whois)

	cert, pool := newTestCertificate(t)
	getCert := func(*tls.ClientHelloInfo) (*tls.Certificate, error) {
		return &cert, nil
	}

	frontLn, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}

	ctx, cancel := context.WithCancel(context.Background())
	srv := newHTTPSServer(proxy, httpsTLSConfig(getCert))
	errCh := make(chan error, 1)
	go func() {
		errCh <- serveHTTPS(ctx, srv, frontLn, true)
	}()
	t.Cleanup(func() {
		cancel()
		if err := <-errCh; err != nil {
			t.Errorf("serveHTTPS returned error: %v", err)
		}
	})

	addr := frontLn.Addr().String()
	return &testHTTPSProxy{
		addr: addr,
		url:  "https://" + addr,
		pool: pool,
	}
}

func newNoRedirectH2Client(p *testHTTPSProxy, totalTimeout time.Duration) *http.Client {
	return &http.Client{
		Timeout: totalTimeout,
		CheckRedirect: func(*http.Request, []*http.Request) error {
			return http.ErrUseLastResponse
		},
		Transport: &http.Transport{
			DisableCompression: true,
			ForceAttemptHTTP2:  true,
			TLSClientConfig: &tls.Config{
				RootCAs:    p.pool,
				NextProtos: []string{"h2", "http/1.1"},
			},
		},
	}
}

func TestReverseProxyUnixSocketResponseHeaderTimeout(t *testing.T) {
	const handlerDelay = 250 * time.Millisecond

	sock := filepath.Join(t.TempDir(), "ui.sock")
	ln, err := net.Listen("unix", sock)
	if err != nil {
		t.Fatal(err)
	}
	upstream := &http.Server{Handler: http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		if r.Header.Get("Tailscale-User-Login") != "casey@example.test" {
			http.Error(w, "missing login", http.StatusForbidden)
			return
		}
		select {
		case <-time.After(handlerDelay):
		case <-r.Context().Done():
			return
		}
		switch r.URL.Path {
		case "/oauth/google/callback":
			w.Header().Set("Location", "/accounts/google/acct_synthetic000000000000000000/calendar")
			w.Header().Set("Cache-Control", "no-store")
			w.Header().Set("Set-Cookie", "__Host-ward-oauth=; Max-Age=0; Path=/; Secure; HttpOnly; SameSite=Lax")
			w.WriteHeader(http.StatusSeeOther)
		case "/accounts/action/google-disconnect":
			w.Header().Set("Content-Type", "text/event-stream")
			w.Header().Set("Cache-Control", "no-store")
			flusher := w.(http.Flusher)
			io.WriteString(w, "event: datastar-patch-elements\ndata: elements <div id=\"flash\"></div>\n\n")
			flusher.Flush()
			io.WriteString(w, "event: datastar-execute-script\ndata: script window.location.href =\"/accounts/google?notice=revoked\"\n\n")
			flusher.Flush()
		default:
			http.NotFound(w, r)
		}
	})}
	go upstream.Serve(ln)
	t.Cleanup(func() { upstream.Close() })

	t.Run("short_timeout_returns_502_for_slow_callback_and_disconnect", func(t *testing.T) {
		p := startTestUnixHTTPSProxy(t, sock, "casey@example.test", 80*time.Millisecond)
		c := newNoRedirectH2Client(p, 5*time.Second)
		defer c.CloseIdleConnections()

		cbResp, err := c.Get(p.url + "/oauth/google/callback?state=s&code=c")
		if err != nil {
			t.Fatal(err)
		}
		io.Copy(io.Discard, cbResp.Body)
		cbResp.Body.Close()
		if cbResp.StatusCode != http.StatusBadGateway {
			t.Errorf("callback status = %d, want 502", cbResp.StatusCode)
		}

		req, err := http.NewRequest(http.MethodPost, p.url+"/accounts/action/google-disconnect", strings.NewReader("{}"))
		if err != nil {
			t.Fatal(err)
		}
		req.Header.Set("Content-Type", "application/json")
		discResp, err := c.Do(req)
		if err != nil {
			t.Fatal(err)
		}
		io.Copy(io.Discard, discResp.Body)
		discResp.Body.Close()
		if discResp.StatusCode != http.StatusBadGateway {
			t.Errorf("disconnect status = %d, want 502", discResp.StatusCode)
		}
	})

	t.Run("aligned_timeout_delivers_303_and_sse_headers", func(t *testing.T) {
		p := startTestUnixHTTPSProxy(t, sock, "casey@example.test", time.Second)
		c := newNoRedirectH2Client(p, 5*time.Second)
		defer c.CloseIdleConnections()

		cbResp, err := c.Get(p.url + "/oauth/google/callback?state=s&code=c")
		if err != nil {
			t.Fatal(err)
		}
		io.Copy(io.Discard, cbResp.Body)
		cbResp.Body.Close()
		if cbResp.StatusCode != http.StatusSeeOther {
			t.Fatalf("callback status = %d, want 303", cbResp.StatusCode)
		}
		if got, want := cbResp.Header.Get("Location"), "/accounts/google/acct_synthetic000000000000000000/calendar"; got != want {
			t.Errorf("Location = %q, want %q", got, want)
		}
		if got := cbResp.Header.Get("Cache-Control"); got != "no-store" {
			t.Errorf("Cache-Control = %q, want no-store", got)
		}
		if !strings.Contains(cbResp.Header.Get("Set-Cookie"), "Max-Age=0") {
			t.Errorf("Set-Cookie = %q, want Max-Age=0 clear", cbResp.Header.Get("Set-Cookie"))
		}

		req, err := http.NewRequest(http.MethodPost, p.url+"/accounts/action/google-disconnect", strings.NewReader("{}"))
		if err != nil {
			t.Fatal(err)
		}
		req.Header.Set("Content-Type", "application/json")
		discResp, err := c.Do(req)
		if err != nil {
			t.Fatal(err)
		}
		body, err := io.ReadAll(discResp.Body)
		discResp.Body.Close()
		if err != nil {
			t.Fatal(err)
		}
		if discResp.StatusCode != http.StatusOK {
			t.Fatalf("disconnect status = %d, want 200", discResp.StatusCode)
		}
		if !strings.HasPrefix(discResp.Header.Get("Content-Type"), "text/event-stream") {
			t.Errorf("Content-Type = %q, want text/event-stream", discResp.Header.Get("Content-Type"))
		}
		if !strings.Contains(string(body), "/accounts/google?notice=revoked") {
			t.Errorf("SSE body = %q, want revoked redirect", string(body))
		}
	})
}

func postControlJSON(t *testing.T, controlURL, path string, payload any) map[string]any {
	t.Helper()
	var body io.Reader
	if payload != nil {
		b, err := json.Marshal(payload)
		if err != nil {
			t.Fatal(err)
		}
		body = bytes.NewReader(b)
	}
	req, err := http.NewRequest(http.MethodPost, controlURL+path, body)
	if err != nil {
		t.Fatal(err)
	}
	req.Header.Set("Content-Type", "application/json")
	resp, err := (&http.Client{Timeout: 30 * time.Second}).Do(req)
	if err != nil {
		t.Fatalf("control POST %s: %v", path, err)
	}
	defer resp.Body.Close()
	raw, err := io.ReadAll(resp.Body)
	if err != nil {
		t.Fatal(err)
	}
	if resp.StatusCode != http.StatusOK {
		t.Fatalf("control POST %s status %d: %s", path, resp.StatusCode, raw)
	}
	var out map[string]any
	if err := json.Unmarshal(raw, &out); err != nil {
		t.Fatalf("control POST %s decode %q: %v", path, raw, err)
	}
	return out
}

func brokerActionPost(t *testing.T, c *http.Client, baseURL, path string, payload any) (int, http.Header, string) {
	t.Helper()
	b, err := json.Marshal(payload)
	if err != nil {
		t.Fatal(err)
	}
	req, err := http.NewRequest(http.MethodPost, baseURL+path, bytes.NewReader(b))
	if err != nil {
		t.Fatal(err)
	}
	req.Header.Set("Content-Type", "application/json")
	req.Header.Set("Accept-Encoding", "identity")
	req.Header.Set("Datastar-Request", "true")
	req.Header.Set("Sec-Fetch-Site", "same-origin")
	resp, err := c.Do(req)
	if err != nil {
		t.Fatalf("POST %s: %v", path, err)
	}
	defer resp.Body.Close()
	raw, err := io.ReadAll(resp.Body)
	if err != nil {
		t.Fatalf("POST %s read body: %v", path, err)
	}
	return resp.StatusCode, resp.Header, string(raw)
}

var (
	redirectRE    = regexp.MustCompile(`window\.location\.href ="([^"]+)"`)
	oauthCookieRE = regexp.MustCompile(`__Host-ward-oauth=([^;]+)`)
	acctPathRE    = regexp.MustCompile(`/accounts/google/(acct_[a-z2-7]{20,32})/calendar`)
)

func startConsentViaProxy(t *testing.T, c *http.Client, baseURL string) (authURL, cookieVal string) {
	t.Helper()
	status, hdrs, body := brokerActionPost(t, c, baseURL, "/accounts/action/google-connect", map[string]any{"intent": "add"})
	if status != http.StatusOK {
		t.Fatalf("google-connect status = %d, want 200; body=%s", status, body)
	}
	m := redirectRE.FindStringSubmatch(body)
	if m == nil {
		t.Fatalf("google-connect missing redirect in body: %s", body)
	}
	cm := oauthCookieRE.FindStringSubmatch(hdrs.Get("Set-Cookie"))
	if cm == nil {
		t.Fatalf("google-connect missing __Host-ward-oauth cookie: %q", hdrs.Get("Set-Cookie"))
	}
	return m[1], cm[1]
}

func callbackViaProxy(t *testing.T, c *http.Client, baseURL, state, code, cookieVal string) (int, http.Header, time.Duration) {
	t.Helper()
	q := url.Values{"state": {state}, "code": {code}}.Encode()
	req, err := http.NewRequest(http.MethodGet, baseURL+"/oauth/google/callback?"+q, nil)
	if err != nil {
		t.Fatal(err)
	}
	req.Header.Set("Cookie", "__Host-ward-oauth="+cookieVal)
	t0 := time.Now()
	resp, err := c.Do(req)
	elapsed := time.Since(t0)
	if err != nil {
		t.Fatalf("callback GET failed after %v: %v", elapsed, err)
	}
	io.Copy(io.Discard, resp.Body)
	resp.Body.Close()
	return resp.StatusCode, resp.Header, elapsed
}

// TestBrokerProxyDeadlinesAgainstLiveBroker drives the real ts-plug HTTPS
// reverse proxy over 443:unix:<ui.sock> against a live ts-broker and slow
// synthetic loopback provider fixture.
func TestBrokerProxyDeadlinesAgainstLiveBroker(t *testing.T) {
	uiSocket := os.Getenv("TS_PLUG_TEST_BROKER_UI_SOCKET")
	controlURL := os.Getenv("TS_PLUG_TEST_CONTROL_URL")
	if uiSocket == "" || controlURL == "" {
		t.Skip("set TS_PLUG_TEST_BROKER_UI_SOCKET and TS_PLUG_TEST_CONTROL_URL to run against a live broker fixture")
	}
	timeoutStr := os.Getenv("TS_PLUG_TEST_RESPONSE_HEADER_TIMEOUT")
	if timeoutStr == "" {
		timeoutStr = "80s"
	}
	headerTimeout, err := time.ParseDuration(timeoutStr)
	if err != nil {
		t.Fatalf("invalid TS_PLUG_TEST_RESPONSE_HEADER_TIMEOUT %q: %v", timeoutStr, err)
	}

	p := startTestUnixHTTPSProxy(t, uiSocket, "casey@example.test", headerTimeout)
	c := newNoRedirectH2Client(p, 120*time.Second)
	defer c.CloseIdleConnections()

	t.Run("slow_callback_token_and_certs_redirect", func(t *testing.T) {
		postControlJSON(t, controlURL, "/reset", map[string]any{
			"tokenDelayMs": 8000,
			"certsDelayMs": 8000,
			"clearCerts":   true,
		})
		authURL, cookieVal := startConsentViaProxy(t, c, p.url)
		consented := postControlJSON(t, controlURL, "/consent", map[string]any{
			"authUrl": authURL,
			"subject": "sub-proxy-callback",
		})
		status, hdrs, elapsed := callbackViaProxy(t, c, p.url, consented["state"].(string), consented["code"].(string), cookieVal)
		t.Logf("slow_callback: proxyTimeout=%v status=%d elapsed=%v location=%q", headerTimeout, status, elapsed.Round(time.Millisecond), hdrs.Get("Location"))
		if status != http.StatusSeeOther {
			st := postControlJSON(t, controlURL, "/state", nil)
			t.Fatalf("callback status = %d after %v, want 303 (broker state=%v)", status, elapsed.Round(time.Millisecond), st)
		}
		loc := hdrs.Get("Location")
		m := acctPathRE.FindStringSubmatch(loc)
		if m == nil {
			t.Fatalf("Location = %q, want /accounts/google/acct_.../calendar", loc)
		}
		if got := hdrs.Get("Cache-Control"); got != "no-store" {
			t.Errorf("Cache-Control = %q, want no-store", got)
		}
		if !strings.Contains(hdrs.Get("Set-Cookie"), "Max-Age=0") {
			t.Errorf("Set-Cookie = %q, want cookie clear", hdrs.Get("Set-Cookie"))
		}
		st := postControlJSON(t, controlURL, "/state", nil)
		if got := int(st["linkCount"].(float64)); got != 1 {
			t.Fatalf("linkCount = %d, want 1", got)
		}

		replayStatus, replayHdrs, _ := callbackViaProxy(t, c, p.url, consented["state"].(string), consented["code"].(string), cookieVal)
		if replayStatus != http.StatusSeeOther || replayHdrs.Get("Location") != "/accounts/google?notice=flow_used" {
			t.Fatalf("replay got status=%d location=%q, want 303 flow_used", replayStatus, replayHdrs.Get("Location"))
		}
		stAfter := postControlJSON(t, controlURL, "/state", nil)
		if got := int(stAfter["linkCount"].(float64)); got != 1 {
			t.Fatalf("linkCount after replay = %d, want 1", got)
		}
		if got := int(stAfter["exchangeCalls"].(float64)); got != 1 {
			t.Fatalf("exchangeCalls after replay = %d, want 1", got)
		}
	})

	t.Run("slow_disconnect_with_concurrent_rotating_refresh", func(t *testing.T) {
		postControlJSON(t, controlURL, "/reset", map[string]any{
			"tokenDelayMs": 0,
			"certsDelayMs": 0,
		})
		authURL, cookieVal := startConsentViaProxy(t, c, p.url)
		consented := postControlJSON(t, controlURL, "/consent", map[string]any{
			"authUrl": authURL,
			"subject": "sub-proxy-disconnect",
		})
		cbStatus, cbHdrs, _ := callbackViaProxy(t, c, p.url, consented["state"].(string), consented["code"].(string), cookieVal)
		if cbStatus != http.StatusSeeOther {
			t.Fatalf("setup callback status = %d", cbStatus)
		}
		m := acctPathRE.FindStringSubmatch(cbHdrs.Get("Location"))
		if m == nil {
			t.Fatalf("setup callback location = %q", cbHdrs.Get("Location"))
		}
		acctID := m[1]

		postControlJSON(t, controlURL, "/start-rotating-refresh", map[string]any{
			"accountId":      acctID,
			"refreshDelayMs": 8000,
			"revokeDelayMs":  8000,
		})

		t0 := time.Now()
		status, hdrs, body := brokerActionPost(t, c, p.url, "/accounts/action/google-disconnect", map[string]any{
			"accountId": acctID,
			"confirm":   acctID,
		})
		elapsed := time.Since(t0)
		t.Logf("slow_disconnect: proxyTimeout=%v status=%d elapsed=%v contentType=%q", headerTimeout, status, elapsed.Round(time.Millisecond), hdrs.Get("Content-Type"))
		if status != http.StatusOK {
			st := postControlJSON(t, controlURL, "/state", nil)
			t.Fatalf("disconnect status = %d after %v, want 200 SSE (broker state=%v)", status, elapsed.Round(time.Millisecond), st)
		}
		if !strings.HasPrefix(hdrs.Get("Content-Type"), "text/event-stream") {
			t.Errorf("Content-Type = %q, want text/event-stream", hdrs.Get("Content-Type"))
		}
		if !strings.Contains(body, "/accounts/google?notice=revoked") {
			t.Fatalf("disconnect SSE body = %q, want revoked redirect", body)
		}
		st := postControlJSON(t, controlURL, "/state", nil)
		if got := int(st["linkCount"].(float64)); got != 0 {
			t.Errorf("linkCount = %d, want 0", got)
		}
		if got := int(st["pendingCount"].(float64)); got != 0 {
			t.Errorf("pendingCount = %d, want 0", got)
		}
		if got, _ := st["revokedSuccessor"].(bool); !got {
			t.Errorf("revokedSuccessor = %v, want true (no lost rotation); state=%v", st["revokedSuccessor"], st)
		}
	})

	t.Run("slow_revocation_retry", func(t *testing.T) {
		postControlJSON(t, controlURL, "/reset", map[string]any{
			"tokenDelayMs":  0,
			"certsDelayMs":  0,
			"revokeMode":    "transient",
			"revokeDelayMs": 0,
		})
		authURL, cookieVal := startConsentViaProxy(t, c, p.url)
		consented := postControlJSON(t, controlURL, "/consent", map[string]any{
			"authUrl": authURL,
			"subject": "sub-proxy-retry",
		})
		cbStatus, cbHdrs, _ := callbackViaProxy(t, c, p.url, consented["state"].(string), consented["code"].(string), cookieVal)
		if cbStatus != http.StatusSeeOther {
			t.Fatalf("setup callback status = %d", cbStatus)
		}
		acctID := acctPathRE.FindStringSubmatch(cbHdrs.Get("Location"))[1]

		discStatus, _, discBody := brokerActionPost(t, c, p.url, "/accounts/action/google-disconnect", map[string]any{
			"accountId": acctID,
			"confirm":   acctID,
		})
		if discStatus != http.StatusOK || !strings.Contains(discBody, "/accounts/google?notice=revocation_pending") {
			t.Fatalf("initial transient disconnect status=%d body=%q", discStatus, discBody)
		}
		stPending := postControlJSON(t, controlURL, "/state", nil)
		retryRef := stPending["firstRetryRef"].(string)

		postControlJSON(t, controlURL, "/hold-subject-and-script-revoke", map[string]any{
			"subject":       "sub-proxy-retry",
			"lockHoldMs":    8000,
			"revokeDelayMs": 8000,
			"revokeMode":    "ok",
		})

		t0 := time.Now()
		status, hdrs, body := brokerActionPost(t, c, p.url, "/accounts/action/google-revocation-retry", map[string]any{
			"retryRef": retryRef,
		})
		elapsed := time.Since(t0)
		t.Logf("slow_revocation_retry: proxyTimeout=%v status=%d elapsed=%v", headerTimeout, status, elapsed.Round(time.Millisecond))
		if status != http.StatusOK {
			t.Fatalf("revocation-retry status = %d after %v, want 200 SSE", status, elapsed.Round(time.Millisecond))
		}
		if !strings.HasPrefix(hdrs.Get("Content-Type"), "text/event-stream") {
			t.Errorf("Content-Type = %q, want text/event-stream", hdrs.Get("Content-Type"))
		}
		if !strings.Contains(body, "Google access revoked.") {
			t.Fatalf("revocation-retry body = %q, want revoked flash", body)
		}
		stAfter := postControlJSON(t, controlURL, "/state", nil)
		if got := int(stAfter["pendingCount"].(float64)); got != 0 {
			t.Errorf("pendingCount = %d, want 0", got)
		}
	})

	t.Run("slow_callback_unconfirmed_write_preserves_recovery_outcome", func(t *testing.T) {
		postControlJSON(t, controlURL, "/reset", map[string]any{
			"tokenDelayMs": 7000,
			"certsDelayMs": 0,
		})
		authURL, cookieVal := startConsentViaProxy(t, c, p.url)
		consented := postControlJSON(t, controlURL, "/consent", map[string]any{
			"authUrl": authURL,
			"subject": "sub-proxy-unconfirmed-cb",
		})
		postControlJSON(t, controlURL, "/hold-writer-on-exchange", map[string]any{"holdMs": 12000})

		status, hdrs, elapsed := callbackViaProxy(t, c, p.url, consented["state"].(string), consented["code"].(string), cookieVal)
		t.Logf("slow_callback_unconfirmed: proxyTimeout=%v status=%d elapsed=%v location=%q", headerTimeout, status, elapsed.Round(time.Millisecond), hdrs.Get("Location"))
		if status != http.StatusSeeOther {
			t.Fatalf("unconfirmed callback status = %d after %v, want 303", status, elapsed.Round(time.Millisecond))
		}
		if got, want := hdrs.Get("Location"), "/accounts/google?notice=consent_unconfirmed"; got != want {
			t.Fatalf("Location = %q, want %q", got, want)
		}
		replayStatus, replayHdrs, _ := callbackViaProxy(t, c, p.url, consented["state"].(string), consented["code"].(string), cookieVal)
		if replayStatus != http.StatusSeeOther || replayHdrs.Get("Location") != "/accounts/google?notice=flow_used" {
			t.Fatalf("replay got status=%d location=%q, want 303 flow_used", replayStatus, replayHdrs.Get("Location"))
		}
		postControlJSON(t, controlURL, "/await-writer", nil)
		st := postControlJSON(t, controlURL, "/state", nil)
		if got := int(st["linkCount"].(float64)); got != 1 {
			t.Fatalf("eventual linkCount = %d, want 1", got)
		}
	})

	t.Run("slow_disconnect_unconfirmed_revocation_write_never_claims_revoked", func(t *testing.T) {
		postControlJSON(t, controlURL, "/reset", map[string]any{
			"tokenDelayMs":  0,
			"certsDelayMs":  0,
			"revokeMode":    "ok",
			"revokeDelayMs": 7000,
		})
		authURL, cookieVal := startConsentViaProxy(t, c, p.url)
		consented := postControlJSON(t, controlURL, "/consent", map[string]any{
			"authUrl": authURL,
			"subject": "sub-proxy-unconfirmed-disc",
		})
		cbStatus, cbHdrs, _ := callbackViaProxy(t, c, p.url, consented["state"].(string), consented["code"].(string), cookieVal)
		if cbStatus != http.StatusSeeOther {
			t.Fatalf("setup callback status = %d", cbStatus)
		}
		acctID := acctPathRE.FindStringSubmatch(cbHdrs.Get("Location"))[1]

		postControlJSON(t, controlURL, "/hold-writer-on-revoke", map[string]any{"holdMs": 12000})

		t0 := time.Now()
		status, hdrs, body := brokerActionPost(t, c, p.url, "/accounts/action/google-disconnect", map[string]any{
			"accountId": acctID,
			"confirm":   acctID,
		})
		elapsed := time.Since(t0)
		t.Logf("slow_disconnect_unconfirmed_revoke_write: proxyTimeout=%v status=%d elapsed=%v", headerTimeout, status, elapsed.Round(time.Millisecond))
		if status != http.StatusOK {
			t.Fatalf("disconnect status = %d after %v, want 200 SSE", status, elapsed.Round(time.Millisecond))
		}
		if !strings.HasPrefix(hdrs.Get("Content-Type"), "text/event-stream") {
			t.Errorf("Content-Type = %q, want text/event-stream", hdrs.Get("Content-Type"))
		}
		if !strings.Contains(body, "/accounts/google?notice=revocation_pending") {
			t.Fatalf("disconnect SSE body = %q, want revocation_pending (never falsely claim revoked)", body)
		}
		if strings.Contains(body, "notice=revoked") {
			t.Fatalf("disconnect SSE body falsely reported notice=revoked: %q", body)
		}
		postControlJSON(t, controlURL, "/await-writer", nil)
	})

	t.Run("page_sse_stream_opens_immediately", func(t *testing.T) {
		req, err := http.NewRequest(http.MethodPost, p.url+"/accounts/google", strings.NewReader("{}"))
		if err != nil {
			t.Fatal(err)
		}
		req.Header.Set("Content-Type", "application/json")
		req.Header.Set("Datastar-Request", "true")
		req.Header.Set("Sec-Fetch-Site", "same-origin")
		ctx, cancel := context.WithTimeout(context.Background(), 5*time.Second)
		defer cancel()
		resp, err := c.Do(req.WithContext(ctx))
		if err != nil {
			t.Fatal(err)
		}
		defer resp.Body.Close()
		if resp.StatusCode != http.StatusOK {
			t.Fatalf("stream status = %d, want 200", resp.StatusCode)
		}
		line, err := bufio.NewReader(resp.Body).ReadString('\n')
		if err != nil {
			t.Fatal(err)
		}
		if !strings.HasPrefix(line, "event: ") {
			t.Errorf("first SSE line = %q, want event:", line)
		}
	})
}
