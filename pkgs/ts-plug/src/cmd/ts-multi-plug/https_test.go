package main

import (
	"bufio"
	"bytes"
	"context"
	"crypto/ecdsa"
	"crypto/elliptic"
	"crypto/rand"
	"crypto/sha1"
	"crypto/sha256"
	"crypto/tls"
	"crypto/x509"
	"crypto/x509/pkix"
	"encoding/base64"
	"encoding/binary"
	"encoding/hex"
	"encoding/json"
	"fmt"
	"io"
	"math/big"
	"net"
	"net/http"
	"strconv"
	"strings"
	"sync/atomic"
	"testing"
	"time"

	"tailscale.com/client/tailscale/apitype"
	"tailscale.com/tailcfg"
)

type testHTTPSProxy struct {
	addr         string
	url          string
	pool         *x509.CertPool
	certRequests *atomic.Int32
}

func newTestCertificate(t *testing.T) (tls.Certificate, *x509.CertPool) {
	t.Helper()
	priv, err := ecdsa.GenerateKey(elliptic.P256(), rand.Reader)
	if err != nil {
		t.Fatal(err)
	}
	tmpl := &x509.Certificate{
		SerialNumber:          big.NewInt(1),
		Subject:               pkix.Name{CommonName: "127.0.0.1"},
		NotBefore:             time.Now().Add(-time.Hour),
		NotAfter:              time.Now().Add(time.Hour),
		KeyUsage:              x509.KeyUsageDigitalSignature | x509.KeyUsageCertSign,
		ExtKeyUsage:           []x509.ExtKeyUsage{x509.ExtKeyUsageServerAuth},
		BasicConstraintsValid: true,
		IsCA:                  true,
		IPAddresses:           []net.IP{net.ParseIP("127.0.0.1")},
		DNSNames:              []string{"localhost"},
	}
	der, err := x509.CreateCertificate(rand.Reader, tmpl, tmpl, &priv.PublicKey, priv)
	if err != nil {
		t.Fatal(err)
	}
	leaf, err := x509.ParseCertificate(der)
	if err != nil {
		t.Fatal(err)
	}
	pool := x509.NewCertPool()
	pool.AddCert(leaf)
	return tls.Certificate{
		Certificate: [][]byte{der},
		PrivateKey:  priv,
		Leaf:        leaf,
	}, pool
}

func startTestHTTPSProxy(t *testing.T, upstreamHandler http.Handler, preWrappedTLS bool) *testHTTPSProxy {
	t.Helper()

	upstreamLn, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	upstreamSrv := &http.Server{Handler: upstreamHandler}
	go upstreamSrv.Serve(upstreamLn)
	t.Cleanup(func() { upstreamSrv.Close() })

	portMap := NewPortMapFlag(443, 8080)
	if err := portMap.Set("443:" + upstreamLn.Addr().String()); err != nil {
		t.Fatal(err)
	}
	whois := func(context.Context, string) (*apitype.WhoIsResponse, error) {
		return &apitype.WhoIsResponse{
			Node:        &tailcfg.Node{Name: "peer.tail-scale.ts.net."},
			UserProfile: &tailcfg.UserProfile{LoginName: "alice@example.com"},
		}, nil
	}
	proxy := createReverseProxy(portMap, whois)

	cert, pool := newTestCertificate(t)
	var certRequests atomic.Int32
	getCert := func(*tls.ClientHelloInfo) (*tls.Certificate, error) {
		certRequests.Add(1)
		return &cert, nil
	}

	frontLn, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}

	ctx, cancel := context.WithCancel(context.Background())
	var srv *http.Server
	serveLn := frontLn
	useServeTLS := !preWrappedTLS
	if preWrappedTLS {
		serveLn = tls.NewListener(frontLn, httpsTLSConfig(getCert))
		srv = newHTTPSServer(proxy, nil)
	} else {
		srv = newHTTPSServer(proxy, httpsTLSConfig(getCert))
	}

	errCh := make(chan error, 1)
	go func() {
		errCh <- serveHTTPS(ctx, srv, serveLn, useServeTLS)
	}()
	t.Cleanup(func() {
		cancel()
		if err := <-errCh; err != nil {
			t.Errorf("serveHTTPS returned error: %v", err)
		}
	})

	addr := frontLn.Addr().String()
	return &testHTTPSProxy{
		addr:         addr,
		url:          "https://" + addr,
		pool:         pool,
		certRequests: &certRequests,
	}
}

func newH2Client(pool *x509.CertPool) *http.Client {
	return &http.Client{
		Transport: &http.Transport{
			ForceAttemptHTTP2: true,
			TLSClientConfig: &tls.Config{
				RootCAs:    pool,
				NextProtos: []string{"h2", "http/1.1"},
			},
		},
	}
}

func TestHTTPSNegotiatesH2AndHTTP1(t *testing.T) {
	for _, mode := range []struct {
		name          string
		preWrappedTLS bool
	}{
		{"non-funnel", false},
	} {
		t.Run(mode.name, func(t *testing.T) {
			p := startTestHTTPSProxy(t, http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
				w.Header().Set("X-Upstream-Proto", r.Header.Get("X-Forwarded-Proto"))
				io.WriteString(w, "ok")
			}), mode.preWrappedTLS)

			t.Run("h2", func(t *testing.T) {
				c := newH2Client(p.pool)
				defer c.CloseIdleConnections()

				resp, err := c.Get(p.url + "/ping")
				if err != nil {
					t.Fatal(err)
				}
				defer resp.Body.Close()
				body, _ := io.ReadAll(resp.Body)

				if resp.Proto != "HTTP/2.0" {
					t.Errorf("Proto = %q, want HTTP/2.0", resp.Proto)
				}
				if resp.TLS == nil || resp.TLS.NegotiatedProtocol != "h2" {
					t.Errorf("ALPN = %v, want h2", resp.TLS)
				}
				if got := resp.Header.Get("X-Upstream-Proto"); got != "https" {
					t.Errorf("X-Forwarded-Proto = %q, want https", got)
				}
				if string(body) != "ok" {
					t.Errorf("body = %q, want ok", body)
				}
				if p.certRequests.Load() == 0 {
					t.Error("GetCertificate was never called")
				}
			})

			t.Run("http1_only", func(t *testing.T) {
				c := &http.Client{
					Transport: &http.Transport{
						TLSClientConfig: &tls.Config{
							RootCAs:    p.pool,
							NextProtos: []string{"http/1.1"},
						},
					},
				}
				defer c.CloseIdleConnections()

				resp, err := c.Get(p.url + "/ping")
				if err != nil {
					t.Fatal(err)
				}
				defer resp.Body.Close()
				body, _ := io.ReadAll(resp.Body)

				if resp.Proto != "HTTP/1.1" {
					t.Errorf("Proto = %q, want HTTP/1.1", resp.Proto)
				}
				if resp.TLS == nil || resp.TLS.NegotiatedProtocol != "http/1.1" {
					t.Errorf("ALPN = %v, want http/1.1", resp.TLS)
				}
				if string(body) != "ok" {
					t.Errorf("body = %q, want ok", body)
				}
			})

			t.Run("no_alpn", func(t *testing.T) {
				c := &http.Client{
					Transport: &http.Transport{
						TLSNextProto:    map[string]func(string, *tls.Conn) http.RoundTripper{},
						TLSClientConfig: &tls.Config{RootCAs: p.pool},
					},
				}
				defer c.CloseIdleConnections()

				resp, err := c.Get(p.url + "/ping")
				if err != nil {
					t.Fatal(err)
				}
				defer resp.Body.Close()
				if resp.Proto != "HTTP/1.1" {
					t.Errorf("Proto = %q, want HTTP/1.1", resp.Proto)
				}
			})
		})
	}
}

func TestHTTP2FlowControlSettingsAndNoExtendedConnect(t *testing.T) {
	for _, mode := range []struct {
		name          string
		preWrappedTLS bool
	}{
		{"non-funnel", false},
	} {
		t.Run(mode.name, func(t *testing.T) {
			p := startTestHTTPSProxy(t, http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {}), mode.preWrappedTLS)

			conn, err := tls.Dial("tcp", p.addr, &tls.Config{
				RootCAs:    p.pool,
				NextProtos: []string{"h2"},
			})
			if err != nil {
				t.Fatal(err)
			}
			defer conn.Close()

			if got := conn.ConnectionState().NegotiatedProtocol; got != "h2" {
				t.Fatalf("ALPN = %q, want h2", got)
			}

			// Send HTTP/2 client connection preface and an empty SETTINGS frame.
			preface := append([]byte("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"), 0, 0, 0, 4, 0, 0, 0, 0, 0)
			if _, err := conn.Write(preface); err != nil {
				t.Fatal(err)
			}

			conn.SetReadDeadline(time.Now().Add(2 * time.Second))
			settings := map[uint16]uint32{}
			var connWindow uint32 = 65535
			var gotSettings, gotWindowUpdate bool
			for !(gotSettings && gotWindowUpdate) {
				hdr := make([]byte, 9)
				if _, err := io.ReadFull(conn, hdr); err != nil {
					t.Fatalf("reading HTTP/2 frame header: %v", err)
				}
				length := int(hdr[0])<<16 | int(hdr[1])<<8 | int(hdr[2])
				ftype := hdr[3]
				flags := hdr[4]
				streamID := binary.BigEndian.Uint32(hdr[5:9]) & 0x7fffffff
				payload := make([]byte, length)
				if _, err := io.ReadFull(conn, payload); err != nil {
					t.Fatalf("reading HTTP/2 frame payload: %v", err)
				}
				switch ftype {
				case 4: // SETTINGS
					if flags&1 != 0 {
						continue
					}
					for i := 0; i+6 <= len(payload); i += 6 {
						id := binary.BigEndian.Uint16(payload[i : i+2])
						val := binary.BigEndian.Uint32(payload[i+2 : i+6])
						settings[id] = val
					}
					gotSettings = true
				case 8: // WINDOW_UPDATE
					if streamID == 0 && len(payload) == 4 {
						connWindow += binary.BigEndian.Uint32(payload) & 0x7fffffff
						gotWindowUpdate = true
					}
				}
			}

			const (
				settingInitialWindowSize    = 4
				settingEnableConnectProtoID = 8
			)
			if got := settings[settingInitialWindowSize]; got != httpsMaxReceiveBufferPerStream {
				t.Errorf("SETTINGS_INITIAL_WINDOW_SIZE = %d, want %d", got, httpsMaxReceiveBufferPerStream)
			}
			if connWindow != httpsMaxReceiveBufferPerConnection {
				t.Errorf("connection receive window = %d, want %d", connWindow, httpsMaxReceiveBufferPerConnection)
			}
			if v, ok := settings[settingEnableConnectProtoID]; ok && v != 0 {
				t.Errorf("SETTINGS_ENABLE_CONNECT_PROTOCOL = %d, want unset so WebSocket clients negotiate http/1.1", v)
			}
		})
	}
}

func TestHTTP2SSEStreamsEachEventAsWritten(t *testing.T) {
	prevTimeout := *flagResponseHeaderTimeout
	*flagResponseHeaderTimeout = 0
	t.Cleanup(func() { *flagResponseHeaderTimeout = prevTimeout })

	releaseSecond := make(chan struct{})
	upstreamDone := make(chan struct{})
	p := startTestHTTPSProxy(t, http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		defer close(upstreamDone)
		w.Header().Set("Content-Type", "text/event-stream")
		w.Header().Set("Cache-Control", "no-cache")
		flusher, ok := w.(http.Flusher)
		if !ok {
			http.Error(w, "no flusher", http.StatusInternalServerError)
			return
		}
		io.WriteString(w, "data: first\n\n")
		flusher.Flush()

		select {
		case <-releaseSecond:
		case <-r.Context().Done():
			return
		case <-time.After(5 * time.Second):
			return
		}

		io.WriteString(w, "data: second\n\n")
		flusher.Flush()
	}), false)

	c := newH2Client(p.pool)
	defer c.CloseIdleConnections()

	ctx, cancel := context.WithTimeout(context.Background(), 5*time.Second)
	defer cancel()
	req, err := http.NewRequestWithContext(ctx, http.MethodGet, p.url+"/events", nil)
	if err != nil {
		t.Fatal(err)
	}
	resp, err := c.Do(req)
	if err != nil {
		t.Fatal(err)
	}
	defer resp.Body.Close()

	if resp.Proto != "HTTP/2.0" {
		t.Fatalf("Proto = %q, want HTTP/2.0", resp.Proto)
	}

	lines := make(chan string, 8)
	readErr := make(chan error, 1)
	go func() {
		sc := bufio.NewScanner(resp.Body)
		for sc.Scan() {
			if line := sc.Text(); line != "" {
				lines <- line
			}
		}
		readErr <- sc.Err()
		close(lines)
	}()

	select {
	case got := <-lines:
		if got != "data: first" {
			t.Fatalf("first event = %q, want %q", got, "data: first")
		}
	case <-time.After(2 * time.Second):
		t.Fatal("timed out waiting for first SSE event before second event was written")
	}

	close(releaseSecond)

	select {
	case got := <-lines:
		if got != "data: second" {
			t.Fatalf("second event = %q, want %q", got, "data: second")
		}
	case <-time.After(2 * time.Second):
		t.Fatal("timed out waiting for second SSE event")
	}

	if err := <-readErr; err != nil {
		t.Fatalf("reading SSE stream: %v", err)
	}
	<-upstreamDone
}

func TestHTTP2QueryMethodWithJSONBody(t *testing.T) {
	wantBody := `{"filter":{"status":"active","tags":["a","b"]},"limit":25}`
	type upstreamEcho struct {
		Method        string `json:"method"`
		ContentType   string `json:"content_type"`
		ContentLength int64  `json:"content_length"`
		Body          string `json:"body"`
	}

	p := startTestHTTPSProxy(t, http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		body, err := io.ReadAll(r.Body)
		if err != nil {
			http.Error(w, err.Error(), http.StatusBadRequest)
			return
		}
		w.Header().Set("Content-Type", "application/json")
		json.NewEncoder(w).Encode(upstreamEcho{
			Method:        r.Method,
			ContentType:   r.Header.Get("Content-Type"),
			ContentLength: r.ContentLength,
			Body:          string(body),
		})
	}), false)

	c := newH2Client(p.pool)
	defer c.CloseIdleConnections()

	req, err := http.NewRequest("QUERY", p.url+"/search", strings.NewReader(wantBody))
	if err != nil {
		t.Fatal(err)
	}
	req.Header.Set("Content-Type", "application/json")

	resp, err := c.Do(req)
	if err != nil {
		t.Fatal(err)
	}
	defer resp.Body.Close()

	if resp.Proto != "HTTP/2.0" {
		t.Errorf("Proto = %q, want HTTP/2.0", resp.Proto)
	}
	if resp.StatusCode != http.StatusOK {
		t.Fatalf("status = %d, want 200", resp.StatusCode)
	}

	var got upstreamEcho
	if err := json.NewDecoder(resp.Body).Decode(&got); err != nil {
		t.Fatal(err)
	}
	if got.Method != "QUERY" {
		t.Errorf("Method = %q, want QUERY", got.Method)
	}
	if got.ContentType != "application/json" {
		t.Errorf("Content-Type = %q, want application/json", got.ContentType)
	}
	if got.ContentLength != int64(len(wantBody)) {
		t.Errorf("ContentLength = %d, want %d", got.ContentLength, len(wantBody))
	}
	if got.Body != wantBody {
		t.Errorf("Body = %q, want %q", got.Body, wantBody)
	}
}

func TestHTTP2LargeRequestBodyAnd413ByLength(t *testing.T) {
	const (
		bodySize     = 40 << 20 // 40 MiB
		rejectLimit  = 10 << 20 // 10 MiB for the 413 subtest
		chunkPattern = "0123456789abcdef"
	)

	type uploadSummary struct {
		ContentLength    int64    `json:"content_length"`
		HeaderLength     string   `json:"header_length"`
		TransferEncoding []string `json:"transfer_encoding"`
		BytesRead        int64    `json:"bytes_read"`
		SHA256           string   `json:"sha256"`
	}

	p := startTestHTTPSProxy(t, http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		if r.URL.Path == "/limit" {
			if r.ContentLength > rejectLimit {
				http.Error(w, "request body too large", http.StatusRequestEntityTooLarge)
				return
			}
			w.WriteHeader(http.StatusOK)
			return
		}

		h := sha256.New()
		n, err := io.Copy(h, r.Body)
		if err != nil {
			http.Error(w, err.Error(), http.StatusBadRequest)
			return
		}
		json.NewEncoder(w).Encode(uploadSummary{
			ContentLength:    r.ContentLength,
			HeaderLength:     r.Header.Get("Content-Length"),
			TransferEncoding: r.TransferEncoding,
			BytesRead:        n,
			SHA256:           hex.EncodeToString(h.Sum(nil)),
		})
	}), false)

	c := newH2Client(p.pool)
	defer c.CloseIdleConnections()

	t.Run("40MiB_intact_with_content_length", func(t *testing.T) {
		payload := bytes.Repeat([]byte(chunkPattern), bodySize/len(chunkPattern))
		wantSum := sha256.Sum256(payload)
		wantHex := hex.EncodeToString(wantSum[:])

		req, err := http.NewRequest(http.MethodPost, p.url+"/upload", bytes.NewReader(payload))
		if err != nil {
			t.Fatal(err)
		}
		req.ContentLength = int64(len(payload))
		req.Header.Set("Content-Type", "application/octet-stream")

		resp, err := c.Do(req)
		if err != nil {
			t.Fatal(err)
		}
		defer resp.Body.Close()

		if resp.Proto != "HTTP/2.0" {
			t.Errorf("Proto = %q, want HTTP/2.0", resp.Proto)
		}
		if resp.StatusCode != http.StatusOK {
			body, _ := io.ReadAll(resp.Body)
			t.Fatalf("status = %d (%s), want 200", resp.StatusCode, body)
		}

		var got uploadSummary
		if err := json.NewDecoder(resp.Body).Decode(&got); err != nil {
			t.Fatal(err)
		}
		if got.ContentLength != bodySize {
			t.Errorf("upstream ContentLength = %d, want %d", got.ContentLength, bodySize)
		}
		if got.HeaderLength != strconv.Itoa(bodySize) {
			t.Errorf("upstream Content-Length header = %q, want %q", got.HeaderLength, strconv.Itoa(bodySize))
		}
		if len(got.TransferEncoding) != 0 {
			t.Errorf("upstream Transfer-Encoding = %v, want none", got.TransferEncoding)
		}
		if got.BytesRead != bodySize {
			t.Errorf("upstream BytesRead = %d, want %d", got.BytesRead, bodySize)
		}
		if got.SHA256 != wantHex {
			t.Errorf("upstream SHA256 = %s, want %s", got.SHA256, wantHex)
		}
	})

	t.Run("reject_413_by_content_length", func(t *testing.T) {
		body := io.LimitReader(&zeroReader{}, bodySize)
		req, err := http.NewRequest(http.MethodPost, p.url+"/limit", body)
		if err != nil {
			t.Fatal(err)
		}
		req.ContentLength = bodySize

		resp, err := c.Do(req)
		if err != nil {
			t.Fatal(err)
		}
		defer resp.Body.Close()
		io.Copy(io.Discard, resp.Body)

		if resp.Proto != "HTTP/2.0" {
			t.Errorf("Proto = %q, want HTTP/2.0", resp.Proto)
		}
		if resp.StatusCode != http.StatusRequestEntityTooLarge {
			t.Errorf("status = %d, want 413", resp.StatusCode)
		}
	})
}

type zeroReader struct{}

func (*zeroReader) Read(p []byte) (int, error) {
	clear(p)
	return len(p), nil
}

func wsAcceptKey(key string) string {
	const wsGUID = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
	sum := sha1.Sum([]byte(key + wsGUID))
	return base64.StdEncoding.EncodeToString(sum[:])
}

func writeWSFrame(w io.Writer, opcode byte, payload []byte, mask bool) error {
	if len(payload) > 125 {
		return fmt.Errorf("test helper only writes frames <= 125 bytes, got %d", len(payload))
	}
	var hdr [2]byte
	hdr[0] = 0x80 | (opcode & 0x0f)
	hdr[1] = byte(len(payload))
	if mask {
		hdr[1] |= 0x80
	}
	if _, err := w.Write(hdr[:]); err != nil {
		return err
	}
	if mask {
		maskKey := [4]byte{0x37, 0xfa, 0x21, 0x3d}
		if _, err := w.Write(maskKey[:]); err != nil {
			return err
		}
		masked := make([]byte, len(payload))
		for i, b := range payload {
			masked[i] = b ^ maskKey[i%4]
		}
		_, err := w.Write(masked)
		return err
	}
	_, err := w.Write(payload)
	return err
}

func readWSFrame(r io.Reader) (byte, []byte, error) {
	var hdr [2]byte
	if _, err := io.ReadFull(r, hdr[:]); err != nil {
		return 0, nil, err
	}
	opcode := hdr[0] & 0x0f
	masked := hdr[1]&0x80 != 0
	n := int(hdr[1] & 0x7f)
	if n > 125 {
		return 0, nil, fmt.Errorf("unexpected extended payload length code %d", n)
	}
	var maskKey [4]byte
	if masked {
		if _, err := io.ReadFull(r, maskKey[:]); err != nil {
			return 0, nil, err
		}
	}
	payload := make([]byte, n)
	if _, err := io.ReadFull(r, payload); err != nil {
		return 0, nil, err
	}
	if masked {
		for i := range payload {
			payload[i] ^= maskKey[i%4]
		}
	}
	return opcode, payload, nil
}

func TestHTTPSWebSocketUpgrade(t *testing.T) {
	p := startTestHTTPSProxy(t, http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		if r.URL.Path == "/ping" {
			io.WriteString(w, "pong")
			return
		}
		if !strings.EqualFold(r.Header.Get("Upgrade"), "websocket") {
			http.Error(w, "expected websocket upgrade", http.StatusBadRequest)
			return
		}
		key := r.Header.Get("Sec-WebSocket-Key")
		hj, ok := w.(http.Hijacker)
		if !ok {
			http.Error(w, "hijack unsupported", http.StatusInternalServerError)
			return
		}
		conn, rw, err := hj.Hijack()
		if err != nil {
			return
		}
		defer conn.Close()

		fmt.Fprintf(rw, "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: %s\r\n\r\n", wsAcceptKey(key))
		if err := rw.Flush(); err != nil {
			return
		}
		op, msg, err := readWSFrame(rw)
		if err != nil {
			return
		}
		_ = writeWSFrame(rw, op, append([]byte("echo: "), msg...), false)
		_ = rw.Flush()
	}), false)

	// Confirm the same listener actively serves HTTP/2 before upgrading a WebSocket.
	h2Client := newH2Client(p.pool)
	defer h2Client.CloseIdleConnections()
	resp, err := h2Client.Get(p.url + "/ping")
	if err != nil {
		t.Fatal(err)
	}
	resp.Body.Close()
	if resp.Proto != "HTTP/2.0" {
		t.Fatalf("GET /ping Proto = %q, want HTTP/2.0", resp.Proto)
	}

	for _, tc := range []struct {
		name       string
		nextProtos []string
		wantALPN   string
	}{
		{"alpn_http1", []string{"http/1.1"}, "http/1.1"},
		{"no_alpn", nil, ""},
	} {
		t.Run(tc.name, func(t *testing.T) {
			conn, err := tls.Dial("tcp", p.addr, &tls.Config{
				RootCAs:    p.pool,
				NextProtos: tc.nextProtos,
			})
			if err != nil {
				t.Fatal(err)
			}
			defer conn.Close()
			conn.SetDeadline(time.Now().Add(5 * time.Second))

			if got := conn.ConnectionState().NegotiatedProtocol; got != tc.wantALPN {
				t.Fatalf("ALPN = %q, want %q", got, tc.wantALPN)
			}

			key := base64.StdEncoding.EncodeToString([]byte("0123456789abcdef"))
			req := fmt.Sprintf("GET /ws HTTP/1.1\r\nHost: %s\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: %s\r\nSec-WebSocket-Version: 13\r\n\r\n", p.addr, key)
			if _, err := io.WriteString(conn, req); err != nil {
				t.Fatal(err)
			}

			br := bufio.NewReader(conn)
			upResp, err := http.ReadResponse(br, &http.Request{Method: http.MethodGet})
			if err != nil {
				t.Fatal(err)
			}
			if upResp.StatusCode != http.StatusSwitchingProtocols {
				t.Fatalf("upgrade status = %d, want 101", upResp.StatusCode)
			}
			if got, want := upResp.Header.Get("Sec-WebSocket-Accept"), wsAcceptKey(key); got != want {
				t.Fatalf("Sec-WebSocket-Accept = %q, want %q", got, want)
			}

			if err := writeWSFrame(conn, 0x1, []byte("hello through ts-plug"), true); err != nil {
				t.Fatal(err)
			}
			op, got, err := readWSFrame(br)
			if err != nil {
				t.Fatal(err)
			}
			if op != 0x1 {
				t.Errorf("opcode = %d, want 1 (text)", op)
			}
			if string(got) != "echo: hello through ts-plug" {
				t.Errorf("ws payload = %q, want %q", got, "echo: hello through ts-plug")
			}
		})
	}
}
