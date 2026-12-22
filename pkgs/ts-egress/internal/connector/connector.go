// Package connector serves household Swamp's Google Calendar requests on a
// local socket (connector-transport/1). Each request names one operation
// from a fixed table and the broker's opaque IDs. The connector checks it
// against that operation, asks the broker's authorization socket for a
// bearer for that request alone, sends it to www.googleapis.com and answers
// through a closed projection of Google's response. It is not a proxy: the
// destination, paths and headers are fixed here, and it holds no account
// state.
package connector

import (
	"bufio"
	"cmp"
	"context"
	"crypto/tls"
	"crypto/x509"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"log/slog"
	"net"
	"net/http"
	"sync"
	"time"
)

const (
	// DefaultMaxConnections bounds concurrent connections handled by Serve
	// when Connector.MaxConnections is not set.
	DefaultMaxConnections = 16

	requestTimeout  = 5 * time.Second
	upstreamTimeout = 30 * time.Second
	writeTimeout    = 10 * time.Second
	lingerTimeout   = time.Second
)

// Connector answers one request per connection. The zero value refuses
// every peer and every upstream dial.
type Connector struct {
	// Peer reports whether conn comes from the one user the socket serves.
	// Nil refuses everyone.
	Peer func(conn net.Conn) bool
	// AuthorizeSocket is the broker's authorization socket.
	AuthorizeSocket string
	// AuthorizeTimeout bounds one authorization from dial to answer. Zero
	// means two seconds.
	AuthorizeTimeout time.Duration
	// MaxConnections bounds concurrent connections served by Serve. Zero or
	// negative means DefaultMaxConnections.
	MaxConnections int
	// Dial opens the TCP connection to www.googleapis.com:443. Nil refuses
	// every upstream dial.
	Dial func(ctx context.Context, network, address string) (net.Conn, error)
	// RootCAs verifies Google. Nil means the system roots.
	RootCAs *x509.CertPool
	Audit   *slog.Logger

	once      sync.Once
	transport *http.Transport
	now       func() time.Time
}

// Serve answers connections accepted from ln until ln is closed or ctx ends,
// enforcing MaxConnections and waiting for in-flight connections before
// returning.
func (c *Connector) Serve(ctx context.Context, ln net.Listener) error {
	limit := c.MaxConnections
	if limit <= 0 {
		limit = DefaultMaxConnections
	}
	sem := make(chan struct{}, limit)
	stopAccept := context.AfterFunc(ctx, func() { _ = ln.Close() })
	defer stopAccept()
	defer ln.Close()

	var wg sync.WaitGroup
	defer func() {
		wg.Wait()
		if c.transport != nil {
			c.transport.CloseIdleConnections()
		}
	}()

	for {
		conn, err := ln.Accept()
		if err != nil {
			if ctx.Err() != nil || errors.Is(err, net.ErrClosed) {
				return nil
			}
			var ne net.Error
			if errors.As(err, &ne) && ne.Timeout() {
				continue
			}
			return err
		}
		select {
		case sem <- struct{}{}:
		default:
			_ = conn.Close()
			slog.Warn("connector connection limit reached, closing connection", "limit", limit)
			continue
		}
		wg.Add(1)
		go func() {
			defer wg.Done()
			defer func() { <-sem }()
			stopConn := context.AfterFunc(ctx, func() { _ = conn.Close() })
			defer stopConn()
			c.ServeConn(ctx, conn)
		}()
	}
}

// ServeConn answers the one request on conn and closes it.
func (c *Connector) ServeConn(ctx context.Context, conn net.Conn) {
	defer conn.Close()
	r, cl := c.handle(ctx, conn)
	c.audit(cl, r)
	_ = conn.SetWriteDeadline(time.Now().Add(writeTimeout))
	if writeReply(conn, r) == nil {
		linger(conn)
	}
}

func (c *Connector) handle(ctx context.Context, conn net.Conn) (reply, *call) {
	if c.Peer == nil || !c.Peer(conn) {
		return refused(403, 0, refusePeer), nil
	}
	_ = conn.SetReadDeadline(time.Now().Add(requestTimeout))
	br := bufio.NewReaderSize(conn, maxHead)
	h, err := readHead(br)
	if err != nil {
		return refused(403, 0, refuseHeader), nil
	}
	cl, reason := h.check(br)
	if reason != "" {
		return refused(403, 0, reason), nil
	}
	g, deny, err := authorize(ctx, c.AuthorizeSocket, cmp.Or(c.AuthorizeTimeout, 2*time.Second), cl, c.now)
	switch {
	case err != nil:
		return refused(503, 0, "broker-unavailable"), cl
	case deny == "busy" || deny == "unavailable" || deny == "timeout":
		return refused(503, 0, "broker-"+deny), cl
	case deny != "":
		return refused(403, 0, "broker-"+deny), cl
	}
	ctx, cancel := context.WithTimeout(ctx, upstreamTimeout)
	defer cancel()
	return forward(c.roundTripper(), outbound(ctx, cl, g), cl, g), cl
}

func (c *Connector) roundTripper() http.RoundTripper {
	c.once.Do(func() {
		dial := c.Dial
		c.transport = &http.Transport{
			DialContext: func(ctx context.Context, network, address string) (net.Conn, error) {
				if address != googleHost+":443" {
					return nil, fmt.Errorf("refusing to dial %s", address)
				}
				if dial == nil {
					return nil, errors.New("connector dialer is not configured")
				}
				return dial(ctx, network, address)
			},
			TLSClientConfig:        &tls.Config{ServerName: googleHost, RootCAs: c.RootCAs, MinVersion: tls.VersionTLS12},
			TLSHandshakeTimeout:    10 * time.Second,
			DisableKeepAlives:      true,
			DisableCompression:     true,
			MaxResponseHeaderBytes: 64 << 10,
		}
	})
	return c.transport
}

// audit writes one line per request. A request refused before the broker
// gets status and reason only, since its binding headers are unchecked
// caller text (D12).
func (c *Connector) audit(cl *call, r reply) {
	if c.Audit == nil {
		return
	}
	attrs := []slog.Attr{slog.Int("status", r.status), orNull("reason", r.reason, r.reason != "")}
	if cl != nil {
		attrs = append(attrs,
			slog.String("operation", cl.op.name),
			slog.String("definition", cl.definition.Name),
			slog.String("member", cl.member),
			slog.String("accountId", cl.account),
			orNull("calendarId", cl.calendar, cl.calendar != ""),
			orNull("upstream", r.upstream, r.upstream != 0),
		)
	}
	c.Audit.LogAttrs(context.Background(), slog.LevelInfo, "connector", attrs...)
}

func orNull(key string, v any, ok bool) slog.Attr {
	if !ok {
		v = nil
	}
	return slog.Any(key, v)
}

func writeReply(w io.Writer, r reply) error {
	body := r.body
	if r.reason != "" {
		body, _ = json.Marshal(map[string]string{"error": r.reason})
	}
	bw := bufio.NewWriter(w)
	fmt.Fprintf(bw, "HTTP/1.1 %d %s\r\nContent-Type: application/json\r\n", r.status, http.StatusText(r.status))
	if r.etag != "" {
		fmt.Fprintf(bw, "ETag: %s\r\n", r.etag)
	}
	fmt.Fprintf(bw, "Content-Length: %d\r\nConnection: close\r\n\r\n", len(body))
	bw.Write(body)
	return bw.Flush()
}

// linger half-closes conn and reads what the client still sends, so a
// refusal that came before the body is read is not lost to a reset.
func linger(conn net.Conn) {
	cw, ok := conn.(interface{ CloseWrite() error })
	if !ok || cw.CloseWrite() != nil {
		return
	}
	_ = conn.SetReadDeadline(time.Now().Add(lingerTimeout))
	_, _ = io.Copy(io.Discard, io.LimitReader(conn, maxHead+maxRequestBody))
}
