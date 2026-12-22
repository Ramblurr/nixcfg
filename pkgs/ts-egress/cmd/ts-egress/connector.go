package main

import (
	"context"
	"crypto/x509"
	"errors"
	"fmt"
	"log/slog"
	"net"
	"os/user"
	"strconv"

	"github.com/ramblurr/nixcfg/pkgs/ts-egress/internal/connector"
)

type connectorRunner struct {
	ln   net.Listener
	stop context.CancelFunc
	done chan struct{}
}

func lookupPeerUID(username string) (uint32, error) {
	u, err := user.Lookup(username)
	if err != nil {
		return 0, fmt.Errorf("connector peerUser %q: %w", username, err)
	}
	uid, err := strconv.ParseUint(u.Uid, 10, 32)
	if err != nil {
		return 0, fmt.Errorf("connector peerUser %q uid %q: %w", username, u.Uid, err)
	}
	return uint32(uid), nil
}

func startConnector(
	ctx context.Context,
	cfg connectorSettings,
	dial func(context.Context, string, string) (net.Conn, error),
	rootCAs *x509.CertPool,
	audit *slog.Logger,
) (*connectorRunner, error) {
	uid, err := lookupPeerUID(cfg.peerUser)
	if err != nil {
		return nil, err
	}
	ln, err := connector.Listen(cfg.socket)
	if err != nil {
		return nil, err
	}
	connCtx, stop := context.WithCancel(ctx)
	c := &connector.Connector{
		Peer:             connector.PeerUID(uid),
		AuthorizeSocket:  cfg.authorizeSocket,
		AuthorizeTimeout: cfg.authorizeTimeout,
		MaxConnections:   cfg.maxConnections,
		Dial:             dial,
		RootCAs:          rootCAs,
		Audit:            audit,
	}
	r := &connectorRunner{ln: ln, stop: stop, done: make(chan struct{})}
	go func() {
		defer close(r.done)
		if err := c.Serve(connCtx, ln); err != nil {
			slog.Error("connector listener stopped", "socket", cfg.socket, "err", err)
		}
	}()
	return r, nil
}

func (r *connectorRunner) Close() error {
	r.stop()
	err := r.ln.Close()
	<-r.done
	if errors.Is(err, net.ErrClosed) {
		return nil
	}
	return err
}
