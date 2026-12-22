package main

// A local listener for one tailnet peer: a client sends a plain origin-form
// request, and ts-plug sends it to https://<peer>:443 as this node. The
// client chooses only the method, path, query, headers and body.

import (
	"context"
	"crypto/tls"
	"crypto/x509"
	"errors"
	"fmt"
	"log/slog"
	"net"
	"net/http"
	"net/http/httputil"
	"net/netip"
	"strings"
	"time"

	"tailscale.com/ipn/ipnstate"
	"tailscale.com/util/dnsname"
)

// peerHTTPS is where a -peer-https-listen request goes: the one peer whose
// MagicDNS name is name, on port 443, over TLS verified for that name.
type peerHTTPS struct {
	name   string // FQDN without the trailing dot: TLS server name and Host
	status func(context.Context) (*ipnstate.Status, error)
	dial   netstackDial
	roots  *x509.CertPool // nil means the system roots
}

const peerHTTPSPort = 443

// parsePeerHTTPS checks -peer-https and -peer-https-listen, which go
// together.
func parsePeerHTTPS(name, listen string) error {
	switch {
	case name == "" && listen == "":
		return nil
	case name == "" || listen == "":
		return errors.New("-peer-https and -peer-https-listen go together")
	}
	if !strings.HasPrefix(listen, "unix:") {
		return fmt.Errorf("-peer-https-listen %q: want unix:<absolute path>", listen)
	}
	_, ipErr := netip.ParseAddr(name)
	if ipErr == nil || !strings.Contains(name, ".") || strings.HasSuffix(name, ".") || dnsname.ValidHostname(name) != nil {
		return fmt.Errorf("-peer-https %q: want the peer's MagicDNS name, such as app.example.ts.net", name)
	}
	return nil
}

// peerAddr returns a Tailscale IP of the peer named name in the netmap.
// Only an exact MagicDNS name matches: no short name, no host DNS.
func peerAddr(st *ipnstate.Status, name string) (netip.Addr, error) {
	for _, peer := range st.Peer {
		if strings.EqualFold(strings.TrimSuffix(peer.DNSName, "."), name) && len(peer.TailscaleIPs) > 0 {
			return peer.TailscaleIPs[0], nil
		}
	}
	return netip.Addr{}, fmt.Errorf("%s is not in the current netmap", name)
}

// dialPeer ignores addr, which Rewrite always makes the peer's name.
func (p *peerHTTPS) dialPeer(ctx context.Context, _, _ string) (net.Conn, error) {
	st, err := p.status(ctx)
	if err != nil {
		return nil, err
	}
	ip, err := peerAddr(st, p.name)
	if err != nil {
		return nil, err
	}
	return p.dial(ctx, "tcp", netip.AddrPortFrom(ip, peerHTTPSPort))
}

func (p *peerHTTPS) handler() http.Handler {
	proxy := &httputil.ReverseProxy{
		Rewrite: func(pr *httputil.ProxyRequest) {
			pr.Out.URL.Scheme = "https"
			pr.Out.URL.Host = p.name
			pr.Out.Host = p.name
		},
		Transport: &http.Transport{
			DialContext: p.dialPeer,
			TLSClientConfig: &tls.Config{
				ServerName: p.name,
				RootCAs:    p.roots,
				MinVersion: tls.VersionTLS12,
			},
			TLSHandshakeTimeout: 10 * time.Second,
		},
		ErrorHandler: func(w http.ResponseWriter, r *http.Request, err error) {
			slog.Warn("peer HTTPS request failed", slog.String("peer", p.name), slog.Any("error", err))
			http.Error(w, "peer unreachable", http.StatusBadGateway)
		},
	}
	return http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		if r.Method == http.MethodConnect || !strings.HasPrefix(r.RequestURI, "/") {
			http.Error(w, "send an origin-form request; the destination is fixed", http.StatusBadRequest)
			return
		}
		proxy.ServeHTTP(w, r)
	})
}

func startPeerHTTPS(p *peerHTTPS, listen string, fail func(error)) error {
	ln, err := listenLocal(listen)
	if err != nil {
		return fmt.Errorf("listen for -peer-https on %s: %w", listen, err)
	}
	server := &http.Server{Handler: p.handler()}
	go func() {
		fail(fmt.Errorf("peer HTTPS listener stopped: %w", server.Serve(ln)))
	}()
	slog.Info("peer HTTPS listening", slog.String("local", ln.Addr().String()), slog.String("peer", p.name))
	return nil
}
