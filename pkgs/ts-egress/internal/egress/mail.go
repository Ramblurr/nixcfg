package egress

import (
	"bytes"
	"cmp"
	"context"
	"crypto/tls"
	"crypto/x509"
	"errors"
	"fmt"
	"io"
	"log/slog"
	"net"
	"net/netip"
	"strconv"
	"strings"
	"time"

	mailauth "git.outskirtslabs.com/ol/go-mail-auth-injector"

	"github.com/ramblurr/nixcfg/pkgs/ts-egress/internal/policy"
)

// MailRelay serves Mail verdicts. It terminates the client's implicit TLS
// with a leaf from the egress CA, dials the real server by name with
// normal certificate verification, and lets mailauth carry the session
// until a login succeeds. A login's password must be exactly the
// placeholder of a credential that one of the flow's rules lists, and the
// secret goes upstream in its place. After the login both directions are
// spliced untouched.
type MailRelay struct {
	Leaves  *Leaves
	Secrets SecretSource
	// RootCAs verifies upstream servers. Nil means the system roots.
	RootCAs *x509.CertPool
	Audit   *slog.Logger
	// LoginTimeout bounds the TLS handshakes and the session before a
	// login succeeds. Zero means a minute.
	LoginTimeout time.Duration
}

var mailProtocols = map[policy.MailProtocol]mailauth.Protocol{
	policy.MailIMAP: mailauth.IMAP,
	policy.MailSMTP: mailauth.SMTP,
}

// Login refusal reasons, logged on the login audit line.
const (
	reasonNotPlaceholder = "not-a-placeholder"
	reasonMechanism      = "mechanism-not-allowed"
	reasonStartTLS       = "starttls"
	reasonMalformedLogin = "malformed-login"
)

// refusal is why the egress refused a login. Its error is logged and
// never carries a secret.
type refusal struct {
	reason string
	err    error
}

func (r *refusal) Error() string {
	if r.err != nil {
		return r.reason + ": " + r.err.Error()
	}
	return r.reason
}

func (m *MailRelay) Serve(ctx context.Context, caller *Caller, v policy.Mail, reauth Reauthorize, dst netip.AddrPort, client net.Conn, peeked []byte, dial func(*Caller) DialFunc) (up, down int64, err error) {
	cc := &countingConn{Conn: client, r: io.MultiReader(bytes.NewReader(peeked), client)}
	defer func() { up, down = cc.in.Load(), cc.out.Load() }()
	lctx, cancel := context.WithTimeout(ctx, cmp.Or(m.LoginTimeout, time.Minute))
	defer cancel()

	tc := tls.Server(cc, &tls.Config{
		MinVersion: tls.VersionTLS12,
		GetCertificate: func(h *tls.ClientHelloInfo) (*tls.Certificate, error) {
			if policy.NormalizeName(h.ServerName) != v.Name {
				return nil, fmt.Errorf("SNI %q is not %q", h.ServerName, v.Name)
			}
			return m.Leaves.For(v.Name)
		},
	})
	if err := tc.HandshakeContext(lctx); err != nil {
		return 0, 0, fmt.Errorf("client handshake: %w", err)
	}
	// Dial the name the rule matched, never the client's address.
	raw, err := dial(caller)(lctx, "tcp", net.JoinHostPort(v.Name, strconv.Itoa(int(dst.Port()))))
	if err != nil {
		return 0, 0, err
	}
	server := tls.Client(raw, &tls.Config{ServerName: v.Name, RootCAs: m.RootCAs, MinVersion: tls.VersionTLS12})
	defer server.Close()
	if err := server.HandshakeContext(lctx); err != nil {
		return 0, 0, fmt.Errorf("upstream handshake: %w", err)
	}

	l := &mailLogin{m: m, caller: caller, v: v, reauth: reauth, src: addrPort(client.RemoteAddr()), rules: map[string]string{}}
	in := mailauth.Injector{Protocol: mailProtocols[v.Protocol], Lookup: l.lookup}
	res, err := in.Run(lctx, tc, server)
	l.log(res)
	if err != nil {
		if errors.Is(err, io.EOF) {
			return 0, 0, nil
		}
		return 0, 0, err
	}
	if _, err := server.Write(res.FromClient); err != nil {
		return 0, 0, err
	}
	if _, err := tc.Write(res.FromServer); err != nil {
		return 0, 0, err
	}
	stop := context.AfterFunc(ctx, func() {
		_ = tc.Close()
		_ = server.Close()
	})
	defer stop()
	splice(tc, server)
	return 0, 0, nil
}

// mailLogin answers mailauth's lookups for one flow and logs its logins.
type mailLogin struct {
	m      *MailRelay
	caller *Caller
	v      policy.Mail
	reauth Reauthorize
	src    netip.AddrPort
	// rules maps each credential a lookup resolved to the rule that
	// lists it.
	rules map[string]string
}

// lookup resolves password when it is exactly the placeholder of a
// credential that the flow's rules list under the caller's current grants.
func (l *mailLogin) lookup(ctx context.Context, password string) (mailauth.Credential, error) {
	name, ok := strings.CutPrefix(password, policy.PlaceholderPrefix)
	if !ok || name == "" || strings.ContainsFunc(name, func(r rune) bool { return r > 0x7f || !isNameByte(byte(r)) }) {
		return mailauth.Credential{}, &refusal{reason: reasonNotPlaceholder}
	}
	_, now := l.reauth(ctx)
	switch now := now.(type) {
	case policy.Mail:
		if now.Name != l.v.Name || now.Protocol != l.v.Protocol {
			return mailauth.Credential{Name: name}, &refusal{reason: reasonRevoked}
		}
		for _, r := range now.Rules {
			for _, c := range r.Credentials {
				if c.Name != name {
					continue
				}
				l.rules[name] = r.ID
				secret, err := l.m.Secrets.Get(ctx, c.Secret)
				if err != nil {
					return mailauth.Credential{Name: name}, &refusal{reason: reasonSecret, err: err}
				}
				return mailauth.Credential{Name: name, Secret: secret}, nil
			}
		}
		return mailauth.Credential{Name: name}, &refusal{reason: reasonPlaceholderOther}
	case policy.Deny:
		return mailauth.Credential{Name: name}, &refusal{reason: reasonRevoked + ":" + string(now.Reason)}
	}
	return mailauth.Credential{Name: name}, &refusal{reason: reasonRevoked}
}

// log writes one login audit line for each login, and one for a session
// the server authenticated before any login.
func (l *mailLogin) log(res mailauth.Result) {
	if res.Preauthenticated {
		l.line("preauthenticated", "", "", nil)
	}
	for _, a := range res.Attempts {
		reason, err := loginReason(a.Err)
		l.line(a.Outcome.String(), a.Credential, reason, err)
	}
}

func loginReason(err error) (string, error) {
	var r *refusal
	switch {
	case err == nil:
		return "", nil
	case errors.As(err, &r):
		return r.reason, r.err
	case errors.Is(err, mailauth.ErrMechanism):
		return reasonMechanism, nil
	case errors.Is(err, mailauth.ErrStartTLS):
		return reasonStartTLS, nil
	case errors.Is(err, mailauth.ErrMalformedLogin):
		return reasonMalformedLogin, nil
	case errors.Is(err, mailauth.ErrInvalidSecret):
		return reasonSecret, err
	}
	return "", err
}

func (l *mailLogin) line(outcome, credential, reason string, err error) {
	attrs := []slog.Attr{
		slog.String("src", l.src.String()),
		slog.String("node", l.caller.Node),
		slog.Any("tags", l.caller.Tags),
		slog.String("host", l.v.Name),
		slog.String("protocol", string(l.v.Protocol)),
		slog.String("outcome", outcome),
	}
	for _, a := range []struct{ k, v string }{{"rule", l.rules[credential]}, {"credential", credential}, {"reason", reason}} {
		if a.v != "" {
			attrs = append(attrs, slog.String(a.k, a.v))
		}
	}
	if err != nil {
		attrs = append(attrs, slog.String("error", err.Error()))
	}
	l.m.Audit.LogAttrs(context.Background(), slog.LevelInfo, "login", attrs...)
}
