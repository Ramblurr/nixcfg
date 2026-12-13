package egress

import (
	"bufio"
	"context"
	"crypto/tls"
	"crypto/x509"
	"encoding/base64"
	"errors"
	"io"
	"log/slog"
	"net"
	"net/netip"
	"strings"
	"sync"
	"testing"
	"time"

	"github.com/ramblurr/nixcfg/pkgs/ts-egress/internal/policy"
)

const mailSecret = "real-mail-secret"

var mailPlaceholder = policy.PlaceholderPrefix + "MAIL"

// fakeMail is an implicit-TLS IMAP or SMTP server. It accepts a login
// with mailSecret, then echoes every byte back.
type fakeMail struct {
	addr string
	mu   sync.Mutex
	// logins holds the password of each login, in order.
	logins []string
	// post holds the bytes received after the login.
	post []byte
}

func (f *fakeMail) seen() ([]string, string) {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]string(nil), f.logins...), string(f.post)
}

// startFakeMail serves proto for name with a leaf from leaves.
func startFakeMail(t *testing.T, proto policy.MailProtocol, name string, leaves *Leaves) *fakeMail {
	t.Helper()
	ln, err := tls.Listen("tcp", "127.0.0.1:0", &tls.Config{
		GetCertificate: func(*tls.ClientHelloInfo) (*tls.Certificate, error) { return leaves.For(name) },
	})
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { _ = ln.Close() })
	f := &fakeMail{addr: ln.Addr().String()}
	go func() {
		for {
			c, err := ln.Accept()
			if err != nil {
				return
			}
			go f.serve(c, proto)
		}
	}()
	return f
}

func (f *fakeMail) serve(c net.Conn, proto policy.MailProtocol) {
	defer c.Close()
	r := bufio.NewReader(c)
	say := func(s string) { _, _ = io.WriteString(c, s) }
	login := func(pass string) bool {
		f.mu.Lock()
		defer f.mu.Unlock()
		f.logins = append(f.logins, pass)
		return pass == mailSecret
	}
	plain := func(b64 string) bool {
		raw, _ := base64.StdEncoding.DecodeString(b64)
		parts := strings.Split(string(raw), "\x00")
		return len(parts) == 3 && login(parts[2])
	}
	if proto == policy.MailIMAP {
		say("* OK fake IMAP\r\n")
	} else {
		say("220 fake ESMTP\r\n")
	}
	for {
		line, err := r.ReadString('\n')
		if err != nil {
			return
		}
		fields := strings.Fields(line)
		ok := false
		switch {
		case proto == policy.MailIMAP && len(fields) == 4 && fields[1] == "LOGIN":
			ok = login(strings.Trim(fields[3], `"`))
			if !ok {
				say(fields[0] + " NO [AUTHENTICATIONFAILED] bad\r\n")
			}
		case proto == policy.MailIMAP && len(fields) >= 2:
			say(fields[0] + " OK done\r\n")
		case proto == policy.MailSMTP && len(fields) == 3 && fields[0] == "AUTH" && fields[1] == "PLAIN":
			ok = plain(fields[2])
			if !ok {
				say("535 5.7.8 bad\r\n")
			}
		case proto == policy.MailSMTP && len(fields) > 0 && fields[0] == "EHLO":
			say("250-fake\r\n250 AUTH PLAIN LOGIN\r\n")
		case proto == policy.MailSMTP:
			say("250 2.0.0 OK\r\n")
		}
		if !ok {
			continue
		}
		if proto == policy.MailIMAP {
			say(fields[0] + " OK logged in\r\n")
		} else {
			say("235 2.7.0 ok\r\n")
		}
		buf := make([]byte, 4096)
		for {
			n, err := r.Read(buf)
			f.mu.Lock()
			f.post = append(f.post, buf[:n]...)
			f.mu.Unlock()
			_, _ = c.Write(buf[:n])
			if err != nil {
				return
			}
		}
	}
}

func mailRule(proto policy.MailProtocol) *policy.MailRule {
	return &policy.MailRule{
		ID:       "g0.mail0",
		Protocol: proto,
		Credentials: []policy.MailCredential{
			{Name: "MAIL", Secret: policy.SecretRef{Scheme: policy.SecretLiteral, Ref: mailSecret}},
		},
	}
}

// mailHarness runs one MailRelay flow for each client connection.
type mailHarness struct {
	addr     string
	roots    *x509.CertPool // the egress CA, which tenants trust
	upstream *fakeMail
	audit    *auditBuf
	errs     chan error
	mu       sync.Mutex
	verdict  policy.Verdict
}

func newMailHarness(t *testing.T, proto policy.MailProtocol, opts ...func(*MailRelay)) *mailHarness {
	t.Helper()
	const name = "mail.test"
	leaves, roots := testCA(t)
	upLeaves, upRoots := testCA(t)
	h := &mailHarness{
		roots:    roots,
		upstream: startFakeMail(t, proto, name, upLeaves),
		audit:    &auditBuf{},
		errs:     make(chan error, 8),
	}
	v := policy.Mail{Rules: []*policy.MailRule{mailRule(proto)}, Name: name, Protocol: proto}
	h.verdict = v
	m := &MailRelay{Leaves: leaves, Secrets: fakeSecrets{}, RootCAs: upRoots, Audit: slog.New(slog.NewJSONHandler(h.audit, nil)), LoginTimeout: 5 * time.Second}
	for _, o := range opts {
		o(m)
	}
	caller := &Caller{Node: "alice", Tags: []string{"tag:t3-alice"}}
	reauth := func(context.Context) (*Caller, policy.Verdict) {
		h.mu.Lock()
		defer h.mu.Unlock()
		return caller, h.verdict
	}
	dial := func(*Caller) DialFunc {
		return func(ctx context.Context, network, address string) (net.Conn, error) {
			if address != name+":993" {
				return nil, errors.New("unexpected upstream " + address)
			}
			return (&net.Dialer{}).DialContext(ctx, network, h.upstream.addr)
		}
	}
	ln, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { _ = ln.Close() })
	h.addr = ln.Addr().String()
	go func() {
		for {
			c, err := ln.Accept()
			if err != nil {
				return
			}
			go func() {
				defer c.Close()
				_, _, err := m.Serve(context.Background(), caller, v, reauth, netip.MustParseAddrPort("192.0.2.1:993"), c, nil, dial)
				h.errs <- err
			}()
		}
	}()
	return h
}

func (h *mailHarness) setVerdict(v policy.Verdict) {
	h.mu.Lock()
	defer h.mu.Unlock()
	h.verdict = v
}

// session is a tenant's connection through the relay.
type session struct {
	t *testing.T
	c *tls.Conn
	r *bufio.Reader
}

func (h *mailHarness) dial(t *testing.T) *session {
	t.Helper()
	raw, err := net.Dial("tcp", h.addr)
	if err != nil {
		t.Fatal(err)
	}
	return newSession(t, raw, h.roots, "mail.test")
}

// newSession starts implicit TLS to name over raw.
func newSession(t *testing.T, raw net.Conn, roots *x509.CertPool, name string) *session {
	t.Helper()
	c := tls.Client(raw, &tls.Config{RootCAs: roots, ServerName: name})
	t.Cleanup(func() { _ = c.Close() })
	_ = c.SetDeadline(time.Now().Add(10 * time.Second))
	return &session{t: t, c: c, r: bufio.NewReader(c)}
}

func (s *session) send(line string) {
	s.t.Helper()
	if _, err := io.WriteString(s.c, line); err != nil {
		s.t.Fatal(err)
	}
}

// expect reads one line and checks that it starts with want.
func (s *session) expect(want string) {
	s.t.Helper()
	line, err := s.r.ReadString('\n')
	if err != nil || !strings.HasPrefix(line, want) {
		s.t.Fatalf("got %q (%v), want a line starting %q", line, err, want)
	}
}

// echo sends msg after the login and checks that it comes back unchanged.
func (s *session) echo(msg string) {
	s.t.Helper()
	s.send(msg)
	got := make([]byte, len(msg))
	if _, err := io.ReadFull(s.r, got); err != nil || string(got) != msg {
		s.t.Fatalf("echo = %q (%v), want %q", got, err, msg)
	}
}

func b64(s string) string { return base64.StdEncoding.EncodeToString([]byte(s)) }

func TestMailSwapsThePlaceholder(t *testing.T) {
	post := "a2 SELECT INBOX\r\n\x00\xff binary after the login\r\n"
	t.Run("imap", func(t *testing.T) {
		h := newMailHarness(t, policy.MailIMAP)
		s := h.dial(t)
		s.expect("* OK fake IMAP")
		s.send("a1 LOGIN casey " + mailPlaceholder + "\r\n")
		s.expect("a1 OK logged in")
		s.echo(post)
		checkSwap(t, h, post)
	})
	t.Run("smtp", func(t *testing.T) {
		h := newMailHarness(t, policy.MailSMTP)
		s := h.dial(t)
		s.expect("220 fake")
		s.send("EHLO tenant\r\n")
		s.expect("250-fake")
		s.expect("250 AUTH")
		s.send("AUTH PLAIN " + b64("\x00casey\x00"+mailPlaceholder) + "\r\n")
		s.expect("235 ")
		s.echo(post)
		checkSwap(t, h, post)
	})
}

func checkSwap(t *testing.T, h *mailHarness, post string) {
	t.Helper()
	logins, got := h.upstream.seen()
	if len(logins) != 1 || logins[0] != mailSecret {
		t.Errorf("upstream logins = %q", logins)
	}
	if got != post {
		t.Errorf("upstream got %q after the login, want %q", got, post)
	}
	line := loginLine(t, h.audit)
	if line["outcome"] != "accepted" || line["credential"] != "MAIL" || line["rule"] != "g0.mail0" || line["node"] != "alice" {
		t.Errorf("login audit line = %v", line)
	}
	if strings.Contains(h.audit.buf.String(), mailSecret) {
		t.Error("the audit log carries the secret")
	}
}

func loginLine(t *testing.T, ab *auditBuf) map[string]any {
	t.Helper()
	for deadline := time.Now().Add(3 * time.Second); time.Now().Before(deadline); time.Sleep(10 * time.Millisecond) {
		for _, l := range ab.lines(t) {
			if l["msg"] == "login" {
				return l
			}
		}
	}
	t.Fatal("no login audit line")
	return nil
}

func TestMailRefusesWithoutAnUpstreamLogin(t *testing.T) {
	for _, tc := range []struct {
		name, send, reply, reason string
		deny                      bool
	}{
		{"not a placeholder", "a1 LOGIN casey hunter2\r\n", "a1 NO [AUTHENTICATIONFAILED]", reasonNotPlaceholder, false},
		{"a placeholder with a suffix", "a1 LOGIN casey " + mailPlaceholder + "X\r\n", "a1 NO [AUTHENTICATIONFAILED]", reasonPlaceholderOther, false},
		{"a placeholder the rule does not list", "a1 LOGIN casey " + policy.PlaceholderPrefix + "OTHER\r\n", "a1 NO [AUTHENTICATIONFAILED]", reasonPlaceholderOther, false},
		{"a revoked grant", "a1 LOGIN casey " + mailPlaceholder + "\r\n", "a1 NO [AUTHENTICATIONFAILED]", reasonRevoked + ":" + string(policy.ReasonNoRule), true},
		{"another mechanism", "a1 AUTHENTICATE XOAUTH2 dG9rZW4=\r\n", "a1 NO", reasonMechanism, false},
		{"starttls", "a1 STARTTLS\r\n", "a1 NO", reasonStartTLS, false},
	} {
		t.Run(tc.name, func(t *testing.T) {
			h := newMailHarness(t, policy.MailIMAP)
			if tc.deny {
				h.setVerdict(policy.Deny{Reason: policy.ReasonNoRule})
			}
			s := h.dial(t)
			s.expect("* OK fake IMAP")
			s.send(tc.send)
			s.expect(tc.reply)
			// The login lines are written when the login phase ends.
			_ = s.c.Close()
			if logins, _ := h.upstream.seen(); len(logins) != 0 {
				t.Errorf("upstream got logins %q", logins)
			}
			if line := loginLine(t, h.audit); line["outcome"] != "refused" || line["reason"] != tc.reason {
				t.Errorf("login audit line = %v, want reason %s", line, tc.reason)
			}
		})
	}
}

func TestMailFailsClosedWithoutTheSecret(t *testing.T) {
	h := newMailHarness(t, policy.MailIMAP, func(m *MailRelay) { m.Secrets = fakeSecrets{err: errors.New("connect down")} })
	s := h.dial(t)
	s.expect("* OK fake IMAP")
	s.send("a1 LOGIN casey " + mailPlaceholder + "\r\n")
	s.expect("a1 NO [AUTHENTICATIONFAILED]")
	_ = s.c.Close()
	if logins, _ := h.upstream.seen(); len(logins) != 0 {
		t.Errorf("upstream got logins %q", logins)
	}
	if line := loginLine(t, h.audit); line["reason"] != reasonSecret || line["error"] != "connect down" {
		t.Errorf("login audit line = %v", line)
	}
}

func TestMailVerifiesTheUpstream(t *testing.T) {
	h := newMailHarness(t, policy.MailIMAP, func(m *MailRelay) { m.RootCAs = x509.NewCertPool() })
	s := h.dial(t)
	if line, err := s.r.ReadString('\n'); err == nil {
		t.Fatalf("an unverified upstream greeted: %q", line)
	}
	var verr *tls.CertificateVerificationError
	if err := <-h.errs; !errors.As(err, &verr) {
		t.Fatalf("Serve = %v, want a verification error", err)
	}
}
