package egress

import (
	"context"
	"errors"
	"net"
	"net/netip"
	"testing"
	"time"

	"golang.org/x/net/dns/dnsmessage"

	"github.com/ramblurr/nixcfg/pkgs/ts-egress/internal/policy"
)

func buildSyntheticDNS(t *testing.T, hdr dnsmessage.Header, q dnsmessage.Question, answers, authorities []dnsmessage.Resource, opts int, extraAdditional bool) []byte {
	t.Helper()
	b := dnsmessage.NewBuilder(nil, hdr)
	if err := b.StartQuestions(); err != nil {
		t.Fatal(err)
	}
	if q.Name.Length > 0 {
		if err := b.Question(q); err != nil {
			t.Fatal(err)
		}
	}
	if len(answers) > 0 {
		if err := b.StartAnswers(); err != nil {
			t.Fatal(err)
		}
		for _, r := range answers {
			a := r.Body.(*dnsmessage.AResource)
			if err := b.AResource(r.Header, *a); err != nil {
				t.Fatal(err)
			}
		}
	}
	if len(authorities) > 0 {
		if err := b.StartAuthorities(); err != nil {
			t.Fatal(err)
		}
		for _, r := range authorities {
			a := r.Body.(*dnsmessage.AResource)
			if err := b.AResource(r.Header, *a); err != nil {
				t.Fatal(err)
			}
		}
	}
	if opts > 0 || extraAdditional {
		if err := b.StartAdditionals(); err != nil {
			t.Fatal(err)
		}
		for range opts {
			var rh dnsmessage.ResourceHeader
			if err := rh.SetEDNS0(1232, dnsmessage.RCodeSuccess, true); err != nil {
				t.Fatal(err)
			}
			opt := dnsmessage.OPTResource{
				Options: []dnsmessage.Option{{Code: 10, Data: []byte{1, 2, 3, 4, 5, 6, 7, 8}}},
			}
			if err := b.OPTResource(rh, opt); err != nil {
				t.Fatal(err)
			}
		}
		if extraAdditional {
			if err := b.AResource(dnsmessage.ResourceHeader{
				Name:  dnsmessage.MustNewName("public.example.org."),
				Class: dnsmessage.ClassINET,
				TTL:   60,
			}, dnsmessage.AResource{A: [4]byte{140, 82, 112, 3}}); err != nil {
				t.Fatal(err)
			}
		}
	}
	raw, err := b.Finish()
	if err != nil {
		t.Fatal(err)
	}
	return raw
}

func TestDNSRelayRestrictsToOrdinaryQueries(t *testing.T) {
	resolver, calls := fakeDualResolver(t, map[string]netip.Addr{
		"public.example.org.": netip.MustParseAddr("140.82.112.3"),
		"ipv6.example.org.":   netip.MustParseAddr("2606:2800:220:1:248:1893:25c8:1946"),
	})
	s, _ := newServer(whoWith(pilotWildcardGrant), resolver)
	src := netip.MustParseAddrPort("100.100.1.1:5353")
	dst := netip.MustParseAddrPort("1.1.1.1:53")

	pubQ := dnsmessage.Question{
		Name:  dnsmessage.MustNewName("public.example.org."),
		Type:  dnsmessage.TypeA,
		Class: dnsmessage.ClassINET,
	}
	sampleRR := dnsmessage.Resource{
		Header: dnsmessage.ResourceHeader{
			Name:  dnsmessage.MustNewName("public.example.org."),
			Class: dnsmessage.ClassINET,
			TTL:   60,
		},
		Body: &dnsmessage.AResource{A: [4]byte{140, 82, 112, 3}},
	}

	rejected := map[string][]byte{
		"opcode iquery": buildSyntheticDNS(t, dnsmessage.Header{ID: 1, OpCode: 1, RecursionDesired: true}, pubQ, nil, nil, 0, false),
		"opcode status": buildSyntheticDNS(t, dnsmessage.Header{ID: 2, OpCode: 2}, dnsmessage.Question{}, nil, nil, 0, false),
		"opcode notify": buildSyntheticDNS(t, dnsmessage.Header{ID: 3, OpCode: 4}, dnsmessage.Question{
			Name: dnsmessage.MustNewName("public.example.org."), Type: dnsmessage.TypeSOA, Class: dnsmessage.ClassINET,
		}, nil, nil, 0, false),
		"opcode update": buildSyntheticDNS(t, dnsmessage.Header{ID: 4, OpCode: 5}, dnsmessage.Question{
			Name: dnsmessage.MustNewName("public.example.org."), Type: dnsmessage.TypeSOA, Class: dnsmessage.ClassINET,
		}, nil, []dnsmessage.Resource{sampleRR}, 0, false),
		"opcode dso":          buildSyntheticDNS(t, dnsmessage.Header{ID: 5, OpCode: 6}, pubQ, nil, nil, 0, false),
		"response bit set":    buildSyntheticDNS(t, dnsmessage.Header{ID: 6, Response: true}, pubQ, nil, nil, 0, false),
		"authoritative flag":  buildSyntheticDNS(t, dnsmessage.Header{ID: 7, Authoritative: true}, pubQ, nil, nil, 0, false),
		"truncated flag":      buildSyntheticDNS(t, dnsmessage.Header{ID: 8, Truncated: true}, pubQ, nil, nil, 0, false),
		"recursion available": buildSyntheticDNS(t, dnsmessage.Header{ID: 9, RecursionAvailable: true}, pubQ, nil, nil, 0, false),
		"nonzero rcode":       buildSyntheticDNS(t, dnsmessage.Header{ID: 10, RCode: dnsmessage.RCodeFormatError}, pubQ, nil, nil, 0, false),
		"answer section":      buildSyntheticDNS(t, dnsmessage.Header{ID: 11, RecursionDesired: true}, pubQ, []dnsmessage.Resource{sampleRR}, nil, 0, false),
		"authority section":   buildSyntheticDNS(t, dnsmessage.Header{ID: 12, RecursionDesired: true}, pubQ, nil, []dnsmessage.Resource{sampleRR}, 0, false),
		"non-opt additional":  buildSyntheticDNS(t, dnsmessage.Header{ID: 13, RecursionDesired: true}, pubQ, nil, nil, 0, true),
		"two opt additionals": buildSyntheticDNS(t, dnsmessage.Header{ID: 14, RecursionDesired: true}, pubQ, nil, nil, 2, false),
		"chaos class query":   buildSyntheticDNS(t, dnsmessage.Header{ID: 15, RecursionDesired: true}, dnsmessage.Question{Name: dnsmessage.MustNewName("version.bind."), Type: dnsmessage.TypeTXT, Class: dnsmessage.ClassCHAOS}, nil, nil, 0, false),
		"axfr zone transfer":  buildSyntheticDNS(t, dnsmessage.Header{ID: 16, RecursionDesired: true}, dnsmessage.Question{Name: dnsmessage.MustNewName("public.example.org."), Type: dnsTypeAXFR, Class: dnsmessage.ClassINET}, nil, nil, 0, false),
		"ixfr zone transfer":  buildSyntheticDNS(t, dnsmessage.Header{ID: 17, RecursionDesired: true}, dnsmessage.Question{Name: dnsmessage.MustNewName("public.example.org."), Type: dnsTypeIXFR, Class: dnsmessage.ClassINET}, nil, nil, 0, false),
		"opt pseudo qtype":    buildSyntheticDNS(t, dnsmessage.Header{ID: 18, RecursionDesired: true}, dnsmessage.Question{Name: dnsmessage.MustNewName("public.example.org."), Type: dnsmessage.TypeOPT, Class: dnsmessage.ClassINET}, nil, nil, 0, false),
		"tsig meta qtype":     buildSyntheticDNS(t, dnsmessage.Header{ID: 19, RecursionDesired: true}, dnsmessage.Question{Name: dnsmessage.MustNewName("public.example.org."), Type: dnsTypeTSIG, Class: dnsmessage.ClassINET}, nil, nil, 0, false),
	}

	for name, msg := range rejected {
		for _, proto := range []policy.Proto{policy.UDP, policy.TCP} {
			t.Run(name+"/"+string(proto), func(t *testing.T) {
				rec := &record{start: time.Now(), proto: proto, src: src, dst: dst}
				resp, err := s.answerDNS(context.Background(), rec, string(proto), msg)
				if resp != nil || !errors.Is(err, errBadQuery) {
					t.Fatalf("answerDNS = (%v, %v), want (nil, errBadQuery)", resp, err)
				}
			})
		}
	}
	if calls.Load() != 0 {
		t.Fatalf("rejected DNS messages dispatched %d upstream calls, want 0", calls.Load())
	}

	runPipeTCP(t, s, "1.1.1.1:53", func(c net.Conn) {
		_ = c.SetDeadline(time.Now().Add(2 * time.Second))
		if err := writeTCPMsg(c, rejected["opcode update"]); err != nil {
			t.Fatal(err)
		}
		if resp, err := readTCPMsg(c); err == nil {
			t.Fatalf("expected TCP close on UPDATE opcode, got response %x", resp)
		}
	})
	if calls.Load() != 0 {
		t.Fatalf("TCP UPDATE dispatched %d upstream calls, want 0", calls.Load())
	}

	allowed := []struct {
		name  string
		proto policy.Proto
		msg   []byte
	}{
		{
			"plain A udp",
			policy.UDP,
			buildSyntheticDNS(t, dnsmessage.Header{ID: 101, RecursionDesired: true}, pubQ, nil, nil, 0, false),
		},
		{
			"edns AAAA tcp",
			policy.TCP,
			buildSyntheticDNS(t, dnsmessage.Header{ID: 102, RecursionDesired: true, AuthenticData: true}, dnsmessage.Question{
				Name: dnsmessage.MustNewName("ipv6.example.org."), Type: dnsmessage.TypeAAAA, Class: dnsmessage.ClassINET,
			}, nil, nil, 1, false),
		},
		{
			"edns HTTPS with AD and CD udp",
			policy.UDP,
			buildSyntheticDNS(t, dnsmessage.Header{ID: 103, RecursionDesired: true, AuthenticData: true, CheckingDisabled: true}, dnsmessage.Question{
				Name: dnsmessage.MustNewName("public.example.org."), Type: dnsmessage.Type(65), Class: dnsmessage.ClassINET,
			}, nil, nil, 1, false),
		},
	}

	for _, tc := range allowed {
		t.Run(tc.name, func(t *testing.T) {
			rec := &record{start: time.Now(), proto: tc.proto, src: src, dst: dst}
			resp, err := s.answerDNS(context.Background(), rec, string(tc.proto), tc.msg)
			if err != nil {
				t.Fatalf("ordinary query failed: %v", err)
			}
			var m dnsmessage.Message
			if err := m.Unpack(resp); err != nil {
				t.Fatalf("unpack response: %v", err)
			}
			if m.Header.RCode != dnsmessage.RCodeSuccess {
				t.Fatalf("rcode = %v, want NOERROR", m.Header.RCode)
			}
		})
	}
	if calls.Load() != int32(len(allowed)) {
		t.Fatalf("upstream calls = %d, want %d", calls.Load(), len(allowed))
	}

	rec := &record{start: time.Now(), proto: policy.UDP, src: src, dst: dst}
	resp, err := s.answerDNS(context.Background(), rec, "udp", queryEDNS(t, "dav.home.example."))
	if err != nil {
		t.Fatalf("denied EDNS query err: %v", err)
	}
	var refusedMsg dnsmessage.Message
	if err := refusedMsg.Unpack(resp); err != nil {
		t.Fatal(err)
	}
	codes, hasOPT := edeCodes(t, refusedMsg)
	if refusedMsg.Header.RCode != dnsmessage.RCodeRefused || !hasOPT || len(codes) != 1 || codes[0] != edeBlocked {
		t.Fatalf("denied EDNS response rcode=%v hasOPT=%v ede=%v", refusedMsg.Header.RCode, hasOPT, codes)
	}
	if calls.Load() != int32(len(allowed)) {
		t.Fatalf("denied EDNS query reached upstream: calls = %d", calls.Load())
	}
}
