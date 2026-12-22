package policy

import (
	"errors"
	"net/netip"
	"reflect"
	"syscall"
	"testing"
)

const (
	syntheticStarterGrant = `{
		"tls": [
			{"hosts": ["github.com", "api.github.com", "*.githubusercontent.com"], "ports": [443]},
			{"hosts": ["cache.nixos.org", "registry.npmjs.org"], "ports": [443]}
		],
		"dns": {"allow": "rules"}
	}`
	syntheticMailGrant = `{
		"mail": [
			{
				"hosts": ["imap.mail.example"],
				"ports": [993],
				"protocol": "imap",
				"credentials": [{"name": "MAIL_MEMBER", "secret": "literal:imap-secret"}]
			},
			{
				"hosts": ["smtp.mail.example"],
				"ports": [465],
				"protocol": "smtp",
				"credentials": [{"name": "MAIL_MEMBER", "secret": "literal:smtp-secret"}]
			}
		],
		"dns": {"allow": "rules"}
	}`
	syntheticSwampGrant = `{
		"http": [
			{
				"hosts": ["swamp.example"],
				"ports": [443],
				"methods": ["GET"],
				"paths": ["/api/whoami"],
				"credentials": [
					{
						"name": "SWAMP_API_KEY",
						"secret": "literal:swamp-secret",
						"inject": {"header": "X-Api-Key", "format": "{secret}"}
					}
				]
			}
		],
		"dns": {"allow": "rules"}
	}`
	syntheticSTTGrant = `{
		"http": [
			{
				"hosts": ["stt.example"],
				"ports": [443],
				"methods": ["GET"],
				"paths": ["/v1/audio/transcriptions/realtime"],
				"credentials": [
					{
						"name": "STT_API_KEY",
						"secret": "literal:stt-secret",
						"inject": {"header": "Authorization", "format": "Bearer {secret}"}
					}
				]
			}
		],
		"dns": {"allow": "rules"}
	}`
	syntheticShopAndPushGrant = `{
		"tls": [
			{"hosts": ["accounts.shop.example", "mcp.shop.example", "push.example"], "ports": [443]}
		],
		"dns": {"allow": "rules"}
	}`
	syntheticPublicHTTPSGrant = `{
		"tls": [
			{"hosts": ["*"], "ports": [443]}
		],
		"deny": {
			"cidrs": [
				"0.0.0.0/8",
				"10.0.0.0/8",
				"100.64.0.0/10",
				"127.0.0.0/8",
				"169.254.0.0/16",
				"172.16.0.0/12",
				"192.168.0.0/16",
				"198.18.0.0/15",
				"224.0.0.0/4",
				"240.0.0.0/4",
				"203.0.113.206/32",
				"2001:db8:e3ac::/48",
				"64:ff9b::/96",
				"64:ff9b:1::/48",
				"2002::/16"
			],
			"hosts": [
				"*.home.example",
				"*.work.example",
				"nix-cache.moot.example",
				"*.home.arpa",
				"*.in-addr.arpa",
				"*.ip6.arpa",
				"*.tailnet.example",
				"*.peer-tailnet.example",
				"*.local",
				"*.internal"
			]
		},
		"dns": {"allow": "rules"}
	}`
	syntheticWorksteadBrokerGrant = `{
		"http": [{"hosts": ["api.github.com", "github.com"], "ports": [443]}],
		"broker": {"groups": ["workstead-github"], "modes": ["inject"]}
	}`
)

func TestPublicHTTPSMemberPolicyDecide(t *testing.T) {
	egressFloor := NewFloor([]netip.Addr{
		netip.MustParseAddr("100.100.9.9"),
		netip.MustParseAddr("172.20.20.27"),
		netip.MustParseAddr("2001:db8:ffff::27"),
	})

	pilot := mustParse(t,
		syntheticStarterGrant,
		syntheticMailGrant,
		syntheticSwampGrant,
		syntheticSTTGrant,
		syntheticShopAndPushGrant,
		syntheticPublicHTTPSGrant,
	)
	if !pilot.Private.Block {
		t.Fatal("pilot policy disabled private range blocking")
	}
	if pilot.Broker != nil {
		t.Fatalf("pilot policy unexpectedly carries broker ceiling: %+v", pilot.Broker)
	}

	sibling := mustParse(t,
		syntheticStarterGrant,
		syntheticMailGrant,
		syntheticSwampGrant,
		syntheticSTTGrant,
		syntheticShopAndPushGrant,
	)
	workstead := mustParse(t,
		syntheticStarterGrant,
		syntheticWorksteadBrokerGrant,
	)

	const (
		publicIPv4 = "140.82.112.3"
		publicIPv6 = "[2606:2800:220:1:248:1893:25c8:1946]"
	)

	tests := []struct {
		name string
		p    *Policy
		fl   Flow
		want Verdict
	}{
		// Pilot allowed public HTTPS 443 and DNS.
		{"pilot public ipv4 https 443", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "shop.example.org"}, PassThrough{Rule: "g5.tls0", Name: "shop.example.org"}},
		{"pilot public ipv6 https 443", pilot, Flow{Proto: TCP, Dst: ap(publicIPv6 + ":443"), SNI: "news.example.net"}, PassThrough{Rule: "g5.tls0", Name: "news.example.net"}},
		{"pilot public dns", pilot, Flow{Proto: UDP, Dst: ap("1.1.1.1:53"), DNSQuestion: "shop.example.org"}, Relay{Rule: "dns"}},

		// Service precedence preserved over wildcard TLS.
		{"pilot http swamp stays decrypted", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "swamp.example"}, Decrypt{Rules: []*HTTPRule{&pilot.HTTP[0]}, Name: "swamp.example", TLS: true}},
		{"pilot http stt stays decrypted", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "stt.example"}, Decrypt{Rules: []*HTTPRule{&pilot.HTTP[1]}, Name: "stt.example", TLS: true}},
		{"pilot mail imap stays on mail relay", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":993"), SNI: "imap.mail.example"}, Mail{Rules: []*MailRule{&pilot.Mail[0]}, Name: "imap.mail.example", Protocol: MailIMAP}},
		{"pilot mail smtp stays on mail relay", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":465"), SNI: "smtp.mail.example"}, Mail{Rules: []*MailRule{&pilot.Mail[1]}, Name: "smtp.mail.example", Protocol: MailSMTP}},
		{"pilot existing explicit tls still passes", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "accounts.shop.example"}, PassThrough{Rule: "g4.tls0", Name: "accounts.shop.example"}},
		{"pilot existing starter tls still passes", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "github.com"}, PassThrough{Rule: "g0.tls0", Name: "github.com"}},

		// Non-443 and non-TLS protocols denied.
		{"pilot plain http 80 denied", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":80"), HTTPHost: "shop.example.org"}, Deny{ReasonNoRule}},
		{"pilot plain http on 443 denied", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), HTTPHost: "shop.example.org"}, Deny{ReasonNoRule}},
		{"pilot tls without sni denied", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443")}, Deny{ReasonNoRule}},
		{"pilot tls non-443 port denied", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":8443"), SNI: "shop.example.org"}, Deny{ReasonNoRule}},
		{"pilot udp 443 quic to http host denied", pilot, Flow{Proto: UDP, Dst: ap(publicIPv4 + ":443"), DstNames: []string{"swamp.example"}}, Deny{ReasonQUIC}},
		{"pilot udp 443 quic to public host denied", pilot, Flow{Proto: UDP, Dst: ap(publicIPv4 + ":443"), DstNames: []string{"shop.example.org"}}, Deny{ReasonNoRule}},

		// LAN, private, and full config/non-public-ipv4.nix ranges denied.
		{"pilot this-network 0/8 zero denied", pilot, Flow{Proto: TCP, Dst: ap("0.0.0.0:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot this-network 0/8 host denied", pilot, Flow{Proto: TCP, Dst: ap("0.1.2.3:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot v4-mapped 0/8 denied", pilot, Flow{Proto: TCP, Dst: ap("[::ffff:0.1.2.3]:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot lan 10/8 denied", pilot, Flow{Proto: TCP, Dst: ap("10.9.4.10:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot lan 172.16/12 denied", pilot, Flow{Proto: TCP, Dst: ap("172.20.20.1:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot lan 192.168/16 denied", pilot, Flow{Proto: TCP, Dst: ap("192.168.1.1:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot benchmarking 198.18/15 low denied", pilot, Flow{Proto: TCP, Dst: ap("198.18.0.1:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot benchmarking 198.18/15 high denied", pilot, Flow{Proto: TCP, Dst: ap("198.19.255.254:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot v4-mapped benchmarking denied", pilot, Flow{Proto: TCP, Dst: ap("[::ffff:198.18.0.1]:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot multicast 224/4 denied", pilot, Flow{Proto: TCP, Dst: ap("224.0.0.1:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot reserved 240/4 denied", pilot, Flow{Proto: TCP, Dst: ap("240.0.0.1:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot v4-mapped reserved denied", pilot, Flow{Proto: TCP, Dst: ap("[::ffff:240.0.0.1]:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot broadcast 255.255.255.255 denied", pilot, Flow{Proto: TCP, Dst: ap("255.255.255.255:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot ipv6 ula denied", pilot, Flow{Proto: TCP, Dst: ap("[fd12::1]:443"), SNI: "shop.example.org"}, Deny{ReasonPrivate}},
		{"pilot v4-mapped lan denied", pilot, Flow{Proto: TCP, Dst: ap("[::ffff:10.9.4.10]:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},

		// Host, loopback, link-local, metadata, and tailnet floor denied.
		{"pilot loopback v4 denied", pilot, Flow{Proto: TCP, Dst: ap("127.0.0.1:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot loopback v6 denied", pilot, Flow{Proto: TCP, Dst: ap("[::1]:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot egress self lan denied", pilot, Flow{Proto: TCP, Dst: ap("172.20.20.27:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot egress self tailnet denied", pilot, Flow{Proto: TCP, Dst: ap("100.100.9.9:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot egress self v6 denied", pilot, Flow{Proto: TCP, Dst: ap("[2001:db8:ffff::27]:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot metadata v4 denied", pilot, Flow{Proto: TCP, Dst: ap("169.254.169.254:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot link-local v6 denied", pilot, Flow{Proto: TCP, Dst: ap("[fe80::1]:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot metadata ec2 v6 denied", pilot, Flow{Proto: TCP, Dst: ap("[fd00:ec2::254]:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot metadata oracle v6 denied", pilot, Flow{Proto: TCP, Dst: ap("[fd20:ce::254]:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot v4-mapped metadata denied", pilot, Flow{Proto: TCP, Dst: ap("[::ffff:169.254.169.254]:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot ungranted tailnet v4 denied", pilot, Flow{Proto: TCP, Dst: ap("100.73.219.1:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},
		{"pilot ungranted tailnet v6 denied", pilot, Flow{Proto: TCP, Dst: ap("[fd7a:115c:a1e0::1]:443"), SNI: "shop.example.org"}, Deny{ReasonFloor}},

		// Household public IPv4/IPv6, NAT64, and 6to4 denied.
		{"pilot household wan ipv4 denied", pilot, Flow{Proto: TCP, Dst: ap("203.0.113.206:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot v4-mapped household wan denied", pilot, Flow{Proto: TCP, Dst: ap("[::ffff:203.0.113.206]:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot household ipv6 prefix base denied", pilot, Flow{Proto: TCP, Dst: ap("[2001:db8:e3ac::1]:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot household ipv6 vlan subnet denied", pilot, Flow{Proto: TCP, Dst: ap("[2001:db8:e3ac:4::1]:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot household ipv6 upper /48 denied", pilot, Flow{Proto: TCP, Dst: ap("[2001:db8:e3ac:ff00::1]:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot nat64 well-known lan denied", pilot, Flow{Proto: TCP, Dst: ap("[64:ff9b::10.9.4.10]:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot nat64 well-known wan denied", pilot, Flow{Proto: TCP, Dst: ap("[64:ff9b::203.0.113.206]:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot nat64 local-use denied", pilot, Flow{Proto: TCP, Dst: ap("[64:ff9b:1::10.9.4.10]:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},
		{"pilot 6to4 denied", pilot, Flow{Proto: TCP, Dst: ap("[2002:0a09:040a::1]:443"), SNI: "shop.example.org"}, Deny{ReasonDenyCIDR}},

		// Household, work, cache, reverse-DNS, tailnet, and local hosts denied on TLS and DNS.
		{"pilot home apex tls denied", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "home.example"}, Deny{ReasonDenyHost}},
		{"pilot home subdomain tls denied", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "dav.home.example"}, Deny{ReasonDenyHost}},
		{"pilot work subdomain tls denied", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "hooks.work.example"}, Deny{ReasonDenyHost}},
		{"pilot internal cache tls denied", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "nix-cache.moot.example"}, Deny{ReasonDenyHost}},
		{"pilot tailnet suffix tls denied", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "moot-broker.tailnet.example"}, Deny{ReasonDenyHost}},
		{"pilot peer tailnet suffix tls denied", pilot, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "peer.peer-tailnet.example"}, Deny{ReasonDenyHost}},
		{"pilot home dns denied", pilot, Flow{Proto: UDP, Dst: ap("1.1.1.1:53"), DNSQuestion: "addams.mgmt.home.example"}, Deny{ReasonDenyHost}},
		{"pilot work dns denied", pilot, Flow{Proto: UDP, Dst: ap("1.1.1.1:53"), DNSQuestion: "git.work.example"}, Deny{ReasonDenyHost}},
		{"pilot cache dns denied", pilot, Flow{Proto: UDP, Dst: ap("1.1.1.1:53"), DNSQuestion: "nix-cache.moot.example"}, Deny{ReasonDenyHost}},
		{"pilot home.arpa dns denied", pilot, Flow{Proto: UDP, Dst: ap("1.1.1.1:53"), DNSQuestion: "router.home.arpa"}, Deny{ReasonDenyHost}},
		{"pilot reverse v4 dns denied", pilot, Flow{Proto: UDP, Dst: ap("1.1.1.1:53"), DNSQuestion: "10.4.9.10.in-addr.arpa"}, Deny{ReasonDenyHost}},
		{"pilot reverse v6 dns denied", pilot, Flow{Proto: UDP, Dst: ap("1.1.1.1:53"), DNSQuestion: "1.0.0.0.ip6.arpa"}, Deny{ReasonDenyHost}},
		{"pilot tailnet dns denied", pilot, Flow{Proto: UDP, Dst: ap("1.1.1.1:53"), DNSQuestion: "dewey.tailnet.example"}, Deny{ReasonDenyHost}},
		{"pilot local dns denied", pilot, Flow{Proto: UDP, Dst: ap("1.1.1.1:53"), DNSQuestion: "printer.local"}, Deny{ReasonDenyHost}},
		{"pilot internal dns denied", pilot, Flow{Proto: UDP, Dst: ap("1.1.1.1:53"), DNSQuestion: "db.internal"}, Deny{ReasonDenyHost}},

		// Sibling member and workstead remain unchanged without the pilot grant.
		{"sibling member arbitrary public https denied", sibling, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "shop.example.org"}, Deny{ReasonNoRule}},
		{"sibling member arbitrary public dns denied", sibling, Flow{Proto: UDP, Dst: ap("1.1.1.1:53"), DNSQuestion: "shop.example.org"}, Deny{ReasonDNSUncovered}},
		{"sibling member existing http still works", sibling, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "swamp.example"}, Decrypt{Rules: []*HTTPRule{&sibling.HTTP[0]}, Name: "swamp.example", TLS: true}},
		{"workstead arbitrary public https denied", workstead, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "shop.example.org"}, Deny{ReasonNoRule}},
		{"workstead arbitrary public dns denied", workstead, Flow{Proto: UDP, Dst: ap("1.1.1.1:53"), DNSQuestion: "shop.example.org"}, Deny{ReasonDNSUncovered}},
		{"workstead github http still decrypts", workstead, Flow{Proto: TCP, Dst: ap(publicIPv4 + ":443"), SNI: "api.github.com"}, Decrypt{Rules: []*HTTPRule{&workstead.HTTP[0]}, Name: "api.github.com", TLS: true}},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			tt.fl.Src = alice
			if got := egressFloor.Decide(tt.p, tt.fl); !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("Decide = %#v, want %#v", got, tt.want)
			}
		})
	}
}

func TestPublicHTTPSMemberDialControl(t *testing.T) {
	egressFloor := NewFloor([]netip.Addr{
		netip.MustParseAddr("100.100.9.9"),
		netip.MustParseAddr("172.20.20.27"),
	})
	pilot := mustParse(t, syntheticStarterGrant, syntheticPublicHTTPSGrant)
	check := egressFloor.DialControl(pilot)

	for addr, want := range map[string]Reason{
		"140.82.112.3:443":                         "",
		"[2606:2800:220:1:248:1893:25c8:1946]:443": "",
		"0.0.0.0:443":                              ReasonFloor,
		"0.1.2.3:443":                              ReasonFloor,
		"[::ffff:0.1.2.3]:443":                     ReasonFloor,
		"10.9.4.10:443":                            ReasonDenyCIDR,
		"172.20.20.1:443":                          ReasonDenyCIDR,
		"192.168.1.1:443":                          ReasonDenyCIDR,
		"198.18.0.1:443":                           ReasonDenyCIDR,
		"198.19.255.254:443":                       ReasonDenyCIDR,
		"[::ffff:198.18.0.1]:443":                  ReasonDenyCIDR,
		"224.0.0.1:443":                            ReasonFloor,
		"240.0.0.1:443":                            ReasonDenyCIDR,
		"[::ffff:240.0.0.1]:443":                   ReasonDenyCIDR,
		"255.255.255.255:443":                      ReasonFloor,
		"[fd12::1]:443":                            ReasonPrivate,
		"[::ffff:10.9.4.10]:443":                   ReasonDenyCIDR,
		"127.0.0.1:443":                            ReasonFloor,
		"[::1]:443":                                ReasonFloor,
		"172.20.20.27:443":                         ReasonFloor,
		"100.100.9.9:443":                          ReasonFloor,
		"100.73.219.1:443":                         ReasonFloor,
		"[fd7a:115c:a1e0::1]:443":                  ReasonFloor,
		"169.254.169.254:443":                      ReasonFloor,
		"[fe80::1%eth0]:443":                       ReasonFloor,
		"[fd00:ec2::254]:443":                      ReasonFloor,
		"[fd20:ce::254]:443":                       ReasonFloor,
		"203.0.113.206:443":                        ReasonDenyCIDR,
		"[::ffff:203.0.113.206]:443":               ReasonDenyCIDR,
		"[2001:db8:e3ac:4::1]:443":                 ReasonDenyCIDR,
		"[64:ff9b::10.9.4.10]:443":                 ReasonDenyCIDR,
		"[64:ff9b::203.0.113.206]:443":             ReasonDenyCIDR,
		"[64:ff9b:1::10.9.4.10]:443":               ReasonDenyCIDR,
		"[2002:0a09:040a::1]:443":                  ReasonDenyCIDR,
	} {
		err := check("tcp", addr, syscall.RawConn(nil))
		var de *DenyError
		switch {
		case want == "" && err != nil:
			t.Errorf("%s: unexpected %v", addr, err)
		case want != "" && (!errors.As(err, &de) || de.Reason != want):
			t.Errorf("%s: err = %v, want reason %s", addr, err, want)
		}
	}
}
