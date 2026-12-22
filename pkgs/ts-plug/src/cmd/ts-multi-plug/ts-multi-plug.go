// Copyright (c) Tailscale Inc & AUTHORS
// SPDX-License-Identifier: BSD-3-Clause

package main

import (
	"bufio"
	"context"
	"crypto/tls"
	"flag"
	"fmt"
	"io"
	"log/slog"
	"net"
	"net/http"
	"net/http/httputil"
	"net/netip"
	"net/url"
	"os"
	"os/exec"
	"os/signal"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"syscall"
	"time"

	"tailscale.com/client/local"
	"tailscale.com/client/tailscale/apitype"
	"tailscale.com/tailcfg"
	"tailscale.com/tsnet"
	"tailscale.com/types/views"
)

var (
	flagHostname      string
	flagDir           string
	flagLogLevel      string
	flagAdvertiseTags tagsFlag
	flagDebugTSNet    = flag.Bool("debug-tsnet", false, "enable tsnet.Server logging")

	// HTTP flags
	httpEnable = flag.Bool("http", false, "Enable HTTP listener (default 80:8080)")
	flagHttp   = NewPortMapFlag(80, 8080)

	// HTTPS flags
	httpsEnable    = flag.Bool("https", false, "Enable HTTPS listener (default 443:8080)")
	noDefaultHTTPS = flag.Bool("no-default-https", false, "Skip the implicit HTTPS listener on 443; explicit -https and -https-port still work")
	flagHttps      = NewPortMapFlag(443, 8080)

	// DNS flags
	dnsEnable = flag.Bool("dns", false, "Enable DNS listener (default 53:53)")
	flagDNS   = NewPortMapFlag(53, 53)

	flagPublic = flag.Bool("public", false, "Enable public https access")

	flagInheritOutput = flag.Bool("inherit-output", false, "Give the command ts-plug's stdout and stderr instead of logging each line it writes")

	flagSOCKS5Addr = flag.String("socks5", "", "Local SOCKS5 proxy listen address (host:port or unix:/path/to/socket) that dials through this node")
	flagHTTPProxy  = flag.String("http-proxy", "", "Local HTTP proxy listen address (host:port or unix:/path/to/socket) that dials through this node")

	flagPeerHTTPS       = flag.String("peer-https", "", "MagicDNS name of the one tailnet peer that -peer-https-listen reaches, over TLS on port 443")
	flagPeerHTTPSListen = flag.String("peer-https-listen", "", "unix:/path/to/socket where local clients send origin-form HTTP requests that this node sends to -peer-https")

	flagExitNode       = flag.String("exit-node", "", "Exit node (Tailscale IP or peer name) for internet traffic; the local proxies then dial only over the tailnet, never the host network")
	flagDNSResolver    = flag.String("dns-resolver", "", "Numeric DNS server ip:port that the local proxies query over the tailnet for names outside it; required with -exit-node, so lookups leave through the exit node as port 53 traffic")
	flagTransparentTCP = flag.String("transparent-tcp", "", "Listen address for TCP that nftables steers here (TPROXY or REDIRECT); each connection goes to its original destination over the tailnet")
	flagTransparentUDP = flag.String("transparent-udp", "", "Listen address for UDP that nftables steers here with TPROXY; each flow goes to its original destination over the tailnet")

	flagDialTimeout           = flag.Duration("dial-timeout", 2*time.Second, "Reverse-proxy dial timeout to the upstream (0 = no limit)")
	flagResponseHeaderTimeout = flag.Duration("response-header-timeout", time.Second, "Reverse-proxy response-header timeout (0 = no limit; useful for streaming / slow-first-byte upstreams)")
	flagIdleConnTimeout       = flag.Duration("idle-conn-timeout", 0, "Reverse-proxy idle connection timeout (0 = no limit)")
	flagChildShutdownTimeout  = flag.Duration("child-shutdown-timeout", 0, "Grace period to wait for the command to exit after SIGTERM before sending SIGKILL (0 = kill immediately on shutdown)")

	flagPort           uint16
	flagStaticEndpoint netip.AddrPort
	flagLocalAPISocket = flag.String("localapi-socket", "", "Absolute path of a unix socket that serves this node's LocalAPI, for the tailscale CLI's --socket")

	flagNodeUserTag = flag.String("node-user-tag", "", "With -node-users, the ACL tag a caller needs before its node name can become its Tailscale-Node-User")
	flagNodeUsers   = flag.String("node-users", "", "Comma-separated node names, first label only, that a caller with -node-user-tag gets as Tailscale-Node-User; every other caller gets it empty")
	nodeUsers       nodeUserPolicy

	flagSSHStdio     = flag.String("ssh-stdio", "", "Serve SSH on tailnet port 22 and connect each session's stdio to this TCP ip:port, such as a socket-activated nix-daemon --stdio; needs -ssh-allow-tags")
	flagSSHAllowTags tagsFlag
)

func init() {
	flag.Var(flagHttp, "http-port", "HTTP port mapping (in:out, port, in:ip:port, or in:unix:/path/to/socket)")
	flag.Var(flagHttps, "https-port", "HTTPS port mapping (in:out, port, in:ip:port, or in:unix:/path/to/socket)")
	flag.Var(flagDNS, "dns-port", "DNS port mapping (in:out or port)")

	flag.StringVar(&flagHostname, "hostname", "tsmultiplug", "hostname on tailnet")
	flag.StringVar(&flagHostname, "hn", "tsmultiplug", "hostname on tailnet (short)")
	flag.StringVar(&flagDir, "dir", ".data", "directory to store tailscale state")
	flag.StringVar(&flagLogLevel, "log", "info", "Log level (debug | info | warn | error)")
	flag.Func("port", "UDP port of WireGuard and peer-to-peer traffic (default automatic)", func(v string) error {
		port, err := strconv.ParseUint(v, 10, 16)
		flagPort = uint16(port)
		return err
	})
	flag.Func("static-endpoint", "ip:port that peers can reach this node's WireGuard on, advertised besides the endpoints it discovers", func(v string) (err error) {
		flagStaticEndpoint, err = netip.ParseAddrPort(v)
		return err
	})
	flag.Var(&flagSSHAllowTags, "ssh-allow-tags", "Comma-separated ACL tags whose nodes may open -ssh-stdio sessions; every other peer is refused")
	flag.Var(&flagAdvertiseTags, "advertise-tags", "Comma-separated ACL tags for this node (tag:a,tag:b); required when TS_AUTHKEY holds an OAuth client secret (tskey-client-...)")
}

func main() {
	flag.Parse()

	// Set log level
	switch flagLogLevel {
	case "debug":
		slog.SetLogLoggerLevel(slog.LevelDebug)
	case "info":
		slog.SetLogLoggerLevel(slog.LevelInfo)
	case "warn":
		slog.SetLogLoggerLevel(slog.LevelWarn)
	case "error":
		slog.SetLogLoggerLevel(slog.LevelError)
	default:
		slog.Error("unknown log level", slog.String("level", flagLogLevel))
		os.Exit(1)
	}

	// Everything after "--" goes into cmdArgs
	cmdArgs := flag.Args()

	for name, d := range map[string]time.Duration{
		"dial-timeout":            *flagDialTimeout,
		"response-header-timeout": *flagResponseHeaderTimeout,
		"idle-conn-timeout":       *flagIdleConnTimeout,
		"child-shutdown-timeout":  *flagChildShutdownTimeout,
	} {
		if d < 0 {
			slog.Error("negative duration not allowed", "flag", name, "value", d)
			os.Exit(1)
		}
	}

	users, err := parseNodeUsers(*flagNodeUserTag, *flagNodeUsers)
	if err != nil {
		slog.Error("invalid flags", "error", err)
		os.Exit(1)
	}
	nodeUsers = users

	if (*flagSSHStdio == "") != (len(flagSSHAllowTags) == 0) {
		slog.Error("invalid flags", "error", "-ssh-stdio and -ssh-allow-tags go together")
		os.Exit(1)
	}

	if err := parsePeerHTTPS(*flagPeerHTTPS, *flagPeerHTTPSListen); err != nil {
		slog.Error("invalid flags", "error", err)
		os.Exit(1)
	}

	setListenerDefaults()

	if flagDNS.Socket != "" || flagDNS.Host.IsValid() {
		slog.Error("invalid flags", "error", "-dns-port forwards UDP to a local port and takes no unix socket or address upstream")
		os.Exit(1)
	}

	dnsResolver, err := parseDNSResolver(*flagExitNode, *flagDNSResolver)
	if err != nil {
		slog.Error("invalid flags", "error", err)
		os.Exit(1)
	}

	if err := run(cmdArgs, dnsResolver); err != nil {
		slog.Error("exiting", "error", err)
		os.Exit(1)
	}
}

func setListenerDefaults() {
	if !*noDefaultHTTPS && !flagHttp.IsSet() && !flagHttps.IsSet() && !flagDNS.IsSet() && *flagSSHStdio == "" {
		slog.Info("no listeners enabled, using HTTPS by default")
		*httpsEnable = true
	}

	if *httpEnable && !flagHttp.IsSet() {
		flagHttp.Set("")
	}
	if *httpsEnable && !flagHttps.IsSet() {
		flagHttps.Set("")
	}
	if *dnsEnable && !flagDNS.IsSet() {
		flagDNS.Set("")
	}
}

func newServer(hostname, dir string, tags []string, port uint16) *tsnet.Server {
	return &tsnet.Server{
		Hostname:      hostname,
		Dir:           dir,
		AdvertiseTags: tags,
		Port:          port,
	}
}

func startServer(ts *tsnet.Server, staticEndpoint netip.AddrPort) error {
	if err := ts.Start(); err != nil {
		return err
	}
	if staticEndpoint.IsValid() {
		ts.Sys().MagicSock.Get().SetStaticEndpoints(views.SliceOf([]netip.AddrPort{staticEndpoint}))
	}
	return nil
}

func serveLocalAPI(path string, dial func(context.Context, string, string) (net.Conn, error), fail func(error)) (net.Listener, error) {
	ln, err := listenLocal("unix:" + path)
	if err != nil {
		return nil, fmt.Errorf("listen for LocalAPI on %s: %w", path, err)
	}
	go func() {
		for {
			client, err := ln.Accept()
			if err != nil {
				fail(fmt.Errorf("LocalAPI socket: %w", err))
				return
			}
			go func() {
				backend, err := dial(context.Background(), "tcp", "local-tailscaled.sock:80")
				if err != nil {
					client.Close()
					return
				}
				splice(client, client, backend)
			}()
		}
	}()
	return ln, nil
}

func childEnv(environ []string) []string {
	out := make([]string, 0, len(environ)+1)
	for _, entry := range environ {
		if strings.HasPrefix(entry, "TS_AUTHKEY=") ||
			strings.HasPrefix(entry, "TS_AUTH_KEY=") ||
			strings.HasPrefix(entry, "TS_CLIENT_SECRET=") {
			continue
		}
		out = append(out, entry)
	}
	return append(out, "TSPLUG_ACTIVE=1")
}

// run serves until a shutdown signal, the command's exit, or the first
// listener or proxy failure. It returns nil for a signal or a clean command
// exit, so systemd restarts the process only after a failure.
func run(cmdArgs []string, dnsResolver netip.AddrPort) (retErr error) {
	ts := newServer(flagHostname, flagDir, flagAdvertiseTags, flagPort)
	defer ts.Close()

	if *flagDebugTSNet {
		ts.Logf = func(format string, args ...any) {
			cur := slog.SetLogLoggerLevel(slog.LevelDebug) // force debug if this option is on
			slog.Debug(fmt.Sprintf(format, args...))
			slog.SetLogLoggerLevel(cur)
		}
	}

	grace := *flagChildShutdownTimeout
	var (
		ctx    context.Context
		sigCtx context.Context
		// cmdDone stays nil without a command or when childSupervisor is used.
		cmdDone   chan error
		child     *childSupervisor
		childDone <-chan struct{}
	)
	if grace > 0 {
		var cancelSig, cancelRun context.CancelFunc
		sigCtx, cancelSig = context.WithCancel(context.Background())
		stopSignals := watchShutdownSignals(cancelSig)
		defer stopSignals()
		defer cancelSig()
		ctx, cancelRun = context.WithCancel(sigCtx)
		if len(cmdArgs) > 0 {
			cmd := exec.Command(cmdArgs[0], cmdArgs[1:]...)
			cmd.Env = childEnv(os.Environ())
			if err := commandOutput(cmd, *flagInheritOutput, os.Stdout, os.Stderr); err != nil {
				cancelRun()
				return fmt.Errorf("attach logging to command: %w", err)
			}

			slog.Info("starting command", "cmd", strings.Join(cmdArgs, " "))
			var err error
			child, err = startChild(cmd, grace, cancelRun)
			if err != nil {
				cancelRun()
				return fmt.Errorf("start command: %w", err)
			}
			slog.Info("command started")
			childDone = child.Done()
			defer func() {
				if stopErr := child.Stop(); stopErr != nil && retErr == nil {
					retErr = stopErr
				}
			}()
		} else {
			slog.Info("no command given, proxying to an externally managed upstream")
		}
		defer cancelRun()
	} else {
		// ctx ends on a shutdown signal, and on return, which kills the command
		// before ts.Close runs.
		var stop context.CancelFunc
		ctx, stop = signal.NotifyContext(context.Background(), syscall.SIGINT, syscall.SIGTERM, syscall.SIGHUP)
		defer stop()
		sigCtx = ctx

		if len(cmdArgs) > 0 {
			// start the child process that will handle requests
			cmd := exec.CommandContext(ctx, cmdArgs[0], cmdArgs[1:]...)
			cmd.Env = childEnv(os.Environ())
			if err := commandOutput(cmd, *flagInheritOutput, os.Stdout, os.Stderr); err != nil {
				return fmt.Errorf("attach logging to command: %w", err)
			}

			slog.Info("starting command", "cmd", strings.Join(cmdArgs, " "))
			if err := cmd.Start(); err != nil {
				return fmt.Errorf("start command: %w", err)
			}
			slog.Info("command started")
			cmdDone = make(chan error, 1)
			go func() { cmdDone <- cmd.Wait() }()
		} else {
			// Without a command, ts-plug only proxies to an externally managed
			// upstream, such as a separate service running as another user.
			slog.Info("no command given, proxying to an externally managed upstream")
		}
	}

	// failed holds the first listener or proxy failure.
	failed := make(chan error, 1)
	fail := func(err error) {
		select {
		case failed <- err:
		default:
		}
	}

	if err := startServer(ts, flagStaticEndpoint); err != nil {
		return fmt.Errorf("start tsnet server: %w", err)
	}
	lc, err := ts.LocalClient()
	if err != nil {
		return fmt.Errorf("get tsnet LocalClient: %w", err)
	}
	if *flagLocalAPISocket != "" {
		ln, err := serveLocalAPI(*flagLocalAPISocket, lc.Dial, fail)
		if err != nil {
			return err
		}
		defer ln.Close()
	}

	// ts.Up blocks until the node is running. Cancelling ctx on a signal
	// makes it return early instead of hanging.
	st, err := ts.Up(ctx)
	if err != nil {
		if sigCtx.Err() != nil {
			slog.Info("signal received during startup, shutting down")
			return nil
		}
		if child != nil && child.Exited() {
			return childExitResult(child.WaitErr())
		}
		return fmt.Errorf("start tsnet server: %w", err)
	}

	// Select the exit node before any listener can dial.
	exitCtx, cancelExit := context.WithTimeout(ctx, exitNodeWait)
	err = setExitNode(exitCtx, lc, *flagExitNode)
	cancelExit()
	if err != nil {
		if sigCtx.Err() != nil {
			slog.Info("signal received during startup, shutting down")
			return nil
		}
		if child != nil && child.Exited() {
			return childExitResult(child.WaitErr())
		}
		return fmt.Errorf("set exit node: %w", err)
	}
	viaNetstack, err := newNetstackDial(ts)
	if err != nil {
		return err
	}

	hostname := strings.TrimSuffix(st.Self.DNSName, ".")

	if flagHttp.IsSet() {
		go func() {
			if err := startHTTPListener(ctx, ts, lc, hostname, flagHttp); err != nil {
				fail(fmt.Errorf("HTTP listener: %w", err))
			}
		}()
	}
	if flagHttps.IsSet() {
		go func() {
			if err := startHTTPSListener(ctx, ts, lc, hostname, flagHttps, *flagPublic); err != nil {
				fail(fmt.Errorf("HTTPS listener: %w", err))
			}
		}()
	}
	if flagDNS.IsSet() {
		go func() {
			if err := startDNSListener(ctx, ts, lc, hostname, flagDNS); err != nil {
				fail(fmt.Errorf("DNS listener: %w", err))
			}
		}()
	}
	if *flagSSHStdio != "" {
		ln, err := ts.ListenSSH(":22")
		if err != nil {
			return fmt.Errorf("listen for SSH: %w", err)
		}
		defer ln.Close()
		go serveSSHStdio(ln, *flagSSHStdio, flagSSHAllowTags, fail)
	}
	proxyDialer := &tailnetDialer{ts: ts, lc: lc}
	if *flagExitNode != "" {
		proxyDialer.viaNetstack = viaNetstack
		proxyDialer.dnsResolver = dnsResolver
	}
	if err := startLocalProxies(proxyDialer.Dial, *flagSOCKS5Addr, *flagHTTPProxy, fail); err != nil {
		return fmt.Errorf("start local proxies: %w", err)
	}
	if *flagPeerHTTPSListen != "" {
		peer := &peerHTTPS{name: *flagPeerHTTPS, status: lc.Status, dial: viaNetstack}
		if err := startPeerHTTPS(peer, *flagPeerHTTPSListen, fail); err != nil {
			return err
		}
	}
	if *flagTransparentTCP != "" {
		if err := startTransparentTCP(*flagTransparentTCP, viaNetstack, fail); err != nil {
			return err
		}
	}
	if *flagTransparentUDP != "" {
		if err := startTransparentUDP(*flagTransparentUDP, viaNetstack, fail); err != nil {
			return err
		}
	}

	select {
	case <-sigCtx.Done():
		if grace == 0 {
			slog.Info("signal received, shutting down")
		}
		return nil
	case err := <-failed:
		return err
	case <-childDone:
		if sigCtx.Err() != nil {
			return nil
		}
		return childExitResult(child.WaitErr())
	case err := <-cmdDone:
		if sigCtx.Err() != nil {
			slog.Info("signal received, shutting down")
			return nil
		}
		return childExitResult(err)
	}
}

// startHTTPListener starts an HTTP listener on the tailnet
func startHTTPListener(ctx context.Context, ts *tsnet.Server, lc *local.Client, hostname string, portMap *PortMapFlag) error {
	listener, err := ts.Listen("tcp", fmt.Sprintf(":%d", portMap.In))
	if err != nil {
		return fmt.Errorf("failed to listen on HTTP port %d: %w", portMap.In, err)
	}
	defer listener.Close()

	slog.Info(fmt.Sprintf("listening at (HTTP): http://%s:%d", hostname, portMap.In))

	httpServer := &http.Server{
		Handler: createReverseProxy(portMap, lc.WhoIs),
	}

	go func() {
		<-ctx.Done()
		httpServer.Close()
	}()

	if err := httpServer.Serve(listener); err != nil && err != http.ErrServerClosed {
		return fmt.Errorf("HTTP server error: %w", err)
	}

	return nil
}

const (
	// HTTP/2 receive flow-control windows, kept under net/http.HTTP2Config's
	// documented 4 MiB ceiling so tens-of-MiB uploads do not stall on tailnet RTT.
	httpsMaxReceiveBufferPerConnection = 3 << 20
	httpsMaxReceiveBufferPerStream     = 3 << 20
)

func httpsTLSConfig(getCert func(*tls.ClientHelloInfo) (*tls.Certificate, error)) *tls.Config {
	return &tls.Config{
		GetCertificate: getCert,
		NextProtos:     []string{"h2", "http/1.1"},
	}
}

func newHTTPSServer(handler http.Handler, tlsConfig *tls.Config) *http.Server {
	var protocols http.Protocols
	protocols.SetHTTP1(true)
	protocols.SetHTTP2(true)
	return &http.Server{
		Handler:   handler,
		Protocols: &protocols,
		TLSConfig: tlsConfig,
		HTTP2: &http.HTTP2Config{
			MaxReceiveBufferPerConnection: httpsMaxReceiveBufferPerConnection,
			MaxReceiveBufferPerStream:     httpsMaxReceiveBufferPerStream,
		},
	}
}

func serveHTTPS(ctx context.Context, srv *http.Server, ln net.Listener, useServeTLS bool) error {
	done := make(chan struct{})
	defer close(done)
	go func() {
		select {
		case <-ctx.Done():
			srv.Close()
		case <-done:
		}
	}()

	var err error
	if useServeTLS {
		err = srv.ServeTLS(ln, "", "")
	} else {
		err = srv.Serve(ln)
	}
	if err != nil && err != http.ErrServerClosed {
		return fmt.Errorf("HTTPS server error: %w", err)
	}
	return nil
}

// startHTTPSListener starts an HTTPS listener on the tailnet
func startHTTPSListener(ctx context.Context, ts *tsnet.Server, lc *local.Client, hostname string, portMap *PortMapFlag, useFunnel bool) error {
	handler := createReverseProxy(portMap, lc.WhoIs)

	if useFunnel {
		listener, err := ts.ListenFunnel("tcp", ":443")
		if err != nil {
			return fmt.Errorf("failed to listen to funnel port 443: %w", err)
		}
		defer listener.Close()
		slog.Info(fmt.Sprintf("listening at (FUNNEL HTTPS): https://%s", hostname))

		return serveHTTPS(ctx, &http.Server{Handler: handler}, listener, false)
	}

	st, err := ts.Up(ctx)
	if err != nil {
		return fmt.Errorf("failed to listen on HTTPS port %d: %w", portMap.In, err)
	}
	if st.CurrentTailnet == nil || !st.CurrentTailnet.MagicDNSEnabled {
		return fmt.Errorf("failed to listen on HTTPS port %d: MagicDNS must be enabled in the Tailscale admin panel", portMap.In)
	}
	if len(st.CertDomains) == 0 {
		return fmt.Errorf("failed to listen on HTTPS port %d: HTTPS must be enabled in the Tailscale admin panel", portMap.In)
	}

	listener, err := ts.Listen("tcp", fmt.Sprintf(":%d", portMap.In))
	if err != nil {
		return fmt.Errorf("failed to listen on HTTPS port %d: %w", portMap.In, err)
	}
	defer listener.Close()
	slog.Info(fmt.Sprintf("listening at (HTTPS): https://%s:%d", hostname, portMap.In))

	httpServer := newHTTPSServer(handler, httpsTLSConfig(lc.GetCertificate))
	return serveHTTPS(ctx, httpServer, listener, true)
}

// startDNSListener starts a DNS packet forwarder on the tailnet
func startDNSListener(ctx context.Context, ts *tsnet.Server, lc *local.Client, hostname string, portMap *PortMapFlag) error {
	// Get Tailscale status to retrieve our IP address
	status, err := lc.Status(ctx)
	if err != nil {
		return fmt.Errorf("failed to get tailscale status: %w", err)
	}
	if len(status.TailscaleIPs) == 0 {
		return fmt.Errorf("no tailscale IPs available")
	}

	// Use the first Tailscale IP (typically IPv4)
	tsIP := status.TailscaleIPs[0]

	// Listen on tailnet side
	tsConn, err := ts.ListenPacket("udp", fmt.Sprintf("%s:%d", tsIP, portMap.In))
	if err != nil {
		return fmt.Errorf("failed to listen on DNS port %d: %w", portMap.In, err)
	}
	defer tsConn.Close()

	slog.Info(fmt.Sprintf("listening at (DNS): %s:%d -> 127.0.0.1:%d", hostname, portMap.In, portMap.Out))

	// Create upstream connection to localhost DNS
	upstreamAddr := fmt.Sprintf("127.0.0.1:%d", portMap.Out)

	// Buffer for DNS packets (DNS typically uses 512 bytes, but we'll support larger)
	buffer := make([]byte, 4096)

	for {
		select {
		case <-ctx.Done():
			return nil
		default:
			// Set read deadline to allow context cancellation
			slog.Debug("Waiting for DNS query...") //"
			tsConn.SetReadDeadline(time.Now().Add(1 * time.Second))

			n, clientAddr, err := tsConn.ReadFrom(buffer)
			slog.Debug("DNS query received", "client", clientAddr, "size", n)
			if err != nil {
				if netErr, ok := err.(net.Error); ok && netErr.Timeout() {
					continue // timeout is expected, check context and retry
				}
				// Check if context was cancelled
				if ctx.Err() != nil {
					return nil
				}
				slog.Error("DNS read error", "error", err)
				continue
			}

			// Forward to upstream DNS server
			go handleDNSQuery(buffer[:n], clientAddr, tsConn, upstreamAddr)
		}
	}
}

// handleDNSQuery forwards a DNS query to upstream and sends response back
func handleDNSQuery(query []byte, clientAddr net.Addr, tsConn net.PacketConn, upstreamAddr string) {
	// Create connection to upstream DNS
	upstreamConn, err := net.Dial("udp", upstreamAddr)
	if err != nil {
		slog.Error("failed to connect to upstream DNS", "error", err, "upstream", upstreamAddr)
		return
	}
	defer upstreamConn.Close()

	// Set deadlines
	upstreamConn.SetDeadline(time.Now().Add(5 * time.Second))

	// Send query to upstream
	if _, err := upstreamConn.Write(query); err != nil {
		slog.Error("failed to write to upstream DNS", "error", err)
		return
	}

	// Read response from upstream
	response := make([]byte, 4096)
	n, err := upstreamConn.Read(response)
	if err != nil {
		slog.Error("failed to read from upstream DNS", "error", err)
		return
	}

	// Send response back to client
	if _, err := tsConn.WriteTo(response[:n], clientAddr); err != nil {
		slog.Error("failed to write response to client", "error", err)
		return
	}

	slog.Debug("DNS query handled", "client", clientAddr, "size", n)
}

// ReverseProxy strips hop-by-hop headers and Forwarded,
// X-Forwarded-For, X-Forwarded-Host and X-Forwarded-Proto before Rewrite runs,
// so a caller can neither forge nor suppress the headers Rewrite sets. Other
// X-Forwarded-* headers, such as X-Forwarded-Port, pass through untrusted.
func createReverseProxy(portMap *PortMapFlag, whois whoisFunc) *httputil.ReverseProxy {
	dialer := &net.Dialer{Timeout: *flagDialTimeout}
	dial := dialer.DialContext
	upstream := &url.URL{Scheme: "http", Host: fmt.Sprintf("localhost:%d", portMap.Out)}
	if portMap.Host.IsValid() {
		upstream.Host = netip.AddrPortFrom(portMap.Host, uint16(portMap.Out)).String()
	}
	if portMap.Socket != "" {
		upstream.Host = "localhost"
		dial = func(ctx context.Context, _, _ string) (net.Conn, error) {
			return dialer.DialContext(ctx, "unix", portMap.Socket)
		}
	}

	return &httputil.ReverseProxy{
		Rewrite: func(pr *httputil.ProxyRequest) {
			pr.SetURL(upstream)
			pr.Out.URL.RawQuery = pr.In.URL.RawQuery
			pr.Out.Host = pr.In.Host
			pr.SetXForwarded()
			setIdentity(pr.Out.Header, pr.In, whois, nodeUsers)
		},
		Transport: &http.Transport{
			DialContext:           dial,
			ResponseHeaderTimeout: *flagResponseHeaderTimeout,
			IdleConnTimeout:       *flagIdleConnTimeout,
		},
	}
}

type whoisFunc func(ctx context.Context, remoteAddr string) (*apitype.WhoIsResponse, error)

// nodeUserPolicy decides which callers an upstream may take as a named user:
// those whose node carries tag and whose node name's first label is listed.
type nodeUserPolicy struct {
	tag   string
	names []string
}

func parseNodeUsers(tag, names string) (nodeUserPolicy, error) {
	if (tag == "") != (names == "") {
		return nodeUserPolicy{}, fmt.Errorf("-node-user-tag and -node-users go together")
	}
	if tag == "" {
		return nodeUserPolicy{}, nil
	}
	if err := tailcfg.CheckTag(tag); err != nil {
		return nodeUserPolicy{}, fmt.Errorf("-node-user-tag %q: %w", tag, err)
	}
	p := nodeUserPolicy{tag: tag, names: strings.Split(names, ",")}
	if slices.Contains(p.names, "") {
		return nodeUserPolicy{}, fmt.Errorf("-node-users %q has an empty name", names)
	}
	return p, nil
}

// user returns the caller's Tailscale-Node-User, or "" when the policy does
// not name it.
func (p nodeUserPolicy) user(node *tailcfg.Node, name string) string {
	label, _, _ := strings.Cut(name, ".")
	if p.tag == "" || !slices.Contains(node.Tags, p.tag) || !slices.Contains(p.names, label) {
		return ""
	}
	return label
}

// setIdentity overwrites the Tailscale-* headers with the caller's identity
// from WhoIs, including Tailscale-Node-User when users names the caller.
func setIdentity(h http.Header, r *http.Request, whois whoisFunc, users nodeUserPolicy) {
	var ul, dn, pp, nn, nt, nu string

	who, err := whois(r.Context(), r.RemoteAddr)
	if err != nil {
		slog.Error("whois lookup failed", "error", err, "remote", r.RemoteAddr)
	} else {
		slog.Debug("set Tailscale-* headers",
			slog.String("remote", r.RemoteAddr),
			slog.String("node", string(who.Node.StableID)),
		)

		nn = strings.TrimSuffix(who.Node.Name, ".")
		nt = strings.Join(who.Node.Tags, ",")
		nu = users.user(who.Node, nn)
		if !who.Node.IsTagged() {
			ul = who.UserProfile.LoginName
			dn = who.UserProfile.DisplayName
			pp = who.UserProfile.ProfilePicURL
		}
	}

	h.Set("Tailscale-User-Login", ul)
	h.Set("Tailscale-User-Name", dn)
	h.Set("Tailscale-User-Profile-Pic", pp)
	h.Set("Tailscale-Node-Name", nn)
	h.Set("Tailscale-Node-Tags", nt)
	h.Set("Tailscale-Node-User", nu)
}

// commandOutput sends cmd's output to stdout and stderr unchanged when
// inherit is set, so a service manager gets the command's lines as written.
// Otherwise ts-plug logs each line.
func commandOutput(cmd *exec.Cmd, inherit bool, stdout, stderr io.Writer) error {
	if inherit {
		cmd.Stdout, cmd.Stderr = stdout, stderr
		return nil
	}
	return attachLogging(cmd)
}

// attachLogging attaches logging to a command's stdout and stderr
// and logs them to the slog logger.
// It returns an error if it fails to attach the pipes.
func attachLogging(cmd *exec.Cmd) error {

	stdoutPipe, err := cmd.StdoutPipe()
	if err != nil {
		return err
	}
	stderrPipe, err := cmd.StderrPipe()
	if err != nil {
		return err
	}

	// log stdout
	go func() {
		scanner := bufio.NewScanner(stdoutPipe)
		for scanner.Scan() {
			slog.Info(fmt.Sprintf("cmd > %s", scanner.Text()))
		}
		if err := scanner.Err(); err != nil {
			slog.Error("reading stdout failed", "error", err)
		}
	}()

	// log stderr
	go func() {
		scanner := bufio.NewScanner(stderrPipe)
		for scanner.Scan() {
			slog.Info(fmt.Sprintf("cmd stderr> %s", scanner.Text()))
		}
		if err := scanner.Err(); err != nil {
			slog.Error("reading stderr failed", "error", err)
		}
	}()

	return nil
}

type PortMapFlag struct {
	In     int
	Out    int
	Host   netip.Addr
	Socket string
	isSet  bool

	defaultIn  int
	defaultOut int
}

// NewPortMapFlag creates a new PortMapFlag with default in/out ports
func NewPortMapFlag(in, out int) *PortMapFlag {
	return &PortMapFlag{
		defaultIn:  in,
		defaultOut: out,
	}
}

func (p *PortMapFlag) String() string {
	if !p.isSet {
		return fmt.Sprintf("%d:%d", p.defaultIn, p.defaultOut)
	}
	if p.Socket != "" {
		return fmt.Sprintf("%d:unix:%s", p.In, p.Socket)
	}
	if p.Host.IsValid() {
		return fmt.Sprintf("%d:%s", p.In, netip.AddrPortFrom(p.Host, uint16(p.Out)))
	}
	return fmt.Sprintf("%d:%d", p.In, p.Out)
}

func (p *PortMapFlag) IsSet() bool {
	return p.isSet
}

func (p *PortMapFlag) Set(value string) error {
	p.isSet = true
	p.Socket = ""
	p.Host = netip.Addr{}

	if value == "" {
		p.In = p.defaultIn
		p.Out = p.defaultOut
		return nil
	}

	in, out, mapped := strings.Cut(value, ":")
	inPort, err := strconv.Atoi(in)
	if err != nil {
		return fmt.Errorf("invalid in port format: %s", in)
	}
	p.In = inPort
	if !mapped {
		p.Out = inPort
		return nil
	}
	if socket, ok := strings.CutPrefix(out, "unix:"); ok {
		if !filepath.IsAbs(socket) {
			return fmt.Errorf("unix socket upstream must be an absolute filesystem path, not abstract or relative: %s", value)
		}
		p.Socket = socket
		return nil
	}
	if strings.Contains(out, ":") {
		upstream, err := netip.ParseAddrPort(out)
		if err != nil {
			return fmt.Errorf("upstream must be a port, ip:port or unix:<path>: %s", out)
		}
		p.Host = upstream.Addr()
		p.Out = int(upstream.Port())
		return nil
	}
	outPort, err := strconv.Atoi(out)
	if err != nil {
		return fmt.Errorf("invalid out port format: %s", out)
	}
	p.Out = outPort
	return nil
}

type tagsFlag []string

func (t *tagsFlag) String() string { return strings.Join(*t, ",") }

func (t *tagsFlag) Set(value string) error {
	if value == "" {
		*t = nil
		return nil
	}
	tags := strings.Split(value, ",")
	for _, tag := range tags {
		if err := tailcfg.CheckTag(tag); err != nil {
			return fmt.Errorf("%q: %w", tag, err)
		}
	}
	*t = tags
	return nil
}
