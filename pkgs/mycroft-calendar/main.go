// Command mycroft-calendar serves a member’s Calendar agent socket and browser consent.
package main

import (
	"context"
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"errors"
	"fmt"
	"io"
	"log"
	"net"
	"net/http"
	"net/url"
	"os"
	"os/signal"
	"path/filepath"
	"slices"
	"strings"
	"syscall"
	"time"
)

var googleEndpoints = endpoints{
	auth:   "https://accounts.google.com/o/oauth2/v2/auth",
	token:  "https://oauth2.googleapis.com/token",
	revoke: "https://oauth2.googleapis.com/revoke",
	api:    "https://www.googleapis.com/calendar/v3",
}

type endpoints struct{ auth, token, revoke, api string }

type client struct{ id, secret, redirect string }

type config struct {
	origin       string // https://host[:port], no path
	login        string // owner of the agent socket
	browserLogin string // optional browser-only member, never bound to an agent socket
	stateDir     string
	client       *client // nil when credentials are missing or unusable
	google       endpoints
	http         *http.Client
	now          func() time.Time
}

func main() {
	log.SetFlags(0)
	cfg, err := configFromEnv()
	if err != nil {
		log.Fatal(err)
	}
	if cfg.client == nil {
		log.Print("google client credentials unavailable, serving as unconfigured")
	}
	ctx, stop := signal.NotifyContext(context.Background(), syscall.SIGINT, syscall.SIGTERM)
	defer stop()
	b, err := newBroker(cfg)
	if err != nil {
		log.Fatal(err)
	}
	if err := b.serve(ctx, os.Getenv("RUNTIME_DIRECTORY")); err != nil {
		log.Fatal(err)
	}
}

func configFromEnv() (config, error) {
	cfg := config{
		login:        os.Getenv("CALENDAR_LOGIN"),
		browserLogin: os.Getenv("CALENDAR_BROWSER_LOGIN"),
		stateDir:     os.Getenv("STATE_DIRECTORY"),
		google:       googleEndpoints,
		http:         &http.Client{Timeout: 30 * time.Second},
		now:          time.Now,
	}
	origin, err := parseOrigin(os.Getenv("CALENDAR_ORIGIN"))
	if err != nil {
		return cfg, err
	}
	cfg.origin = origin
	if cfg.login == "" || strings.ContainsAny(cfg.login, " \t\r\n") {
		return cfg, errors.New("CALENDAR_LOGIN must be one login")
	}
	if cfg.browserLogin == cfg.login || strings.ContainsAny(cfg.browserLogin, " \t\r\n") {
		return cfg, errors.New("invalid browser-only login")
	}
	for _, name := range []string{"STATE_DIRECTORY", "RUNTIME_DIRECTORY", "CREDENTIALS_DIRECTORY"} {
		if v := os.Getenv(name); v == "" || !filepath.IsAbs(v) {
			return cfg, fmt.Errorf("%s must be an absolute path", name)
		}
	}
	cfg.client = loadClient(filepath.Join(os.Getenv("CREDENTIALS_DIRECTORY"), "google-client.json"), origin+"/oauth/callback")
	return cfg, nil
}

func parseOrigin(s string) (string, error) {
	u, err := url.Parse(s)
	if err != nil || u.Scheme != "https" || u.Host == "" || u.User != nil ||
		(u.Path != "" && u.Path != "/") || u.RawQuery != "" || u.Fragment != "" {
		return "", errors.New("CALENDAR_ORIGIN must be an https origin without a path")
	}
	return "https://" + u.Host, nil
}

// loadClient reads Google's Web OAuth client JSON. It ignores the file's
// endpoint URLs and requires the exact production redirect.
func loadClient(path, redirect string) *client {
	raw, err := os.ReadFile(path)
	if err != nil {
		return nil
	}
	var f struct {
		Web struct {
			ClientID     string   `json:"client_id"`
			ClientSecret string   `json:"client_secret"`
			RedirectURIs []string `json:"redirect_uris"`
		} `json:"web"`
	}
	if json.Unmarshal(raw, &f) != nil || f.Web.ClientID == "" || f.Web.ClientSecret == "" ||
		!slices.Contains(f.Web.RedirectURIs, redirect) {
		return nil
	}
	return &client{id: f.Web.ClientID, secret: f.Web.ClientSecret, redirect: redirect}
}

func (b *broker) browserOnly() bool { return b.cfg.login == b.cfg.browserLogin }

func (b *broker) browserMember() (*broker, error) {
	cfg := b.cfg
	cfg.login = cfg.browserLogin
	id := sha256.Sum256([]byte(cfg.login))
	cfg.stateDir = filepath.Join(cfg.stateDir, "browser-"+hex.EncodeToString(id[:]))
	if err := os.MkdirAll(cfg.stateDir, 0o700); err != nil {
		return nil, err
	}
	return newBroker(cfg)
}

// serve listens on browser.sock (owner only, for the trusted ingress) and
// agent.sock (owner and group) until ctx ends.
func (b *broker) serve(ctx context.Context, runtimeDir string) error {
	syscall.Umask(0o077)
	handler := b.browserHandler()
	if login := b.cfg.browserLogin; login != "" {
		member, err := b.browserMember()
		owner := handler
		var other http.Handler
		if err == nil {
			other = member.browserHandler()
		} else {
			log.Print("browser-only member unavailable")
			other = http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
				http.Error(w, "Unavailable", http.StatusServiceUnavailable)
			})
		}
		handler = http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
			if r.Header.Get("Tailscale-User-Login") == login {
				other.ServeHTTP(w, r)
				return
			}
			owner.ServeHTTP(w, r)
		})
	}
	browserLn, err := listenUnix(filepath.Join(runtimeDir, "browser.sock"), 0o600)
	if err != nil {
		return err
	}
	agentLn, err := listenUnix(filepath.Join(runtimeDir, "agent.sock"), 0o660)
	if err != nil {
		browserLn.Close()
		return err
	}
	srv := &http.Server{
		Handler:           handler,
		ReadHeaderTimeout: 10 * time.Second,
		ReadTimeout:       30 * time.Second,
		WriteTimeout:      60 * time.Second,
		MaxHeaderBytes:    16 << 10,
		ErrorLog:          log.New(io.Discard, "", 0),
	}
	errc := make(chan error, 2)
	go func() { errc <- srv.Serve(browserLn) }()
	go func() { errc <- b.serveAgent(agentLn) }()
	select {
	case <-ctx.Done():
	case err = <-errc:
	}
	agentLn.Close()
	shutdown, cancel := context.WithTimeout(context.Background(), 5*time.Second)
	defer cancel()
	srv.Shutdown(shutdown)
	return err
}

func listenUnix(path string, mode os.FileMode) (net.Listener, error) {
	if err := os.Remove(path); err != nil && !errors.Is(err, os.ErrNotExist) {
		return nil, err
	}
	ln, err := net.Listen("unix", path)
	if err != nil {
		return nil, err
	}
	if err := os.Chmod(path, mode); err != nil {
		ln.Close()
		return nil, err
	}
	return ln, nil
}
