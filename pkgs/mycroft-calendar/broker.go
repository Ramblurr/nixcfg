package main

import (
	"context"
	"crypto/rand"
	"encoding/base64"
	"encoding/json"
	"errors"
	"log"
	"os"
	"path/filepath"
	"sync"
	"time"
)

const (
	pendingFor = 15 * time.Minute
	grantFile  = "grant.json"
)

// grant is the member's persisted authorization: one refresh token and the
// one calendar the member chose.
type grant struct {
	Refresh   string `json:"refresh_token"`
	Calendar  string `json:"calendar_id"`
	Name      string `json:"calendar_name"`
	Reconnect bool   `json:"reconnect_required,omitempty"`
}

// flow is one pending connection. It is unclaimed until a browser session
// posts /connect, authorizing while state is outstanding, and choosing once
// Google returned a grant.
type flow struct {
	expires   time.Time
	session   string
	state     string
	verifier  string
	refresh   string
	calendars map[string]calendar // by opaque handle
}

type broker struct {
	cfg config
	key []byte // per-process CSRF key, so a restart voids old forms

	mu     sync.Mutex
	grant  *grant
	flow   *flow
	failed bool

	tokMu     sync.Mutex // serializes refreshes
	access    string
	accessExp time.Time
}

func newBroker(cfg config) (*broker, error) {
	b := &broker{cfg: cfg, key: []byte(randomToken())}
	if err := os.Chmod(cfg.stateDir, 0o700); err != nil {
		return nil, errors.New("state directory unavailable")
	}
	raw, err := os.ReadFile(filepath.Join(cfg.stateDir, grantFile))
	switch {
	case errors.Is(err, os.ErrNotExist):
	case err != nil:
		return nil, errors.New("grant unreadable")
	default:
		var g grant
		if json.Unmarshal(raw, &g) != nil || g.Refresh == "" || g.Calendar == "" {
			log.Print("ignoring malformed grant")
		} else {
			b.grant = &g
		}
	}
	return b, nil
}

func randomToken() string {
	buf := make([]byte, 32)
	rand.Read(buf)
	return base64.RawURLEncoding.EncodeToString(buf)
}

// saveGrant atomically replaces the persisted grant, or removes it for nil.
func (b *broker) saveGrant(g *grant) error {
	path := filepath.Join(b.cfg.stateDir, grantFile)
	if g == nil {
		if err := os.Remove(path); err != nil && !errors.Is(err, os.ErrNotExist) {
			return err
		}
		return nil
	}
	raw, err := json.Marshal(g)
	if err != nil {
		return err
	}
	tmp, err := os.CreateTemp(b.cfg.stateDir, ".grant-*")
	if err != nil {
		return err
	}
	defer os.Remove(tmp.Name())
	if _, err := tmp.Write(raw); err != nil {
		tmp.Close()
		return err
	}
	if err := tmp.Sync(); err != nil {
		tmp.Close()
		return err
	}
	if err := tmp.Close(); err != nil {
		return err
	}
	if err := os.Rename(tmp.Name(), path); err != nil {
		return err
	}
	dir, err := os.Open(b.cfg.stateDir)
	if err != nil {
		return err
	}
	defer dir.Close()
	return dir.Sync()
}

// currentFlow drops an expired flow. Callers hold mu.
func (b *broker) currentFlow() *flow {
	if b.flow != nil && !b.cfg.now().Before(b.flow.expires) {
		b.dropFlow()
	}
	return b.flow
}

// dropFlow discards the pending flow and revokes any grant it obtained but
// never stored. Callers hold mu.
func (b *broker) dropFlow() {
	if b.flow != nil && b.flow.refresh != "" {
		b.revokeLater(b.flow.refresh)
	}
	b.flow = nil
}

func (b *broker) revokeLater(token string) {
	go func() {
		ctx, cancel := context.WithTimeout(context.Background(), 30*time.Second)
		defer cancel()
		if b.revoke(ctx, token) != nil {
			log.Print("revoking an unused grant failed")
		}
	}()
}

func (b *broker) status() string {
	b.mu.Lock()
	defer b.mu.Unlock()
	return b.statusLocked()
}

func (b *broker) statusLocked() string {
	switch {
	case b.cfg.client == nil:
		return "unconfigured"
	case b.currentFlow() != nil:
		return "pending"
	case b.grant != nil && b.grant.Reconnect:
		return "reconnect_required"
	case b.grant != nil:
		return "connected"
	case b.failed:
		return "failed"
	}
	return "disconnected"
}

// authorize opens a fresh pending flow for the browser unless a working
// grant exists.
func (b *broker) authorize() string {
	b.mu.Lock()
	defer b.mu.Unlock()
	switch s := b.statusLocked(); s {
	case "unconfigured", "connected":
		return s
	}
	b.dropFlow()
	b.failed = false
	b.flow = &flow{expires: b.cfg.now().Add(pendingFor)}
	return "pending"
}

// disconnect revokes the grant at Google, then forgets it. When Google
// cannot be reached the grant stays so the member can retry.
func (b *broker) disconnect(ctx context.Context) (string, error) {
	b.mu.Lock()
	b.dropFlow()
	b.failed = false
	g := b.grant
	b.mu.Unlock()
	if b.cfg.client == nil {
		return "unconfigured", nil
	}
	if g == nil {
		return "disconnected", nil
	}
	if b.revoke(ctx, g.Refresh) != nil {
		return "", errUnavailable
	}
	b.mu.Lock()
	defer b.mu.Unlock()
	if b.grant == g {
		if b.saveGrant(nil) != nil {
			log.Print("removing the grant failed")
			return "", errUnavailable
		}
		b.grant = nil
		b.access = ""
	}
	return b.statusLocked(), nil
}

// accessToken returns a live access token and the granted calendar ID.
func (b *broker) accessToken(ctx context.Context) (string, string, error) {
	b.tokMu.Lock()
	defer b.tokMu.Unlock()
	b.mu.Lock()
	g, access, exp := b.grant, b.access, b.accessExp
	b.mu.Unlock()
	if b.cfg.client == nil || g == nil || g.Reconnect {
		return "", "", errNotConnected
	}
	if access != "" && b.cfg.now().Before(exp) {
		return access, g.Calendar, nil
	}
	access, ttl, err := b.refresh(ctx, g.Refresh)
	b.mu.Lock()
	defer b.mu.Unlock()
	if b.grant != g {
		return "", "", errUnavailable
	}
	if errors.Is(err, errInvalidGrant) {
		broken := *g
		broken.Reconnect = true
		if b.saveGrant(&broken) != nil {
			log.Print("recording the broken grant failed")
		}
		b.grant = &broken
		log.Print("google rejected the grant, reconnect required")
		return "", "", errNotConnected
	}
	if err != nil {
		return "", "", errUnavailable
	}
	b.access, b.accessExp = access, b.cfg.now().Add(ttl-time.Minute)
	return access, g.Calendar, nil
}

func (b *broker) dropAccess(access string) {
	b.mu.Lock()
	defer b.mu.Unlock()
	if b.access == access {
		b.access = ""
	}
}
