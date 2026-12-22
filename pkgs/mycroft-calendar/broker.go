package main

import (
	"context"
	"crypto/hmac"
	"crypto/rand"
	"crypto/sha256"
	"encoding/base64"
	"encoding/json"
	"errors"
	"log"
	"os"
	"path/filepath"
	"regexp"
	"sync"
	"time"
)

const (
	pendingFor   = 15 * time.Minute
	grantFile    = "grant.json"
	grantVersion = 2
)

// memberKind says how a broker's member reaches it.
type memberKind int

const (
	// agentMember connects when their agent asks, over agent.sock.
	agentMember memberKind = iota
	// browserTest starts consent in the browser and grants calendar names
	// only. No agent reaches it.
	browserTest
	// devMember starts consent in the browser or over the dev socket, with
	// the same scopes as an agent member.
	devMember
)

type access string

const (
	accessOff   access = "off"
	accessRead  access = "read"
	accessWrite access = "write"
)

// grant is the member's persisted authorization: one refresh token for one
// Google account and the calendars the member chose. A grant is never
// mutated once published, so readers may keep a snapshot without the lock.
type grant struct {
	Version   int         `json:"version"`
	Refresh   string      `json:"refresh_token"`
	Events    bool        `json:"events_scope"` // Google granted calendar.events
	Key       string      `json:"calendar_key"` // derives the agent's calendar IDs
	Calendars []selection `json:"calendars"`
	Reconnect bool        `json:"reconnect_required,omitempty"`
}

type selection struct {
	GoogleID string `json:"google_id"`
	Name     string `json:"name"`
	Access   access `json:"access"`
}

var calendarIDChars = regexp.MustCompile(`^[A-Za-z0-9_-]{1,128}$`)

// calendarID is the opaque ID the agent uses for a Google calendar. The
// per-connection key keeps it stable across restarts and re-selection, and
// distinct between members.
func (g *grant) calendarID(googleID string) string {
	mac := hmac.New(sha256.New, []byte(g.Key))
	mac.Write([]byte(googleID))
	return "cal_" + base64.RawURLEncoding.EncodeToString(mac.Sum(nil)[:16])
}

func (g *grant) lookup(id string) (selection, bool) {
	for _, s := range g.Calendars {
		if hmac.Equal([]byte(g.calendarID(s.GoogleID)), []byte(id)) {
			return s, true
		}
	}
	return selection{}, false
}

// parseGrant reads a persisted grant. A grant from before multiple calendars
// becomes one selection with write access, since that picker offered only
// writable calendars. legacyEvents says whether such a grant came with event
// access. migrated reports that the caller should persist the result.
func parseGrant(raw []byte, legacyEvents bool) (g *grant, migrated bool, ok bool) {
	var f struct {
		grant
		LegacyCalendar string `json:"calendar_id"`
		LegacyName     string `json:"calendar_name"`
	}
	if json.Unmarshal(raw, &f) != nil || f.Refresh == "" {
		return nil, false, false
	}
	if f.Version == 0 && f.LegacyCalendar != "" {
		name := f.LegacyName
		if name == f.LegacyCalendar { // the old picker fell back to the raw ID
			name = ""
		}
		return &grant{
			Version:   grantVersion,
			Refresh:   f.Refresh,
			Events:    legacyEvents,
			Key:       randomToken(),
			Calendars: []selection{{GoogleID: f.LegacyCalendar, Name: name, Access: accessWrite}},
			Reconnect: f.Reconnect,
		}, true, true
	}
	g = &f.grant
	if g.Version != grantVersion || g.Key == "" {
		return nil, false, false
	}
	seen := map[string]bool{}
	for _, s := range g.Calendars {
		if s.GoogleID == "" || seen[s.GoogleID] || (s.Access != accessRead && s.Access != accessWrite) {
			return nil, false, false
		}
		seen[s.GoogleID] = true
	}
	return g, false, true
}

// flow is one pending connection. It is unclaimed until a browser session
// posts /connect, authorizing while state is outstanding, and choosing once
// Google returned a grant.
type flow struct {
	expires  time.Time
	session  string
	state    string
	verifier string
	refresh  string
	events   bool
	picker   *picker
}

type broker struct {
	cfg  config
	kind memberKind
	key  []byte // per-process CSRF key, so a restart voids old forms

	mu     sync.Mutex
	grant  *grant
	flow   *flow
	edit   *picker // a browser changing the calendars of the current grant
	failed bool

	tokMu     sync.Mutex // serializes refreshes
	access    string
	accessExp time.Time
}

func newBroker(cfg config, kind memberKind) (*broker, error) {
	b := &broker{cfg: cfg, kind: kind, key: []byte(randomToken())}
	if err := os.Chmod(cfg.stateDir, 0o700); err != nil {
		return nil, errors.New("state directory unavailable")
	}
	raw, err := os.ReadFile(filepath.Join(cfg.stateDir, grantFile))
	switch {
	case errors.Is(err, os.ErrNotExist):
	case err != nil:
		return nil, errors.New("grant unreadable")
	default:
		g, migrated, ok := parseGrant(raw, kind == agentMember)
		if !ok {
			log.Print("ignoring malformed grant")
			break
		}
		if migrated {
			if b.saveGrant(g) != nil {
				log.Print("saving the migrated grant failed")
			} else {
				log.Print("migrated the grant to multiple calendars")
			}
		}
		b.grant = g
	}
	return b, nil
}

func randomToken() string {
	buf := make([]byte, 32)
	rand.Read(buf)
	return base64.RawURLEncoding.EncodeToString(buf)
}

// needsEvents says whether this member's connection must include event
// access.
func (b *broker) needsEvents() bool { return b.kind != browserTest }

// browserStarts says whether the member may start consent from the browser.
func (b *broker) browserStarts() bool { return b.kind != agentMember }

// usable reports whether g serves this member without new consent.
func (b *broker) usable(g *grant) bool {
	return g != nil && !g.Reconnect && (g.Events || !b.needsEvents())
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

// publish stores g as the member's grant. Callers hold mu.
func (b *broker) publish(g *grant) error {
	if err := b.saveGrant(g); err != nil {
		return err
	}
	if b.grant == nil || b.grant.Refresh != g.Refresh {
		b.access = ""
	}
	b.grant, b.flow, b.edit, b.failed = g, nil, nil, false
	return nil
}

// currentFlow drops an expired flow. Callers hold mu.
func (b *broker) currentFlow() *flow {
	if b.flow != nil && !b.cfg.now().Before(b.flow.expires) {
		b.dropFlow()
	}
	return b.flow
}

// dropFlow discards the pending flow and any grant it obtained but never
// stored. Callers hold mu.
func (b *broker) dropFlow() {
	if b.flow != nil && b.flow.refresh != "" {
		b.discard(b.flow.refresh)
	}
	b.flow = nil
}

// discard forgets a refresh token that was never stored. Google revokes the
// whole authorization of an account for this client, not one token, so while
// a grant is stored the token stays unrevoked rather than risk revoking the
// working grant with it. Callers hold mu.
func (b *broker) discard(token string) {
	if b.grant != nil {
		return
	}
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
	case b.grant != nil && !b.usable(b.grant):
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
	b.startFlow()
	return "pending"
}

// startFlow replaces any pending flow with a fresh unclaimed one. Callers
// hold mu.
func (b *broker) startFlow() *flow {
	b.dropFlow()
	b.failed = false
	b.edit = nil
	b.flow = &flow{expires: b.cfg.now().Add(pendingFor)}
	return b.flow
}

// disconnect revokes the grant at Google, then forgets it. When Google
// cannot be reached the grant stays so the member can retry.
func (b *broker) disconnect(ctx context.Context) (string, error) {
	b.mu.Lock()
	b.dropFlow()
	b.failed = false
	b.edit = nil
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
	if b.grant != nil && b.grant.Refresh == g.Refresh {
		if b.saveGrant(nil) != nil {
			log.Print("removing the grant failed")
			return "", errUnavailable
		}
		b.grant, b.edit = nil, nil
		b.access = ""
	}
	return b.statusLocked(), nil
}

// usableGrant returns the current grant when it serves this member.
func (b *broker) usableGrant() *grant {
	b.mu.Lock()
	defer b.mu.Unlock()
	if b.cfg.client == nil || !b.usable(b.grant) {
		return nil
	}
	return b.grant
}

// accessToken returns a live access token for g's refresh token, as long as
// that token is still the member's.
func (b *broker) accessToken(ctx context.Context, g *grant) (string, error) {
	b.tokMu.Lock()
	defer b.tokMu.Unlock()
	b.mu.Lock()
	cur, access, exp := b.grant, b.access, b.accessExp
	b.mu.Unlock()
	if b.cfg.client == nil || !b.usable(cur) || cur.Refresh != g.Refresh {
		return "", errNotConnected
	}
	if access != "" && b.cfg.now().Before(exp) {
		return access, nil
	}
	access, ttl, err := b.refresh(ctx, g.Refresh)
	b.mu.Lock()
	defer b.mu.Unlock()
	if b.grant == nil || b.grant.Refresh != g.Refresh {
		return "", errUnavailable
	}
	if errors.Is(err, errInvalidGrant) {
		broken := *b.grant
		broken.Reconnect = true
		if b.saveGrant(&broken) != nil {
			log.Print("recording the broken grant failed")
		}
		b.grant, b.edit = &broken, nil
		log.Print("google rejected the grant, reconnect required")
		return "", errNotConnected
	}
	if err != nil {
		return "", errUnavailable
	}
	b.access, b.accessExp = access, b.cfg.now().Add(ttl-time.Minute)
	return access, nil
}

func (b *broker) dropAccess(access string) {
	b.mu.Lock()
	defer b.mu.Unlock()
	if b.access == access {
		b.access = ""
	}
}
