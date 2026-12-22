package main

import (
	"encoding/json"
	"os"
	"path/filepath"
	"testing"
	"time"
)

// TestSocketFixture serves the broker's agent sockets against fakeGoogle for
// a client outside Go, such as the Swamp behavior. It runs only when
// MYCROFT_CALENDAR_FIXTURE names an existing directory whose path is short
// enough for a Unix socket:
//
//	MYCROFT_CALENDAR_FIXTURE=$dir go test -run TestSocketFixture -timeout 30m .
//
// Viki's agent.sock then serves Family <Kids> (write) and School (read), and
// Casey's dev.sock his primary calendar (write). calendars.json lists both by
// socket name and appears once the sockets are ready. Create a file named
// stop in the directory to end the run.
func TestSocketFixture(t *testing.T) {
	dir := os.Getenv("MYCROFT_CALENDAR_FIXTURE")
	if dir == "" {
		t.Skip("MYCROFT_CALENDAR_FIXTURE is not set")
	}
	h := newHarnessIn(t, dir)
	h.cfg.browserLogin = casey
	h.cfg.devSocket = filepath.Join(dir, "dev.sock")
	h.restart()
	h.connect(map[string]access{family: accessWrite, school: accessRead})
	h.browserLogin = casey
	h.consent(map[string]access{primary: accessWrite})

	raw, err := json.MarshalIndent(map[string][]cal{
		"agent.sock": h.calendars(),
		"dev.sock":   h.calendarsAt("dev.sock"),
	}, "", "  ")
	if err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(filepath.Join(dir, "calendars.json"), append(raw, '\n'), 0o600); err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { os.Remove(filepath.Join(dir, "calendars.json")) })
	deadline, ok := t.Deadline()
	if !ok {
		deadline = time.Now().Add(time.Hour)
	}
	for time.Until(deadline) > 10*time.Second {
		if _, err := os.Stat(filepath.Join(dir, "stop")); err == nil {
			return
		}
		time.Sleep(100 * time.Millisecond)
	}
}
