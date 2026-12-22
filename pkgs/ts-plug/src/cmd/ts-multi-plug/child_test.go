// Copyright (c) Tailscale Inc & AUTHORS
// SPDX-License-Identifier: BSD-3-Clause

package main

import (
	"bytes"
	"errors"
	"os"
	"os/exec"
	"os/signal"
	"path/filepath"
	"strconv"
	"strings"
	"sync"
	"syscall"
	"testing"
	"time"
)

// TestChildHelperProcess runs as a deterministic child process when
// TS_PLUG_TEST_CHILD_MODE is set.
func TestChildHelperProcess(t *testing.T) {
	mode := os.Getenv("TS_PLUG_TEST_CHILD_MODE")
	if mode == "" {
		return
	}

	readyFile := os.Getenv("TS_PLUG_TEST_READY_FILE")
	termFile := os.Getenv("TS_PLUG_TEST_TERM_FILE")
	markerFile := os.Getenv("TS_PLUG_TEST_MARKER_FILE")
	pidFile := os.Getenv("TS_PLUG_TEST_PID_FILE")
	delayMs, _ := strconv.Atoi(os.Getenv("TS_PLUG_TEST_DELAY_MS"))
	exitCode, _ := strconv.Atoi(os.Getenv("TS_PLUG_TEST_EXIT_CODE"))

	if pidFile != "" {
		_ = os.WriteFile(pidFile, []byte(strconv.Itoa(os.Getpid())), 0o600)
	}

	switch mode {
	case "exit":
		if readyFile != "" {
			_ = os.WriteFile(readyFile, []byte("ready"), 0o600)
		}
		if delayMs > 0 {
			time.Sleep(time.Duration(delayMs) * time.Millisecond)
		}
		os.Exit(exitCode)

	case "drain":
		signal.Reset(syscall.SIGINT)
		sigCh := make(chan os.Signal, 4)
		signal.Notify(sigCh, syscall.SIGTERM)
		if readyFile != "" {
			_ = os.WriteFile(readyFile, []byte("ready"), 0o600)
		}
		<-sigCh
		if termFile != "" {
			_ = os.WriteFile(termFile, []byte("term"), 0o600)
		}
		if delayMs > 0 {
			time.Sleep(time.Duration(delayMs) * time.Millisecond)
		}
		if markerFile != "" {
			_ = os.WriteFile(markerFile, []byte("drained"), 0o600)
		}
		os.Exit(exitCode)

	case "default-term":
		signal.Reset(syscall.SIGTERM)
		if readyFile != "" {
			_ = os.WriteFile(readyFile, []byte("ready"), 0o600)
		}
		select {}

	case "ignore-term":
		sigCh := make(chan os.Signal, 4)
		signal.Notify(sigCh, syscall.SIGTERM)
		if readyFile != "" {
			_ = os.WriteFile(readyFile, []byte("ready"), 0o600)
		}
		for {
			<-sigCh
		}

	default:
		os.Exit(99)
	}
}

func helperChildCmd(t *testing.T, env map[string]string) *exec.Cmd {
	t.Helper()
	cmd := exec.Command(os.Args[0], "-test.run=^TestChildHelperProcess$")
	cmd.Env = append(os.Environ(), "GO_WANT_HELPER_PROCESS=1")
	for k, v := range env {
		cmd.Env = append(cmd.Env, k+"="+v)
	}
	return cmd
}

func waitForFile(t *testing.T, path string, timeout time.Duration) {
	t.Helper()
	deadline := time.Now().Add(timeout)
	for time.Now().Before(deadline) {
		if _, err := os.Stat(path); err == nil {
			return
		}
		time.Sleep(15 * time.Millisecond)
	}
	t.Fatalf("timed out waiting for %s", path)
}

func waitForPIDGone(t *testing.T, pid int, timeout time.Duration) {
	t.Helper()
	deadline := time.Now().Add(timeout)
	for time.Now().Before(deadline) {
		if err := syscall.Kill(pid, 0); errors.Is(err, syscall.ESRCH) {
			return
		}
		time.Sleep(15 * time.Millisecond)
	}
	t.Fatalf("pid %d still alive after %s", pid, timeout)
}

func readPIDFile(t *testing.T, path string) int {
	t.Helper()
	b, err := os.ReadFile(path)
	if err != nil {
		t.Fatalf("read pid file %s: %v", path, err)
	}
	pid, err := strconv.Atoi(strings.TrimSpace(string(b)))
	if err != nil {
		t.Fatalf("parse pid %q: %v", b, err)
	}
	return pid
}

func TestChildSupervisorGracefulDrain(t *testing.T) {
	for _, tc := range []struct {
		name     string
		exitCode string
	}{
		{"exit-0", "0"},
		{"exit-143", "143"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			dir := t.TempDir()
			ready := filepath.Join(dir, "ready")
			marker := filepath.Join(dir, "drained")
			cmd := helperChildCmd(t, map[string]string{
				"TS_PLUG_TEST_CHILD_MODE":  "drain",
				"TS_PLUG_TEST_READY_FILE":  ready,
				"TS_PLUG_TEST_MARKER_FILE": marker,
				"TS_PLUG_TEST_DELAY_MS":    "150",
				"TS_PLUG_TEST_EXIT_CODE":   tc.exitCode,
			})
			exited := make(chan struct{})
			child, err := startChild(cmd, 3*time.Second, func() { close(exited) })
			if err != nil {
				t.Fatal(err)
			}
			waitForFile(t, ready, 5*time.Second)

			if err := child.Stop(); err != nil {
				t.Fatalf("Stop() returned error: %v", err)
			}
			<-exited
			if !child.Exited() {
				t.Fatal("child.Exited() = false after Stop()")
			}
			if _, err := os.Stat(marker); err != nil {
				t.Fatalf("drain marker missing: %v", err)
			}
			if err := child.Stop(); err != nil {
				t.Fatalf("second Stop() returned error: %v", err)
			}
		})
	}
}

func TestChildSupervisorHungEscalation(t *testing.T) {
	dir := t.TempDir()
	ready := filepath.Join(dir, "ready")
	pidFile := filepath.Join(dir, "pid")
	cmd := helperChildCmd(t, map[string]string{
		"TS_PLUG_TEST_CHILD_MODE": "ignore-term",
		"TS_PLUG_TEST_READY_FILE": ready,
		"TS_PLUG_TEST_PID_FILE":   pidFile,
	})
	child, err := startChild(cmd, 200*time.Millisecond, nil)
	if err != nil {
		t.Fatal(err)
	}
	waitForFile(t, ready, 5*time.Second)
	pid := readPIDFile(t, pidFile)

	start := time.Now()
	err = child.Stop()
	elapsed := time.Since(start)
	if err == nil {
		t.Fatal("Stop() = nil for hung child, want timeout escalation error")
	}
	if elapsed < 180*time.Millisecond {
		t.Fatalf("Stop() returned too quickly (%s), expected grace wait before SIGKILL", elapsed)
	}
	if !child.Exited() {
		t.Fatal("child.Exited() = false after SIGKILL escalation")
	}
	waitForPIDGone(t, pid, 2*time.Second)
}

func TestChildSupervisorNormalAndErrorExit(t *testing.T) {
	for _, tc := range []struct {
		name        string
		exitCode    string
		wantExitErr bool
		wantStopErr bool
	}{
		{"normal-exit-0", "0", false, false},
		{"error-exit-7", "7", true, true},
	} {
		t.Run(tc.name, func(t *testing.T) {
			cmd := helperChildCmd(t, map[string]string{
				"TS_PLUG_TEST_CHILD_MODE": "exit",
				"TS_PLUG_TEST_EXIT_CODE":  tc.exitCode,
			})
			onExitCalled := make(chan struct{})
			child, err := startChild(cmd, 2*time.Second, func() { close(onExitCalled) })
			if err != nil {
				t.Fatal(err)
			}
			select {
			case <-child.Done():
			case <-time.After(5 * time.Second):
				t.Fatal("timed out waiting for child exit")
			}
			<-onExitCalled
			if gotErr := childExitResult(child.WaitErr()); (gotErr != nil) != tc.wantExitErr {
				t.Fatalf("childExitResult = %v, wantErr = %v", gotErr, tc.wantExitErr)
			}
			if gotErr := child.Stop(); (gotErr != nil) != tc.wantStopErr {
				t.Fatalf("Stop() after exit = %v, wantErr = %v", gotErr, tc.wantStopErr)
			}
		})
	}
}

func TestChildSupervisorUnexpectedShutdownExit(t *testing.T) {
	t.Run("non-zero-exit-before-deadline", func(t *testing.T) {
		for _, code := range []string{"1", "7", "137"} {
			t.Run("exit-"+code, func(t *testing.T) {
				dir := t.TempDir()
				ready := filepath.Join(dir, "ready")
				cmd := helperChildCmd(t, map[string]string{
					"TS_PLUG_TEST_CHILD_MODE": "drain",
					"TS_PLUG_TEST_READY_FILE": ready,
					"TS_PLUG_TEST_DELAY_MS":   "50",
					"TS_PLUG_TEST_EXIT_CODE":  code,
				})
				child, err := startChild(cmd, 3*time.Second, nil)
				if err != nil {
					t.Fatal(err)
				}
				waitForFile(t, ready, 5*time.Second)
				if err := child.Stop(); err == nil {
					t.Fatalf("Stop() = nil for child exiting %s during drain, want error", code)
				}
			})
		}
	})

	t.Run("external-signal-before-deadline", func(t *testing.T) {
		for _, tc := range []struct {
			name string
			sig  syscall.Signal
		}{
			{"sigkill", syscall.SIGKILL},
			{"sigint", syscall.SIGINT},
		} {
			t.Run(tc.name, func(t *testing.T) {
				dir := t.TempDir()
				ready := filepath.Join(dir, "ready")
				termFile := filepath.Join(dir, "term")
				pidFile := filepath.Join(dir, "pid")
				cmd := helperChildCmd(t, map[string]string{
					"TS_PLUG_TEST_CHILD_MODE": "drain",
					"TS_PLUG_TEST_READY_FILE": ready,
					"TS_PLUG_TEST_TERM_FILE":  termFile,
					"TS_PLUG_TEST_PID_FILE":   pidFile,
					"TS_PLUG_TEST_DELAY_MS":   "5000",
					"TS_PLUG_TEST_EXIT_CODE":  "0",
				})
				child, err := startChild(cmd, 5*time.Second, nil)
				if err != nil {
					t.Fatal(err)
				}
				waitForFile(t, ready, 5*time.Second)
				childPID := readPIDFile(t, pidFile)

				stopErrCh := make(chan error, 1)
				go func() { stopErrCh <- child.Stop() }()
				waitForFile(t, termFile, 5*time.Second)
				if err := syscall.Kill(childPID, tc.sig); err != nil {
					t.Fatal(err)
				}
				if err := <-stopErrCh; err == nil {
					t.Fatalf("Stop() = nil after child died from %s during drain, want error", tc.sig)
				}
			})
		}
	})

	t.Run("direct-sigterm-is-normal", func(t *testing.T) {
		dir := t.TempDir()
		ready := filepath.Join(dir, "ready")
		cmd := helperChildCmd(t, map[string]string{
			"TS_PLUG_TEST_CHILD_MODE": "default-term",
			"TS_PLUG_TEST_READY_FILE": ready,
		})
		child, err := startChild(cmd, 3*time.Second, nil)
		if err != nil {
			t.Fatal(err)
		}
		waitForFile(t, ready, 5*time.Second)
		if err := child.Stop(); err != nil {
			t.Fatalf("Stop() = %v for child terminated by SIGTERM, want nil", err)
		}
	})
}

func TestChildSupervisorStopAfterPriorExit(t *testing.T) {
	for _, tc := range []struct {
		name     string
		mode     string
		exitCode string
		killSig  syscall.Signal
		wantErr  bool
	}{
		{"exit-0", "exit", "0", 0, false},
		{"exit-143", "exit", "143", 0, false},
		{"sigterm", "default-term", "", syscall.SIGTERM, false},
		{"exit-7", "exit", "7", 0, true},
		{"sigkill", "ignore-term", "", syscall.SIGKILL, true},
	} {
		t.Run(tc.name, func(t *testing.T) {
			dir := t.TempDir()
			ready := filepath.Join(dir, "ready")
			pidFile := filepath.Join(dir, "pid")
			cmd := helperChildCmd(t, map[string]string{
				"TS_PLUG_TEST_CHILD_MODE": tc.mode,
				"TS_PLUG_TEST_READY_FILE": ready,
				"TS_PLUG_TEST_PID_FILE":   pidFile,
				"TS_PLUG_TEST_EXIT_CODE":  tc.exitCode,
			})
			child, err := startChild(cmd, 2*time.Second, nil)
			if err != nil {
				t.Fatal(err)
			}
			if tc.killSig != 0 {
				waitForFile(t, ready, 5*time.Second)
				if err := syscall.Kill(readPIDFile(t, pidFile), tc.killSig); err != nil {
					t.Fatal(err)
				}
			}
			select {
			case <-child.Done():
			case <-time.After(5 * time.Second):
				t.Fatal("timed out waiting for child exit")
			}
			if err := child.Stop(); (err != nil) != tc.wantErr {
				t.Fatalf("Stop() after prior %s = %v, wantErr = %v", tc.name, err, tc.wantErr)
			}
		})
	}
}

func TestChildSupervisorErrProcessDoneRaces(t *testing.T) {
	cases := []struct {
		name     string
		mode     string
		exitCode string
		finish   func(pid int) error
		wantErr  bool
	}{
		{
			name:     "exit-0",
			mode:     "drain",
			exitCode: "0",
			finish:   func(pid int) error { return syscall.Kill(pid, syscall.SIGTERM) },
			wantErr:  false,
		},
		{
			name:     "exit-143",
			mode:     "drain",
			exitCode: "143",
			finish:   func(pid int) error { return syscall.Kill(pid, syscall.SIGTERM) },
			wantErr:  false,
		},
		{
			name:    "sigterm",
			mode:    "default-term",
			finish:  func(pid int) error { return syscall.Kill(pid, syscall.SIGTERM) },
			wantErr: false,
		},
		{
			name:     "exit-7",
			mode:     "drain",
			exitCode: "7",
			finish:   func(pid int) error { return syscall.Kill(pid, syscall.SIGTERM) },
			wantErr:  true,
		},
		{
			name:    "sigkill",
			mode:    "ignore-term",
			finish:  func(pid int) error { return syscall.Kill(pid, syscall.SIGKILL) },
			wantErr: true,
		},
	}

	t.Run("signal-term-err-process-done", func(t *testing.T) {
		for _, tc := range cases {
			t.Run(tc.name, func(t *testing.T) {
				dir := t.TempDir()
				ready := filepath.Join(dir, "ready")
				pidFile := filepath.Join(dir, "pid")
				cmd := helperChildCmd(t, map[string]string{
					"TS_PLUG_TEST_CHILD_MODE": tc.mode,
					"TS_PLUG_TEST_READY_FILE": ready,
					"TS_PLUG_TEST_PID_FILE":   pidFile,
					"TS_PLUG_TEST_EXIT_CODE":  tc.exitCode,
				})
				child, err := startChild(cmd, 2*time.Second, nil)
				if err != nil {
					t.Fatal(err)
				}
				waitForFile(t, ready, 5*time.Second)
				pid := readPIDFile(t, pidFile)

				origSignal := child.signalTerm
				child.signalTerm = func() error {
					if err := tc.finish(pid); err != nil {
						return err
					}
					<-child.Done()
					err := origSignal()
					if !errors.Is(err, os.ErrProcessDone) {
						t.Errorf("expected os.ErrProcessDone from Signal after reap, got %v", err)
					}
					return err
				}

				if err := child.Stop(); (err != nil) != tc.wantErr {
					t.Fatalf("Stop() on SIGTERM ErrProcessDone (%s) = %v, wantErr = %v", tc.name, err, tc.wantErr)
				}
			})
		}
	})

	t.Run("timeout-kill-err-process-done", func(t *testing.T) {
		for _, tc := range cases {
			t.Run(tc.name, func(t *testing.T) {
				dir := t.TempDir()
				ready := filepath.Join(dir, "ready")
				pidFile := filepath.Join(dir, "pid")
				cmd := helperChildCmd(t, map[string]string{
					"TS_PLUG_TEST_CHILD_MODE": tc.mode,
					"TS_PLUG_TEST_READY_FILE": ready,
					"TS_PLUG_TEST_PID_FILE":   pidFile,
					"TS_PLUG_TEST_EXIT_CODE":  tc.exitCode,
				})
				child, err := startChild(cmd, 40*time.Millisecond, nil)
				if err != nil {
					t.Fatal(err)
				}
				waitForFile(t, ready, 5*time.Second)
				pid := readPIDFile(t, pidFile)

				child.signalTerm = func() error { return nil }
				origKill := child.kill
				child.kill = func() error {
					if err := tc.finish(pid); err != nil {
						return err
					}
					<-child.Done()
					err := origKill()
					if !errors.Is(err, os.ErrProcessDone) {
						t.Errorf("expected os.ErrProcessDone from Kill after reap, got %v", err)
					}
					return err
				}

				if err := child.Stop(); (err != nil) != tc.wantErr {
					t.Fatalf("Stop() on Kill ErrProcessDone (%s) = %v, wantErr = %v", tc.name, err, tc.wantErr)
				}
			})
		}
	})
}

var (
	builtPlugOnce sync.Once
	builtPlugPath string
	builtPlugErr  error
)

func TestMain(m *testing.M) {
	code := m.Run()
	if builtPlugPath != "" {
		_ = os.RemoveAll(filepath.Dir(builtPlugPath))
	}
	os.Exit(code)
}

func buildPlugBinary(t *testing.T) string {
	t.Helper()
	builtPlugOnce.Do(func() {
		dir, err := os.MkdirTemp("", "ts-plug-test-bin-*")
		if err != nil {
			builtPlugErr = err
			return
		}
		builtPlugPath = filepath.Join(dir, "ts-plug")
		cmd := exec.Command("go", "build", "-o", builtPlugPath, ".")
		out, err := cmd.CombinedOutput()
		if err != nil {
			builtPlugErr = errors.New(string(out) + ": " + err.Error())
		}
	})
	if builtPlugErr != nil {
		t.Fatalf("build ts-plug binary: %v", builtPlugErr)
	}
	return builtPlugPath
}

func plugCmdWithHelper(t *testing.T, plugArgs []string, childEnv map[string]string) (*exec.Cmd, *bytes.Buffer) {
	t.Helper()
	bin := buildPlugBinary(t)
	stateDir := filepath.Join(t.TempDir(), "tsnet")
	args := append([]string{"-hostname", "plugtest", "-dir", stateDir, "-inherit-output"}, plugArgs...)
	args = append(args, "--", os.Args[0], "-test.run=^TestChildHelperProcess$")
	cmd := exec.Command(bin, args...)
	cmd.Env = append(os.Environ(), "GO_WANT_HELPER_PROCESS=1")
	for k, v := range childEnv {
		cmd.Env = append(cmd.Env, k+"="+v)
	}
	var out bytes.Buffer
	cmd.Stdout = &out
	cmd.Stderr = &out
	return cmd, &out
}

func TestPlugChildShutdownFlagValidation(t *testing.T) {
	bin := buildPlugBinary(t)
	cmd := exec.Command(bin, "-child-shutdown-timeout", "-1s")
	out, err := cmd.CombinedOutput()
	if err == nil {
		t.Fatalf("expected non-zero exit for negative -child-shutdown-timeout, output: %s", out)
	}
	if !strings.Contains(string(out), "negative duration not allowed") {
		t.Fatalf("unexpected output: %s", out)
	}
}

func TestPlugGracefulDrainOnSIGTERM(t *testing.T) {
	dir := t.TempDir()
	ready := filepath.Join(dir, "ready")
	marker := filepath.Join(dir, "drained")
	pidFile := filepath.Join(dir, "pid")

	cmd, out := plugCmdWithHelper(t,
		[]string{"-child-shutdown-timeout", "5s"},
		map[string]string{
			"TS_PLUG_TEST_CHILD_MODE":  "drain",
			"TS_PLUG_TEST_READY_FILE":  ready,
			"TS_PLUG_TEST_MARKER_FILE": marker,
			"TS_PLUG_TEST_PID_FILE":    pidFile,
			"TS_PLUG_TEST_DELAY_MS":    "300",
			"TS_PLUG_TEST_EXIT_CODE":   "143",
		},
	)
	if err := cmd.Start(); err != nil {
		t.Fatal(err)
	}
	waitForFile(t, ready, 5*time.Second)
	childPID := readPIDFile(t, pidFile)

	if err := cmd.Process.Signal(syscall.SIGTERM); err != nil {
		t.Fatal(err)
	}
	if err := cmd.Wait(); err != nil {
		t.Fatalf("ts-plug exited with error after graceful drain: %v\noutput:\n%s", err, out.String())
	}
	if _, err := os.Stat(marker); err != nil {
		t.Fatalf("child did not finish graceful drain before ts-plug exited: %v\noutput:\n%s", err, out.String())
	}
	waitForPIDGone(t, childPID, 2*time.Second)
}

func TestPlugRepeatedSignalsDuringDrain(t *testing.T) {
	dir := t.TempDir()
	ready := filepath.Join(dir, "ready")
	marker := filepath.Join(dir, "drained")
	pidFile := filepath.Join(dir, "pid")

	cmd, out := plugCmdWithHelper(t,
		[]string{"-child-shutdown-timeout", "5s"},
		map[string]string{
			"TS_PLUG_TEST_CHILD_MODE":  "drain",
			"TS_PLUG_TEST_READY_FILE":  ready,
			"TS_PLUG_TEST_MARKER_FILE": marker,
			"TS_PLUG_TEST_PID_FILE":    pidFile,
			"TS_PLUG_TEST_DELAY_MS":    "500",
			"TS_PLUG_TEST_EXIT_CODE":   "143",
		},
	)
	if err := cmd.Start(); err != nil {
		t.Fatal(err)
	}
	waitForFile(t, ready, 5*time.Second)
	childPID := readPIDFile(t, pidFile)

	if err := cmd.Process.Signal(syscall.SIGTERM); err != nil {
		t.Fatal(err)
	}
	time.Sleep(80 * time.Millisecond)
	_ = cmd.Process.Signal(syscall.SIGTERM)
	time.Sleep(80 * time.Millisecond)
	_ = cmd.Process.Signal(syscall.SIGINT)

	if err := cmd.Wait(); err != nil {
		t.Fatalf("ts-plug failed on repeated signals: %v\noutput:\n%s", err, out.String())
	}
	if _, err := os.Stat(marker); err != nil {
		t.Fatalf("repeated signals cut child drain short: %v\noutput:\n%s", err, out.String())
	}
	if !strings.Contains(out.String(), "ignoring repeated signal") {
		t.Fatalf("expected repeated signal log, got:\n%s", out.String())
	}
	waitForPIDGone(t, childPID, 2*time.Second)
}

func TestPlugHungChildEscalation(t *testing.T) {
	dir := t.TempDir()
	ready := filepath.Join(dir, "ready")
	pidFile := filepath.Join(dir, "pid")

	cmd, out := plugCmdWithHelper(t,
		[]string{"-child-shutdown-timeout", "300ms"},
		map[string]string{
			"TS_PLUG_TEST_CHILD_MODE": "ignore-term",
			"TS_PLUG_TEST_READY_FILE": ready,
			"TS_PLUG_TEST_PID_FILE":   pidFile,
		},
	)
	if err := cmd.Start(); err != nil {
		t.Fatal(err)
	}
	waitForFile(t, ready, 5*time.Second)
	childPID := readPIDFile(t, pidFile)

	start := time.Now()
	if err := cmd.Process.Signal(syscall.SIGTERM); err != nil {
		t.Fatal(err)
	}
	err := cmd.Wait()
	elapsed := time.Since(start)
	if err == nil {
		t.Fatalf("ts-plug exited 0 after hung child SIGKILL escalation, want non-zero\noutput:\n%s", out.String())
	}
	if elapsed < 250*time.Millisecond {
		t.Fatalf("ts-plug exited too fast (%s) before grace timeout", elapsed)
	}
	if !strings.Contains(out.String(), "sending SIGKILL") {
		t.Fatalf("expected SIGKILL escalation log, got:\n%s", out.String())
	}
	waitForPIDGone(t, childPID, 2*time.Second)
}

func TestPlugStartupErrorStopsChild(t *testing.T) {
	dir := t.TempDir()
	ready := filepath.Join(dir, "ready")
	marker := filepath.Join(dir, "drained")
	pidFile := filepath.Join(dir, "pid")
	missingSock := filepath.Join(dir, "no-such-dir", "localapi.sock")

	cmd, out := plugCmdWithHelper(t,
		[]string{"-child-shutdown-timeout", "3s", "-localapi-socket", missingSock},
		map[string]string{
			"TS_PLUG_TEST_CHILD_MODE":  "drain",
			"TS_PLUG_TEST_READY_FILE":  ready,
			"TS_PLUG_TEST_MARKER_FILE": marker,
			"TS_PLUG_TEST_PID_FILE":    pidFile,
			"TS_PLUG_TEST_DELAY_MS":    "50",
			"TS_PLUG_TEST_EXIT_CODE":   "0",
		},
	)
	err := cmd.Run()
	if err == nil {
		t.Fatalf("expected non-zero exit on startup error\noutput:\n%s", out.String())
	}
	if !strings.Contains(out.String(), "stopping command gracefully") {
		t.Fatalf("expected graceful child stop on startup error, got:\n%s", out.String())
	}
	waitForPIDGone(t, readPIDFile(t, pidFile), 2*time.Second)
	if _, err := os.Stat(marker); err != nil {
		t.Fatalf("expected child to run drain handler on startup error: %v\noutput:\n%s", err, out.String())
	}
}

func TestPlugChildExitDuringStartup(t *testing.T) {
	for _, tc := range []struct {
		name     string
		exitCode string
		wantErr  bool
	}{
		{"normal-exit-0", "0", false},
		{"rollback-refusal-exit-2", "2", true},
		{"unexpected-exit-143-without-shutdown", "143", true},
	} {
		t.Run(tc.name, func(t *testing.T) {
			cmd, out := plugCmdWithHelper(t,
				[]string{"-child-shutdown-timeout", "3s"},
				map[string]string{
					"TS_PLUG_TEST_CHILD_MODE": "exit",
					"TS_PLUG_TEST_DELAY_MS":   "100",
					"TS_PLUG_TEST_EXIT_CODE":  tc.exitCode,
				},
			)
			done := make(chan error, 1)
			if err := cmd.Start(); err != nil {
				t.Fatal(err)
			}
			go func() { done <- cmd.Wait() }()
			select {
			case err := <-done:
				if (err != nil) != tc.wantErr {
					t.Fatalf("ts-plug exit err = %v, wantErr = %v\noutput:\n%s", err, tc.wantErr, out.String())
				}
			case <-time.After(10 * time.Second):
				_ = cmd.Process.Kill()
				t.Fatalf("ts-plug hung in startup after child exited\noutput:\n%s", out.String())
			}
		})
	}
}

func TestPlugDefaultLegacyImmediateKill(t *testing.T) {
	dir := t.TempDir()
	ready := filepath.Join(dir, "ready")
	marker := filepath.Join(dir, "drained")
	pidFile := filepath.Join(dir, "pid")

	cmd, out := plugCmdWithHelper(t,
		nil,
		map[string]string{
			"TS_PLUG_TEST_CHILD_MODE":  "drain",
			"TS_PLUG_TEST_READY_FILE":  ready,
			"TS_PLUG_TEST_MARKER_FILE": marker,
			"TS_PLUG_TEST_PID_FILE":    pidFile,
			"TS_PLUG_TEST_DELAY_MS":    "500",
			"TS_PLUG_TEST_EXIT_CODE":   "0",
		},
	)
	if err := cmd.Start(); err != nil {
		t.Fatal(err)
	}
	waitForFile(t, ready, 5*time.Second)
	childPID := readPIDFile(t, pidFile)

	if err := cmd.Process.Signal(syscall.SIGTERM); err != nil {
		t.Fatal(err)
	}
	if err := cmd.Wait(); err != nil {
		t.Fatalf("legacy ts-plug exited with error: %v\noutput:\n%s", err, out.String())
	}
	waitForPIDGone(t, childPID, 2*time.Second)
	if _, err := os.Stat(marker); err == nil {
		t.Fatalf("legacy mode (timeout 0) waited for drain marker; expected immediate kill")
	}
}

func TestPlugDrainNormalAndExpectedTermExits(t *testing.T) {
	for _, tc := range []struct {
		name     string
		mode     string
		exitCode string
	}{
		{"exit-0", "drain", "0"},
		{"exit-143", "drain", "143"},
		{"direct-sigterm", "default-term", "0"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			dir := t.TempDir()
			ready := filepath.Join(dir, "ready")
			pidFile := filepath.Join(dir, "pid")

			cmd, out := plugCmdWithHelper(t,
				[]string{"-child-shutdown-timeout", "5s"},
				map[string]string{
					"TS_PLUG_TEST_CHILD_MODE": tc.mode,
					"TS_PLUG_TEST_READY_FILE": ready,
					"TS_PLUG_TEST_PID_FILE":   pidFile,
					"TS_PLUG_TEST_DELAY_MS":   "50",
					"TS_PLUG_TEST_EXIT_CODE":  tc.exitCode,
				},
			)
			if err := cmd.Start(); err != nil {
				t.Fatal(err)
			}
			waitForFile(t, ready, 5*time.Second)
			childPID := readPIDFile(t, pidFile)

			if err := cmd.Process.Signal(syscall.SIGTERM); err != nil {
				t.Fatal(err)
			}
			if err := cmd.Wait(); err != nil {
				t.Fatalf("ts-plug exited with error for %s: %v\noutput:\n%s", tc.name, err, out.String())
			}
			if !strings.Contains(out.String(), "command exited cleanly") {
				t.Fatalf("expected clean exit log for %s, got:\n%s", tc.name, out.String())
			}
			waitForPIDGone(t, childPID, 2*time.Second)
		})
	}
}

func TestPlugDrainUnexpectedExitStatusPropagates(t *testing.T) {
	for _, code := range []string{"1", "7", "137"} {
		t.Run("exit-"+code, func(t *testing.T) {
			dir := t.TempDir()
			ready := filepath.Join(dir, "ready")
			pidFile := filepath.Join(dir, "pid")

			cmd, out := plugCmdWithHelper(t,
				[]string{"-child-shutdown-timeout", "5s"},
				map[string]string{
					"TS_PLUG_TEST_CHILD_MODE": "drain",
					"TS_PLUG_TEST_READY_FILE": ready,
					"TS_PLUG_TEST_PID_FILE":   pidFile,
					"TS_PLUG_TEST_DELAY_MS":   "50",
					"TS_PLUG_TEST_EXIT_CODE":  code,
				},
			)
			if err := cmd.Start(); err != nil {
				t.Fatal(err)
			}
			waitForFile(t, ready, 5*time.Second)
			childPID := readPIDFile(t, pidFile)

			if err := cmd.Process.Signal(syscall.SIGTERM); err != nil {
				t.Fatal(err)
			}
			err := cmd.Wait()
			if err == nil {
				t.Fatalf("ts-plug exited 0 when child exited %s during drain, want non-zero\noutput:\n%s", code, out.String())
			}
			var exitErr *exec.ExitError
			if !errors.As(err, &exitErr) || exitErr.ExitCode() != 1 {
				t.Fatalf("ts-plug exit err = %v, want exit status 1\noutput:\n%s", err, out.String())
			}
			if strings.Contains(out.String(), "command exited cleanly") {
				t.Fatalf("ts-plug logged clean exit when child exited %s during drain:\n%s", code, out.String())
			}
			waitForPIDGone(t, childPID, 2*time.Second)
		})
	}
}

func TestPlugDrainExternalSignalPropagates(t *testing.T) {
	for _, tc := range []struct {
		name string
		sig  syscall.Signal
	}{
		{"sigkill", syscall.SIGKILL},
		{"sigabrt", syscall.SIGABRT},
	} {
		t.Run(tc.name, func(t *testing.T) {
			dir := t.TempDir()
			ready := filepath.Join(dir, "ready")
			termFile := filepath.Join(dir, "term")
			pidFile := filepath.Join(dir, "pid")

			cmd, out := plugCmdWithHelper(t,
				[]string{"-child-shutdown-timeout", "5s"},
				map[string]string{
					"TS_PLUG_TEST_CHILD_MODE": "drain",
					"TS_PLUG_TEST_READY_FILE": ready,
					"TS_PLUG_TEST_TERM_FILE":  termFile,
					"TS_PLUG_TEST_PID_FILE":   pidFile,
					"TS_PLUG_TEST_DELAY_MS":   "5000",
					"TS_PLUG_TEST_EXIT_CODE":  "0",
				},
			)
			if err := cmd.Start(); err != nil {
				t.Fatal(err)
			}
			waitForFile(t, ready, 5*time.Second)
			childPID := readPIDFile(t, pidFile)

			if err := cmd.Process.Signal(syscall.SIGTERM); err != nil {
				t.Fatal(err)
			}
			waitForFile(t, termFile, 5*time.Second)
			if err := syscall.Kill(childPID, tc.sig); err != nil {
				t.Fatal(err)
			}
			err := cmd.Wait()
			if err == nil {
				t.Fatalf("ts-plug exited 0 when child died from %s during drain, want non-zero\noutput:\n%s", tc.sig, out.String())
			}
			var exitErr *exec.ExitError
			if !errors.As(err, &exitErr) || exitErr.ExitCode() != 1 {
				t.Fatalf("ts-plug exit err = %v, want exit status 1\noutput:\n%s", err, out.String())
			}
			if strings.Contains(out.String(), "command exited cleanly") {
				t.Fatalf("ts-plug logged clean exit when child died from %s during drain:\n%s", tc.sig, out.String())
			}
			waitForPIDGone(t, childPID, 2*time.Second)
		})
	}
}

func TestPlugChildSIGKILLRacingCancellationPropagates(t *testing.T) {
	dir := t.TempDir()
	ready := filepath.Join(dir, "ready")
	pidFile := filepath.Join(dir, "pid")

	cmd, out := plugCmdWithHelper(t,
		[]string{"-child-shutdown-timeout", "5s"},
		map[string]string{
			"TS_PLUG_TEST_CHILD_MODE": "ignore-term",
			"TS_PLUG_TEST_READY_FILE": ready,
			"TS_PLUG_TEST_PID_FILE":   pidFile,
		},
	)
	if err := cmd.Start(); err != nil {
		t.Fatal(err)
	}
	waitForFile(t, ready, 5*time.Second)
	childPID := readPIDFile(t, pidFile)

	if err := syscall.Kill(childPID, syscall.SIGKILL); err != nil {
		t.Fatal(err)
	}
	_ = cmd.Process.Signal(syscall.SIGTERM)

	err := cmd.Wait()
	if err == nil {
		t.Fatalf("ts-plug exited 0 when child SIGKILL raced cancellation, want non-zero\noutput:\n%s", out.String())
	}
	var exitErr *exec.ExitError
	if !errors.As(err, &exitErr) || exitErr.ExitCode() != 1 {
		t.Fatalf("ts-plug exit err = %v, want exit status 1\noutput:\n%s", err, out.String())
	}
	if strings.Contains(out.String(), "command exited cleanly") {
		t.Fatalf("ts-plug logged clean exit on child SIGKILL racing cancellation:\n%s", out.String())
	}
	waitForPIDGone(t, childPID, 2*time.Second)
}

func TestPlugExplicitZeroTimeoutPreservesLegacyImmediateKill(t *testing.T) {
	dir := t.TempDir()
	ready := filepath.Join(dir, "ready")
	marker := filepath.Join(dir, "drained")
	pidFile := filepath.Join(dir, "pid")

	cmd, out := plugCmdWithHelper(t,
		[]string{"-child-shutdown-timeout", "0"},
		map[string]string{
			"TS_PLUG_TEST_CHILD_MODE":  "drain",
			"TS_PLUG_TEST_READY_FILE":  ready,
			"TS_PLUG_TEST_MARKER_FILE": marker,
			"TS_PLUG_TEST_PID_FILE":    pidFile,
			"TS_PLUG_TEST_DELAY_MS":    "500",
			"TS_PLUG_TEST_EXIT_CODE":   "0",
		},
	)
	if err := cmd.Start(); err != nil {
		t.Fatal(err)
	}
	waitForFile(t, ready, 5*time.Second)
	childPID := readPIDFile(t, pidFile)

	if err := cmd.Process.Signal(syscall.SIGTERM); err != nil {
		t.Fatal(err)
	}
	if err := cmd.Wait(); err != nil {
		t.Fatalf("legacy ts-plug (-child-shutdown-timeout 0) exited with error: %v\noutput:\n%s", err, out.String())
	}
	waitForPIDGone(t, childPID, 2*time.Second)
	if _, err := os.Stat(marker); err == nil {
		t.Fatalf("legacy mode (-child-shutdown-timeout 0) waited for drain marker; expected immediate kill")
	}
}
