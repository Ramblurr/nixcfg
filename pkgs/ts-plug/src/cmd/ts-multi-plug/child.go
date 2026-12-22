// Copyright (c) Tailscale Inc & AUTHORS
// SPDX-License-Identifier: BSD-3-Clause

package main

import (
	"context"
	"errors"
	"fmt"
	"log/slog"
	"os"
	"os/exec"
	"os/signal"
	"sync"
	"syscall"
	"time"
)

// childSupervisor manages a child command with bounded SIGTERM-then-SIGKILL
// shutdown so the child can flush durable state before ts-plug exits.
type childSupervisor struct {
	cmd        *exec.Cmd
	grace      time.Duration
	done       chan struct{}
	exitErr    error
	signalTerm func() error
	kill       func() error
}

func startChild(cmd *exec.Cmd, grace time.Duration, onExit func()) (*childSupervisor, error) {
	if err := cmd.Start(); err != nil {
		return nil, err
	}
	c := &childSupervisor{
		cmd:        cmd,
		grace:      grace,
		done:       make(chan struct{}),
		signalTerm: func() error { return cmd.Process.Signal(syscall.SIGTERM) },
		kill:       cmd.Process.Kill,
	}
	go func() {
		c.exitErr = cmd.Wait()
		close(c.done)
		if onExit != nil {
			onExit()
		}
	}()
	return c, nil
}

func (c *childSupervisor) Done() <-chan struct{} {
	return c.done
}

func (c *childSupervisor) Exited() bool {
	select {
	case <-c.done:
		return true
	default:
		return false
	}
}

func (c *childSupervisor) WaitErr() error {
	<-c.done
	return c.exitErr
}

func isExpectedShutdownExit(err error) bool {
	if err == nil {
		return true
	}
	var exitErr *exec.ExitError
	if !errors.As(err, &exitErr) {
		return false
	}
	ws, ok := exitErr.Sys().(syscall.WaitStatus)
	if !ok {
		return exitErr.ExitCode() == 128+int(syscall.SIGTERM)
	}
	if ws.Signaled() {
		return ws.Signal() == syscall.SIGTERM
	}
	return ws.Exited() && (ws.ExitStatus() == 0 || ws.ExitStatus() == 128+int(syscall.SIGTERM))
}

func shutdownExitError(err error) error {
	if isExpectedShutdownExit(err) {
		return nil
	}
	return fmt.Errorf("command exited unexpectedly during shutdown: %w", err)
}

func (c *childSupervisor) finishExited() error {
	if err := shutdownExitError(c.exitErr); err != nil {
		slog.Warn("command exited unexpectedly during shutdown", "error", c.exitErr)
		return err
	}
	slog.Info("command exited cleanly")
	return nil
}

// Stop sends SIGTERM to a still-running child, waits up to grace for it to
// exit, and escalates to SIGKILL if it does not. Safe to call after exit.
func (c *childSupervisor) Stop() error {
	if c.Exited() {
		return shutdownExitError(c.exitErr)
	}
	slog.Info("stopping command gracefully", "timeout", c.grace)
	if err := c.signalTerm(); err != nil {
		if errors.Is(err, os.ErrProcessDone) {
			<-c.done
			return c.finishExited()
		}
		slog.Warn("failed to send SIGTERM to command, sending SIGKILL", "error", err)
		_ = c.kill()
		<-c.done
		return fmt.Errorf("signal command with SIGTERM: %w", err)
	}

	timer := time.NewTimer(c.grace)
	defer timer.Stop()
	select {
	case <-c.done:
		return c.finishExited()
	case <-timer.C:
		slog.Warn("command did not exit before shutdown timeout, sending SIGKILL", "timeout", c.grace)
		killErr := c.kill()
		<-c.done
		if errors.Is(killErr, os.ErrProcessDone) {
			return c.finishExited()
		}
		if killErr != nil {
			return fmt.Errorf("command did not exit within %s, kill failed: %w", c.grace, killErr)
		}
		return fmt.Errorf("command did not exit within %s, killed", c.grace)
	}
}

func childExitResult(err error) error {
	if err != nil {
		return fmt.Errorf("command exited: %w", err)
	}
	slog.Info("command exited")
	return nil
}

// watchShutdownSignals cancels on the first shutdown signal and keeps catching
// repeated signals until the returned stop function runs, so a second signal
// during child drain cannot terminate ts-plug and orphan the child.
func watchShutdownSignals(cancel context.CancelFunc) func() {
	sigCh := make(chan os.Signal, 2)
	signal.Notify(sigCh, syscall.SIGINT, syscall.SIGTERM, syscall.SIGHUP)
	stop := make(chan struct{})
	done := make(chan struct{})
	go func() {
		defer close(done)
		signaled := false
		for {
			select {
			case sig := <-sigCh:
				if !signaled {
					signaled = true
					slog.Info("signal received, shutting down", "signal", sig.String())
					cancel()
				} else {
					slog.Info("shutdown already in progress, ignoring repeated signal", "signal", sig.String())
				}
			case <-stop:
				return
			}
		}
	}()
	var once sync.Once
	return func() {
		once.Do(func() {
			signal.Stop(sigCh)
			close(stop)
			<-done
		})
	}
}
