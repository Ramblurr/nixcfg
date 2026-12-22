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
	cmd     *exec.Cmd
	grace   time.Duration
	done    chan struct{}
	exitErr error
}

func startChild(cmd *exec.Cmd, grace time.Duration, onExit func()) (*childSupervisor, error) {
	if err := cmd.Start(); err != nil {
		return nil, err
	}
	c := &childSupervisor{
		cmd:   cmd,
		grace: grace,
		done:  make(chan struct{}),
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

// Stop sends SIGTERM to a still-running child, waits up to grace for it to
// exit, and escalates to SIGKILL if it does not. Safe to call after exit.
func (c *childSupervisor) Stop() error {
	if c.Exited() {
		return nil
	}
	slog.Info("stopping command gracefully", "timeout", c.grace)
	if err := c.cmd.Process.Signal(syscall.SIGTERM); err != nil {
		if errors.Is(err, os.ErrProcessDone) {
			<-c.done
			return nil
		}
		slog.Warn("failed to send SIGTERM to command, sending SIGKILL", "error", err)
		_ = c.cmd.Process.Kill()
		<-c.done
		return fmt.Errorf("signal command with SIGTERM: %w", err)
	}

	timer := time.NewTimer(c.grace)
	defer timer.Stop()
	select {
	case <-c.done:
		slog.Info("command exited cleanly")
		return nil
	case <-timer.C:
		slog.Warn("command did not exit before shutdown timeout, sending SIGKILL", "timeout", c.grace)
		killErr := c.cmd.Process.Kill()
		<-c.done
		if errors.Is(killErr, os.ErrProcessDone) {
			slog.Info("command exited cleanly")
			return nil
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
