// Package loginroute is the daemon's half of the Login service: it routes a
// workspace to the account root its login flow runs under, and passes the
// verb through to the service (internal/loginrpc), which owns the terminal.
//
// The daemon holds no login business logic. The account root is the daemon's
// knowledge (the account resolver), so the routing stays here, and a
// workspace never reaches the service: the service is keyed by account root
// alone.
package loginroute

import (
	"context"
	"errors"
	"fmt"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/loginrpc"
)

// ConfigDirFunc routes a workspace to the account config root its login flow
// runs under.
type ConfigDirFunc func(ws ids.WorkspaceID) (string, error)

// Service is the slice of the Login service's client the routing drives
// (loginrpc.Client).
type Service interface {
	Open(ctx context.Context, configDir string) error
	Watch(ctx context.Context, configDir string) (<-chan loginrpc.Output, error)
	SendKeystrokes(ctx context.Context, configDir string, data []byte) error
	SendResize(ctx context.Context, configDir string, size loginrpc.Resize) error
	Close(ctx context.Context, configDir string) error
}

// Router answers the login verbs for a workspace.
type Router struct {
	service      Service
	configDirFor ConfigDirFunc
	log          dlog.Logger
}

// New builds the router. Every collaborator is required.
func New(service Service, configDirFor ConfigDirFunc, log dlog.Logger) (*Router, error) {
	switch {
	case service == nil:
		return nil, errors.New("loginroute: the Login service's client is required")
	case configDirFor == nil:
		return nil, errors.New("loginroute: a config-dir resolver is required (the account root is what a login is keyed by)")
	case log == nil:
		return nil, errors.New("loginroute: a logger is required")
	}
	return &Router{service: service, configDirFor: configDirFor, log: log}, nil
}

// route resolves the workspace's account root. A workspace whose account
// cannot be determined has no login to address, and guessing one would log in
// as the wrong account.
func (r *Router) route(ws ids.WorkspaceID, verb string) (string, error) {
	configDir, err := r.configDirFor(ws)
	if err != nil {
		wrapped := fmt.Errorf("loginroute: resolving the account root for workspace %q: %w", ws, err)
		r.log.Error("daemon.loginroute."+verb, "could not resolve the workspace's account root", dlog.Context{
			"workspace": string(ws), "branch": "route-error", "error": wrapped.Error()})
		return "", wrapped
	}
	if configDir == "" {
		err := fmt.Errorf("loginroute: workspace %q resolved to an empty account root", ws)
		r.log.Error("daemon.loginroute."+verb, "workspace resolved to an empty account root", dlog.Context{
			"workspace": string(ws), "branch": "empty-config-dir", "error": err.Error()})
		return "", err
	}
	return configDir, nil
}

// Open starts the login flow for the workspace's account root, or joins the
// one running, and answers the account root.
func (r *Router) Open(ctx context.Context, ws ids.WorkspaceID) (string, error) {
	configDir, err := r.route(ws, "open")
	if err != nil {
		return "", err
	}
	if err := r.service.Open(ctx, configDir); err != nil {
		return "", err
	}
	return configDir, nil
}

// Watch attaches to the workspace's account root's terminal.
func (r *Router) Watch(ctx context.Context, ws ids.WorkspaceID) (<-chan loginrpc.Output, error) {
	configDir, err := r.route(ws, "watch")
	if err != nil {
		return nil, err
	}
	return r.service.Watch(ctx, configDir)
}

// SendKeystrokes writes raw bytes to the workspace's account root's pty.
func (r *Router) SendKeystrokes(ctx context.Context, ws ids.WorkspaceID, data []byte) error {
	configDir, err := r.route(ws, "send_keystrokes")
	if err != nil {
		return err
	}
	return r.service.SendKeystrokes(ctx, configDir, data)
}

// SendResize sets the geometry of the workspace's account root's pty.
func (r *Router) SendResize(ctx context.Context, ws ids.WorkspaceID, size loginrpc.Resize) error {
	configDir, err := r.route(ws, "send_resize")
	if err != nil {
		return err
	}
	return r.service.SendResize(ctx, configDir, size)
}

// Close ends the workspace's account root's login flow.
func (r *Router) Close(ctx context.Context, ws ids.WorkspaceID) error {
	configDir, err := r.route(ws, "close")
	if err != nil {
		return err
	}
	return r.service.Close(ctx, configDir)
}
