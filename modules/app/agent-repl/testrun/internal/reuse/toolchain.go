package reuse

import (
	"context"
	"errors"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"runtime"
	"strings"
	"sync"
	"time"

	"agentrepl/testrun/internal/command"
	"agentrepl/testrun/roster"
)

// hostTool is one program the suites run, whose path and version are part of
// every key.
type hostTool struct {
	name string
	// version is the arguments that make the tool print its version; nil is a
	// tool that has no such flag, keyed by its resolved path alone.
	version []string
	// darwin marks a tool only macOS has.
	darwin bool
}

// hostTools are the tools the suites run. go is read apart (`go env`), and
// sw_vers stands for every program of the system's own directories that
// prints no version of its own (sed, plutil, codesign, ...): those change
// only with the system's build.
//
// A SUITE THAT STARTS RUNNING A NEW TOOL ADDS IT HERE, or an upgrade of that
// tool reuses a pass made with the old one.
var hostTools = []hostTool{
	{name: "gofmt"}, // ships with go, whose version is keyed
	{name: "node", version: []string{"--version"}},
	{name: "npm", version: []string{"--version"}},
	{name: "npx", version: []string{"--version"}},
	{name: "emacs", version: []string{"--version"}},
	{name: "bash", version: []string{"--version"}},
	{name: "git", version: []string{"--version"}},
	{name: "make", version: []string{"--version"}},
	{name: "clang", version: []string{"--version"}},
	{name: "swift", version: []string{"--version"}, darwin: true},
	{name: "swiftc", version: []string{"--version"}, darwin: true},
	{name: "shellcheck", version: []string{"--version"}},
	{name: "protoc", version: []string{"--version"}},
	{name: "protoc-gen-go", version: []string{"--version"}},
	{name: "protoc-gen-connect-go", version: []string{"--version"}},
	{name: "jq", version: []string{"--version"}},
	{name: "python3", version: []string{"--version"}},
	{name: "perl", version: []string{"--version"}},
	{name: "awk", version: []string{"--version"}},
	{name: "sqlite3", version: []string{"--version"}},
	{name: "curl", version: []string{"--version"}},
	{name: "timeout", version: []string{"--version"}},
	{name: "sw_vers", version: []string{"-buildVersion"}, darwin: true},
}

// toolVersionBound bounds one version command. MEASURED 2026-12-22, all of
// hostTools at once on a host at load 17: the slowest (swift, swiftc) answered
// in 0.09s, so about 0.65s at the 7x a full run slows a wait-bound step, and
// the bound is three times that.
const toolVersionBound = 2 * time.Second

// toolRunner runs a tool and answers its standard output.
type toolRunner func(path string, args ...string) (string, error)

// execTool is a toolRunner over the real host, killing a command that has not
// answered within bound.
func execTool(bound time.Duration) toolRunner {
	return func(path string, args ...string) (string, error) {
		ctx, cancel := context.WithTimeout(context.Background(), bound)
		defer cancel()
		out, err := command.Bounded(ctx, path, args...).Output()
		var printed []byte
		var exit *exec.ExitError
		if errors.As(err, &exit) {
			printed = exit.Stderr
		}
		return string(out), command.Outcome(ctx, bound, command.Line(path, args), "", printed, err)
	}
}

// hostToolchain answers the tool versions every keyed suite is built and run
// with, once per run, as this process's PATH resolves them (the runner's own,
// UseCanonicalPath).
func hostToolchain() func(roster.Kind) (map[string]string, error) {
	var once sync.Once
	var tools map[string]string
	var toolsErr error
	return func(roster.Kind) (map[string]string, error) {
		once.Do(func() {
			tools, toolsErr = readToolchain(runtime.GOOS, os.Getenv("PATH"), execTool(toolVersionBound))
		})
		return tools, toolsErr
	}
}

// readToolchain is each tool's resolved path and version, and the Go
// toolchain's target. A tool path does not hold is an error naming it.
func readToolchain(goos, path string, run toolRunner) (map[string]string, error) {
	goTool, err := findTool(path, "go")
	if err != nil {
		return nil, err
	}
	out, err := run(goTool.run, "env", "GOVERSION", "GOOS", "GOARCH")
	if err != nil {
		return nil, fmt.Errorf("reuse: go env: %w", err)
	}
	f := strings.Fields(out)
	if len(f) != 3 {
		return nil, fmt.Errorf("reuse: go env answered %q, want three values", out)
	}
	tools := map[string]string{"go": goTool.resolved + " " + f[0], "goos": f[1], "goarch": f[2]}

	var wanted []hostTool
	for _, t := range hostTools {
		if !t.darwin || goos == "darwin" {
			wanted = append(wanted, t)
		}
	}
	values, errs := make([]string, len(wanted)), make([]error, len(wanted))
	var wg sync.WaitGroup
	for i, t := range wanted {
		wg.Add(1)
		go func() {
			defer wg.Done()
			values[i], errs[i] = toolFact(path, t, run)
		}()
	}
	wg.Wait()
	for i, t := range wanted {
		if errs[i] != nil {
			return nil, errs[i]
		}
		tools[t.name] = values[i]
	}
	return tools, nil
}

// toolFact is what the key holds about one tool.
func toolFact(path string, t hostTool, run toolRunner) (string, error) {
	found, err := findTool(path, t.name)
	if err != nil {
		return "", err
	}
	if t.version == nil {
		return found.resolved, nil
	}
	out, err := run(found.run, t.version...)
	if err != nil {
		return "", fmt.Errorf("reuse: %s %s: %w", t.name, strings.Join(t.version, " "), err)
	}
	version := strings.TrimSpace(out)
	if version == "" {
		return "", fmt.Errorf("reuse: %s %s printed no version", t.name, strings.Join(t.version, " "))
	}
	return found.resolved + " " + version, nil
}

// foundTool is a tool as path holds it: the file to run (a shim acts on the
// name it is run by), and the file that name resolves to, which the key holds
// (a Homebrew link resolves into its versioned Cellar).
type foundTool struct{ run, resolved string }

// findTool is the first executable file named name in path's directories.
func findTool(path, name string) (foundTool, error) {
	for _, dir := range filepath.SplitList(path) {
		p := filepath.Join(dir, name)
		info, err := os.Stat(p)
		if err != nil || !info.Mode().IsRegular() || info.Mode()&0o111 == 0 {
			continue
		}
		resolved, err := filepath.EvalSymlinks(p)
		if err != nil {
			return foundTool{}, fmt.Errorf("reuse: resolve %s: %w", p, err)
		}
		return foundTool{run: p, resolved: resolved}, nil
	}
	return foundTool{}, fmt.Errorf("reuse: the tool %q is not on the runner's PATH (%s): the suites run it, so install it there (/agent-repl-install); the inherited PATH is never searched", name, path)
}
