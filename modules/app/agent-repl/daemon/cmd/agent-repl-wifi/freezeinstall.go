package main

import (
	"context"
	"fmt"
	"io"
	"os"
	"runtime"
	"strings"
	"time"

	"agent-repld/internal/appfreeze"
	"agent-repld/internal/childproc"
)

// The install skill's two verbs. They are run by hand from a shell
// (`agent-repl-wifi freeze-config`, `agent-repl-wifi freeze-survey`), never
// by the service.
const (
	freezeConfigVerb = "freeze-config"
	freezeSurveyVerb = "freeze-survey"
)

// Exit codes of freeze-config: 0 a list is frozen, 3 nothing is frozen, 1 the
// value is refused.
const (
	exitFreezesNothing = 3
	exitRefused        = 1
)

// runFreezeConfig prints what the configured value freezes.
func runFreezeConfig(goos string, getenv func(string) string, out, errOut io.Writer) int {
	apps, line, err := appfreeze.Describe(goos, getenv)
	if err != nil {
		fmt.Fprintf(errOut, "agent-repl-wifi freeze-config: %v\n", err)
		return exitRefused
	}
	fmt.Fprintln(out, line)
	if len(apps) == 0 {
		return exitFreezesNothing
	}
	return 0
}

// runFreezeSurvey prints the applications worth proposing, one per line as
// `<name><TAB><energy score><TAB><network MB>`, the heaviest network traffic
// first, with what is configured, never frozen, agent-repl's own, claude or a
// VPN dropped, and one `# note` line for each VPN that carried traffic. The
// value is read through the same refusal as the service's.
func runFreezeSurvey(ctx context.Context, goos string, getenv func(string) string, run appfreeze.Exec, sleep func(context.Context, int) error, out, errOut io.Writer) int {
	configured, err := appfreeze.AppsFromEnv(goos, getenv)
	if err != nil {
		fmt.Fprintf(errOut, "agent-repl-wifi freeze-survey: %v\n", err)
		return 1
	}
	ranked, err := appfreeze.Survey(ctx, goos, run, sleep)
	if err != nil {
		fmt.Fprintf(errOut, "agent-repl-wifi freeze-survey: the energy sample failed: %v\n", err)
		return 1
	}
	traffic, err := appfreeze.SurveyTraffic(ctx, goos, run, sleep)
	if err != nil {
		fmt.Fprintf(errOut, "agent-repl-wifi freeze-survey: the network traffic sample failed: %v\n", err)
		return 1
	}
	heaviest, notes := appfreeze.ProposeTraffic(traffic, configured)
	for _, n := range notes {
		fmt.Fprintf(out, "# %s\n", n)
	}
	for _, p := range appfreeze.Merge(appfreeze.Propose(ranked, configured), heaviest) {
		fmt.Fprintf(out, "%s\t%.1f\t%.1f\n", p.Name, p.Energy, float64(p.Bytes)/1e6)
	}
	return 0
}

func execTool(ctx context.Context, argv []string) (string, error) {
	stdout, stderr, runErr, err := childproc.Run(childproc.CommandContext(ctx, "/", argv[0], argv[1:]...), nil)
	if err != nil {
		return "", fmt.Errorf("%s: read its output: %w", strings.Join(argv, " "), err)
	}
	if runErr != nil {
		return "", fmt.Errorf("%s: %w: %s", strings.Join(argv, " "), runErr, strings.TrimSpace(stderr))
	}
	return stdout, nil
}

func sleepFor(ctx context.Context, seconds int) error {
	t := time.NewTimer(time.Duration(seconds) * time.Second)
	defer t.Stop()
	select {
	case <-ctx.Done():
		return ctx.Err()
	case <-t.C:
		return nil
	}
}

func freezeInstallMain(verb string, args []string) int {
	switch verb {
	case freezeConfigVerb:
		return runFreezeConfig(runtime.GOOS, os.Getenv, os.Stdout, os.Stderr)
	case hotspotDataVerb:
		return hotspotDataMain(args)
	default:
		ctx, cancel := context.WithTimeout(context.Background(), appfreeze.SurveyTimeout)
		defer cancel()
		return runFreezeSurvey(ctx, runtime.GOOS, os.Getenv, execTool, sleepFor, os.Stdout, os.Stderr)
	}
}
