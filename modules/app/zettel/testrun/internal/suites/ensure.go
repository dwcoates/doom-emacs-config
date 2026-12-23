package suites

import (
	"fmt"
	"os"
	"path/filepath"

	"zettel/testrun/internal/command"
)

// runEnsure runs a module script that makes something ready before units are
// planned or run (npm deps, the webapp dist), with the caller's environment,
// held to ensureLimit. A failure is WHAT failing, carrying the script's whole
// combined output.
func runEnsure(what, path string, args ...string) error {
	_, err := command.Combined(command.Call{What: what, Limit: ensureLimit, Env: os.Environ(), Name: path, Args: args})
	if err != nil {
		return fmt.Errorf("suites: %w", err)
	}
	return nil
}

// ensureNpmDeps makes the npm deps of DIR, a package of MODULE, satisfy its
// lockfile through the one sanctioned path (bin/ensure-deps.sh).
func ensureNpmDeps(module, dir string) error {
	return runEnsure("ensure the npm deps of "+dir, filepath.Join(module, "bin", "ensure-deps.sh"), dir)
}
