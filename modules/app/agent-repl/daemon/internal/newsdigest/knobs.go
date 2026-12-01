package newsdigest

import (
	"crypto/rand"
	"encoding/hex"
	"fmt"
	"strings"
	"time"
)

// The news digest's TEST knobs: they compress its schedule (Go durations;
// unset is the production window). A malformed or non-positive value refuses
// the service's start. EnvSources (a sources file replacing the real sources)
// is the third, and EnvStartDelay the fourth.
const (
	// EnvEvery replaces DefaultEvery.
	EnvEvery = "AGENT_REPL_NEWS_DIGEST_EVERY"
	// EnvRecheck replaces DefaultRecheck.
	EnvRecheck = "AGENT_REPL_NEWS_DIGEST_RECHECK"
)

// Windows are the schedule's three windows, resolved from the knobs.
type Windows struct {
	Every, StartDelay, Recheck time.Duration
}

// WindowsFromEnv resolves the schedule's windows: each knob's value when
// set, else its production default. A value that is not a positive Go
// duration is refused, naming the knob, so a knob that silently did nothing
// never makes a run report a window it did not use.
func WindowsFromEnv(getenv func(string) string) (Windows, error) {
	var w Windows
	for _, k := range []struct {
		env      string
		fallback time.Duration
		into     *time.Duration
	}{
		{EnvStartDelay, DefaultStartDelay, &w.StartDelay},
		{EnvEvery, DefaultEvery, &w.Every},
		{EnvRecheck, DefaultRecheck, &w.Recheck},
	} {
		value := getenv(k.env)
		if strings.TrimSpace(value) == "" {
			*k.into = k.fallback
			continue
		}
		d, err := time.ParseDuration(value)
		switch {
		case err != nil:
			return Windows{}, fmt.Errorf("newsdigest: %s=%q is not a duration: %w", k.env, value, err)
		case d <= 0:
			return Windows{}, fmt.Errorf("newsdigest: %s=%q is not a positive duration", k.env, value)
		}
		*k.into = d
	}
	return w, nil
}

// MintID mints a digest's opaque identity: 128 random bits, hex-encoded.
// Opaque and byte-wise comparable, never parsed.
func MintID() string {
	var b [16]byte
	if _, err := rand.Read(b[:]); err != nil {
		// The operating system's random source failing is no state this
		// service can serve through.
		panic(fmt.Sprintf("newsdigest: the random source failed: %v", err))
	}
	return hex.EncodeToString(b[:])
}
