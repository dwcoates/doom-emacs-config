package harness

import (
	"testing"

	"zettel/daemon/internal/features"
)

func TestFeaturesOnEnvTurnsEveryFeatureOn(t *testing.T) {
	for _, name := range features.Names {
		if want := features.Var(name) + "=" + features.On; !envHas(FeaturesOnEnv(), want) {
			t.Fatalf("FeaturesOnEnv() = %v, want %s", FeaturesOnEnv(), want)
		}
	}
}
