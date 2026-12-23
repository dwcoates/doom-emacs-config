package wsrecord_test

import (
	"os"
	"testing"

	"zettel/daemon/internal/tempdirs/tempdirstest"
)

// TestMain runs this package's tests under ONE exempt temporary root, so the
// real registry wsmcompat_test.go opens (wsm.WithTemporaryGuard) registers the
// directories it makes and refuses every other temporary folder.
func TestMain(m *testing.M) { os.Exit(tempdirstest.Main(m)) }
