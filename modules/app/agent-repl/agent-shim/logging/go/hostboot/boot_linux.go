package hostboot

import (
	"bufio"
	"errors"
	"os"
	"strconv"
	"strings"
)

// platformBootTimeMillis reads linux's /proc/stat btime, the boot instant in
// whole seconds since the epoch, which the kernel sets once at boot. A
// derivation from the uptime (now minus sysinfo's seconds up) is not used:
// it moves with the clock and with the second it is read in, so two
// processes of one boot would disagree.
func platformBootTimeMillis() (int64, error) {
	f, err := os.Open("/proc/stat")
	if err != nil {
		return 0, err
	}
	defer f.Close()
	s := bufio.NewScanner(f)
	for s.Scan() {
		if v, ok := strings.CutPrefix(s.Text(), "btime "); ok {
			sec, err := strconv.ParseInt(strings.TrimSpace(v), 10, 64)
			if err != nil {
				return 0, err
			}
			return sec * 1000, nil
		}
	}
	if err := s.Err(); err != nil {
		return 0, err
	}
	return 0, errors.New("/proc/stat holds no btime line")
}
