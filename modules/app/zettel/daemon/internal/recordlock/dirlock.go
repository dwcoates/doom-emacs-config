package recordlock

import (
	"context"
	"errors"
	"fmt"
	"os"
	"syscall"

	"zettel/daemon/internal/inflight"
)

// HoldDirectory waits until this process holds the lock on the standing
// directory DIR, and answers what lets it go; a nil release with no error
// says CTX ended first. standBy, once, is told the lock is held elsewhere and
// the wait begins.
//
// A FLOCK, THE ONE THIS PACKAGE TAKES: a record lock needs a file open for
// writing, which a directory never is. It is for a lock whose holder need
// only be the sole one eventually, since a child forked at the holder's death
// may keep it until that child's exec (the package's own account above): a
// waiter then waits a moment longer, and no two ever hold it. The wait is in
// the kernel, which hands the lock over at the holder's exit, however it ended.
func HoldDirectory(ctx context.Context, dir string, standBy func()) (release func(), err error) {
	f, err := os.Open(dir)
	if err != nil {
		return nil, fmt.Errorf("recordlock: open the directory to lock: %w", err)
	}
	err = syscall.Flock(int(f.Fd()), syscall.LOCK_EX|syscall.LOCK_NB)
	if err == nil {
		return func() { _ = f.Close() }, nil
	}
	if !errors.Is(err, syscall.EWOULDBLOCK) {
		_ = f.Close()
		return nil, fmt.Errorf("recordlock: lock the directory %q: %w", dir, err)
	}
	standBy()
	taken := make(chan error, 1)
	// A BLOCKED FLOCK CANNOT BE INTERRUPTED: a wait CTX ends leaves it
	// pending, and whatever it takes then is let go at once.
	inflight.Standing(func() {
		for {
			err := syscall.Flock(int(f.Fd()), syscall.LOCK_EX)
			if errors.Is(err, syscall.EINTR) {
				continue
			}
			taken <- err
			return
		}
	})
	select {
	case err := <-taken:
		if err != nil {
			_ = f.Close()
			return nil, fmt.Errorf("recordlock: wait for the directory %q: %w", dir, err)
		}
		return func() { _ = f.Close() }, nil
	case <-ctx.Done():
		inflight.Standing(func() {
			<-taken
			_ = f.Close()
		})
		return nil, nil
	}
}
