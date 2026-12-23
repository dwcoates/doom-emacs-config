package persistentwifi

import (
	"context"
	"errors"
	"fmt"
	"os"
	"syscall"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/inflight"
)

const opOneKeeper = "daemon.persistentwifi.one_keeper"

// HoldMachine waits until this process is the machine's one keeper of the
// lid-closed operation, and answers what lets it go; a nil release says CTX
// ended first.
//
// ONE MACHINE HAS ONE KEEPER, however many installs of Zettel stand on it
// (each in a home of its own): two would write the power settings against each
// other, each by its own user's stored choice, and join networks over one
// another. The first to start keeps, and the next stands by, serving nothing,
// until the kernel hands it the lock: at the keeper's exit, however it ended.
//
// THE LOCK IS ON userHome ITSELF, a directory every install shares and none
// owns, so no install writes a file outside its own home for it. A flock,
// since a record lock needs a file open for writing; its descriptor closes at
// exec, so no tool the service runs carries it.
func HoldMachine(ctx context.Context, userHome string, log dlog.Logger) (release func(), err error) {
	fields := dlog.Context{"lock": userHome}
	f, err := os.Open(userHome)
	if err != nil {
		log.Error(opOneKeeper, "the machine's one-keeper lock could not be opened", dlog.WithCause(fields, err))
		return nil, fmt.Errorf("persistentwifi: open the one-keeper lock %q: %w", userHome, err)
	}
	err = syscall.Flock(int(f.Fd()), syscall.LOCK_EX|syscall.LOCK_NB)
	if err == nil {
		log.Debug(opOneKeeper, "this service is the machine's keeper", fields)
		return func() { _ = f.Close() }, nil
	}
	if !errors.Is(err, syscall.EWOULDBLOCK) {
		_ = f.Close()
		log.Error(opOneKeeper, "the machine's one-keeper lock could not be taken", dlog.WithCause(fields, err))
		return nil, fmt.Errorf("persistentwifi: take the one-keeper lock %q: %w", userHome, err)
	}
	log.Info(opOneKeeper, "another install of Zettel keeps this machine's lid-closed operation; this one stands by until it ends", fields)
	taken := make(chan error, 1)
	// A blocked flock cannot be interrupted, so a wait CTX ends leaves it
	// pending; the process that waited is then exiting.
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
			log.Error(opOneKeeper, "the wait for the machine's one-keeper lock failed", dlog.WithCause(fields, err))
			return nil, fmt.Errorf("persistentwifi: wait for the one-keeper lock %q: %w", userHome, err)
		}
		log.Info(opOneKeeper, "the other install's keeper ended; this service is the machine's keeper now", fields)
		return func() { _ = f.Close() }, nil
	case <-ctx.Done():
		log.Info(opOneKeeper, "this service stopped while it stood by", fields)
		return nil, nil
	}
}
