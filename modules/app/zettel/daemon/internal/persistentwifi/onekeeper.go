package persistentwifi

import (
	"context"
	"fmt"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/recordlock"
)

const opOneKeeper = "daemon.persistentwifi.one_keeper"

// HoldMachine waits until this process is the machine's one keeper of the
// lid-closed operation, and answers what lets it go; a nil release with no
// error says CTX ended first.
//
// ONE MACHINE HAS ONE KEEPER, however many installs of Zettel stand on it
// (each in a home of its own): two would write the power settings against each
// other, each by its own stored choice, and join networks over one another.
// The first to start keeps, and the next stands by, serving nothing, until
// the kernel hands it the lock at the keeper's exit, however it ended.
//
// THE LOCK IS ON userHome ITSELF, a directory every install shares and none
// owns, so no install writes a file outside its own home for it.
func HoldMachine(ctx context.Context, userHome string, log dlog.Logger) (release func(), err error) {
	fields := dlog.Context{"lock": userHome}
	release, err = recordlock.HoldDirectory(ctx, userHome, func() {
		log.Info(opOneKeeper, "another install of Zettel keeps this machine's lid-closed operation; this one stands by until it ends", fields)
	})
	switch {
	case err != nil:
		log.Error(opOneKeeper, "the machine's one-keeper lock could not be taken", dlog.WithCause(fields, err))
		return nil, fmt.Errorf("persistentwifi: the one-keeper lock: %w", err)
	case release == nil:
		log.Info(opOneKeeper, "this service stopped while it stood by", fields)
		return nil, nil
	}
	log.Info(opOneKeeper, "this service is the machine's keeper", fields)
	return release, nil
}
