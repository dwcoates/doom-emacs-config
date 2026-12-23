package deploy

import "context"

// InstallLabels is a ServiceManager that adds Suffix to every label it hands
// Manager. The daemon names a service by its label everywhere; the suffix is
// this install's (zettelhome.Home.LabelSuffix), and bin/requirements.sh adds
// the same one to the definitions it writes, so an install in a home of its
// own never touches the services of the one beside it.
type InstallLabels struct {
	Manager ServiceManager
	Suffix  string
}

var _ ServiceManager = InstallLabels{}

// Status implements ServiceManager.
func (l InstallLabels) Status(ctx context.Context, label string) (bool, int, error) {
	return l.Manager.Status(ctx, label+l.Suffix)
}

// Restart implements ServiceManager.
func (l InstallLabels) Restart(ctx context.Context, label string) error {
	return l.Manager.Restart(ctx, label+l.Suffix)
}

// Stop implements ServiceManager.
func (l InstallLabels) Stop(ctx context.Context, label string) error {
	return l.Manager.Stop(ctx, label+l.Suffix)
}

// Start implements ServiceManager.
func (l InstallLabels) Start(ctx context.Context, label string) error {
	return l.Manager.Start(ctx, label+l.Suffix)
}

// Definition implements ServiceManager.
func (l InstallLabels) Definition(label string) string {
	return l.Manager.Definition(label + l.Suffix)
}
