// Package daemonrules holds every rule test of the daemon module: the tests
// that read the daemon's Go sources and hold them to a structural rule (one
// home per pattern, every X goes through Y, no Z outside its package), one
// file per daemon package they hold (<package path>_rules_test.go), plus the
// rules that span packages.
//
// They live here, in reposcans, rather than beside the packages they hold,
// because the merge gate runs the rule suites first, in a tests round of
// their own (testrun/roster's Rules suites): a rule test beside its package
// would run only with the rest of the gate's suites, after the whole run. Each test runs in the directory of the package it holds
// (sourcescan.InPackage), so the paths it reads keep their meaning, and
// TestNoDaemonCodeOutsideReposcansReadsGoSource fails a source-reading test
// anywhere else in the daemon module.
package daemonrules
