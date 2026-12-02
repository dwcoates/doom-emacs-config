package workspace

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"regexp"

	"agent-repld/internal/dlog"
	"agent-repld/internal/gitclient"
	"agent-repld/internal/refusalarm"
)

// opCreateProject is the operation every record CreateProject writes is filed
// under.
const opCreateProject = "daemon.project.create"

// rpcCreateProject is the rpc CreateProject's refusals name.
const rpcCreateProject = "CreateProject"

// ProjectKind is which tree a new project is made in, and so which account
// its sessions run under (agentrepl.v1.CreateProjectRequest.kind).
type ProjectKind int

const (
	// ProjectPersonal is a personal project, made under ~/workspace.
	ProjectPersonal ProjectKind = iota + 1
	// ProjectWork is a work project, made under $MULTI_REPO_ROOT.
	ProjectWork
)

// String is the kind as the log records name it.
func (k ProjectKind) String() string {
	switch k {
	case ProjectPersonal:
		return "personal"
	case ProjectWork:
		return "work"
	}
	return fmt.Sprintf("ProjectKind(%d)", int(k))
}

// PersonalProjectsDir is the tree a personal project is made under, inside
// the user's home directory.
const PersonalProjectsDir = "workspace"

// FirstCommitMessage is the message of a new project's empty first commit.
const FirstCommitMessage = "Initial commit"

// projectName is the one rule a project's name keeps
// (agentrepl.v1.CreateProjectRequest.name): one path component of ASCII
// letters, digits, `.`, `_` and `-`, beginning with a letter or a digit, so
// it can never climb out of its tree, hide itself, or read as a flag.
var projectName = regexp.MustCompile(`^[A-Za-z0-9][A-Za-z0-9._-]*$`)

// ValidProjectName reports whether NAME keeps the project-name rule.
func ValidProjectName(name string) bool {
	return projectName.MatchString(name)
}

// CreateProject makes a new project in order: the directory, `git init`, an
// empty first commit, and the registration RegisterRepository runs, which
// opens the repository's main worktree as a workspace. No agent and no model
// takes part.
//
// NOTHING IS LEFT HALF MADE. Once the directory exists, any refusal or
// failure removes it before the answer; a removal that itself fails is
// surfaced as a failure, never hidden behind the refusal it followed.
//
// THE DIRECTORY IS NEVER ADOPTED. Something already standing at it is the
// directory_exists refusal, so a typo never turns an existing checkout into a
// fresh repository.
func (v *verbs) CreateProject(ctx context.Context, name string, kind ProjectKind) (RegisteredRepository, error) {
	log := v.deps.Log.Global().With(dlog.Context{"name": name, "kind": kind.String()})
	if !ValidProjectName(name) {
		return RegisteredRepository{}, refuseWith(log, rpcCreateProject, ArmInvalidName,
			fmt.Sprintf("the project name %q is not one path component of ASCII letters, digits, '.', '_' and '-' beginning with a letter or digit", name),
			false, map[string]any{"name": name})
	}
	root, err := v.projectRoot(log, kind)
	if err != nil {
		return RegisteredRepository{}, err
	}
	dir := filepath.Join(root, name)
	log = log.With(dlog.Context{"root": root, "dir": dir})
	if err := os.MkdirAll(root, 0o755); err != nil {
		log.Error(opCreateProject, "the project tree could not be made", dlog.Context{"cause": err.Error()})
		return RegisteredRepository{}, fmt.Errorf("create project %q: make its tree %q: %w", name, root, err)
	}
	if err := os.Mkdir(dir, 0o755); err != nil {
		if errors.Is(err, fs.ErrExist) {
			return RegisteredRepository{}, refuseWith(log, rpcCreateProject, ArmDirectoryExists,
				fmt.Sprintf("%q already exists", dir), false, map[string]any{"dir": dir})
		}
		log.Error(opCreateProject, "the project directory could not be made", dlog.Context{"cause": err.Error()})
		return RegisteredRepository{}, fmt.Errorf("create project %q: make %q: %w", name, dir, err)
	}
	registered, err := v.makeProject(ctx, log, dir)
	if err != nil {
		return RegisteredRepository{}, v.removeHalfMadeProject(log, dir, err)
	}
	log.Info(opCreateProject, "made a project and registered its repository", dlog.Context{
		"repository": string(registered.Repository.ID), "workspace": string(registered.Workspace.ID),
	})
	return registered, nil
}

// projectRoot answers the tree a project of KIND is made under, or the
// multi_repo_root_unset refusal for a work project on a daemon with no work
// tree.
func (v *verbs) projectRoot(log dlog.Logger, kind ProjectKind) (string, error) {
	switch kind {
	case ProjectPersonal:
		return filepath.Join(v.deps.HomeDir, PersonalProjectsDir), nil
	case ProjectWork:
		if v.deps.MultiRepoRoot == "" {
			return "", refuse(log, rpcCreateProject, ArmMultiRepoRootUnset,
				"a work project is made under $MULTI_REPO_ROOT, and this daemon was launched without one", false)
		}
		return v.deps.MultiRepoRoot, nil
	}
	// The server maps the request's oneof onto exactly the two kinds, so any
	// other value is a caller's bug.
	panic(fmt.Sprintf("invariant: CreateProject asked for project kind %v", kind))
}

// makeProject runs the steps after the directory exists: `git init`, the
// empty first commit, and the registration. Each step records its own
// refusal or failure.
func (v *verbs) makeProject(ctx context.Context, log dlog.Logger, dir string) (RegisteredRepository, error) {
	if err := v.deps.Git.Init(ctx, dir); err != nil {
		return RegisteredRepository{}, refuseGitStep(log, dir, "init", err)
	}
	if _, err := v.deps.Git.CommitEmpty(ctx, dir, FirstCommitMessage); err != nil {
		return RegisteredRepository{}, refuseGitStep(log, dir, "first_commit", err)
	}
	registered, err := v.RegisterRepository(ctx, dir)
	if err != nil {
		// RegisterRepository recorded its own refusal or failure; a refusal
		// is answered under this rpc's name.
		return RegisteredRepository{}, namedRefusal(err, rpcCreateProject)
	}
	return registered, nil
}

// refuseGitStep answers the git_failed refusal for STEP (the nested arm of
// agentrepl.v1.CreateProjectGitFailed.step), carrying git's own words as its
// detail. Git's exit itself was recorded by the git client.
func refuseGitStep(log dlog.Logger, dir, step string, err error) error {
	detail := err.Error()
	var failure *gitclient.Error
	if errors.As(err, &failure) {
		detail = failure.Stderr + failure.Stdout
	}
	return refuseWith(log, rpcCreateProject, ArmGitFailed,
		fmt.Sprintf("git's %s step failed in %q: %v", step, dir, err), false,
		map[string]any{"dir": dir, "step": refusalarm.Nested(step), "detail": detail})
}

// removeHalfMadeProject removes DIR after CAUSE stopped the project being
// made, and answers CAUSE. A removal that fails is recorded at ERROR and
// answered as a failure naming both, so a half-made project never hides
// behind the refusal that left it.
func (v *verbs) removeHalfMadeProject(log dlog.Logger, dir string, cause error) error {
	if err := os.RemoveAll(dir); err != nil {
		log.Error(opCreateProject, "the half-made project could not be removed", dlog.Context{
			"cause": err.Error(), "stopped_by": cause.Error(),
		})
		return fmt.Errorf("create project: %v; and the half-made project %q could not be removed: %w", cause, dir, err)
	}
	log.Info(opCreateProject, "removed the half-made project", dlog.Context{"stopped_by": cause.Error()})
	return cause
}
