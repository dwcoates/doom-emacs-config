// Package watcherpass is the daemon's side of the Watcher service: the
// passthrough of every agent API verb the Watcher owns, and the host service
// (watcher.v1.WatcherHost) the daemon serves to it alone.
//
// THE DAEMON HOLDS NO WATCHER LOGIC (proto/AGENTS.md, "An auxiliary service's
// protos are its own"). It resolves what only it knows (a workspace's id and
// life, a `#<number>`, a repository), calls the Watcher, and answers the
// Watcher's answer translated one to one.
//
// THE TRANSLATION IS WIRE-LEVEL. Every watcher.v1 answer mirrors its
// agentrepl.v1 message field for field, number for number, so Translate
// marshals one and unmarshals the other: one to one by construction, with no
// second author of the mapping. The descriptor-parity test (translate_test.go)
// walks every translated pair and fails the moment either side gains,
// loses or respells a field, so a core change never silently drops one.
package watcherpass

import (
	"fmt"

	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"

	workspacev1 "agentrepl/proto/workspace/v1"
)

// Translate answers FROM, a watcher.v1 message, as its core mirror TO, by
// their shared wire form. A message that does not unmarshal as its mirror is
// a mirror that diverged, which the parity test exists to catch first: it
// panics.
func Translate[T proto.Message](from proto.Message, to T) T {
	wire, err := proto.Marshal(from)
	if err != nil {
		panic(fmt.Sprintf("watcherpass: marshal %s: %v", from.ProtoReflect().Descriptor().FullName(), err))
	}
	if err := proto.Unmarshal(wire, to); err != nil {
		panic(fmt.Sprintf("watcherpass: %s does not read as its mirror %s: %v", from.ProtoReflect().Descriptor().FullName(), to.ProtoReflect().Descriptor().FullName(), err))
	}
	return to
}

// Dirs resolves the directory of a workspace or a repository by its id, from
// the daemon's registry: the one field of workspace.v1's refs the Watcher
// never knows. An id the registry does not hold answers "".
type Dirs struct {
	Workspace  func(id string) string
	Repository func(id string) string
}

// FillDirs fills the dir of every workspace.v1.WorkspaceRef and
// workspace.v1.RepositoryRef anywhere in MSG, from DIRS, in place: what the
// Watcher's answer, translated, carries only the ids of.
func FillDirs(msg proto.Message, dirs Dirs) {
	fill(msg.ProtoReflect(), dirs)
}

var (
	workspaceRefName  = (&workspacev1.WorkspaceRef{}).ProtoReflect().Descriptor().FullName()
	repositoryRefName = (&workspacev1.RepositoryRef{}).ProtoReflect().Descriptor().FullName()
)

func fill(m protoreflect.Message, dirs Dirs) {
	switch m.Descriptor().FullName() {
	case workspaceRefName:
		ref := m.Interface().(*workspacev1.WorkspaceRef)
		if ref.Dir == "" && dirs.Workspace != nil {
			ref.Dir = dirs.Workspace(ref.Id)
		}
		return
	case repositoryRefName:
		ref := m.Interface().(*workspacev1.RepositoryRef)
		if ref.Dir == "" && dirs.Repository != nil {
			ref.Dir = dirs.Repository(ref.Id)
		}
		return
	}
	m.Range(func(fd protoreflect.FieldDescriptor, v protoreflect.Value) bool {
		switch {
		case fd.IsList() && fd.Message() != nil:
			list := v.List()
			for i := 0; i < list.Len(); i++ {
				fill(list.Get(i).Message(), dirs)
			}
		case fd.IsMap() && fd.MapValue().Message() != nil:
			v.Map().Range(func(_ protoreflect.MapKey, mv protoreflect.Value) bool {
				fill(mv.Message(), dirs)
				return true
			})
		case fd.Message() != nil && !fd.IsMap():
			fill(v.Message(), dirs)
		}
		return true
	})
}

// protoMessage is every generated message.
type protoMessage = proto.Message
