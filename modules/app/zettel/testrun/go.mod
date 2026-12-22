module zettel/testrun

go 1.24.0

require (
	zettel/logging v0.0.0-00010101000000-000000000000
	zettel/proto v0.0.0
	golang.org/x/sys v0.37.0
	google.golang.org/protobuf v1.36.11
)

replace zettel/logging => ../agent-shim/logging/go

replace zettel/proto => ../proto/gen/go
