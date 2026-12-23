module zettel/testservice

go 1.24.0

require (
	zettel/logging v0.0.0
	zettel/proto v0.0.0
	connectrpc.com/connect v1.17.0
	golang.org/x/net v0.43.0
)

require (
	golang.org/x/sys v0.37.0 // indirect
	golang.org/x/text v0.28.0 // indirect
	google.golang.org/protobuf v1.36.11 // indirect
)

replace zettel/logging => ../agent-shim/logging/go

replace zettel/proto => ../proto/gen/go
