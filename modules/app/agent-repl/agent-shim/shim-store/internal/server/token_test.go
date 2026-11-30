package server

import (
	"strings"
	"testing"
)

func TestMintReturnsADistinctTokenEachTime(t *testing.T) {
	// Arrange.
	registry := newTokenRegistry()

	// Act.
	first, err := registry.mint("a1", 1)
	if err != nil {
		t.Fatalf("mint = %v, want nil", err)
	}
	second, err := registry.mint("a1", 1)
	if err != nil {
		t.Fatalf("mint = %v, want nil", err)
	}

	// Assert.
	if first == second {
		t.Fatalf("two mints returned the same token %q", first)
	}
}

func TestMintBindsTheBookAndThePin(t *testing.T) {
	// Arrange.
	registry := newTokenRegistry()
	token, err := registry.mint("a1", 42)
	if err != nil {
		t.Fatalf("mint = %v, want nil", err)
	}

	// Act.
	entry, ok := registry.consume(token)

	// Assert.
	if !ok || entry.agentID != "a1" || entry.pinSeq != 42 {
		t.Fatalf("entry = %+v (ok %t), want {a1 42}", entry, ok)
	}
}

func TestMintPrefixesTheTokenWithTheStoresLife(t *testing.T) {
	// Arrange.
	registry := newTokenRegistry()

	// Act.
	token, err := registry.mint("a1", 1)
	if err != nil {
		t.Fatalf("mint = %v, want nil", err)
	}

	// Assert.
	life, rest, ok := strings.Cut(token, ".")
	if !ok || life != registry.life || !isHex(life, 2*lifeBytes) || !isHex(rest, 2*tokenBytes) {
		t.Fatalf("token = %q, want %q followed by a dot and %d hex digits", token, registry.life, 2*tokenBytes)
	}
}

func TestEachRegistryDrawsItsOwnLife(t *testing.T) {
	// Arrange / Act. Each store process is one registry, so one life.
	first, second := newTokenRegistry(), newTokenRegistry()

	// Assert.
	if first.life == second.life {
		t.Fatalf("two registries drew the same life %q", first.life)
	}
}

func TestPreviousLife(t *testing.T) {
	registry := newTokenRegistry()
	own, err := registry.mint("a1", 1)
	if err != nil {
		t.Fatalf("mint = %v, want nil", err)
	}
	other, err := newTokenRegistry().mint("a1", 1)
	if err != nil {
		t.Fatalf("mint = %v, want nil", err)
	}
	const body = "0123456789abcdef0123456789abcdef"
	tests := []struct {
		name  string
		token string
		want  bool
	}{
		{name: "this life's token", token: own, want: false},
		{name: "another life's well-formed token", token: other, want: true},
		{name: "a dotless token", token: body, want: false},
		{name: "an empty token", token: "", want: false},
		{name: "a life of the wrong length", token: "0123456789abcde." + body, want: false},
		{name: "a life that is not hex", token: "0123456789abcdeg." + body, want: false},
		{name: "an uppercase life", token: "0123456789ABCDEF." + body, want: false},
		{name: "a body of the wrong length", token: "0123456789abcdef." + body[1:], want: false},
		{name: "a body that is not hex", token: "0123456789abcdef." + body[1:] + "z", want: false},
		{name: "two dots", token: "0123456789abcdef." + body + ".00", want: false},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			// Arrange: the registry and tokens above.

			// Act.
			got := registry.previousLife(test.token)

			// Assert.
			if got != test.want {
				t.Fatalf("previousLife(%q) = %t, want %t", test.token, got, test.want)
			}
		})
	}
}

func TestConsumeRetiresTheToken(t *testing.T) {
	// Arrange. A token is a capability spent by exactly one watch.
	registry := newTokenRegistry()
	token, err := registry.mint("a1", 1)
	if err != nil {
		t.Fatalf("mint = %v, want nil", err)
	}
	if _, ok := registry.consume(token); !ok {
		t.Fatal("the first consume failed")
	}

	// Act.
	_, ok := registry.consume(token)

	// Assert.
	if ok {
		t.Fatal("the second consume succeeded, want a single-use token")
	}
}

func TestConsumeRefusesATokenThatWasNeverMinted(t *testing.T) {
	// Arrange.
	registry := newTokenRegistry()

	// Act.
	_, ok := registry.consume("deadbeef")

	// Assert.
	if ok {
		t.Fatal("consume of an unminted token succeeded, want a refusal")
	}
}

func TestOutstandingCountsUnspentTokens(t *testing.T) {
	// Arrange.
	registry := newTokenRegistry()
	if _, err := registry.mint("a1", 1); err != nil {
		t.Fatalf("mint = %v, want nil", err)
	}
	token, err := registry.mint("a2", 1)
	if err != nil {
		t.Fatalf("mint = %v, want nil", err)
	}

	// Act.
	registry.consume(token)

	// Assert.
	if got := registry.outstanding(); got != 1 {
		t.Fatalf("outstanding = %d, want 1", got)
	}
}

func TestTokenHashNeverDisclosesTheToken(t *testing.T) {
	// Arrange. A log is not a place to publish a capability.
	token := "0123456789abcdef0123456789abcdef"

	// Act.
	hash := tokenHash(token)

	// Assert.
	if strings.Contains(hash, token) || strings.Contains(token, hash) {
		t.Fatalf("hash %q discloses the token %q", hash, token)
	}
}

func TestTokenHashIsStableForOneToken(t *testing.T) {
	// Arrange. The same watch must be greppable across its records.
	token := "0123456789abcdef0123456789abcdef"

	// Act.
	first, second := tokenHash(token), tokenHash(token)

	// Assert.
	if first != second {
		t.Fatalf("hash = %q then %q, want a stable value", first, second)
	}
}
