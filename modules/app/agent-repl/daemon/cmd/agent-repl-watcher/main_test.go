package main

import (
	"encoding/hex"
	"testing"
)

func TestNewNonceIsSixteenHexDigitsAndFresh(t *testing.T) {
	// Act
	first, err1 := newNonce()
	second, err2 := newNonce()

	// Assert
	if err1 != nil || err2 != nil || len(first) != 16 || first == second {
		t.Fatalf("newNonce = %q, %q (%v, %v)", first, second, err1, err2)
	}
	if _, err := hex.DecodeString(first); err != nil {
		t.Fatalf("%q is not hex: %v", first, err)
	}
}
