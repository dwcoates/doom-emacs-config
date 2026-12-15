package feedorder

import "testing"

func TestEntryBaseIsFixedWidthHex(t *testing.T) {
	// Arrange, Act
	got := EntryBase(ClassOwn, 0x1a2b, 3)

	// Assert
	if want := "20000000000001a2b00000003"; got != want {
		t.Fatalf("EntryBase = %q, want %q", got, want)
	}
}

func TestEntryBasesSortByTheirPlaces(t *testing.T) {
	cases := []struct {
		name           string
		earlier, later string
	}{
		{name: "by moment", earlier: EntryBase(ClassOwn, 0xff, 9), later: EntryBase(ClassOwn, 0x100, 0)},
		{name: "by ordinal", earlier: EntryBase(ClassOwn, 7, 1), later: EntryBase(ClassOwn, 7, 2)},
		{name: "by class", earlier: EntryBase(ClassInherited, 0xfff, 0), later: EntryBase(ClassOwn, 1, 0)},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			if !(tc.earlier < tc.later) {
				t.Fatalf("%q does not sort before %q", tc.earlier, tc.later)
			}
		})
	}
}

func TestAFollowerSortsBetweenItsBaseAndTheNextEntry(t *testing.T) {
	// Arrange
	base := EntryBase(ClassOwn, 7, 0)
	entryRow := base + "00000000"
	next := EntryBase(ClassOwn, 7, 1)

	// Act
	follower := Follower(base, 1)

	// Assert
	if !(base < follower && follower < entryRow && follower < next) {
		t.Fatalf("follower %q is not between %q and %q, nor before the entry row %q", follower, base, next, entryRow)
	}
}

func TestSplitFollower(t *testing.T) {
	base := EntryBase(ClassOwn, 7, 0)
	cases := []struct {
		name     string
		key      string
		wantBase string
		wantN    uint32
		wantOK   bool
		wantErr  bool
	}{
		{name: "a follower", key: Follower(base, 0x2a), wantBase: base, wantN: 0x2a, wantOK: true},
		{name: "an entry key", key: base + "00000001"},
		{name: "an unreadable count", key: base + ".zz", wantOK: true, wantErr: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			gotBase, gotN, gotOK, err := SplitFollower(tc.key)

			// Assert
			if (err != nil) != tc.wantErr || gotOK != tc.wantOK || gotBase != tc.wantBase || gotN != tc.wantN {
				t.Fatalf("SplitFollower(%q) = %q, %d, %v, %v", tc.key, gotBase, gotN, gotOK, err)
			}
		})
	}
}

func TestRowOrder(t *testing.T) {
	cases := []struct {
		name       string
		key        string
		wantPinned bool
	}{
		{name: "an entry's key is placed", key: EntryBase(ClassOwn, 7, 0) + "00000000"},
		{name: "a follower is placed", key: Follower(EntryBase(ClassOwn, 7, 0), 1)},
		{name: "a pin key is pinned", key: "~000000000000000700000000", wantPinned: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := RowOrder(tc.key)

			// Assert
			if got.GetKey() != tc.key || (got.GetPinned() != nil) != tc.wantPinned {
				t.Fatalf("RowOrder(%q) = %v, want the key, pinned %v", tc.key, got, tc.wantPinned)
			}
		})
	}
}

func TestAtMs(t *testing.T) {
	base := EntryBase(ClassOwn, 0x1a2b, 3)
	cases := []struct {
		name    string
		key     string
		wantAt  int64
		wantOK  bool
		wantErr bool
	}{
		{name: "an entry base", key: base, wantAt: 0x1a2b, wantOK: true},
		{name: "an entry's row", key: base + "00000002", wantAt: 0x1a2b, wantOK: true},
		{name: "a follower", key: Follower(base+"00000000", 4), wantAt: 0x1a2b, wantOK: true},
		{name: "a bare class", key: string(ClassOwn)},
		{name: "a key too short for a moment", key: "2000a", wantErr: true},
		{name: "an unreadable moment", key: "2zzzzzzzzzzzzzzzz00000000", wantErr: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			gotAt, gotOK, err := AtMs(tc.key)
			// Assert
			if (err != nil) != tc.wantErr || gotOK != tc.wantOK || gotAt != tc.wantAt {
				t.Fatalf("AtMs(%q) = %d, %v, %v", tc.key, gotAt, gotOK, err)
			}
		})
	}
}
