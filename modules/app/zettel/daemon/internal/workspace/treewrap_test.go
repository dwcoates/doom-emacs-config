package workspace

import (
	"context"
	"errors"
	"testing"

	"zettel/daemon/internal/wsm"
)

func TestUpdateTreeWrapColumns(t *testing.T) {
	u := func(n uint32) *uint32 { return &n }
	tests := []struct {
		name      string
		first     *uint32
		then      *uint32
		wantWidth uint32
		wantSet   bool
	}{
		{name: "a width is recorded", then: u(40), wantWidth: 40, wantSet: true},
		{name: "a later width replaces an earlier one", first: u(40), then: u(80), wantWidth: 80, wantSet: true},
		{name: "a clear is recorded as no width", first: u(40), then: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			ctx := context.Background()
			if tt.first != nil {
				if err := f.verbs.UpdateTreeWrapColumns(ctx, "w1", tt.first); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			err := f.verbs.UpdateTreeWrapColumns(ctx, "w1", tt.then)

			// Assert
			width, set, _ := f.db.TreeWrapColumns(ctx, "w1")
			if err != nil || width != tt.wantWidth || set != tt.wantSet {
				t.Fatalf("recorded = %d, %v, err %v; want %d, %v", width, set, err, tt.wantWidth, tt.wantSet)
			}
		})
	}
}

func TestUpdateTreeWrapColumnsErrors(t *testing.T) {
	u := func(n uint32) *uint32 { return &n }
	t.Run("a width outside the range is refused and records nothing", func(t *testing.T) {
		// Arrange
		f := newFixture(t)
		f.workspace("w1", t.TempDir())

		// Act
		err := f.verbs.UpdateTreeWrapColumns(context.Background(), "w1", u(wsm.MinTreeWrapColumns-1))

		// Assert
		var outside *wsm.TreeWrapRangeError
		if !errors.As(err, &outside) {
			t.Fatalf("err = %v, want a *wsm.TreeWrapRangeError", err)
		}
	})
	t.Run("a failed record is logged and returned", func(t *testing.T) {
		// Arrange
		f := newFixture(t)
		f.workspace("w1", t.TempDir())
		f.db.treeWrapSetErr = errors.New("disk full")

		// Act
		err := f.verbs.UpdateTreeWrapColumns(context.Background(), "w1", u(40))

		// Assert
		if err == nil || !errors.Is(err, f.db.treeWrapSetErr) {
			t.Fatalf("err = %v, want the record's failure wrapped", err)
		}
		if records := recordsAt(f.log, opTreeWrap, "error"); len(records) != 1 || records[0]["cause"] != "disk full" {
			t.Fatalf("ERROR records = %v, want one carrying the cause", records)
		}
	})
	t.Run("an unknown workspace is refused", func(t *testing.T) {
		f := newFixture(t)
		if err := f.verbs.UpdateTreeWrapColumns(context.Background(), "nobody", u(40)); err == nil {
			t.Fatal("an unknown workspace was served")
		}
	})
}
