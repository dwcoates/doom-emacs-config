package workspace

import (
	"context"
	"errors"
	"testing"

	"agent-repld/internal/wsm"
)

func TestUpdateTreeWrapColumns(t *testing.T) {
	u := func(n uint32) *uint32 { return &n }
	tests := []struct {
		name        string
		first       *uint32
		then        *uint32
		wantRecords []*uint32
		wantWidth   uint32
		wantSet     bool
	}{
		{name: "a width is recorded and stated to the topbar", then: u(40), wantRecords: []*uint32{u(40)}, wantWidth: 40, wantSet: true},
		{name: "a later width replaces an earlier one", first: u(40), then: u(80), wantRecords: []*uint32{u(40), u(80)}, wantWidth: 80, wantSet: true},
		{name: "a clear is recorded and stated as no width", first: u(40), then: nil, wantRecords: []*uint32{u(40), nil}},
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
			if len(f.topbarTreeWraps) != len(tt.wantRecords) {
				t.Fatalf("topbar was stated %d widths, want %d", len(f.topbarTreeWraps), len(tt.wantRecords))
			}
			for i, want := range tt.wantRecords {
				got := f.topbarTreeWraps[i]
				if (got == nil) != (want == nil) || (got != nil && *got != *want) {
					t.Fatalf("topbar width %d = %v, want %v", i, got, want)
				}
			}
		})
	}
}

func TestUpdateTreeWrapColumnsErrors(t *testing.T) {
	u := func(n uint32) *uint32 { return &n }
	t.Run("a width outside the range is refused and states nothing", func(t *testing.T) {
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
		if len(f.topbarTreeWraps) != 0 {
			t.Fatalf("topbar was stated %d widths after a refusal, want none", len(f.topbarTreeWraps))
		}
	})
	t.Run("a failed record is logged, returned and states nothing", func(t *testing.T) {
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
		if len(f.topbarTreeWraps) != 0 {
			t.Fatalf("topbar was stated %d widths after a failed record, want none", len(f.topbarTreeWraps))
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

func TestPublishNamingStatesTheTreeWrapWidth(t *testing.T) {
	t.Run("a recorded width rides the naming", func(t *testing.T) {
		// Arrange
		f := newFixture(t)
		ws := f.workspace("w1", t.TempDir())
		forty := uint32(40)
		if err := f.db.SetTreeWrapColumns(context.Background(), "w1", &forty); err != nil {
			t.Fatal(err)
		}

		// Act
		err := f.verbs.(*verbs).publishNaming(context.Background(), f.log.logger, ws, productionStandings{})

		// Assert
		got := f.topbarNamings[len(f.topbarNamings)-1].TreeWrapColumns
		if err != nil || got == nil || *got != 40 {
			t.Fatalf("naming width = %v, err %v; want 40", got, err)
		}
	})
	t.Run("a failed read is logged and returned", func(t *testing.T) {
		f := newFixture(t)
		ws := f.workspace("w1", t.TempDir())
		f.db.treeWrapReadErr = errors.New("locked")
		if err := f.verbs.(*verbs).publishNaming(context.Background(), f.log.logger, ws, productionStandings{}); err == nil {
			t.Fatal("publishNaming ignored a failed tree-wrap read")
		}
	})
}
