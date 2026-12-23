package wsm

import (
	"context"
	"errors"
	"testing"
)

func TestTreeWrapColumns(t *testing.T) {
	u := func(n uint32) *uint32 { return &n }
	tests := []struct {
		name    string
		sets    []*uint32
		want    uint32
		wantSet bool
	}{
		{name: "unset by default", want: 0, wantSet: false},
		{name: "a phone width is recorded", sets: []*uint32{u(40)}, want: 40, wantSet: true},
		{name: "the floor is accepted", sets: []*uint32{u(MinTreeWrapColumns)}, want: MinTreeWrapColumns, wantSet: true},
		{name: "the ceiling is accepted", sets: []*uint32{u(MaxTreeWrapColumns)}, want: MaxTreeWrapColumns, wantSet: true},
		{name: "a later width replaces an earlier one", sets: []*uint32{u(40), u(80)}, want: 80, wantSet: true},
		{name: "a clear drops the setting", sets: []*uint32{u(40), nil}, want: 0, wantSet: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			ctx := context.Background()

			// Act
			for _, set := range tt.sets {
				if err := s.SetTreeWrapColumns(ctx, ws.ID, set); err != nil {
					t.Fatalf("SetTreeWrapColumns: %v", err)
				}
			}
			got, set, err := s.TreeWrapColumns(ctx, ws.ID)

			// Assert
			if err != nil || got != tt.want || set != tt.wantSet {
				t.Fatalf("TreeWrapColumns = %d, %v, %v; want %d, %v", got, set, err, tt.want, tt.wantSet)
			}
		})
	}
}

func TestSetTreeWrapColumnsRefusals(t *testing.T) {
	u := func(n uint32) *uint32 { return &n }
	t.Run("below the floor is refused, logged and leaves the setting", func(t *testing.T) {
		// Arrange
		s, log := testStore(t)
		ws := testWorkspace(t, s)
		ctx := context.Background()
		if err := s.SetTreeWrapColumns(ctx, ws.ID, u(40)); err != nil {
			t.Fatal(err)
		}

		// Act
		err := s.SetTreeWrapColumns(ctx, ws.ID, u(MinTreeWrapColumns-1))

		// Assert
		var rangeErr *TreeWrapRangeError
		if !errors.As(err, &rangeErr) || rangeErr.Requested != MinTreeWrapColumns-1 {
			t.Fatalf("err = %v, want a *TreeWrapRangeError for %d", err, MinTreeWrapColumns-1)
		}
		if got, _, _ := s.TreeWrapColumns(ctx, ws.ID); got != 40 {
			t.Fatalf("setting = %d, want it left at 40", got)
		}
		var found bool
		for _, r := range log.Records() {
			if r.Level == "error" && r.Operation == "daemon.wsm.set_tree_wrap_columns" && r.Context["columns"] == uint32(MinTreeWrapColumns-1) {
				found = true
			}
		}
		if !found {
			t.Fatalf("no canonical error record with the requested columns; got %+v", log.Records())
		}
	})
	t.Run("above the ceiling is refused", func(t *testing.T) {
		s, _ := testStore(t)
		ws := testWorkspace(t, s)
		err := s.SetTreeWrapColumns(context.Background(), ws.ID, u(MaxTreeWrapColumns+1))
		var rangeErr *TreeWrapRangeError
		if !errors.As(err, &rangeErr) {
			t.Fatalf("err = %v, want a *TreeWrapRangeError", err)
		}
	})
	t.Run("an unknown workspace is not found", func(t *testing.T) {
		s, _ := testStore(t)
		_, _, err := s.TreeWrapColumns(context.Background(), "nope")
		if !errors.Is(err, ErrNotFound) {
			t.Fatalf("read err = %v, want ErrNotFound", err)
		}
		if err := s.SetTreeWrapColumns(context.Background(), "nope", u(40)); err == nil {
			t.Fatal("set on an unknown workspace succeeded")
		}
	})
}
