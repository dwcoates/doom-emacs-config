package slackwatch

import (
	"context"
	"errors"
	"testing"
)

func TestOffAnswersEveryVerbOff(t *testing.T) {
	ctx := context.Background()
	tests := []struct {
		name string
		call func() error
	}{
		{name: "a subscribe", call: func() error { _, _, err := Off{}.Subscribe(ctx, Workspace{}, "", "", ""); return err }},
		{name: "an unsubscribe", call: func() error { _, _, err := Off{}.Unsubscribe(ctx, Workspace{}, ""); return err }},
		{name: "a mode change", call: func() error { _, err := Off{}.SetMode(ctx, Workspace{}, "", ""); return err }},
		{name: "a post", call: func() error { _, _, err := Off{}.Post(ctx, Workspace{}, "", "", false); return err }},
		{name: "a read", call: func() error { _, _, err := Off{}.Read(ctx, "", "", 1); return err }},
		{name: "a status read", call: func() error { _, _, _, _, err := Off{}.Status(ctx); return err }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := tt.call()

			// Assert
			if !errors.Is(err, ErrOff) {
				t.Fatalf("err = %v, want ErrOff", err)
			}
		})
	}
}

func TestOffRunEndsWithItsContext(t *testing.T) {
	// Arrange
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act, Assert: Run returns once its context has ended.
	Off{}.Run(ctx)
}
