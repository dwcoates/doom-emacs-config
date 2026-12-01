package persistentwifi

import (
	"errors"
	"testing"

	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"
)

func TestValidateUpdate(t *testing.T) {
	tests := []struct {
		name    string
		req     *persistentwifiv1.UpdatePersistentWifiModeRequest
		wantErr error
	}{
		{"on is valid", &persistentwifiv1.UpdatePersistentWifiModeRequest{Action: &persistentwifiv1.UpdatePersistentWifiModeRequest_On{On: &persistentwifiv1.UpdatePersistentWifiModeOn{}}}, nil},
		{"off is valid", &persistentwifiv1.UpdatePersistentWifiModeRequest{Action: &persistentwifiv1.UpdatePersistentWifiModeRequest_Off{Off: &persistentwifiv1.UpdatePersistentWifiModeOff{}}}, nil},
		{"toggle is valid", &persistentwifiv1.UpdatePersistentWifiModeRequest{Action: &persistentwifiv1.UpdatePersistentWifiModeRequest_Toggle{Toggle: &persistentwifiv1.UpdatePersistentWifiModeToggle{}}}, nil},
		{"no action is refused", &persistentwifiv1.UpdatePersistentWifiModeRequest{}, ErrNoAction},
		{"no request is refused", nil, ErrNoAction},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			valid, err := ValidateUpdate(tt.req)

			// Assert
			if !errors.Is(err, tt.wantErr) {
				t.Fatalf("ValidateUpdate() error = %v, want %v", err, tt.wantErr)
			}
			if tt.wantErr == nil && valid.req != tt.req {
				t.Fatalf("the valid update holds %v, want the request it was made from", valid.req)
			}
		})
	}
}
