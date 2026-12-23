package metricsquery

import (
	"context"
	"net/http"
	"net/http/httptest"
	"strings"
	"testing"
	"time"
)

const okAnswer = `{"status":"success","data":{"resultType":"vector","result":[` +
	`{"metric":{"outcome":"landed"},"value":[1795817988,"4"]}]}}`

func TestDecode(t *testing.T) {
	tests := []struct {
		name    string
		status  int
		body    string
		want    []Sample
		wantErr string
	}{
		{name: "a vector's series and labels", status: 200, body: okAnswer, want: []Sample{{Labels: map[string]string{"outcome": "landed"}, Value: 4}}},
		{name: "no series is an empty answer", status: 200, body: `{"status":"success","data":{"resultType":"vector","result":[]}}`, want: []Sample{}},
		{name: "a non-JSON body", status: 200, body: `<html>`, wantErr: "with no JSON"},
		{name: "an error status", status: 422, body: `{"status":"error","error":"bad query"}`, wantErr: "bad query"},
		{name: "a success status with an error body", status: 200, body: `{"status":"error","error":"boom"}`, wantErr: "boom"},
		{name: "a scalar is no vector", status: 200, body: `{"status":"success","data":{"resultType":"scalar","result":[]}}`, wantErr: `not a vector`},
		{name: "a value that is no number", status: 200, body: `{"status":"success","data":{"resultType":"vector","result":[{"metric":{},"value":[1,"x"]}]}}`, wantErr: `the value "x"`},
		{name: "a sample with no value", status: 200, body: `{"status":"success","data":{"resultType":"vector","result":[{"metric":{},"value":[1,2]}]}}`, wantErr: "has no value"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got, err := decode("q", tc.status, []byte(tc.body))

			// Assert
			if tc.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tc.wantErr) {
					t.Fatalf("error = %v; want one containing %q", err, tc.wantErr)
				}
				return
			}
			if err != nil {
				t.Fatalf("decode: %v", err)
			}
			if len(got) != len(tc.want) {
				t.Fatalf("got %+v; want %+v", got, tc.want)
			}
			for i := range got {
				if got[i].Value != tc.want[i].Value || got[i].Labels["outcome"] != tc.want[i].Labels["outcome"] {
					t.Fatalf("got %+v; want %+v", got, tc.want)
				}
			}
		})
	}
}

func TestDecodeReadsNaNAsTheStoresAnswerToADivisionByNothing(t *testing.T) {
	// Act
	got, err := decode("q", 200, []byte(`{"status":"success","data":{"resultType":"vector","result":[{"metric":{},"value":[1,"NaN"]}]}}`))

	// Assert
	if err != nil || len(got) != 1 || got[0].Value == got[0].Value {
		t.Fatalf("decode = %+v, %v; want one NaN sample", got, err)
	}
}

func TestQueryAsksTheStoreForTheQuery(t *testing.T) {
	// Arrange
	var asked string
	store := httptest.NewServer(http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		asked = r.URL.Path + "?" + r.URL.Query().Get("query")
		_, _ = w.Write([]byte(okAnswer))
	}))
	defer store.Close()

	// Act
	got, err := New(store.URL).Query(context.Background(), `sum(up)`)

	// Assert
	if err != nil || len(got) != 1 {
		t.Fatalf("Query = %+v, %v; want one sample", got, err)
	}
	if asked != "/api/v1/query?sum(up)" {
		t.Fatalf("asked %q; want the instant query endpoint with the query", asked)
	}
}

func TestQueryFailsLoudlyWhenTheStoreIsDown(t *testing.T) {
	// Arrange
	store := httptest.NewServer(http.NotFoundHandler())
	url := store.URL
	store.Close()

	// Act
	_, err := New(url).Query(context.Background(), "up")

	// Assert
	if err == nil || !strings.Contains(err.Error(), `query "up" within `) {
		t.Fatalf("error = %v; want one naming the query and its bound", err)
	}
}

func TestQueryIsBoundedByTheTimeout(t *testing.T) {
	// Arrange
	release := make(chan struct{})
	store := httptest.NewServer(http.HandlerFunc(func(http.ResponseWriter, *http.Request) { <-release }))
	defer store.Close()
	defer close(release)
	started := time.Now()

	// Act
	_, err := New(store.URL).Query(context.Background(), "up")

	// Assert
	if err == nil {
		t.Fatal("a store that never answers must fail the query")
	}
	if took := time.Since(started); took > 3*QueryTimeout {
		t.Fatalf("the query waited %s; want it bounded by %s", took, QueryTimeout)
	}
}
