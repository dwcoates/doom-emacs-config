// Package metricsquery reads the metrics store (VictoriaMetrics, per the
// /agent-repl-metrics skill) over its Prometheus HTTP query API, so the
// daemon can answer a question the store's history holds, such as the merge
// queue summary's timings.
package metricsquery

import (
	"context"
	"encoding/json"
	"fmt"
	"io"
	"net/http"
	"net/url"
	"strconv"
	"time"
)

// DefaultURL is where the store listens, the address the metrics skill's
// run.sh reads when AGENT_REPL_METRICS_URL names none.
const DefaultURL = "http://127.0.0.1:8428"

// QueryTimeout bounds one instant query. The heaviest query the merge queue
// summary asks (a histogram's buckets over seven days) took 118 ms against
// the store on 2026-11-27, so the bound is three times that.
const QueryTimeout = 350 * time.Millisecond

// Sample is one series of an instant query's answer.
type Sample struct {
	// Labels are the series' labels.
	Labels map[string]string
	// Value is the series' value now.
	Value float64
}

// Reader answers instant PromQL queries.
type Reader interface {
	Query(ctx context.Context, promql string) ([]Sample, error)
}

// Client is a Reader over the store's HTTP API.
type Client struct {
	base string
	http *http.Client
}

// New is a Client of the store at BASE, its URL without a trailing path.
func New(base string) *Client {
	return &Client{base: base, http: &http.Client{}}
}

// Query evaluates PROMQL now, bounded by QueryTimeout. An answer that is not
// a successful vector is an error: it says what the store answered.
func (c *Client) Query(ctx context.Context, promql string) ([]Sample, error) {
	ctx, cancel := context.WithTimeout(ctx, QueryTimeout)
	defer cancel()
	target := c.base + "/api/v1/query?" + url.Values{"query": {promql}}.Encode()
	req, err := http.NewRequestWithContext(ctx, http.MethodGet, target, nil)
	if err != nil {
		return nil, fmt.Errorf("metricsquery: build the query request: %w", err)
	}
	resp, err := c.http.Do(req)
	if err != nil {
		return nil, fmt.Errorf("metricsquery: query %q within %s: %w", promql, QueryTimeout, err)
	}
	defer resp.Body.Close()
	body, err := io.ReadAll(resp.Body)
	if err != nil {
		return nil, fmt.Errorf("metricsquery: read the answer to %q: %w", promql, err)
	}
	return decode(promql, resp.StatusCode, body)
}

// decode reads the store's answer to PROMQL.
func decode(promql string, status int, body []byte) ([]Sample, error) {
	var answer struct {
		Status string `json:"status"`
		Error  string `json:"error"`
		Data   struct {
			ResultType string `json:"resultType"`
			Result     []struct {
				Metric map[string]string  `json:"metric"`
				Value  [2]json.RawMessage `json:"value"`
			} `json:"result"`
		} `json:"data"`
	}
	if err := json.Unmarshal(body, &answer); err != nil {
		return nil, fmt.Errorf("metricsquery: the store answered %d to %q with no JSON: %w", status, promql, err)
	}
	if status != http.StatusOK || answer.Status != "success" {
		return nil, fmt.Errorf("metricsquery: the store answered %d (%s) to %q: %s", status, answer.Status, promql, answer.Error)
	}
	if answer.Data.ResultType != "vector" {
		return nil, fmt.Errorf("metricsquery: the store answered a %q to %q, not a vector", answer.Data.ResultType, promql)
	}
	out := make([]Sample, 0, len(answer.Data.Result))
	for _, r := range answer.Data.Result {
		var text string
		if err := json.Unmarshal(r.Value[1], &text); err != nil {
			return nil, fmt.Errorf("metricsquery: a sample of %q has no value: %w", promql, err)
		}
		value, err := strconv.ParseFloat(text, 64)
		if err != nil {
			return nil, fmt.Errorf("metricsquery: a sample of %q has the value %q: %w", promql, text, err)
		}
		out = append(out, Sample{Labels: r.Metric, Value: value})
	}
	return out, nil
}
