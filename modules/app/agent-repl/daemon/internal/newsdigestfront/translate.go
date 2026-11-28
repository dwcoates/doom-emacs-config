package newsdigestfront

import (
	"errors"
	"fmt"

	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	newsdigestv1 "agentrepl/proto/newsdigest/v1"
)

// THE TRANSLATION IS ONE TO ONE. newsdigest.v1.Digest* is the service's own
// respelling of frontend.v1.NewsDigest*: the same messages under the service's
// names, with the SAME field numbers. Every message of the digest therefore
// crosses by its wire form (digestToFrontend), which cannot drop or reorder a
// field, and the one fact the service does not have, the Agent SDK version
// agent-repl runs, is stated here. TestDigestMirrorsFrontend walks both
// packages' descriptors and fails when a field, an arm or a message is added
// on one side and not the other, which is what the compiler would otherwise
// catch between two spellings of one type.

// digestToFrontend translates the service's digest into the frontend's
// overlay and states the Agent SDK version on its header: known with version,
// or the unknown arm when version is empty.
func digestToFrontend(digest *newsdigestv1.DigestOverlay, version string) (*frontendv1.NewsDigestOverlay, error) {
	wire, err := proto.Marshal(digest)
	if err != nil {
		return nil, fmt.Errorf("newsdigestfront: encode the service's digest: %w", err)
	}
	overlay := &frontendv1.NewsDigestOverlay{}
	if err := proto.Unmarshal(wire, overlay); err != nil {
		return nil, fmt.Errorf("newsdigestfront: decode the digest as the frontend's overlay: %w", err)
	}
	if overlay.GetHeader() == nil {
		return nil, errors.New("newsdigestfront: the service's digest carries no header")
	}
	overlay.Header.SdkVersion = sdkVersion(version)
	return overlay, nil
}

// sdkVersion is the header's Agent SDK version: the one the shim last
// reported, or the unknown arm when none has.
func sdkVersion(version string) *frontendv1.NewsDigestSdkVersion {
	if version == "" {
		return &frontendv1.NewsDigestSdkVersion{Answer: &frontendv1.NewsDigestSdkVersion_Unknown{
			Unknown: &frontendv1.NewsDigestSdkVersionUnknown{},
		}}
	}
	return &frontendv1.NewsDigestSdkVersion{Answer: &frontendv1.NewsDigestSdkVersion_Known{
		Known: &frontendv1.NewsDigestSdkVersionKnown{Version: version},
	}}
}

// standingToFrontend translates the service's standing into the standing the
// webviews draw.
func standingToFrontend(standing *newsdigestv1.WatchDigestResponse, version string) (*agentreplv1.NewsDigestStanding, error) {
	switch s := standing.GetStanding().(type) {
	case *newsdigestv1.WatchDigestResponse_Shown:
		overlay, err := digestToFrontend(s.Shown, version)
		if err != nil {
			return nil, err
		}
		return &agentreplv1.NewsDigestStanding{Standing: &agentreplv1.NewsDigestStanding_Shown{Shown: overlay}}, nil
	case *newsdigestv1.WatchDigestResponse_None:
		return noneStanding(), nil
	default:
		return nil, errors.New("newsdigestfront: the service's standing names neither a digest nor none")
	}
}

// noneStanding is the standing that draws no digest.
func noneStanding() *agentreplv1.NewsDigestStanding {
	return &agentreplv1.NewsDigestStanding{Standing: &agentreplv1.NewsDigestStanding_None{
		None: &agentreplv1.NewsDigestNone{},
	}}
}

// dismissToService translates the webview's dismissal into the service's.
func dismissToService(req *agentreplv1.DismissNewsDigestRequest) *newsdigestv1.DismissDigestRequest {
	return &newsdigestv1.DismissDigestRequest{Id: &newsdigestv1.DigestId{Value: req.GetId().GetValue()}}
}

// dismissToFrontend translates the service's answer into the agent API's. The
// service's own failure is no answer of the contract: it is returned as the
// error it is, for the server to surface as a failure.
func dismissToFrontend(resp *newsdigestv1.DismissDigestResponse) (*agentreplv1.DismissNewsDigestResponse, error) {
	switch {
	case resp.GetSuccess() != nil:
		return &agentreplv1.DismissNewsDigestResponse{Result: &agentreplv1.DismissNewsDigestResponse_Success{
			Success: &agentreplv1.DismissNewsDigestSuccess{},
		}}, nil
	case resp.GetError().GetUnknownDigest() != nil:
		return &agentreplv1.DismissNewsDigestResponse{Result: &agentreplv1.DismissNewsDigestResponse_Error{
			Error: &agentreplv1.DismissNewsDigestError{Cause: &agentreplv1.DismissNewsDigestError_UnknownDigest{
				UnknownDigest: &agentreplv1.DismissNewsDigestUnknownDigest{},
			}},
		}}, nil
	case resp.GetError().GetFailed() != nil:
		return nil, &ServiceFailure{Verb: "DismissDigest", Reason: resp.GetError().GetFailed().GetReason()}
	default:
		return nil, errors.New("newsdigestfront: the service's dismiss answer names no outcome")
	}
}

// refreshToFrontend translates the service's answer into the agent API's.
func refreshToFrontend(resp *newsdigestv1.RefreshDigestResponse) (*agentreplv1.RefreshNewsDigestResponse, error) {
	if success := resp.GetSuccess(); success != nil {
		switch produced := success.GetProduced().(type) {
		case *newsdigestv1.RefreshDigestSuccess_Shown:
			return refreshSuccess(&agentreplv1.RefreshNewsDigestSuccess{Produced: &agentreplv1.RefreshNewsDigestSuccess_Shown{
				Shown: &agentreplv1.RefreshNewsDigestShown{Items: produced.Shown.GetItems()},
			}}), nil
		case *newsdigestv1.RefreshDigestSuccess_NothingNew:
			return refreshSuccess(&agentreplv1.RefreshNewsDigestSuccess{Produced: &agentreplv1.RefreshNewsDigestSuccess_NothingNew{
				NothingNew: &agentreplv1.RefreshNewsDigestNothingNew{},
			}}), nil
		default:
			return nil, errors.New("newsdigestfront: the service's refresh success names no product")
		}
	}
	switch cause := resp.GetError().GetCause().(type) {
	case *newsdigestv1.RefreshDigestError_AlreadyRunning:
		return refreshError(&agentreplv1.RefreshNewsDigestError{Cause: &agentreplv1.RefreshNewsDigestError_AlreadyRunning{
			AlreadyRunning: &agentreplv1.RefreshNewsDigestAlreadyRunning{},
		}}), nil
	case *newsdigestv1.RefreshDigestError_ModelFailed:
		return refreshError(&agentreplv1.RefreshNewsDigestError{Cause: &agentreplv1.RefreshNewsDigestError_ModelFailed{
			ModelFailed: &agentreplv1.RefreshNewsDigestModelFailed{Reason: cause.ModelFailed.GetReason()},
		}}), nil
	case *newsdigestv1.RefreshDigestError_NoSourceRead:
		return refreshError(&agentreplv1.RefreshNewsDigestError{Cause: &agentreplv1.RefreshNewsDigestError_NoSourceRead{
			NoSourceRead: &agentreplv1.RefreshNewsDigestNoSourceRead{},
		}}), nil
	case *newsdigestv1.RefreshDigestError_Failed:
		return nil, &ServiceFailure{Verb: "RefreshDigest", Reason: cause.Failed.GetReason()}
	default:
		return nil, errors.New("newsdigestfront: the service's refresh answer names no outcome")
	}
}

func refreshSuccess(s *agentreplv1.RefreshNewsDigestSuccess) *agentreplv1.RefreshNewsDigestResponse {
	return &agentreplv1.RefreshNewsDigestResponse{Result: &agentreplv1.RefreshNewsDigestResponse_Success{Success: s}}
}

func refreshError(e *agentreplv1.RefreshNewsDigestError) *agentreplv1.RefreshNewsDigestResponse {
	return &agentreplv1.RefreshNewsDigestResponse{Result: &agentreplv1.RefreshNewsDigestResponse_Error{Error: e}}
}

// redisplayResult reads the service's redisplay answer: nil when it was
// handled, else the failure it stated.
func redisplayResult(resp *newsdigestv1.RedisplayDigestResponse) error {
	switch {
	case resp.GetSuccess() != nil:
		return nil
	case resp.GetError().GetFailed() != nil:
		return &ServiceFailure{Verb: "RedisplayDigest", Reason: resp.GetError().GetFailed().GetReason()}
	default:
		return errors.New("newsdigestfront: the service's redisplay answer names no outcome")
	}
}

// ServiceFailure is a failure of the service's own state, which its answer
// states as the `failed` cause. The service already recorded it; the daemon
// surfaces it to the caller as the failure it is.
type ServiceFailure struct {
	// Verb is the service rpc that failed.
	Verb string
	// Reason is the failure in the service's words.
	Reason string
}

func (f *ServiceFailure) Error() string {
	return "newsdigestfront: the news digest service failed " + f.Verb + ": " + f.Reason
}
