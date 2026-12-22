package main

import (
	shimv1 "agentrepl/proto/shim/v1"

	"google.golang.org/protobuf/proto"
)

// The shim.v1 verb names the control protocol addresses. Workflow verbs are
// deliberately absent: they answer the typed not-implemented failure and are
// never scripted.
const (
	RPCStartSession             = "StartSession"
	RPCSummarizeConversation    = "SummarizeConversation"
	RPCWatchSession             = "WatchSession"
	RPCSetSessionModel          = "SetSessionModel"
	RPCSetSessionPermissionMode = "SetSessionPermissionMode"
	RPCSetSessionEffort         = "SetSessionEffort"
	RPCSetSessionRemoteControl  = "SetSessionRemoteControl"
	RPCSetSessionAutoCompaction = "SetSessionAutoCompaction"
	RPCHibernate                = "Hibernate"
	RPCSendKeepalive            = "SendKeepalive"
	RPCRetryVendorErrorNow      = "RetryVendorErrorNow"
	RPCNetworkChanged           = "NetworkChanged"
	RPCKillSession              = "KillSession"
	RPCDescribeCarry            = "DescribeCarry"
	RPCDetachSession            = "DetachSession"
	RPCStartTurn                = "StartTurn"
	RPCWatchAgent               = "WatchAgent"
	RPCUpdateAgent              = "UpdateAgent"
	RPCKillTurn                 = "KillTurn"
	RPCRollBackSession          = "RollBackSession"
	RPCWatchBash                = "WatchBash"
	RPCStopBash                 = "StopBash"
	RPCDetachForeground         = "DetachForeground"
	RPCReadTranscripts          = "ReadTranscripts"
	RPCResolvePeerDelivery      = "ResolvePeerDelivery"
	RPCResolveVendorTask        = "ResolveVendorTask"
	RPCGetForkPoint             = "GetForkPoint"
	RPCForkSession              = "ForkSession"
	RPCReviseResponse           = "ReviseResponse"
)

// newResponse mints the empty response message for one verb, so `answer`
// payloads decode into the right type.
func newResponse(rpc string) proto.Message {
	switch rpc {
	case RPCStartSession:
		return &shimv1.StartSessionResponse{}
	case RPCSummarizeConversation:
		return &shimv1.SummarizeConversationResponse{}
	case RPCSetSessionModel:
		return &shimv1.SetSessionModelResponse{}
	case RPCSetSessionPermissionMode:
		return &shimv1.SetSessionPermissionModeResponse{}
	case RPCSetSessionEffort:
		return &shimv1.SetSessionEffortResponse{}
	case RPCSetSessionRemoteControl:
		return &shimv1.SetSessionRemoteControlResponse{}
	case RPCSetSessionAutoCompaction:
		return &shimv1.SetSessionAutoCompactionResponse{}
	case RPCHibernate:
		return &shimv1.HibernateResponse{}
	case RPCSendKeepalive:
		return &shimv1.SendKeepaliveResponse{}
	case RPCRetryVendorErrorNow:
		return &shimv1.RetryVendorErrorNowResponse{}
	case RPCNetworkChanged:
		return &shimv1.NetworkChangedResponse{}
	case RPCKillSession:
		return &shimv1.KillSessionResponse{}
	case RPCDescribeCarry:
		return &shimv1.DescribeCarryResponse{}
	case RPCDetachSession:
		return &shimv1.DetachSessionResponse{}
	case RPCRollBackSession:
		return &shimv1.RollBackSessionResponse{}
	case RPCStartTurn:
		return &shimv1.StartTurnResponse{}
	case RPCUpdateAgent:
		return &shimv1.UpdateAgentResponse{}
	case RPCKillTurn:
		return &shimv1.KillTurnResponse{}
	case RPCStopBash:
		return &shimv1.StopBashResponse{}
	case RPCDetachForeground:
		return &shimv1.DetachForegroundResponse{}
	case RPCReadTranscripts:
		return &shimv1.ReadTranscriptsResponse{}
	case RPCResolvePeerDelivery:
		return &shimv1.ResolvePeerDeliveryResponse{}
	case RPCResolveVendorTask:
		return &shimv1.ResolveVendorTaskResponse{}
	case RPCGetForkPoint:
		return &shimv1.GetForkPointResponse{}
	case RPCForkSession:
		return &shimv1.ForkSessionResponse{}
	case RPCReviseResponse:
		return &shimv1.ReviseResponseResponse{}
	default:
		return nil
	}
}

// knownRPC reports whether the verb can be recorded, expected and counted.
// The four stream verbs have no scriptable answer but are still recorded.
func knownRPC(rpc string) bool {
	switch rpc {
	case RPCWatchSession, RPCWatchAgent, RPCWatchBash:
		return true
	default:
		return newResponse(rpc) != nil
	}
}

// answerable reports whether `answer` may queue a response for the verb.
func answerable(rpc string) bool { return newResponse(rpc) != nil }
