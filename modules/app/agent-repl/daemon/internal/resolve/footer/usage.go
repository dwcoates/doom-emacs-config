package footer

import (
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/wsm"
)

// THE ACCOUNT'S USAGE: the line a status with nothing more specific to say
// shows (activity.go), and the tokens panel's usage. It is the ACCOUNT'S
// (account.go), and being always true it carries no age (owner ruling,
// 2026-09-30).

// usage composes the usage line: the account's allowances, or the unobserved
// arm before any figure has been observed. It is NEVER EMPTY: each arm is
// drawn in words.
func (r *resolver) usage(s *wsState) *frontendv1.FooterActivityUsage {
	if figures := r.usageFigures(s); figures != nil {
		return &frontendv1.FooterActivityUsage{Line: &frontendv1.FooterActivityUsage_Figures{Figures: figures}}
	}
	return &frontendv1.FooterActivityUsage{Line: &frontendv1.FooterActivityUsage_Unobserved{
		Unobserved: &frontendv1.FooterActivityUsageUnobserved{}}}
}

// usageFigures is the account's usage allowances, or nil before any figure
// has been observed. EVERY FIGURE ON HAND IS DRAWN, WHETHER OR NOT ANY IS NEAR
// ITS LIMIT: the line is always true, so the reader always knows how close the
// account is. `newsworthy` only colors an allowance; it never decides whether
// the line is drawn.
//
// A window the vendor never reported (a weekly allowance the account does not
// have, an overage window most accounts never see) is drawn ABSENT rather than
// synthesized.
func (r *resolver) usageFigures(s *wsState) *frontendv1.FooterActivityUsageFigures {
	nowS := r.opts.clock.Now().Unix()
	rate := &s.usage.rate
	weekly := r.weeklyAllowance(rate, nowS)
	overage := r.allowance(&rate.overage, nowS)
	spend := monthlySpend(rate.monthlySpend)
	if weekly == nil && overage == nil && spend == nil {
		return nil
	}
	return &frontendv1.FooterActivityUsageFigures{
		Weekly:       weekly,
		Overage:      overage,
		MonthlySpend: spend,
	}
}

// monthlySpend projects the account's spend onto the drawn element, or nil
// when no spend is on hand. A capped spend carries spent / limit, so the
// client paints the gradient without dividing money; a zero limit is drawn
// full rather than divided by.
func monthlySpend(m *wsm.MonthlySpendFigures) *frontendv1.FooterMonthlySpend {
	if m == nil {
		return nil
	}
	money := func(amount int64) *frontendv1.FooterMoney {
		return &frontendv1.FooterMoney{AmountMinor: amount, Currency: m.Currency}
	}
	spend := &frontendv1.FooterMonthlySpend{Spent: money(m.SpentMinor)}
	if m.LimitMinor == nil {
		spend.Limit = &frontendv1.FooterMonthlySpend_Uncapped{Uncapped: &frontendv1.FooterMonthlySpendUncapped{}}
		return spend
	}
	utilization := 1.0
	if *m.LimitMinor > 0 {
		utilization = float64(m.SpentMinor) / float64(*m.LimitMinor)
	}
	spend.Limit = &frontendv1.FooterMonthlySpend_Capped{Capped: &frontendv1.FooterMonthlySpendCapped{
		Limit: money(*m.LimitMinor), Utilization: utilization}}
	return spend
}

// weeklyAllowance projects the seven-day windows onto the weekly element: the
// account-wide window and, beside it, the per-model ones. Nil when none of
// them is figured; its models are nil when neither model window is.
func (r *resolver) weeklyAllowance(rate *rateState, nowS int64) *frontendv1.FooterWeeklyAllowance {
	overall := r.allowance(&rate.weekly, nowS)
	opus := r.allowance(&rate.weeklyOpus, nowS)
	sonnet := r.allowance(&rate.weeklySonnet, nowS)
	var models *frontendv1.FooterWeeklyModelAllowances
	if opus != nil || sonnet != nil {
		models = &frontendv1.FooterWeeklyModelAllowances{Opus: opus, Sonnet: sonnet}
	}
	if overall == nil && models == nil {
		return nil
	}
	return &frontendv1.FooterWeeklyAllowance{Overall: overall, Models: models}
}

// allowance projects one window's evidence onto the drawn allowance, or nil
// when no figure has been observed for it. The status arm is COPIED, arm for
// arm, from the window's last rate-limit event; no event yet, an event the
// vendor left statusless, or a verdict about a window instance that has
// since reset (allowanceWindow.liveVerdict) draws NO arm — nothing is
// defaulted to "allowed".
func (r *resolver) allowance(w *allowanceWindow, nowS int64) *frontendv1.FooterAllowance {
	if !w.figured {
		return nil
	}
	allowance := &frontendv1.FooterAllowance{
		Newsworthy:  w.utilization >= r.opts.rateNewsworth,
		ResetsAtS:   w.resetsAtS,
		Utilization: w.utilization,
	}
	switch w.liveVerdict(nowS) {
	case wsm.VerdictAllowed:
		allowance.Status = &frontendv1.FooterAllowance_Allowed{Allowed: &frontendv1.FooterAllowanceAllowed{}}
	case wsm.VerdictAllowedWarning:
		allowance.Status = &frontendv1.FooterAllowance_AllowedWarning{AllowedWarning: &frontendv1.FooterAllowanceAllowedWarning{}}
	case wsm.VerdictRejected:
		allowance.Status = &frontendv1.FooterAllowance_Rejected{Rejected: &frontendv1.FooterAllowanceRejected{}}
	}
	return allowance
}
