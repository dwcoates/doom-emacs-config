# Configuration Monitor

agent-repl has features that only work once the person running it sets
something up (a shell-profile variable, a macOS permission, a sudo grant, a
browser sign-in). When one of them is met unconfigured, the workspace that met
it should see a red-bordered notice in its feed, and its agent should be told,
with a brief asking it to offer `/agent-repl-install` if the user agrees.

Design ran in autonomous mode.

## Assumptions

- Objective: every configurable feature met unconfigured while serving a
  workspace is surfaced to that workspace, once per feature.
- Frontend presence: the notice is a prompt bubble the daemon sent (the
  existing daemon-notice drawing), marked so the webapp draws a red border.
- Systems: daemon (registry, monitor, encounter sites), webapp (red border,
  topbar's asking workspace), Emacs (reports MULTI_REPO_ROOT), persistent-wifi
  service (typed outcomes).
- Non-additive change: the persistent-wifi store-save failure no longer rides
  `power_settings_refused`; it has its own arm.

## Iteration sequence

1. Prompt origin. 2. Feed marker. 3. Feature vocabulary. 4. Report endpoint.
5. Persistent-wifi typed outcomes and asking workspace.

## Landed changes

### 1. `conversation.v1.PromptOrigin.PROMPT_ORIGIN_CONFIGURATION_NOTICE = 57`

- What: a new daemon-notice origin, spend cause automated, delivered on
  arrival, drawn headed "Zettel Configuration Monitor".
- Why: the notice is both the feed item and the agent's prompt, so one row
  carries it; a second, separate feed row would say the same thing twice.
- Consequences: `promptorigin.DaemonNotice` and `DeliveredOnArrival` include
  it; `feed.DaemonSubsystem` names it.

### 2. `frontend.v1.FeedUserPrompt.configuration_notice = 7`

- What: an empty marker message; set exactly on prompts of the new origin.
- Why: the client holds no rule about which daemon notices are red, so the
  daemon states it per row.

### 3. `agentrepl.v1.UnconfiguredFeature`

- What: a oneof of one message per feature, each carrying the detail the
  notice names (email, subdomain, config dir, Focus name, refusal text).
- Why a oneof and not an enum: each feature has its own detail, so an enum
  would carry sibling fields meaningful for one value only.
- The arm is the dedupe key: a workspace is told once per arm. Settings whose
  default is complete (`AGENT_WORKSPACE_PREFIX`, freeze apps,
  `NotificationSeconds`) are deliberately not features: unset is a choice.
- The daemon builds these messages at its own sites too, so there is one
  spelling of a gap inside and outside the daemon.

### 4. `agentrepl.v1.ReportUnconfiguredFeature`

- What: the door for systems other than the daemon (Emacs's `SPC TAB O`
  refusing for want of `MULTI_REPO_ROOT`). Standard workspace-ref error arms.

### 5. Persistent wifi

- `UpdatePersistentWifiModeHotspot.not_configured = 8` in both
  `agentrepl.v1` and `persistentwifi.v1`: an unset hotspot was a `failed` arm
  with prose naming the variable, which nothing could tell apart from a real
  join failure.
- `UpdatePersistentWifiModeError.choice_unkept = 3` in both: the mode store's
  save failure rode `power_settings_refused`, so that arm now means only the
  power write was refused, which on macOS is the pmset sudo grant.
- `agentrepl.v1.UpdatePersistentWifiModeRequest.asked_from = 4`: the workspace
  that asked, so a gap the change meets has a workspace to tell. The
  persistent-wifi service never sees it; the daemon keeps it.

Sweep: nothing obviated.
