# SendUserFile as a modeled tool

Claude Code's built-in `SendUserFile` tool reached the producers' unmodeled
converters, so every call drew the daemon's `daemon.sessionwatcher.unmodeled_activity`
warning ("an activity the schema does not model") and drew no feed card. The
tool is a built-in, so its absence from the schema is a producer defect, not a
genuinely unknowable tool. This change models it as a first-class activity kind,
the way `ReadNotifications` was modeled (2026-11-16-read-notifications.md).

Mode: autonomous (the owner pre-approved contract changes for this work).

## Assumptions

- The call's input is `{files, caption, status, display}`: `files` an array of
  paths, `caption` a sentence, `status` and `display` literals. Evidence tier:
  observed behavior (every recorded call carried `status: "normal"` and
  `display: "render"`).
- The result's text is the vendor's sentence naming what it delivered ("1 file
  delivered to user.\n  <path> → file_uuid: <uuid>"). Evidence tier: observed
  behavior. The text is carried verbatim and never parsed, so a reworded
  sentence cannot invalidate the shape.
- The typed output (`toolUseResult.attachments`: path, size, media type, file
  uuid) is not relied upon: only the file plane sees it, and the card needs
  nothing it adds over the returned text.

## Landed changes

### AgentActivity.send_user_file (tag 39) and the AgentSendUserFile family

- WHAT: a new `item` arm `send_user_file`, and `AgentSendUserFile` with the
  standard tool-call lifecycle oneof `result { start, success, failure }`.
  `AgentSendUserFileRequest` carries the files, in the call's order, and the
  optional caption. The start carries the request and the start instant; the
  success restates the request and carries the returned text verbatim
  (optional) and the settle instant; the failure carries the shared
  `AgentToolFailure` and restates the request.
- WHY: the tool is a built-in and must not be graded unmodeled; the reader
  should see which files the agent sent.
- `status` and `display` are not carried: a constant is not a fact, as
  `AgentPushNotificationStart` already rules for its own `status`.
- Tag 38 is `read_notifications`, so the arm takes 39.
- The settled arms restate the request, as `SETTLES_STAND_ALONE` (revision 1)
  obliges every new arm to from its first producer, so no new
  `AgentActivityContract` revision is needed.
- Consequences: every producer (the shim's stream converter, the sidecar's file
  converter) maps the vendor name `SendUserFile` onto the arm; the daemon's
  feed resolver draws it as a `SendUserFile` tool card with the paths as its
  input and the returned text as its output, and `ActivityToolName` names it.
  The webapp draws the generic tool card and needs no change.

Obviated-declaration sweep: nothing obviated; the change is purely additive.
