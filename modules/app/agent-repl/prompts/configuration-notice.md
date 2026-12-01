<!-- used by: daemon/internal/configmonitor (the Configuration Monitor's notice that a workspace met an unconfigured feature); placeholders: {{feature}}, {{missing}}, {{effect}}, {{setup}} -->
This workspace just met a feature of agent-repl that is not configured on this machine: {{feature}}.

- What is missing: {{missing}}.
- What it left undone: {{effect}}.
- Where it is set: {{setup}}.

Tell the user about it briefly in your next response, and offer to configure it with the `/agent-repl-install` skill. Run that skill only if the user agrees, and change no configuration before they do. Carry on with the work you were doing meanwhile.

This workspace is told of each unconfigured feature once.
