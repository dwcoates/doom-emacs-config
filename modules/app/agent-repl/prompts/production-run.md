<!-- used by: daemon internal/merge/productionrun.go (productionRunBrief); placeholders: {{window_since}}, {{window_until}}, {{sites}}, {{refired_sites}}, {{site_file}}, {{open_children}}, {{name_rule}} -->
The user asked for an on-demand production run: review everything production logged that agent-repl still keeps, from {{window_since}} to {{window_until}}, not only the span since the last landing. Nothing waits on you, and no span is owed for this run.

Your job: find every problem in production across that whole window, and PROPOSE to the user how you would hand each one to a child. Dispatch nothing until the user approves.

What you have:
- Every log site that warned or erred in the window, one entry per site with its template, counts and one sample: `{{site_file}}`
  - {{sites}} sites are listed. With no span before this run to compare against, every site the tally keeps is listed, however old.
  - {{refired_sites}} sites fired again after a child's fix for them landed.
  - Sites an open child owns, sites of an ignored kind, and sites whose fix landed after they last fired are left out, each counted.
- The same, read live: `agent-repld logs sites -since {{window_since}} -until {{window_until}} -level warn`
- Performance: the `/agent-repl-metrics` skill, across every build the metrics store keeps: latencies, CPU and memory per runtime, and the tests' CPU (`agentrepl_test_cpu_seconds`) by landing.
- Your notes on records that need judgement: `docs/DEPLOY-MEDIATOR-NOTES.md`.
- Your children open now, each with the sites it owns: {{open_children}}

Answer the user with your proposal, in the format your metaprompt's "An on-demand run proposes, and the user approves" section sets: one top-level entry per production issue. Then end your turn.

When the user approves some or all of it, dispatch exactly what they approved, all in one call:
- `agent-repld production-mediation dispatch-approved -summary "<what the user approved, in a sentence>"`, with the children as JSON on standard input, in the same form as `dispatch`.
  - Give each child a `name` only when you can name its subject better than the daemon's own minted one. A name you give follows this rule:

{{name_rule}}

Never use `decide` or `dispatch` for this run: those end a span, and this run is no span. You change no code and land nothing yourself.
