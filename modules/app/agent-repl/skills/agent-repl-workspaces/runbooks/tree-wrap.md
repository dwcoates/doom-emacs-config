# Tree-wrap width

- **THE TREE-WRAP WIDTH.** `workspace set WS -tree-wrap auto|COLUMNS` sets the
  column width WS's numbered response trees (the `1 ... / ├── 1.1 ...` trees of
  the metaprompt's TLDR spec) are wrapped to. `auto` clears it, and COLUMNS is a
  whole number from 20 to 200: `-tree-wrap 40` suits a phone. WS may be this
  workspace or another, named as every verb names one.
  - It is the topbar's tree-wrap selector's twin: both send
    `agentrepl.v1.UpdateTreeWrapColumns`, and a change shows on every strip.
  - THE SETTING IS PER WORKSPACE, because remote control is: one workspace is
    read on a phone while another is read at the desk.
  - IT IS A CEILING ON THE BUBBLE'S OWN MEASURED WIDTH, never a floor. The webapp
    wraps each tree to the smaller of the two (`webapp/src/bubble/body.ts`,
    `treeBudgetPx`), so a width wider than the bubble changes nothing.
  - THE AGENT IS TOLD. While a width is set, every prompt that carries a
    workspace note opens with a note stating it (`prompts/tree-wrap-width.md`),
    so an agent controlled from a phone writes short bullets and subbullets for
    that width. It still never wraps its own lines: the viewer wraps them.
  - Set it when the user says they are on a phone, or asks for narrower trees,
    and clear it (`auto`) when they say they are back at the desk.
