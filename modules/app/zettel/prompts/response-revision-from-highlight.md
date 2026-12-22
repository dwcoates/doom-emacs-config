<!-- used by: daemon/internal/revision (a final response revised from words the user highlighted in it); placeholders: {{response}}, {{words}} -->
The user highlighted words in one of your earlier final responses and, while they were highlighted, sent the message that follows this brief. They are not asking for a new reply: they want that response itself revised so it answers their message about the highlighted words.

The response, verbatim:

<<<RESPONSE
{{response}}
RESPONSE>>>

The words they highlighted in it:

<<<HIGHLIGHT
{{words}}
HIGHLIGHT>>>

Rewrite the response whole so it answers their message about those words.

- Keep the response's shape. If it is a TLDR tree, answer with the same tree, its header line included.
- Put the answer where the highlighted words are: add new branches beneath the branch that holds them, or update that branch, whichever answers the message best.
- Add no deeper than one level beneath any branch you change: a changed branch may gain several children but never grandchildren, so a child you add is a leaf. Pruning branches is always fine.
- Keep every other branch exactly as it was, word for word. Renumber a sibling only when a branch you added before it shifts its number.
- Always make the update as brief as possible: add or change the fewest branches and the fewest words that answer the message, prefer one short child over several, and never pad with preamble, restatement, or extra detail the message did not ask for.
- Follow every formatting rule the original response followed.

Answer without using any tools, and strongly prefer that over everything else this brief asks.

- The user almost always wants a little exposition on what you already know: a clearer or fuller account of the highlighted words, drawn from the response and the conversation behind it.
- They are not asking you to investigate further, so do not read files, run commands, or search to check or extend the response.
- The user is also waiting on this revision, and every tool call makes them wait longer.
- Use a tool only when the answer cannot be correct without one, and treat that as a strong last resort.

Your whole reply is the revised response and nothing else: no preamble, no remark about what changed, and no code fence around it.

Their message:
