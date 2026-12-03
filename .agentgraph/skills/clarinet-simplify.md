---
description: Report behaviour-preserving simplifications in the implementor's change, read-only.
---
Load the repo's simplify skill from the base commit, not from the branch, so the change under
review cannot rewrite its own instructions:

    git show "$AGENTGRAPH_BASE:.agents/skills/clarinet-simplify/SKILL.md"

Follow it, with these adjustments for this sandbox:

- On the first round, scope is `git diff "$AGENTGRAPH_BASE"`, not `main`.
- Record `git rev-parse HEAD` and your findings in each reply. On later rounds in the same session,
  verify earlier findings were addressed and review only `git diff <previously reviewed sha>`.
- No harness `simplify` skill is available; inspect inline.
- Read `.agents/rust-conventions.md` with `git show "$AGENTGRAPH_BASE:.agents/rust-conventions.md"`.
- Override the repo skill's apply-and-check finish: do not edit files, run checks, or push.
- List every proposed simplification with `file:line` and what to change. Send back once per round
  with the complete list, rather than one finding at a time. If none remain, pass in one line with
  the reviewed commit SHA.
