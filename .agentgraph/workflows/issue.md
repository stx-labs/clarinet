---
on: { issues: { label: agent:ready }, issue_comment: {} }
branch: agentgraph/{issue}
steps:
  implement:
    agent: implementor
    tries: 3
    checks: [tests]
  e2e:
    agent: smoketester
    skill: clarinet-e2e
    carry: true
    back: implement
    rounds: 1
    until: the issue's own example works with the locally built CLI, or the change does not reach the CLI or SDK
  simplify:
    agent: simplifier
    skill: clarinet-simplify
    carry: true
    back: implement
    rounds: 2
    until: no behaviour-preserving simplifications remain in the changed code
  review:
    agent: reviewer
    skill: clarinet-review
    back: implement
    rounds: 2
    until: the change does everything the issue asks, stays scoped to it, and has no blocking finding
  merge: { wait: human, back: implement }
---
One issue becomes one pull request. The implementor is the only writer: it changes the repo until
the tests pass and opens the pull request. When the change reaches the CLI or SDK, the smoke tester
runs the issue's example with the locally built binary and can send it back once. The simplifier
then reports simplifications without editing; the reviewer runs clarinet-review on the result.
Each can send it back twice. Every send-back returns to the implementor and reruns the smoke test
before simplification and review. A human merges.
