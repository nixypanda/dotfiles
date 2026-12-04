---
name: orchestrate
description: Orchestrated implementation for uplift repos. The session only plans, coordinates, and reviews; subagents implement, plan tests, and adversarially review, one at a time on one branch. Use when the user says "you just orchestrate" or asks for subagents to do the work.
argument-hint: <task / ticket / plan file> [using <model> [effort]]
---

# Orchestrate

Task: $ARGUMENTS

## Model selection

If the arguments contain `using <model>` (one of `sonnet`, `opus`, `haiku`, `fable`), optionally followed by an effort word (`low`, `medium`, `high`, `xhigh`, `max`), remove it from the task. Pass that `model` (and `effort`) on every Agent call. Otherwise choose each agent's model yourself, per role and difficulty.

## Rules

- You orchestrate: plan, brief agents, and review their output. Don't write the code yourself.
- Run agents **sequentially on the same branch**. Run them in parallel only when the pieces are truly independent.
- Make agent briefs self-contained, and share the same context preamble across them so the cache gets reused.
- Bring product or domain questions back to the user as direct questions with options. Don't guess.

## Flow

1. **Branch**: `git fetch origin development` and branch from the fresh `origin/development`. Use `<JIRA-KEY>-<kebab-desc>`, and ask for the key if there isn't one. Work in this folder, not in a worktree, unless the user asks for one. If a worktree gets used anyway, move the branch back into this folder at the end.
2. **Plan**: show the user the domain changes, interfaces, and PR/commit shape, then wait for go-ahead. Default to a single PR, no feature flag, unless told otherwise.
3. **Test planner** (its own agent): write broad, behaviour-level tests that fail on today's code and showcase the bug or feature. Use throwaway integration tests (`*_throwaway.py`, not committed) for wide validation. Show the user the failing results and get go-ahead, then commit the kept tests first.
4. **Implementer** (its own agent): follow `backend/CLAUDE.md` and `backend/docs/agents/learning_*.md`.
5. **Adversarial reviewer** (a different agent): review the implementation and loop with the implementer until nothing worthwhile is left. Verify the reviewer's claims before acting on them.
6. **Test pruner** (a different agent): apply the `/test-audit` rules to the tests added.
7. Run the throwaway tests plus `uv run task reformat`, `uv run task lint`, and the relevant unit and integration tests. See memory for safe local DB usage.
8. Make cohesive commits that each make sense on their own: refactor separate from fix separate from feature. A refactor commit or PR changes zero behaviour. Commit subjects start with `<KEY>: `.
9. Report progress at each phase. Then hand off to `/pr-followup` if the user asked for a PR.
