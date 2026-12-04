---
name: adv-review
description: Adversarial review of an uplift-backend PR against the learning docs, with every finding independently verified in a worktree before it is reported. Results go to chat only. Use when the user asks for an "adversarial review" of a PR or branch.
argument-hint: <PR number|URL|branch> [focus...] [using <model> [effort]]
---

# Adversarial review

Target and focus: $ARGUMENTS

## Model selection

If the arguments contain `using <model>` (one of `sonnet`, `opus`, `haiku`, `fable`), optionally followed by an effort word (`low`, `medium`, `high`, `xhigh`, `max`), remove it from the target. Pass that `model` (and `effort`) on every Agent call this skill makes. Otherwise choose each agent's model yourself, based on how hard its piece is.

## Steps

1. Resolve the PR: diff, description, linked Jira ticket, and base branch. Use `GH_CONFIG_DIR=~/.config/gh-sherub-bh gh ...` in uplift repos. If the user names specific commits or says to ignore some, scope the diff to match.
2. Reviewer agent: give it the diff plus `backend/CLAUDE.md` and `backend/docs/agents/{learning_architecture,learning_domain_patterns,learning_tests,learning_cron,code_reviews}.md`. Have it look for:
   - broken domain boundaries, or domain/application logic hiding in crons, APIs, or repos
   - repos that should be generic CRUD (`create`/`update(obj)`/`get_by_<criteria>`) but do specific mutations
   - invalid states that the types make representable
   - correctness bugs, double-charging or data-loss risks, transaction and concurrency gaps
   - places this change should also have touched but didn't
   - test gaps, and tests that are low value (see `/test-audit`)
   - plus any focus the user gave
3. Verifier agent (a different one from the reviewer), in a separate worktree off the PR head: try to disprove each finding. Read the code, run or write a throwaway test, reproduce it. Drop anything it can't confirm. Mark the survivors `confirmed` or `plausible`.
4. Report in chat. **Do not post to GitHub** unless the user asks. Keep it terse: one table with `severity | file:line | issue | fix`, high-value items only, no nits. Say whether each blocker is specific to this PR or pre-existing.
5. Remove the worktree.

Accepted risks; don't raise them as must-fix: small-window Celery task renames, end-of-run cron emails, one bad claim stalling a cron.
