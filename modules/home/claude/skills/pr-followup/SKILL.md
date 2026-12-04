---
name: pr-followup
description: Open (or update) an uplift PR, get the AI review running, watch CI until green, then triage review comments into worth-fixing vs not. Use when the user asks to create the PR, add the ai-reviewed label, monitor CI, or check what the reviewer said.
argument-hint: [PR number|URL] [using <model> [effort]]
---

# PR follow-up

Target: $ARGUMENTS. If it's empty, use the current branch.

## Model selection

If the arguments contain `using <model>` (one of `sonnet`, `opus`, `haiku`, `fable`), optionally followed by an effort word, pass that `model` (and `effort`) on any Agent call this skill makes. Otherwise choose yourself.

## Steps

All `gh` calls are prefixed with `GH_CONFIG_DIR=~/.config/gh-sherub-bh`.

1. **Pre-flight**: the branch, commit subjects, and PR title carry a Jira key (see the repo CLAUDE.md regex check). Rebase on fresh `origin/development` if it's behind. Push.
2. **Create the PR** if there isn't one. Base is `development`, unless it's stacked. Title is `<KEY>: <outcome>`. Body starts with the `**Ticket:**` link and then runs ~5–8 lines: problem, cause, fix, tests, follow-up. No attribution lines. If the PR already exists, update any stale parts of its description.
3. **AI review**: add the `ai-reviewed` label. If the base isn't `development` (a stacked PR), also run `gh workflow run ai-pr-review.yml --ref development -f pr_number=<N>`. To re-trigger an earlier review, remove and re-add the label.
4. **CI**: watch the checks until they finish. Fix real failures and push. `security/snyk` failing on the lockfile is a known false failure.
5. **Triage**: once the AI review (and any human review) lands, show a table of `comment | worth fixing? | why | proposed fix`. Wait for the user before changing anything.
6. **Replies** (when asked): reply succinctly to each comment, saying what was done or why it wasn't, then resolve the threads. Keep any `<AI ...>` marker the user left. No attribution.
