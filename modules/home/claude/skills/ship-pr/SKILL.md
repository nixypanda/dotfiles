---
name: ship-pr
description: Review the current uplift branch at high effort, fix the real findings into the right commits, then push, open the PR, add the ai-reviewed label, watch CI, and triage review comments. Use when the user types /ship-pr or asks to "ship" a branch all the way to a PR.
argument-hint: [using <model> [effort]]
---

# Ship PR

Typing `/ship-pr` is the user's request to push and open a PR. Don't ask again before pushing (see memory). Never merge the PR.

## Model selection

If the arguments contain `using <model>` (one of `sonnet`, `opus`, `haiku`, `fable`), optionally followed by an effort word, pass that `model` (and `effort`) to any Agent call. Otherwise choose yourself.

## Steps

1. **Pre-flight**: run the repo CLAUDE.md regex check on the branch name and every commit subject in `origin/development..HEAD`. If there's no Jira key, stop and ask for one. `git fetch origin development` and rebase if behind.
2. **Review**: call the Skill tool with `skill: "code-review"` and `args: "high origin/development...HEAD plus uncommitted changes"`. If it runs in the background, wait for its findings.
3. **Fix**: check each finding against the code and what the change is for; the review over-reports. Fix the real ones, and the same fault anywhere else in the diff. For a behaviour fix, add or adjust a test and show it fails without the fix.
4. **Verify**: run `uv run task reformat`, ruff on the changed files, the affected unit tests, and the affected integration tests (see memory for safe local DB use).
5. **Commit**: fold each fix into the commit it belongs to (`git commit --fixup=<sha> <explicit paths>`, then `GIT_SEQUENCE_EDITOR=: git rebase --autosquash origin/development`). Stage explicit paths only. Every subject keeps the Jira key. No attribution.
6. **Report the review**: one line per finding: `path:line`, what's wrong, and fixed or why it was left.
7. **PR**: call the Skill tool with `skill: "pr-followup"` and follow it. That covers push, PR creation or description update, the `ai-reviewed` label, watching CI and fixing real failures, and the triage table. Wait for the user before acting on triage.
