---
name: test-audit
description: Adversarially audit the tests in a PR or branch for low-value, restating, redundant, over-patched, or implementation-pinning tests, and for missing behaviour coverage. Use when the user asks which tests add value, overlap, or should be removed.
argument-hint: <PR number|URL|branch|path> [using <model> [effort]]
---

# Test audit

Target: $ARGUMENTS

## Model selection

If the arguments contain `using <model>` (one of `sonnet`, `opus`, `haiku`, `fable`), optionally followed by an effort word, pass that `model` (and `effort`) on every Agent call. Otherwise choose yourself.

## What counts as a bad test

- **Restatement**: it re-asserts the code line by line, e.g. a domain test that just checks a field got replaced.
- **Redundant**: a broader or larger test already covers it.
- **Implementation-pinning**: it asserts persistence mechanics (which columns get written, call counts, session behaviour) instead of system behaviour.
- **Over-patched**: it mocks so much that it tests the mocks. Prefer a service-level test with real wiring.
- **Fakes in integration tests**: integration tests use real factories and wiring, and mock only external HTTP (`responses`).
- **Integration test for a small flow**: integration tests are for larger multi-step flows, ideally one real lifecycle per aggregate. Single-endpoint filter changes or plain archive/unarchive don't qualify. CI time matters.
- Parametrize near-duplicate unit tests.

## Steps

1. Have an auditor agent go through every test the target adds or changes, and classify each one as keep / remove / merge / move-to-service-level, with a one-line reason.
2. Have a second agent challenge the "remove" verdicts: does deleting the test lose behaviour coverage nothing else has? Restore any test where the answer is yes.
3. List any missing behaviour coverage, briefly.
4. Report a terse table: `test | verdict | reason`. Apply nothing until the user says "do it". When applying, amend the commits the tests came from, so review stays easy.
