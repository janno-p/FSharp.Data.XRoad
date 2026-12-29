---
name: implement
description: "Implement a piece of work based on a spec or set of tickets."
disable-model-invocation: true
---

Implement the work described by the user in the spec or tickets.

If the user passes a ticket reference, fetch it from the issue tracker and state its title before starting. If the reference is ambiguous, ask.

Before editing, record the starting commit (`git rev-parse --verify HEAD`) and existing changes (`git status --short`). Preserve the user's staged and unstaged work.

Call the Skill tool with "tdd" where possible, at pre-agreed seams. Run typechecking and focused tests regularly.

## Before the first review

For changes to parsing, normalization or authorization, trace each changed rule from input through normalization and validation to its public callers.

When replacing a transport, parser, cache or other component, or moving behavior between components, list the guarantees the old path enforced. Include any that now depend on a library default.

When changing caching or resource ownership, trace every owner that can retain a result, including delayed computations and framework caches. Identify what must survive refresh, eviction, failure and disposal. Test overlapping operations in both completion orders. Verify that discarded results can be released while live consumers remain usable.

For each rule or guarantee, map the applicable input categories to public callers in the test fixtures or working notes.

- Pair each rejection with a nearby valid input. Exercise equivalent representations, including missing, empty and duplicate values where they have distinct meanings.
- Test interactions where one rule could bypass another. Include conflicting metadata and content, such as a byte-order mark paired with a malformed header or a chunked body larger than its declared length. Vary one condition at a time against a valid control.
- For each applicable caller, verify the result or safe diagnostic and any forbidden side effect. Reuse shared cases; record which combinations are inapplicable and why.

Work one failing example at a time. Before staging, identify the test that verifies each rule or preserved guarantee through each applicable caller.

## Review

1. Stage only your changes, including new files and deletions. If unrelated staged or unstaged changes exist, restrict review and commit to the paths you fully own. Resolve overlapping edits with the user before staging them.
2. Load `code-review` once with the Skill tool. Run its **staged** procedure with the starting commit, ticket or spec, path restriction and prior decisions grouped by axis. Keep the reviewed tree ID and the helper's `ready` and `verify` commands.
3. Wait for both reports and import them with `code-review`. Resolve common causes together. Reproduce behavioral defects and correct them. Correct documented violations or justify an exception against the cited rule. For optional improvements, record an accepted trade-off, defer with a reason, or include them with a related correction. Record your decision and evidence for each finding in its review axis. A suggestion alone can close with a recorded decision.
4. For each newly exposed case, extend the coverage above across the affected callers before restaging.
5. After any edits, restage and run focused tests and typechecking. Once they pass, repeat the full staged review with fresh reviewers against the same base. Reuse the review session to refresh both briefs. Recording a decision outside the repository leaves the reviewed tree unchanged.

## Final verification and commit

Start final verification only when **both reviewers have finished**, **every finding is resolved or explicitly accepted**, and **`ready` succeeds** for that reviewed tree. Confirm all intended edits are staged. While reviews or corrections are pending, limit checks to focused tests and typechecking.

1. Run the full suite and required release, package and API compatibility checks once for the approved tree.
2. Run the same `ready` command again immediately before committing. It checks the starting `HEAD`, the full index tree and the working files in scope. On failure, reconcile the changes. Any correction or new tree returns to review before final verification.
3. Commit on the current branch, using `git --literal-pathspecs commit --only -- <paths>` for a restricted review. Run the saved `verify` command. It checks the parent, compares the committed files with the reviewed tree and detects changes outside the reviewed paths. Investigate any difference before reporting completion.
