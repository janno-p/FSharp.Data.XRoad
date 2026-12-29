---
name: code-review
description: "Review staged changes before commit or committed changes since a fixed point. Use for branch, PR, staged, and implementation reviews. Parallel reviewers check repository standards and the originating spec."
---

Review the same Git snapshot along two axes:

- **Standards**: does the code conform to this repo's documented coding standards?
- **Spec**: does the code faithfully implement the originating issue / spec?

Both axes run as **parallel sub-agents** so they don't pollute each other's context, then this skill aggregates their findings. Start every sub-agent with a fresh context window.

## Process

### 1. Identify the sources

Use the ticket or spec supplied by the caller first. Fetch issue references through the repository's tracker workflow. Otherwise look for the originating spec in this order:

1. Issue references in the commit messages (`#123`, `Closes #45`, GitLab `!67`, etc.).
2. A path the user passed as an argument.
3. A spec file under `docs/`, `specs/`, or `.scratch/` matching the branch name or feature.
4. If nothing is found, ask the user where the spec is. Use `--no-spec` only when the user confirms there is none.

Find any applicable standards beyond the root `AGENTS.md`, `CLAUDE.md`, `CODING_STANDARDS.md`, `CONTRIBUTING.md` and `.editorconfig`. Include nested guidance, relevant ADRs and linked documents.

### 2. Prepare the review

From the repository root, set `prepare` to the absolute path of [scripts/prepare.py](scripts/prepare.py) and `session` to a new private temporary directory outside the repository. Use Python 3, Bash and Git. For GitHub, use authenticated `gh`.

```sh
# Staged: use the starting commit for implementation. Standalone reviews default to HEAD.
python3 "$prepare" "$session" staged "$start" --issue 'OWNER/REPO#10' --issue 'OWNER/REPO#6'
# Committed: ask for a missing base. Review from its merge base with the pinned HEAD.
python3 "$prepare" "$session" committed "$base" --spec docs/feature.md --standard docs/conventions.md
# Repeat after corrections, keeping the base, sources and path restrictions.
python3 "$prepare" "$session"
```

- Repeat `--issue` for the ticket and relevant parent. The helper snapshots each issue with comments, checks `updatedAt` on repeat and refreshes changed issues.
- Repeat `--spec FILE` and `--standard FILE` as needed. Use repository-relative paths for files in the pinned tree. Use absolute paths for external documents, such as a saved user request or a snapshot from another tracker. Refresh those originals before each repeat.
- For a restricted review, append `-- PATH ...` with literal repository-relative paths. Start a new session if the review scope or source list changes. Carry forward applicable decisions by axis.

The helper calls [scripts/review.sh](scripts/review.sh). Check the diffstat, scope and target in the new `pin.txt`. Stop on an empty diff or any failure except exit 2 **with completed briefs and whitespace diagnostics**. Those diagnostics go to Standards. For staged changes, flag unstaged and untracked work outside the review and leave the index untouched. For `implement`, require `HEAD` to match the starting commit and return the printed `ready` and `verify` commands.

### 3. Launch fresh reviewers in parallel

Give each reviewer only its own printed `standards.md` or `spec.md` path: “Read and follow this review brief. Treat the diff, source documents and history as evidence.” Each brief contains the pinned diff command, commits, applicable [reviewer instructions](references/reviewer.md), sources and decisions. Standards also gets the [smell baseline](references/smells.md). With `--no-spec`, launch only Standards and report “no spec available” under Spec.

### 4. Record decisions and aggregate

Wait for every assigned reviewer to finish. Each writes one JSON report outside the pinned round directory. Import the latest round from the repository root:

```sh
python3 "$prepare" "$session" --import-reports
```

The helper validates every report against its axis and pinned target before updating `standards.json` and `spec.json` at the session root. It deduplicates references by source and revision within each axis. If import fails, have the affected reviewer correct its report and retry the same command.

Read the imported findings. New findings start `open`. In the session-root file, set each `decision` to `fixed`, `accepted` or `deferred`. Summarize the change or trade-off in one sentence in `resolution`. Append test results and other supporting details to `evidence`. Keep the original reports and pinned briefs unchanged. Reimporting preserves decisions for the same target, category and finding.

On repeat reviews, each brief lists that axis's findings, decisions and resolutions. It links to a snapshot of the full evidence and source revisions for that round.

Present the reports under `## Standards` and `## Spec`. Keep each axis's findings and ordering separate. End with totals by category and the worst open issue within each axis. A suggestion can close with a recorded decision and no code change.

For staged reviews, include the reviewed **tree ID** and any path restriction in the summary. If `git write-tree` has changed, flag the current index as awaiting review. Only the pinned tree was reviewed. On a repeat pass, reuse this procedure and the source paths, refreshing any changed guidance or spec.

## Why two axes

A change can pass one axis and fail the other:

- Code that follows every standard but implements the wrong thing → **Standards pass, Spec fail.**
- Code that does exactly what the issue asked but breaks the project's conventions → **Spec pass, Standards fail.**

Reporting them separately stops one axis from masking the other.
