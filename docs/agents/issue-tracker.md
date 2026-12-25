# Issue tracker: GitHub

Publish issues and specs to `janno-p/FSharp.Data.XRoad` with `gh`.
Before creating the first issue in a session, run `gh repo view --json nameWithOwner`.
If the target differs, confirm it with the user before posting.

## Issue operations

- Create: `gh issue create --title "..." --body-file -`. Use a heredoc for multiline text.
- Fetch a ticket: `gh issue view <n> --json number,title,body,labels,comments`.
- List: `gh issue list --state open --json number,title,body,labels,comments`.
  Adjust `--state`, `--label`, and `--limit` as needed.
- Comment: `gh issue comment <n> --body "..."`.
- Change labels: `gh issue edit <n> --remove-label "..." --add-label "..."`.
- Close: post the explanation as a separate comment, then run `gh issue close <n>`.
  GitHub CLI can drop a closing comment if the issue is already closed.

## Sub-issues and blockers

- Create a child with `gh issue create --parent <parent> ...` or link an existing
  child with `gh issue edit <parent> --add-sub-issue <child>`.
- Use `gh issue create --blocked-by <n>,<n> ...` or
  `gh issue edit <child> --add-blocked-by <blocker>`.
- Count open blockers with
  `gh api 'repos/{owner}/{repo}/issues/<n>' --jq .issue_dependencies_summary.blocked_by`.
  Work can start when every blocker is closed.
- If GitHub lacks these features, put `Part of #<parent>` and
  `Blocked by: #<n>, #<n>` at the top of the child body as applicable.
  Check each listed blocker's state.

**PRs as a request surface: no.**

## Wayfinding

- Use one `wayfinder:map` issue for Notes, Decisions-so-far, and Fog.
- Link each ticket as a child and label it `wayfinder:research`, `wayfinder:prototype`,
  `wayfinder:grilling`, or `wayfinder:task`. If sub-issues are unavailable,
  keep a task list on the map.
- In map order, pick the first open, unassigned child with no open blockers.
  Claim it with `gh issue edit <n> --add-assignee @me` as the first write.
- Comment with the answer, close the ticket, and add a summary and link to Decisions-so-far.
