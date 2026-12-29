Review only your assigned axis. Use the pinned Git objects for source context. Keep the repository, index, briefs and decisions read-only. Write only your assigned report file. Run no builds and delegate no work.

Review the entire pinned diff. When you find a defect, check related callers, input forms and failure paths in the same pass. Group cases with a common cause in one finding. Cite each affected location and a concrete example for each distinct failure.

Classify each finding once, by its strongest evidence:

- **Defect**: demonstrate incorrect behavior. Give the input, expected result, observed or traceable result and affected callers. Identify regressions and explain why any pre-existing behavior is in scope. A demonstrated failure takes precedence over a style label.
- **Violation**: cite the applicable written rule or requirement, its source and the contradicting hunk. Include omissions and scope changes with the evidence for the boundary.
- **Suggestion**: describe an optional improvement and its maintenance benefit. A naming preference or baseline smell alone is a suggestion. The implementer can record a decision without changing the tree.

Verify earlier fixes and report open issues. Reopen a resolved finding or accepted trade-off only with new evidence. Cite the changed code, missed requirement or counterexample that invalidates the earlier decision.

For external sources, cite the exact version and path. For GitHub source files, resolve the relevant revision to a full commit SHA and use `gh api --cache 1h -H 'Accept: application/vnd.github.raw+json' 'repos/OWNER/REPO/contents/PATH?ref=SHA'`. Cache only immutable references. Report the pinned paths and SHAs you used.

Write one UTF-8 JSON object at **Report path** below. Use the supplied template, keeping its axis and full target ID. Populate the arrays in review order. Keep empty arrays when there are no entries.

- `findings`: `{"category":"defect","finding":"path:line and failure","evidence":"input, expected and actual behavior"}`. Use `defect`, `violation` or `suggestion` and the evidence required above. The coordinator decides how to resolve each finding.
- `references`: `{"source":"repos/OWNER/REPO/contents/PATH","revision":"FULL_COMMIT_SHA"}` per GitHub file. For other sources use the HTTPS URL and exact revision.

In your reply, give the report path and totals by category. Summarize open findings in under 400 words, or say there are none.

## Standards

Read the listed repository guidance and the supplied smell baseline. Report violations by file and rule. For suggestions, name the smell and quote the hunk. Repository guidance overrides the baseline. Skip what existing tools enforce; include any supplied whitespace failures.

## Spec

Read the supplied ticket, parent spec and comments or local requirements. Quote the applicable requirement for each finding. Account for missing or partial requirements, scope creep and incorrect implementations. Respect the ticket's scope within the parent spec.
