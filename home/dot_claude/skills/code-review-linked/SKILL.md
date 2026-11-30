---
name: code-review-linked
description: Review the current branch against its real target and link every file to the Bitbucket Server PR. Wraps the upstream code-review skill. Use when the user asks to review a branch, a PR, or "review my changes".
---

# Code Review, Linked

This skill wraps the upstream `code-review` skill (from mattpocock/skills). It adds two things:

1. It finds what the branch is reviewed against.
2. It links every file in the report to the Bitbucket Server PR.

Do not copy the upstream rules here. Load the upstream skill and follow it. This keeps it easy to update upstream.

## Process

### 1. Find the review target

Run `pr-context`. Read `kind`, `project`, `repo`, and `branch`.

If the user gave a fixed point (commit, branch, tag, PR), use it. Skip the PR lookup, except for linking in step 3.

Otherwise, if `kind` is `bitbucket-server`:

- Use the `bitbucket-server` MCP tools. Call `list_pull_requests` for the branch as source.
- If a PR exists, take its target branch as the fixed point. Use `origin/<target>`. Run `git fetch origin <target>` first.
- Keep the PR id and its `links.self[0].href`. Step 3 needs them.

If no PR exists, or `kind` is another host, use the default branch of `origin`. Tell the user which fixed point you picked and why.

### 2. Run the upstream review

Invoke the `code-review` skill with the Skill tool. Give it the fixed point from step 1. Follow its process to the end.

### 3. Link the files

Only do this when you have a Bitbucket Server PR. Otherwise print the report as is.

Build the link base from the PR `self` href: `<self-href>/diff`. A file link is `<self-href>/diff#<repo-relative path>`.

Rewrite the final report. For every file path in the Standards and Spec sections, print the path followed by its link on the same line:

    src/foo/bar.ts (https://bitbucket.example.com/projects/KEY/repos/repo/pull-requests/12/diff#src/foo/bar.ts)

Rules:

- Print the full URL as plain text. Do not use markdown link syntax. iTerm2 makes plain URLs clickable (Cmd+click), and a hidden link gives nothing if the terminal does not render it.
- Do not change the findings. Do not merge or rerank them. Only add links.
- Keep line numbers next to the path text, for example `src/foo/bar.ts:42`. The link points to the file only.
- URL-encode spaces and special characters in the path part.
- Add the PR link on its own line at the top of the report.
