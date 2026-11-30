---
name: code-review-linked
description: Review the current branch against its real target and link every file to the pull request (Bitbucket Server, GitHub, GitLab, or any other host). Wraps the upstream code-review skill. Use when the user asks to review a branch, a PR, or "review my changes".
---

# Code Review, Linked

This skill wraps the upstream `code-review` skill (from mattpocock/skills). It adds two things:

1. It finds what the branch is reviewed against.
2. It links every file in the report to the pull request.

Do not copy the upstream rules here. Load the upstream skill and follow it. This keeps it easy to update upstream.

## Process

### 1. Find the review target

Run `pr-context`. Read `kind`, `project`, `repo`, and `branch`.

If the user gave a fixed point (commit, branch, tag, PR), use it. Skip the PR lookup, except for linking in step 3.

Otherwise find the PR of the current branch. Use the first tool that works for `kind`:

- **bitbucket-server:** the `bitbucket-server` MCP. `list_pull_requests` with the branch as source.
- **github:** `gh pr view --json number,url,baseRefName`.
- **gitlab:** `glab mr view`.
- **other:** ask the user for the PR link, or continue without one.

If a PR exists, take its target branch as the fixed point. Use `origin/<target>`. Run `git fetch origin <target>` first. Keep the PR URL for step 3.

If no PR exists, use the default branch of `origin`. Tell the user which fixed point you picked and why.

### 2. Run the upstream review

Invoke the `code-review` skill with the Skill tool. Give it the fixed point from step 1. Follow its process to the end.

### 3. Link the files

Only do this when you have a PR URL. Otherwise print the report as is.

Build one URL per file:

- **Bitbucket Server:** `<pr-url>/diff#<repo-relative path>`.
- **GitHub:** `<pr-url>/files#diff-<sha256 hex of the path>`.
- **GitLab:** `<pr-url>/diffs#<sha1 hex of the path>`.
- **Any other host:** the PR URL itself. Do not guess an anchor format.

Compute the hashes with `printf %s '<path>' | shasum -a 256` (or `-a 1`). URL-encode spaces and special characters in Bitbucket paths.

Put the PR URL on its own line at the top of the report. For every file path in the Standards and Spec sections, add its link.

Rules:

- Do not change the findings. Do not merge or rerank them. Only add links.
- Keep line numbers in the path text, for example `src/foo/bar.ts:42`. The link points to the file only.

### 4. Pick the link format

Check the terminal once. Run:

    [ -n "$ITERM_PROFILE" ] || [ "$LC_TERMINAL" = iTerm2 ] || [ "$__CFBundleIdentifier" = com.googlecode.iterm2 ]

This also works inside herdr, because herdr runs inside iTerm2 and keeps these variables.

- **iTerm2 (exit code 0):** print each file as an OSC 8 hyperlink. The visible text is the path. Write the escape bytes `ESC ] 8 ; ; URL ESC \ text ESC ] 8 ; ; ESC \`. Use the real ESC character (0x1b), not the text `\e`.
- **Otherwise:** print the path followed by the full URL in parentheses, as plain text:

      src/foo/bar.ts (https://host/.../diff#src/foo/bar.ts)

If the escape bytes show up as garbage in the output, switch to the plain format for the rest of the session and tell the user.
