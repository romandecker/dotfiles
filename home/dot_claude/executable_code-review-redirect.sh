#!/bin/sh
# UserPromptSubmit hook. When the prompt starts with /code-review, tell the
# model to also follow the code-review-linked wrapper skill. Costs no tokens
# on other prompts: it prints nothing unless the prompt matches.
prompt=$(jq -r '.prompt // empty' 2>/dev/null)
case "$prompt" in
  "/code-review" | "/code-review "*)
    msg="The user ran /code-review. Also load the code-review-linked skill with the Skill tool and follow it: it finds the PR target as the fixed point and links each file in the final report. Run the upstream code-review process as part of it."
    jq -n --arg msg "$msg" '{hookSpecificOutput: {hookEventName: "UserPromptSubmit", additionalContext: $msg}}'
    ;;
esac
