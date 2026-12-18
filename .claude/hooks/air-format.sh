#!/bin/sh
# Claude Code PostToolUse hook: format an R file with air after Claude edits it.
# Claude Code sends the tool call as JSON on stdin. The hook never fails the
# edit: if jq or air is missing, or the file is not R code, it does nothing.

command -v jq >/dev/null 2>&1 || exit 0
command -v air >/dev/null 2>&1 || exit 0

file=$(jq -r '.tool_input.file_path // empty')
case "$file" in
  *.R | *.r) [ -f "$file" ] && air format "$file" ;;
esac
exit 0
