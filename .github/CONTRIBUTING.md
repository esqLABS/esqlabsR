# Contributing to esqlabsR

This guide covers the setup that is specific to the esqlabsR repository. For
the general workflow (issues, branches, pull requests, code review), see the
[OSP collaboration guide](https://dev.open-systems-pharmacology.org/r-development-resources/collaboration_guide).
For coding conventions, see [`AGENTS.md`](https://github.com/esqLABS/esqlabsR/blob/main/AGENTS.md).

## Formatting R code with air

The repository formats R code with [air](https://posit-dev.github.io/air/).
The settings are in `air.toml` at the repository root.

### Installing air

Install the air command-line tool. See the
[air installation guide](https://posit-dev.github.io/air/cli.html) for the
command for your system. To check the installation, run:

```bash
air --version
```

To format files as you work, turn on format-on-save in your editor. air has
extensions for Positron, VS Code, and RStudio. See the
[air editor guide](https://posit-dev.github.io/air/editors.html).

### Enabling the pre-commit hook

The pre-commit hook in `.githooks/pre-commit` stops a commit when a staged
`.R` file is not formatted with air. Git does not run hooks from a repository
by default, so you enable the hook once for each clone:

```bash
git config core.hooksPath .githooks
```

To check the setting, run the following command. The output is `.githooks`.

```bash
git config --get core.hooksPath
```

A worktree can have its own `core.hooksPath` that overrides this setting.
Claude Code worktrees have one. If the check prints another path in a
worktree, run this command in that worktree:

```bash
git config --worktree core.hooksPath .githooks
```

When the hook stops a commit, it prints the files to format. Format them,
stage them again, and commit:

```bash
air format R/my-file.R
git add R/my-file.R
git commit
```

If air is not installed, the hook prints a warning and lets the commit through.

### Formatting in Claude Code

Claude Code has no format-on-save. The repository file `.claude/settings.json`
runs `.claude/hooks/air-format.sh` after each file edit, and the script formats
the edited `.R` file with air. You do not need to enable this hook: Claude Code
reads `.claude/settings.json` in every session in this repository. The script
needs `jq` and `air` on your `PATH`, and does nothing without them.
