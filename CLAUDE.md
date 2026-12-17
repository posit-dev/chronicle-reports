@AGENTS.md

# Chronicle Reports — Context for Claude Code

The import above loads [AGENTS.md](AGENTS.md), the shared project context for AI assistants.
This file adds only what is specific to Claude Code and to developing the package.

## Claude Code-specific notes

Keep your working notes in the `.claude-notes` directory. Create (or use) a directory with
today's date and add files within it as needed (for example
`.claude-notes/2025-10-25/some-notes.md`). Refer to these notes when starting new tasks or
when you need context about the codebase.

## Development Workflow

Setup and running reports locally are covered in AGENTS.md under Common Tasks.

### Testing

The project uses testthat for unit tests:

```r
library(testthat)
test()
```

### Pre-commit Hooks

The project uses pre-commit hooks (`.pre-commit-config.yaml`) for code quality checks.
Make sure changes pass linting before committing.
