---
name: rtk
description: Use `rtk` (Rust Token Killer) to compact verbose test, build, lint, and git outputs (`rtk go test`, `rtk cargo test`, `rtk pytest`, `rtk git diff`, `rtk git log`) when raw full logs are not required. Do NOT use `rtk` on commands that must emit structured JSON/YAML/TSV or exact raw output.
---

# rtk (Rust Token Killer)

`rtk` is installed on `PATH` to keep verbose developer-command output compact before it enters context.

## When to use `rtk`

Prefix verbose test, build, lint, or git inspection commands when you only need failures, summaries, or compact diffs:

- Tests: `rtk go test ./...`, `rtk cargo test`, `rtk pytest`, `rtk vitest`, `rtk jest`
- Builds / lints: `rtk cargo build`, `rtk cargo clippy`, `rtk tsc`, `rtk ruff check`, `rtk golangci-lint run`
- Git: `rtk git status`, `rtk git diff`, `rtk git log -n 20`
- Logs / search: `rtk err <cmd>`, `rtk test <cmd>`

If `rtk` elides output you later need, inspect it with `rtk recall` or re-run the underlying command directly.

## When NOT to use `rtk`

Run the raw command directly (do **not** prefix with `rtk`) whenever output is parsed or must be exact:

- Structured output (`--json`, `-o json`, `-o yaml`, `--porcelain`, `jq` pipelines, `gh api`, `kubectl get ... -o json`)
- Exact patches, diffs meant for `git apply`, checksums, or file contents
- Debugging subtle failures where full unfiltered stdout/stderr is required
