# Degree planner working context

- Investigate and edit the active worktree, not a pinned build copy under `dist-newstyle/src`; their sources may differ.
- For Haskell language-server references, add `~/.ghcup/bin` to `PATH` before starting HLS. References cover loaded modules only: run `lsp diagnostics` over relevant source and test modules first.
- Preserve existing uncommitted work; inspect the current state before changing branches or applying upstream changes.
