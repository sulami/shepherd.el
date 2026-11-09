This file has outstanding issues.

- opening a stored session replays its whole history through ACP; on a
  large session that is ~2s and 2000+ blocks. A cached render, or
  `session/load` into an existing buffer, would be faster.
- no syntax highlighting inside fenced code blocks: the spans are
  fontified by markdown-mode but the code inside them is not.
- inline images from tool output are not displayed.

Done, kept here because these were the original two:

- it's easy to close the buffer while the session persists, and then the
  buffer is gone — the buffer is now a view over session-owned blocks, so
  closing it loses nothing and reopening rebuilds it.
- we don't have session names, so sessions are impossible to find again —
  names resolve from a local rename (saved to `shepherd-names-file`), then
  omp's stored title, then the first prompt, and `M-x shepherd-switch`
  reaches live and stored sessions from one table.
