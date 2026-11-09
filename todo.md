This file has outstanding issues.

- opening a stored session replays its whole history through ACP; on a
  large session that is ~2s and 2000+ blocks. A cached render, or
  `session/load` into an existing buffer, would be faster.
- session names given here live in a hash table, so they are lost when
  Emacs exits. Writing them to a file would make them survive, unlike
  omp's own titles which most sessions do not have.
- no syntax highlighting inside fenced code blocks: the spans are
  fontified by markdown-mode but the code inside them is not.
- inline images from tool output are not displayed.
