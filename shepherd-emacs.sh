#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
set -eu
if [ "$#" -ne 1 ]; then
    echo 'Expected one Emacs Lisp form' >&2
    exit 2
fi
case ${SHEPHERD_EMACS_PID:?} in *[!0-9]*) exit 2 ;; esac
# Keep the form opaque until the receiving editor checks its identity. A
# different Emacs can acquire the same socket while a chat is still running.
form=$(printf '%s' "$1" | base64)
unset ALTERNATE_EDITOR
exec "$SHEPHERD_EMACSCLIENT" --socket-name "${SHEPHERD_EMACS_SOCKET:?}" --eval "
(if (= (emacs-pid) $SHEPHERD_EMACS_PID)
    (eval (read (decode-coding-string (base64-decode-string \"$form\") 'utf-8)) t)
  (error \"This socket now belongs to a different Emacs\"))"
