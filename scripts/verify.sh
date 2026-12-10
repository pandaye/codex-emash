#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
args=()
if [[ -n ${EMASH_CORE_DIR:-} ]]; then args+=(-L "$EMASH_CORE_DIR"); fi
if [[ -n ${ACP_DIR:-} ]]; then args+=(-L "$ACP_DIR"); fi

"${EMACS:-emacs}" -Q --batch \
  --eval "(progn (require 'package) (package-initialize) (require 'bytecomp))" \
  "${args[@]}" -L . \
  --eval "(let ((byte-compile-error-on-warn t)
                (byte-compile-dest-file-function
                 (lambda (_) (make-temp-file \"codex-emash-\" nil \".elc\"))))
            (unless (byte-compile-file \"codex-emash.el\")
              (kill-emacs 1)))" \
  -l codex-emash.el -l test/codex-emash-test.el -f ert-run-tests-batch-and-exit
