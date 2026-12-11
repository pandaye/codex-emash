#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
args=()
if [[ -n ${EMASH_CORE_DIR:-} ]]; then args+=(-L "$EMASH_CORE_DIR"); fi

"${EMACS:-emacs}" -Q --batch \
  --eval "(progn (require 'package) (package-initialize) (require 'bytecomp) (setq load-prefer-newer t))" \
  "${args[@]}" -L . \
  --eval "(let ((byte-compile-error-on-warn t)
                (byte-compile-dest-file-function
                 (lambda (_) (make-temp-file \"codex-emash-\" nil \".elc\"))))
            (unless (and (byte-compile-file \"codex-emash-rpc.el\")
                         (byte-compile-file \"codex-emash.el\"))
              (kill-emacs 1)))" \
  -l codex-emash.el -l test/codex-emash-test.el -f ert-run-tests-batch-and-exit
