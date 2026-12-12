#!/usr/bin/env bash
# DEPS=doom takes the dependencies from Doom's build, DEPS=elpa installs them into .elpa/.
# azdo-core comes from AZDO_CORE_DIR, by default a checkout next to this one.
# Usage: [DEPS=doom|elpa] test/run.sh [test|integration|compile|checkdoc] [buttercup args...]
# integration also loads code-review from CODE_REVIEW_DIR, by default a checkout
# next to this one, on a branch with its Azure DevOps backend; it needs DEPS=doom.
set -euo pipefail

HERE="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." &>/dev/null && pwd)"
EMACS="${EMACS:-emacs}"
DEPS="${DEPS:-doom}"
version="$("$EMACS" --batch -Q --eval '(princ emacs-version)' | cut -d. -f1,2)"

AZDO_CORE_DIR="${AZDO_CORE_DIR:-$HERE/../azdo-core}"
[[ -f "$AZDO_CORE_DIR/azdo-core.el" ]] || {
    echo "run.sh: no azdo-core.el in $AZDO_CORE_DIR" >&2
    echo "  clone azdo-core next to azdo, or set AZDO_CORE_DIR" >&2
    exit 1
}
AZDO_CORE_DIR="$(cd -- "$AZDO_CORE_DIR" && pwd)"

case "$DEPS" in
doom)
    EMACSDIR="${EMACSDIR:-$HOME/.config/emacs}"
    BUILD="${EMACSDIR}/.local/straight/build-${version}"
    [[ -d "$BUILD" ]] || {
        echo "run.sh: no Doom package build dir at $BUILD (try DEPS=elpa)" >&2
        exit 1
    }
    deps=()
    for dir in "$BUILD"/*/; do
        # the copies Doom built must not shadow these checkouts
        case "$(basename "$dir")" in azdo | azdo-core | code-review) continue ;; esac
        deps+=(-L "${dir%/}")
    done
    ;;
elpa)
    ELPA_DIR="${ELPA_DIR:-$HERE/.elpa/$version}"
    "$EMACS" --batch -Q --eval "(progn
      (setq package-user-dir \"$ELPA_DIR\")
      (package-initialize)
      (dolist (pkg '(plz buttercup))
        (unless (package-installed-p pkg)
          (unless package-archive-contents (package-refresh-contents))
          (package-install pkg))))"
    deps=(--eval "(setq package-user-dir \"$ELPA_DIR\")" -f package-initialize)
    ;;
*)
    echo "run.sh: DEPS must be doom or elpa, not $DEPS" >&2
    exit 2
    ;;
esac

sandbox="$(mktemp -d)"
trap 'rm -rf "$sandbox"' EXIT

cmd="${1:-test}"
shift || true

files=("$HERE"/azdo*.el)
common=(--batch -Q "${deps[@]}" -L "$AZDO_CORE_DIR" -L "$HERE"
    --eval "(setq user-emacs-directory \"${sandbox}/\" azdo-core-az-program \"azdo-tests-must-not-run-az\")")

case "$cmd" in
test)
    AZURE_CONFIG_DIR="$sandbox/azure" "$EMACS" "${common[@]}" -L "$HERE/test" -l buttercup -f buttercup-run-discover "$HERE/test" "$@"
    ;;
integration)
    CODE_REVIEW_DIR="${CODE_REVIEW_DIR:-$HERE/../code-review}"
    [[ -f "$CODE_REVIEW_DIR/code-review-azdo.el" ]] || {
        echo "run.sh: no code-review-azdo.el in $CODE_REVIEW_DIR" >&2
        echo "  check out code-review's feat/azure-devops there, or set CODE_REVIEW_DIR" >&2
        exit 1
    }
    [[ "$DEPS" == doom ]] || {
        echo "run.sh: integration needs code-review's dependencies, so DEPS=doom" >&2
        exit 1
    }
    CODE_REVIEW_DIR="$(cd -- "$CODE_REVIEW_DIR" && pwd)"
    export CODE_REVIEW_DIR
    AZURE_CONFIG_DIR="$sandbox/azure" "$EMACS" "${common[@]}" -L "$CODE_REVIEW_DIR" -L "$HERE/test" \
        --eval "(setq code-review-db-database-file \"${sandbox}/code-review.sqlite\" code-review-log-file \"${sandbox}/code-review.log\")" \
        -l buttercup -f buttercup-run-discover "$HERE/integration" "$@"
    ;;
compile)
    "$EMACS" "${common[@]}" \
        --eval '(setq byte-compile-error-on-warn t byte-compile-dest-file-function (lambda (f) (concat (file-name-sans-extension f) ".elc-sandbox")))' \
        -f batch-byte-compile "${files[@]}"
    rm -f "$HERE"/*.elc-sandbox
    ;;
checkdoc)
    status=0
    for f in "${files[@]}"; do
        "$EMACS" "${common[@]}" --eval "(require 'checkdoc)" --eval "
          (with-current-buffer (find-file-noselect \"$f\")
            (let ((checkdoc-diagnostic-buffer \"*cd*\"))
              (checkdoc-current-buffer t))
            (with-current-buffer (get-buffer-create \"*cd*\")
              (princ (buffer-string))
              (terpri)
              (goto-char (point-min))
              (when (re-search-forward \"^[^ \\n]+:[0-9]+: \" nil t)
                (kill-emacs 1))))" || status=1
    done
    exit $status
    ;;
*)
    echo "usage: $0 [test|integration|compile|checkdoc]" >&2
    exit 2
    ;;
esac
