#!/usr/bin/env bash
# Run locally the tests the pull request gate would run for this branch.
#
#   scripts/test_changed.sh            # the PR gate selection, over all cores
#   scripts/test_changed.sh --all      # every test, as the nightly run (slow)
#   FAST_BASE=<ref> scripts/test_changed.sh   # compare with another base
#   (shallow clone: git fetch --deepen=50 origin main first)
#
# The selection is scripts/ci/fast_gate.py select --pr against origin/main
# (the fork point), as in .github/workflows/pr-fast.yml. It covers committed
# changes only; commit first. Tests marked slow are left to the nightly run.
# pytest runs over all cores (xdist) with -p no:cacheprovider.
# If the selection fails, the changed test files and the smoke set run instead.
# Works on Linux, macOS and Git Bash on Windows; needs git and uv on PATH.
set -uo pipefail

cd "$(dirname "$0")/.." || exit 2
BASE="${FAST_BASE:-origin/main}"
AU="${FAST_GATE_AU:-assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1}"
REPORTS="reports/fast-gate"
export UV_PYTHON="${UV_PYTHON:-3.12}"
export PYTHONUTF8=1
# Install from uv.lock as committed: without this, uv run --no-sources rewrites
# uv.lock in the checkout, and a later `git commit -a` would carry it.
export UV_FROZEN=1

GATE=(uv run -q --no-project --with pyyaml==6.0.2 python scripts/ci/fast_gate.py)
TESTENV=(uv run -q --no-sources --extra test --with "$AU" python)

case "${1:-}" in
  --all)
    shift
    exec "${TESTENV[@]}" scripts/ci/full_suite.py run --all "$@" -- -p no:cacheprovider
    ;;
  -h|--help)
    sed -n '2,14p' "$0"
    exit 0
    ;;
  "") ;;
  *)
    echo "test_changed.sh: unknown argument '$1' (use --all or --help)" >&2
    exit 2
    ;;
esac

if ! git rev-parse --verify -q "$BASE^{commit}" >/dev/null; then
  git fetch -q origin main 2>/dev/null || true
fi
if [ -n "$(git status --porcelain --untracked-files=no 2>/dev/null)" ]; then
  echo "test_changed.sh: uncommitted changes are not in the selection; commit them first." >&2
fi

mkdir -p "$REPORTS"
start=$(date +%s)
if "${GATE[@]}" select --pr --base "$BASE" --head HEAD --out "$REPORTS/selection.json"; then
  "${GATE[@]}" run --enforce --workers logical --uv-with "$AU" \
    --selection "$REPORTS/selection.json" \
    --junit "$REPORTS/junit.xml" --out "$REPORTS/result.json"
  code=$?
else
  echo "test_changed.sh: selection failed; running the changed test files and the smoke set." >&2
  merge_base="$(git merge-base "$BASE" HEAD 2>/dev/null || echo HEAD)"
  files=()
  while IFS= read -r path; do
    path="${path%$'\r'}"
    case "$path" in
      tests/*/test_*.py|tests/test_*.py|tests/*_test.py) [ -f "$path" ] && files+=("$path") ;;
    esac
  done < <( { git diff --name-only "$merge_base" HEAD; git diff --name-only; } 2>/dev/null | sort -u)
  while IFS= read -r path; do
    path="${path%$'\r'}"
    case "$path" in ''|'#'*) continue ;; esac
    [ -f "$path" ] && files+=("$path")
  done < scripts/ci/smoke_tests.txt
  "${TESTENV[@]}" -m pytest -q -n auto -m "not slow" -p no:randomly -p no:cacheprovider --tb=short "${files[@]}"
  code=$?
fi
echo "test_changed.sh: exit $code after $(( $(date +%s) - start )) s"
exit "$code"
