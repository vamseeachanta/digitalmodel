# shellcheck shell=bash
# Shared contract for the OpenFOAM ship-resistance solve chain (#1173, #2023).
#
# WHY THIS EXISTS. The chain that produced the #1173 KCS results ran entirely
# from untracked scripts on one solve host. Exactly one of the twelve
# (yplus_after.sh) was ever committed, and it referenced eleven absent
# siblings -- so the capability could not be reproduced from a clean checkout,
# and the host's copy had already drifted from the repo's.
#
# Every function here exists because the host-side originals got it wrong at
# least once. Read the comments before "simplifying" any of them.

# ---------------------------------------------------------------------------
# Fatal exit. Always to stderr, always non-zero: a chain step that fails must
# never be mistaken for one that had nothing to do.
cfd_die() { echo "FATAL: $*" >&2; exit 1; }

# Resolve the deployment campaign. An explicit campaign remains authoritative;
# otherwise a shell launched anywhere below $HOME/cfd/<campaign> carries enough
# location information to recover it. The final literal keeps old deployments
# working when neither configuration nor location supplies an answer.
cfd_campaign() {
  local campaign reason here prefix
  if [ -n "${DM_CFD_CAMPAIGN:-}" ]; then
    printf '%s' "$DM_CFD_CAMPAIGN"
    return
  fi
  here="$(pwd -P)"
  prefix="${HOME:?HOME unset}/cfd/"
  case "$here/" in
    "$prefix"*/*)
      campaign="${here#"$prefix"}"; campaign="${campaign%%/*}"
      reason="working directory $here"
      ;;
    *)
      if [ -n "${DM_CFD_ROOT:-}" ]; then
        campaign="$(basename "${DM_CFD_ROOT%/}")"
        reason="DM_CFD_ROOT $DM_CFD_ROOT"
      else
        campaign=campaign
        reason="literal fallback (working directory is outside $HOME/cfd)"
      fi
      ;;
  esac
  echo "cfd_chain: resolved campaign $campaign from $reason" >&2
  printf '%s' "$campaign"
}

cfd_campaign_root() {
  local campaign
  campaign="$(cfd_campaign)"
  if [ -n "${DM_CFD_ROOT:-}" ]; then
    printf '%s' "$DM_CFD_ROOT"
  else
    printf '%s/cfd/%s' "${HOME:?HOME unset}" "$campaign"
  fi
}

# ---------------------------------------------------------------------------
# Resolve the case root. NO DEFAULT ABSOLUTE PATH ON PURPOSE:
#   - the originals hard-coded ROOT="$HOME/cfd/dm1173", which is why they only
#     ran on one host and one account;
#   - the repo forbids hard-coded absolute paths
#     (scripts/enforcement/check-no-abs-paths.sh).
# Fail closed when unset: solving into an unintended directory is worse than
# not solving.
cfd_root() {
  [ -n "${DM_CFD_ROOT:-}" ] || cfd_die "DM_CFD_ROOT is unset (export it to the case root)"
  [ -d "$DM_CFD_ROOT" ] || cfd_die "DM_CFD_ROOT does not exist: $DM_CFD_ROOT"
  printf '%s' "$DM_CFD_ROOT"
}

# The case subdirectory is a PARAMETER, not a literal. It defaulted to
# `kcs_cases`, which silently made the chain KCS-shaped: a client hull had to
# be filed under a benchmark's name to run at all. Default preserved so
# existing roots keep working.
cfd_case_dir() {
  [ -n "${1:-}" ] || cfd_die "cfd_case_dir: no case name"
  printf '%s/%s/%s' "$(cfd_root)" "${DM_CFD_CASES_DIR:-kcs_cases}" "$1"
}

# ---------------------------------------------------------------------------
# Timestamped append-only log. UTC because the fleet spans hosts and a local
# timestamp cannot be correlated across them.
cfd_say() { echo "$(date -u +%Y-%m-%dT%H:%M:%SZ) $*" >> "${CFD_LOG:?CFD_LOG unset}"; }

# ---------------------------------------------------------------------------
# Terminal markers, written on success AND failure.
#
# WHY BOTH: a lane that writes a marker only on success makes silence
# ambiguous -- it reads as "still running" and as "died" simultaneously, and
# in practice it reads as success. A 13.5 h zombie poller on this fleet was
# invisible for exactly this reason.
cfd_marker_ok()   { echo "OK $(date -u +%Y-%m-%dT%H:%M:%SZ) $*"     > "${CFD_MARKER:?CFD_MARKER unset}"; }
cfd_marker_fail() { echo "FAILED $(date -u +%Y-%m-%dT%H:%M:%SZ) $*" > "${CFD_MARKER:?CFD_MARKER unset}"; }

# ---------------------------------------------------------------------------
# Load the OpenFOAM environment.
#
# DELIBERATELY tolerant of `set -e` / `set -u`: OpenFOAM etc/bashrc
# dereferences unset variables (WM_PROJECT_DIR) and calls pop_var_context,
# which aborts the shell under either flag. Both have bitten this chain --
# `set -u` first, then `set -e` separately. The flags are saved and restored
# so callers keep their own strictness.
cfd_load_openfoam() {
  # In a checkout the package is in src/. deploy_lane.sh ships it in dm_src/.
  local base="$CFD_LIB/../../.." resolver root saved="$-" rc=0
  resolver="$base/src/digitalmodel/solvers/openfoam_runtime.py"
  if [[ ! -f "$resolver" ]]; then
    resolver="$base/dm_src/digitalmodel/solvers/openfoam_runtime.py"
  fi
  root=$(python3 "$resolver") || cfd_die "cannot resolve OpenFOAM"
  export CFD_OPENFOAM_RUNTIME="$resolver"
  set +eu
  # shellcheck disable=SC1091
  source "$root/etc/bashrc" >/dev/null || rc=$?
  case "$saved" in *e*) set -e ;; esac
  case "$saved" in *u*) set -u ;; esac
  local version="${WM_PROJECT_VERSION:-}"
  [[ $rc == 0 && ${WM_PROJECT_DIR:-} == "$root" && ${version#v} == "${root##*openfoam}" ]] \
    || cfd_die "OpenFOAM environment mismatch loading $root/etc/bashrc"
}

# ---------------------------------------------------------------------------
# Is a solver running?
#
# `pgrep -x` matches the EXECUTABLE NAME. NEVER use `pgrep -f` here: the
# pattern then matches the ssh command line that carries it, so a supervisor
# sees itself and waits forever. That produced a 13.5 h zombie on this fleet,
# and `pkill -f` with the same pattern killed the operator's own session.
cfd_solver_running() { pgrep -x "${1:-interFoam}" >/dev/null 2>&1; }
# `pgrep -xc` prints "0" AND exits 1 when nothing matches, so the obvious
# `pgrep -xc ... || echo 0` appends a SECOND line and the function returns
# "0\n0". `[ "$n" -lt 1 ]` then dies with "integer expression expected", and
# inside an `if` that error reads as FALSE -- i.e. a launcher reports "solver
# running" over a dead solve. Exactly the class of defect this port exists to
# remove, caught in this library by the supervision lane.
cfd_solver_ranks() {
  local n
  n="$(pgrep -xc "${1:-interFoam}" 2>/dev/null)" || true
  printf '%s' "${n:-0}"
}

# ---------------------------------------------------------------------------
# Cell count from checkMesh output. Returns empty (not 0) when unknown, so a
# caller cannot mistake "could not read" for "an empty mesh".
cfd_mesh_cells() {
  local log="$1/log.checkMesh"
  [ -f "$log" ] || return 1
  awk '/^ *cells:/ {print $2; exit}' "$log"
}

# ---------------------------------------------------------------------------
# One mesh verdict for the DTC baseline (stage1_dtchull.sh) and every #1173
# chain case (run_chain.sh). Usage: cfd_mesh_verdict CHECKMESH_LOG [SNAPPY_LOG]
# Prints PASS, WAIVED or FAIL with the reason; returns 1 only for FAIL.
#
# checkMesh judges skewness by its fixed limit of 4 for every face, and it can
# return zero with a failed check, so read the text. The tutorial meshes to its
# own meshQualityDict, which allows boundary skewness up to 20. The unchanged
# v2606 DTC mesh has one hull face at 5.23784 and "Failed 1 mesh checks"
# (docs/domains/cfd/benchmarks/dtchull/mesh-check.txt). WAIVED covers exactly
# that state: the skewness check is the only failure, snappyHexMesh's final
# quality check reports zero faces beyond its internal and boundary limits,
# and the maximum is within the boundary limit that line names. Without a
# snappy log (fitted cases) no waiver applies.
cfd_mesh_verdict() {
  local log="$1" snappy="${2:-}" failed stars max limits
  [ -f "$log" ] || { echo "FAIL no checkMesh log $log"; return 1; }
  failed=$(sed -n 's/^Failed \([0-9]*\) mesh checks.*/\1/p' "$log" | tail -1)
  if grep -q '^Mesh OK' "$log" && [ -z "$failed" ]; then
    echo "PASS Mesh OK, zero failed checks"; return 0
  fi
  stars=$(grep -c '\*\*\*' "$log" || true)
  max=$(sed -n 's/^ *\*\*\*Max skewness = \([0-9.eE+-]*\),.*/\1/p' "$log")
  limits=""
  if [ -n "$snappy" ] && [ -f "$snappy" ]; then
    limits=$(sed -n 's/^ *faces with skewness > \([0-9.]*\) *(internal) or \([0-9.]*\) *(boundary) *: *\([0-9]*\)$/\1 \2 \3/p' "$snappy" | tail -1)
  fi
  if [ "$failed" = 1 ] && [ "$stars" = 1 ] && [ -n "$max" ] && [ -n "$limits" ] \
     && awk -v m="$max" -v l="$limits" 'BEGIN { split(l, a, " "); exit !(a[3] == 0 && m + 0 <= a[2] + 0) }'; then
    echo "WAIVED max skewness $max within the snappy boundary limit ${limits#* }"; return 0
  fi
  echo "FAIL ${failed:-unknown} failed mesh check(s), see $log"; return 1
}

# ---------------------------------------------------------------------------
# Config accessors. Any non-zero exit from the reader is fatal: an unknown
# case must stop the chain, not silently fall through to a default.
cfd_config_path() { printf '%s' "${DM_CFD_CONFIG:?DM_CFD_CONFIG unset}"; }
cfd_cases()       { python3 "$CFD_LIB/cfd_config.py" "$(cfd_config_path)" cases || cfd_die "cannot read cases"; }
cfd_case_get()    { python3 "$CFD_LIB/cfd_config.py" "$(cfd_config_path)" get "$1" "$2" || cfd_die "cannot read $2 for $1"; }
cfd_decompose_n() { python3 "$CFD_LIB/cfd_config.py" "$(cfd_config_path)" decompose "$1" || cfd_die "no decomposition for $1 ranks"; }

# CFD_LIB is where this file lives, so callers need only source it by path.
CFD_LIB="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
export CFD_LIB
