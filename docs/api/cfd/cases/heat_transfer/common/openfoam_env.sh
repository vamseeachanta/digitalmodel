# Source me. Resolves the newest installed OpenCFD OpenFOAM release at run time
# (policy: newest opencfd release, resolved at run time, recorded per run).
# Override with DM_OPENFOAM_DIR=/path/to/openfoamXXXX if a run must be pinned.
_of_root="${DM_OPENFOAM_ROOT:-/usr/lib/openfoam}"
if [ -z "${DM_OPENFOAM_DIR:-}" ]; then
    DM_OPENFOAM_DIR="$(ls -d "$_of_root"/openfoam[0-9]* 2>/dev/null | sort -V | tail -1)"
fi
if [ -z "$DM_OPENFOAM_DIR" ] || [ ! -f "$DM_OPENFOAM_DIR/etc/bashrc" ]; then
    echo "openfoam_env: no OpenCFD OpenFOAM found under $_of_root" >&2
    return 1 2>/dev/null || exit 1
fi
# shellcheck disable=SC1091
case $- in *u*) _of_nounset=1; set +u;; *) _of_nounset=0;; esac
. "$DM_OPENFOAM_DIR/etc/bashrc"
[ "$_of_nounset" = 1 ] && set -u
export DM_OPENFOAM_DIR
echo "openfoam_env: using $DM_OPENFOAM_DIR (OpenFOAM $WM_PROJECT_VERSION)" >&2
