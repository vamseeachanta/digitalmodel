#!/usr/bin/env bash
# The PR CI image: one squashfs file that a pull request job mounts instead of
# checking out 1.7 GB and unpacking a 725 MB uv cache.
#
# Layout of the image (paths inside the squashfs file):
#   dm-ci/bin       uv and uvx
#   dm-ci/python    the uv-managed CPython 3.12
#   dm-ci/venv      the PR test environment (--extra test, as the gate's first
#                   `uv run` builds it), bytecode compiled
#   dm-ci/cache     the uv cache: the test extra, the cached `--with assetutilities`
#                   environment, the Quality Gates tools and pyyaml. Groups with other
#                   extras (fowt, cfd) download those wheels, as without the image.
#                   Every byte here is downloaded by every job (about 100 MB/s).
#   dm-ci/parse-cache.json  generate_owners.py parse results by file content
#   repo            a blob-less depth-1 clone of the snapshot commit with the full
#                   tree written out and an index that matches it
#
# The environment is built at /opt/dm-ci and the repository at $GITHUB_WORKSPACE,
# the paths where `prepare` mounts them, so absolute paths in the venv stay valid.
#
#   ci_image.sh build IMAGE
#       Run from a checkout of the snapshot commit at $GITHUB_WORKSPACE.
#   ci_image.sh prepare IMAGE MERGE_SHA REF
#       Mount the image, fetch MERGE_SHA (depth 2, commits and trees only) into REF
#       and write out the files that differ from the snapshot after one batched
#       blob fetch. HEAD^1, HEAD and the working tree then equal what
#       `git fetch --depth=2 origin +MERGE_SHA:REF && git checkout REF` gives.
#       Exports the uv variables that point at the image to $GITHUB_ENV.
#
# tests/workflows/test_ci_image.py runs both commands against a local origin.
set -euo pipefail

ENV_DIR=${CI_IMAGE_ENV_DIR:-/opt/dm-ci}
MOUNT_DIR=${CI_IMAGE_MOUNT_DIR:-/mnt/dm-ci-image}
WORKSPACE=${CI_IMAGE_WORKSPACE:-${GITHUB_WORKSPACE:-$PWD}}
REPOSITORY_URL=${REPOSITORY_URL:-https://github.com/vamseeachanta/digitalmodel}
ASSETUTILITIES="assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1"
# Unpinned, as quality-gates.yml installs them.
QUALITY_TOOLS=(pytest pytest-cov ruff bandit pyyaml loguru click)
SUDO=${CI_IMAGE_SUDO-sudo}

log() { printf 'ci image: %s\n' "$*" >&2; }

uv_env() {
  export UV_PYTHON=3.12
  export UV_PYTHON_INSTALL_DIR="$ENV_DIR/python"
  export UV_CACHE_DIR="$ENV_DIR/cache"
  export UV_PROJECT_ENVIRONMENT="$ENV_DIR/venv"
  export UV_LINK_MODE=hardlink
}

snapshot_repo() {
  local target=$1 sha
  sha=$(git -C "$WORKSPACE" rev-parse HEAD)
  git init -q "$target"
  git -C "$target" remote add origin "$REPOSITORY_URL"
  git -C "$target" config remote.origin.promisor true
  git -C "$target" config remote.origin.partialclonefilter blob:none
  git -C "$target" config gc.auto 0
  git -C "$target" config maintenance.auto false
  # The mount gives every file a new inode, device and ctime; size, mode and
  # whole-second mtime survive, so the index below stays valid.
  git -C "$target" config core.checkStat minimal
  git -C "$target" config core.trustctime false
  git -C "$target" fetch -q --no-tags --depth=1 --filter=blob:none origin "+$sha:refs/remotes/origin/main"
  # The checked-out files with their mtimes: the editable install built from them
  # above stays current, so uv does not rebuild digitalmodel in every job.
  # A uv newer than the lock's writer may rewrite uv.lock; the snapshot keeps the commit's bytes.
  if [ -n "$(git -C "$WORKSPACE" status --porcelain --untracked-files=no)" ]; then
    log "restoring tracked files the build changed: $(git -C "$WORKSPACE" diff --name-only | tr '\n' ' ')"
    git -C "$WORKSPACE" checkout -q -- .
  fi
  git -C "$WORKSPACE" ls-files -z | tar -C "$WORKSPACE" --null -T - -cf - | tar -xf - -C "$target"
  git -C "$target" update-ref --no-deref HEAD "$sha"
  git -C "$target" read-tree "$sha"
  git -C "$target" update-index -q --really-refresh
  if [ -n "$(git -C "$target" status --porcelain --untracked-files=all)" ]; then
    log "the snapshot differs from $sha"
    git -C "$target" status --short | head -20 >&2
    return 1
  fi
}

build() {
  local image=$1 scratch
  scratch=$(mktemp -d)
  $SUDO mkdir -p "$ENV_DIR"
  $SUDO chown "$(id -u):$(id -g)" "$ENV_DIR"
  mkdir -p "$ENV_DIR/bin"
  cp "$(command -v uv)" "$ENV_DIR/bin/"
  if command -v uvx >/dev/null; then cp "$(command -v uvx)" "$ENV_DIR/bin/"; fi
  uv_env
  cd "$WORKSPACE"
  uv python install 3.12
  rm -rf "$scratch"
  # The environment exactly as the gate's first `uv run` leaves it.
  UV_COMPILE_BYTECODE=1 uv run -q --no-sources --extra test --with "$ASSETUTILITIES" \
    python -c "import digitalmodel, pytest; print('test environment ready')"
  uv run -q --no-project --with pyyaml==6.0.2 python -c "import yaml"
  # The Quality Gates environment's wheels (it resolves them again at run time).
  uv venv -q "$scratch-quality"
  VIRTUAL_ENV="$scratch-quality" UV_NO_SOURCES=true uv pip install -q -e .
  VIRTUAL_ENV="$scratch-quality" uv pip install -q "${QUALITY_TOOLS[@]}"
  rm -rf "$scratch-quality"
  # generate_owners.py parse results for every file of the snapshot.
  FAST_GATE_PARSE_CACHE="$ENV_DIR/parse-cache.json" FAST_GATE_PARSE_CACHE_WRITE=1 \
    uv run -q --no-project --with pyyaml==6.0.2 python scripts/ci/fast_gate.py select --pr \
    --base HEAD --head HEAD --out "$scratch-selection.json" >/dev/null
  rm -f "$scratch-selection.json"
  # No `uv cache prune`: it deletes the cached `--with assetutilities` environment, and
  # every gate group would then install 145 packages (13 s on the overlay).
  snapshot_repo "$scratch-repo"
  log "environment $(du -sh "$ENV_DIR" | cut -f1), repository $(du -sh "$scratch-repo" | cut -f1)"
  # Sources keep their basenames: dm-ci/ and repo/.
  mv "$scratch-repo" "$(dirname "$scratch")/repo"
  mksquashfs "$ENV_DIR" "$(dirname "$scratch")/repo" "$image" -noappend -no-progress -quiet \
    -comp zstd -Xcompression-level 15 -b 1M
  rm -rf "$(dirname "$scratch")/repo"
  log "image $(du -h "$image" | cut -f1)"
}

mount_image() {
  local image=$1 rw
  rw=${CI_IMAGE_RW_DIR:-${RUNNER_TEMP:?}/dm-ci-rw}
  mkdir -p "$rw/env" "$rw/env.work" "$rw/repo" "$rw/repo.work" "$WORKSPACE"
  $SUDO mkdir -p "$MOUNT_DIR" "$ENV_DIR"
  $SUDO mount -t squashfs -o loop,ro "$image" "$MOUNT_DIR"
  $SUDO mount -t overlay overlay \
    -o "lowerdir=$MOUNT_DIR/$(basename "$ENV_DIR"),upperdir=$rw/env,workdir=$rw/env.work" "$ENV_DIR"
  $SUDO mount -t overlay overlay \
    -o "lowerdir=$MOUNT_DIR/repo,upperdir=$rw/repo,workdir=$rw/repo.work" "$WORKSPACE"
}

unmount_image() {
  $SUDO umount "$WORKSPACE" 2>/dev/null || true
  $SUDO umount "$ENV_DIR" 2>/dev/null || true
  $SUDO umount "$MOUNT_DIR" 2>/dev/null || true
}

# Bring the snapshot to $merge with the files a normal checkout would write.
checkout_merge() {
  local merge=$1 ref=$2 snapshot oids changed deleted
  cd "$WORKSPACE"
  SECONDS=0
  snapshot=$(git rev-parse HEAD)
  # The snapshot's ref lets the server leave out every object the snapshot holds.
  git fetch -q --no-tags --prune --no-recurse-submodules --depth=2 --filter=blob:none origin "+$merge:$ref"
  oids=$(mktemp); changed=$(mktemp); deleted=$(mktemp)
  # New blobs for the working tree, and both sides of the change under test so
  # that diffs against HEAD^1 read local objects, as after a depth-2 checkout.
  {
    git diff --raw --no-renames --no-abbrev -z "$snapshot" "$merge"
    if git rev-parse -q --verify "$merge^1" >/dev/null; then
      git diff --raw --no-renames --no-abbrev -z "$merge^1" "$merge"
    fi
  } | tr '\0' '\n' | awk '/^:/ { if ($1 !~ /^:160000/) print $3; if ($2 != "160000") print $4 }' |
    grep -v '^0\{40\}$' | sort -u > "$oids"
  log "fetched the merge commit and trees in ${SECONDS} s"
  if [ -s "$oids" ]; then
    git -c fetch.negotiationAlgorithm=noop fetch -q origin --no-tags --no-write-fetch-head \
      --recurse-submodules=no --filter=blob:none --stdin < "$oids"
  fi
  log "fetched $(wc -l < "$oids") blobs by ${SECONDS} s"
  git diff --no-renames --name-only -z --diff-filter=D "$snapshot" "$merge" > "$deleted"
  git diff --no-renames --name-only -z --diff-filter=d "$snapshot" "$merge" > "$changed"
  if [ -s "$deleted" ]; then
    git --literal-pathspecs rm -q --cached --ignore-unmatch --pathspec-from-file="$deleted" --pathspec-file-nul
    # As git checkout does: remove the files, then any directory left empty.
    xargs -0 rm -f -- < "$deleted"
    xargs -0 -n1 dirname < "$deleted" | sort -ru | while IFS= read -r dir; do
      [ "$dir" = . ] || rmdir -p --ignore-fail-on-non-empty -- "$dir" 2>/dev/null || true
    done
  fi
  if [ -s "$changed" ]; then
    git --literal-pathspecs checkout -q "$merge" --pathspec-from-file="$changed" --pathspec-file-nul
  fi
  git update-ref --no-deref HEAD "$merge"
  log "wrote the changed files by ${SECONDS} s"
  rm -f "$oids" "$changed" "$deleted"
  test "$(git rev-parse HEAD)" = "$merge"
  test -z "$(git status --porcelain --untracked-files=no)"
  log "checked out $merge from snapshot $snapshot ($(git diff --name-only "$snapshot" "$merge" | wc -l) files differ) in ${SECONDS} s"
}

export_env() {
  local target=${GITHUB_ENV:-/dev/null} path_file=${GITHUB_PATH:-/dev/null}
  {
    echo "UV_PYTHON_INSTALL_DIR=$ENV_DIR/python"
    echo "UV_CACHE_DIR=$ENV_DIR/cache"
    echo "UV_PROJECT_ENVIRONMENT=$ENV_DIR/venv"
    echo "FAST_GATE_PARSE_CACHE=$ENV_DIR/parse-cache.json"
  } >> "$target"
  echo "$ENV_DIR/bin" >> "$path_file"
}

prepare() {
  local image=$1 merge=$2 ref=$3 started=$SECONDS
  if ! mount_image "$image"; then
    unmount_image
    return 1
  fi
  log "mounted in $((SECONDS - started)) s"
  if ! (checkout_merge "$merge" "$ref"); then
    log "the image checkout failed; unmounting"
    cd /
    unmount_image
    return 1
  fi
  export_env
}

case ${1:-} in
  build) build "$2" ;;
  prepare) prepare "$2" "$3" "$4" ;;
  # For tests (tests/workflows/test_ci_image.py): the repository half without mounts.
  snapshot) snapshot_repo "$2" ;;
  checkout) checkout_merge "$2" "$3" ;;
  *) echo "usage: $0 build IMAGE | prepare IMAGE MERGE_SHA REF" >&2; exit 2 ;;
esac
