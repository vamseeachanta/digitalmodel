#!/usr/bin/env bash
# Print the environment of an OpenFOAM install, NUL separated. usage: foam_env.sh <install dir>
dir="$1"
set --
# shellcheck disable=SC1091
. "$dir/etc/bashrc" >/dev/null 2>&1
env -0
