"""Every module an atlas response function runs is declared or excused (#5452).

The atlas fingerprint hashes ``refresh.SOURCE_FILES``. A module the response
runs but that list omits can change atlas values while the atlas still reads
as current. This test runs each response function at sample grid points under
``sys.setprofile`` and fails on any repository module it calls that is neither
in ``SOURCE_FILES[basename]`` nor in ``refresh.EXCUSED_SOURCE_FILES``.

Function calls are traced; module-level constants read without a call are not.
Import-time execution is excluded by a warm-up call before tracing.
"""

from __future__ import annotations

import sys
from pathlib import Path

import pytest

from digitalmodel.parametric import generate, refresh
from digitalmodel.parametric.atlas import Axis

REPO_ROOT = Path(refresh.__file__).resolve().parents[3]
SRC = str(REPO_ROOT / "src" / "digitalmodel")


def _sample_points(block: dict) -> list[dict]:
    axes = [Axis.from_dict(a) for a in block["axes"]]
    points = list(generate._grid_points(axes))
    if len(points) <= 3:
        return points
    return [points[0], points[len(points) // 2], points[-1]]


def _modules_run(fn, points: list[dict], kwargs: dict) -> set[str]:
    for point in points[:1]:  # warm-up: lazy imports run here, untraced
        fn(point, **kwargs)
    seen: set[str] = set()

    def profile(frame, event, arg):
        if event == "call" and frame.f_code.co_name != "<module>":
            filename = frame.f_code.co_filename
            if filename.startswith(SRC):
                seen.add(filename)

    previous = sys.getprofile()
    sys.setprofile(profile)
    try:
        for point in points:
            fn(point, **kwargs)
    finally:
        sys.setprofile(previous)
    # The response can call the same solver thousands of times. Resolve each
    # source path once, after restoring the caller's profiling hook.
    return {Path(name).resolve().relative_to(REPO_ROOT).as_posix() for name in seen}


def _traced_ids() -> list[str]:
    ids = []
    for workflow_id in refresh.parametric_workflow_ids():
        if refresh._row(workflow_id)["basename"] in generate.RESPONSE_FUNCS:
            ids.append(workflow_id)
    return ids


def test_excused_modules_exist_and_carry_a_reason():
    for rel, reason in refresh.EXCUSED_SOURCE_FILES.items():
        assert (REPO_ROOT / rel).is_file(), rel
        assert reason.strip(), rel
        for basename, declared in refresh.SOURCE_FILES.items():
            assert rel not in declared, f"{rel} is both declared for {basename} and excused"


def test_declared_source_files_exist():
    for basename, declared in refresh.SOURCE_FILES.items():
        for rel in declared:
            assert (REPO_ROOT / rel).is_file(), f"{basename}: {rel}"


@pytest.mark.parametrize("workflow_id", _traced_ids())
def test_response_runs_only_declared_or_excused_modules(workflow_id, monkeypatch):
    # Match CI so the mooring response validates the tracked citation even
    # when a locally configured wiki lacks the page.
    monkeypatch.setenv("LLM_WIKI_PATH", str(REPO_ROOT))
    row = refresh._row(workflow_id)
    block = row["parametric"]
    basename = row["basename"]
    fn = generate.RESPONSE_FUNCS[basename]
    run = _modules_run(fn, _sample_points(block), block.get("response_kwargs", {}))
    allowed = set(refresh.SOURCE_FILES.get(basename, [])) | set(refresh.EXCUSED_SOURCE_FILES)
    undeclared = sorted(run - allowed)
    assert not undeclared, (
        f"{basename} response runs modules missing from refresh.SOURCE_FILES "
        f"and not excused in refresh.EXCUSED_SOURCE_FILES: {undeclared}"
    )
