# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Run RAFT on one rigid floating wind turbine and return a small summary.

RAFT (https://github.com/WISDEM/RAFT, Apache-2.0) is not a dependency of this package.
Install it in your own environment with ``pip install openraft==2.0.4``. The adapter
follows the source of that version. Its tests use a stand-in for RAFT, so run a known
design before you rely on it.

``Model.solveEigen`` adds the potential-flow added mass only if ``calcBEM`` has run, and
``analyzeUnloaded`` does not run it. The adapter therefore calls ``calcBEM`` first for a
design that uses potential flow. Without it the natural periods would be too short.
"""
from __future__ import annotations

from collections.abc import Mapping
from copy import deepcopy
from dataclasses import dataclass
from importlib.metadata import PackageNotFoundError, version
from tempfile import TemporaryDirectory
from typing import Any

import numpy as np

RAFT_REQUIREMENT = "openraft==2.0.4"
DOFS = ("surge", "sway", "heave", "roll", "pitch", "yaw")


@dataclass(frozen=True)
class RaftSummary:
    """RAFT results for one turbine.

    Attributes:
        raft_version: Installed version of ``openraft``, or ``unknown``.
        offset_unloaded: Platform position without wind, waves or current (m and rad).
        frequencies_hz: Natural frequencies in the order RAFT returned them.
        mode_shapes: One column for each frequency and one row for each motion in ``DOFS``.
        periods_s: Natural period for each motion, or None if the modes cannot be matched
            to the motions one to one. See ``_match_modes``.
        freq_rad: Frequencies of the load case results (rad/s), or None without cases.
        mean_offsets: Mean platform position for each case, or None without cases.
    """

    raft_version: str
    offset_unloaded: tuple[float, ...]
    frequencies_hz: tuple[float, ...]
    mode_shapes: np.ndarray
    periods_s: dict[str, float] | None
    freq_rad: np.ndarray | None = None
    mean_offsets: tuple[tuple[float, ...], ...] | None = None


def _match_modes(modes: np.ndarray) -> list[int] | None:
    """Return the mode of each motion in ``DOFS``, or None if the match is not clear.

    A mode shape mixes metres and radians. A pitch mode can hold more surge in metres
    than pitch in radians, so the largest entry of a mode does not name it. Each rotation
    therefore takes the mode in which that rotation is largest, and each translation then
    does the same among the modes that are left. No two motions may want the same mode.
    """
    size = np.abs(modes)
    rotations = [int(np.argmax(size[row])) for row in (3, 4, 5)]
    if len(set(rotations)) != 3:
        return None
    left = [mode for mode in range(6) if mode not in rotations]
    translations = [left[int(np.argmax(size[row, left]))] for row in (0, 1, 2)]
    if len(set(translations)) != 3:
        return None
    order = translations + rotations
    return order if all(size[row, mode] > 0 for row, mode in enumerate(order)) else None


def _real(values: Any, name: str, shape: tuple[int, ...]) -> np.ndarray:
    """Return finite real numbers of the expected shape."""
    array = np.asarray(values)
    if np.iscomplexobj(array) and np.any(array.imag != 0):
        raise ValueError(f"RAFT returned complex {name}")
    array = np.asarray(array.real, dtype=float)
    if array.shape != shape or not np.all(np.isfinite(array)):
        raise ValueError(f"RAFT {name} must be finite with shape {shape}")
    return array


def run_raft(design: Mapping[str, Any], *, cases: bool = False) -> RaftSummary:
    """Solve the unloaded position and natural periods, and the load cases if asked.

    Args:
        design: RAFT design mapping for one rigid turbine. It is not changed.
        cases: Also run the load cases of the design.

    Returns:
        The results listed in ``RaftSummary``.

    Raises:
        ImportError: RAFT is not installed.
        ValueError: The design is not one six-motion turbine, or a result is not usable.
    """
    if not isinstance(design, Mapping):
        raise ValueError("design must be a mapping")
    if cases:
        table = design.get("cases")
        if not isinstance(table, Mapping) or not table.get("data"):
            raise ValueError("RAFT requires nonempty load cases")
        count = len(table["data"])
    try:
        import raft
    except ImportError as exc:
        raise ImportError(f"RAFT is needed: pip install {RAFT_REQUIREMENT}") from exc
    try:
        installed = version("openraft")
    except PackageNotFoundError:
        installed = "unknown"

    model = raft.Model(deepcopy(dict(design)))
    if len(model.fowtList) != 1 or model.fowtList[0].nDOF != 6:
        raise ValueError("only one rigid turbine with six motions is supported")
    turbine = model.fowtList[0]
    freq_rad = mean_offsets = None
    with TemporaryDirectory() as folder:  # RAFT writes its panel mesh and results here
        model.analyzeUnloaded()
        offset = _real(model.results["properties"]["offset_unloaded"], "offset", (6,))
        if turbine.potMod or turbine.potModMaster in (2, 3):
            turbine.calcBEM(meshDir=folder)
        frequencies, modes = model.solveEigen()
        frequencies = _real(frequencies, "natural frequencies", (6,))
        modes = _real(modes, "mode shapes", (6, 6))
        if np.any(frequencies <= 0):
            raise ValueError("RAFT natural frequencies must be positive")
        if cases:
            model.analyzeCases(meshDir=folder)
            freq_rad = np.array(model.results["freq_rad"], dtype=float)
            # RAFT solves a case twice when it includes second-order mean wave forces.
            solved = model.results["mean_offsets"]
            if not len(solved) or len(solved) % count:
                raise ValueError("RAFT mean offsets do not match the load cases")
            each = len(solved) // count
            mean_offsets = tuple(
                tuple(_real(row, "mean offsets", (6,)).tolist())
                for row in solved[each - 1::each]
            )
    order = _match_modes(modes)
    return RaftSummary(
        raft_version=installed,
        offset_unloaded=tuple(offset.tolist()),
        frequencies_hz=tuple(frequencies.tolist()),
        mode_shapes=modes,
        periods_s=None if order is None else {
            name: float(1.0 / frequencies[mode]) for name, mode in zip(DOFS, order)},
        freq_rad=freq_rad,
        mean_offsets=mean_offsets,
    )
