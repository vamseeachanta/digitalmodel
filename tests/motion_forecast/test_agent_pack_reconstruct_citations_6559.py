# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Agent-pack citations into ``reconstruct.py`` must land on the cited code.

Follow-up to #6559: its line remap shifted citations that were already off,
so several cited the wrong lines. Each claim below names the code text that
its cited range must contain; a later edit that moves the code fails here.
"""

import math
import re
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.motion_forecast.reconstruct import wavenumber

ROOT = Path(__file__).resolve().parents[2]
PACK = ROOT / "src/digitalmodel/motion_forecast/docs/agent-pack.md"
SOURCE = ROOT / "src/digitalmodel/motion_forecast/reconstruct.py"
CITE = re.compile(r"src/digitalmodel/motion_forecast/reconstruct\.py:L(\d+)-L(\d+)")

# (unique text of the pack line, one tuple of required code text per citation)
CLAIMS = [
    ("The core superposes phased incident-wave components",
     [("def reconstruct_motion(", "out[d] +=", "return MotionForecast(", '"n_components"')]),
    ("The package also computes point-of-interest vertical motion",
     [("def vertical_motion_at(", "heave - rx * pitch", "np.gradient(x, t)")]),
    ("| `WaveForecast` | Horizon and origin time",
     [("def wavenumber(", "water_depth must be > 0", "return k_deep")]),
    ("| `asset_location`, `dt`, `t_grid`, `dofs` |",
     [("origin_time must be finite", "dt must be finite", "t_grid must contain only finite",
       "exceeds predictable"),
      ("asset_location: Tuple", "dt: float = 0.2", "dofs: Sequence[str] = DOF_NAMES")]),
    ("Internal phase is `omega*t + phase + arg(H)`",
     [("wave_phase = comp.omega * t + comp.phase + spatial_phase", "spatial_phase = -k * proj",
       "np.angle(H)"),
      ("np.deg2rad(dof[\"pitch\"])", "heave - rx * pitch + ry * roll")]),
    ("| Linear dispersion, `wavenumber` and nested residual",
     [("def wavenumber(", "def f(k: float)", "did not converge")]),
    ("| Phased superposition, `reconstruct_motion`",
     [("for comp in forecast.components:", "k = wavenumber(", "proj = np.cos(brad)",
       "out[d] += comp.amplitude")]),
    ("| Point kinematics and numerical differentiation |",
     [("def vertical_motion_at(", "heave - rx * pitch", "def time_derivative(",
       "np.gradient(x, t)")]),
    ("its only `continue` skips an exactly zero transfer",
     [("if mag == 0.0:", "continue")]),
    ("| S13 |", [("water_depth must be > 0", "return k_deep")]),
    ("| S14 |", [("omega must be finite and >= 0", "if omega == 0:", "return 0.0")]),
    ("| S15 |", [("mag = abs(H)", "if mag == 0.0:", "continue")]),
    ("| S47 |",
     [("asset_location: Tuple[float, float] = (0.0, 0.0)", "dt: float = 0.2"),
      ("if t_grid is None:", "n = max(2, int(round(forecast.horizon / dt)) + 1)",
       "np.linspace(t0, t1, n)"),
      ("origin_time must be finite", "horizon must be finite and positive",
       "dt must be finite and positive")]),
    ("| S48 |", [("heave - rx * pitch + ry * roll", "_rz = offset")]),
    ("| #1358 | Historical shallow-water", [("def wavenumber(", "did not converge")]),
    ("| NumPy | Dispersion, interpolation",
     [("np.tanh(k * water_depth)",),
      ("phase = wave_phase + np.angle(H)", "np.cos(phase)", "np.sin(phase)", "np.deg2rad(dof", "np.gradient(x, t)")]),
]


def _pack_line(text):
    lines = [line for line in PACK.read_text(encoding="utf-8").splitlines() if text in line]
    assert len(lines) == 1, f"expected one pack line containing {text!r}, found {len(lines)}"
    return lines[0]


def _cited(first, last):
    lines = SOURCE.read_text(encoding="utf-8").splitlines()
    assert 1 <= first <= last <= len(lines), (first, last, len(lines))
    return "\n".join(lines[first - 1:last])


@pytest.mark.parametrize("claim,anchors", CLAIMS, ids=[c[0][:40] for c in CLAIMS])
def test_reconstruct_citation_lands_on_cited_code(claim, anchors):
    ranges = [(int(a), int(b)) for a, b in CITE.findall(_pack_line(claim))]
    assert len(ranges) == len(anchors), f"{claim!r}: citations {ranges}"
    for (first, last), needed in zip(ranges, anchors):
        text = _cited(first, last)
        missing = [n for n in needed if n not in text]
        assert not missing, f"{claim!r} cites L{first}-L{last}, which lacks {missing}"


def test_signal_audit_reconstruct_rows_bracket_their_matched_lines():
    """A signal-audit row's citation spans its first to last matched line.

    The matched-line lists are taken at the pack's code pin (section 9), as
    are the rows for every other file; #6559 shifted only the brackets.
    """
    rows = [line for line in PACK.read_text(encoding="utf-8").splitlines()
            if line.startswith("| `reconstruct.py` / ")]
    assert len(rows) == 6
    for row in rows:
        numbers, first, last = re.search(
            r"\| ([\d,]+); \[src/digitalmodel/motion_forecast/reconstruct\.py:L(\d+)-L(\d+)\]",
            row).groups()
        matched = [int(n) for n in numbers.split(",")]
        assert (min(matched), max(matched)) == (int(first), int(last)), row


def test_s14_matches_frequency_behaviour():
    """S14 must say what wavenumber does: zero gives zero, negative raises."""
    row = _pack_line("| S14 |")
    assert "Nonpositive" not in row and "no detection check exists" not in row
    assert "ValueError" in row and "test_input_sweep_5364.py" in row
    assert wavenumber(0.0) == 0.0
    assert wavenumber(-0.0, 10.0) == 0.0
    assert wavenumber(np.int64(0), np.int32(10)) == 0.0
    for omega in (-1.0, -1e-300, np.float32(-0.5), np.int64(-1), -math.inf, math.inf, math.nan, np.nan):
        with pytest.raises(ValueError, match="omega must be finite and >= 0"):
            wavenumber(omega, 10.0)
