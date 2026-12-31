"""fatpack 1.x watch-list pilot (scripts/oss_pilots/fatpack_v1_half_residue.py).

Skips when fatpack is absent or older than 1.0 (no ``residue`` argument);
fatpack is an optional cross-check, never a dependency. Hand values:

* ASTM E1049 Fig. 6 history: ranges 3, 4, 6, 8, 9 with counts 0.5, 1.5, 0.5,
  1.0, 0.5 (``fatpack_matched_cases.ASTM_FIG6_TABLE``).
* Two points (0, 10): one half cycle of range 10 and mean 5.
"""

from __future__ import annotations

import importlib.util
import sys
from pathlib import Path

import numpy as np
import pytest

fatpack = pytest.importorskip("fatpack")

_PATH = Path(__file__).resolve().parents[2] / "scripts" / "oss_pilots" / "fatpack_v1_half_residue.py"
_spec = importlib.util.spec_from_file_location("fatpack_v1_half_residue", _PATH)
pilot = importlib.util.module_from_spec(_spec)
sys.modules.setdefault("fatpack_v1_half_residue", pilot)
_spec.loader.exec_module(pilot)

if not pilot.has_half_residue(fatpack):
    pytest.skip("fatpack < 1.0 has no residue argument", allow_module_level=True)


def test_default_k_half_residue_reproduces_astm_fig6():
    got, hand = pilot.astm_fig6_default()
    assert got == hand


def test_two_points_give_one_half_cycle():
    rows = pilot.fatpack_half([0.0, 10.0], k=5000)
    assert len(rows) == 1
    r, m, n = rows[0]
    assert (r, m, n) == pytest.approx((10.0, 5.0, 0.5))


@pytest.mark.parametrize("name", ["gaussian 1e4, seed 2", "random walk 1e4, seed 5"])
def test_binned_count_loses_cycles_but_not_damage(name):
    """k = 5000 merges reversals inside one class: fewer cycles, same damage to 1e-4."""
    c = pilot.compare(pilot.mc.random_histories()[name], 5000)
    assert c["cycles_fatpack"] <= c["cycles_ours"]
    assert c["max_range_fatpack"] == pytest.approx(c["max_range_ours"], abs=c["class_width"])
    assert c["damage_ratio"] == pytest.approx(1.0, rel=1e-4)


def test_default_k_is_5000():
    """The 0.8.x default of 64 load classes changed in 1.x; callers relying on it shift."""
    import inspect

    assert inspect.signature(fatpack.find_rainflow_ranges).parameters["k"].default == 5000
    y = np.asarray(pilot.mc.ASTM_FIG6)
    full = np.sort(fatpack.find_rainflow_ranges(y))
    np.testing.assert_allclose(full, [3.0, 4.0, 7.0, 9.0], atol=(y.max() - y.min()) / 5000)
