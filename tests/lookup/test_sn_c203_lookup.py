"""DNV-RP-C203 S-N life lookup table (pilot P14, module 4) and its invariants on main.

A small grid of three classes runs in a few seconds. Every invariant break it
finds must be one of the two known causes described in
docs/lookup/sn_c203/README.md:

* the step at the knee: the module switches segment at the knee stress of the
  first segment, and the rounded second-segment intercept does not meet it
  exactly, so either life rises with stress across the knee or seawater with
  CP gives more life than air at the air knee;
* B1 and B2 below 1e5 cycles, where the single-slope free-corrosion curve
  gives more life than the m = 4 curves in air and with CP.

A break of any other kind fails. When the module is fixed these tests stay
green, because they only require that every break is explained.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.lookup import check
from digitalmodel.lookup import sn_c203 as sn

SMALL_STRESS = (5.011872, 20.0, 31.622777, 50.118723, 100.0, 200.0, 501.187234, 1000.0)
SMALL_T = (10.0, 25.0, 50.0, 200.0)
SMALL_SCF = (1.0, 2.0)
SMALL_CLASSES = ("B1", "F", "F1")


@pytest.fixture(scope="module")
def tables():
    return {c: sn.build_table(c, SMALL_STRESS, SMALL_T, SMALL_SCF, refine=False) for c in SMALL_CLASSES}


@pytest.fixture(scope="module")
def reports(tables):
    return {c: check(t, sn.sn_invariants()) for c, t in tables.items()}


def _row(table, cell):
    return table[table.index[table.key(cell)]]


def _explained(cls, table, v) -> bool:
    probes = sn.boundary_probes(cls)
    rows = [_row(table, c) for c in v.cells]
    if v.invariant.startswith("life non-increasing in stress range ("):
        key = "air" if v.invariant.endswith("(air)") else "cp"
        pair = {rows[0]["hot_spot_stress"], rows[1]["hot_spot_stress"]}
        return pair == {probes[f"knee_{key}"], probes[f"knee_{key}_below"]}
    if v.invariant == "seawater with CP not above air":
        return math.isclose(rows[0]["applied_stress"], probes["knee_air"], rel_tol=1e-12)
    if v.invariant in ("free corrosion not above seawater with CP", "free corrosion not above air"):
        return cls in ("B1", "B2") and rows[0]["N_fc"] < 1e5
    return False


def test_small_grid_shape(tables):
    for cls, t in tables.items():
        n_s = len(t.axes["stress_range"])
        assert n_s > len(SMALL_STRESS)  # boundary probes were added
        assert len(t) == n_s * len(SMALL_T) * len(SMALL_SCF)
        assert t.meta["weld_class"] == cls


def test_every_break_has_a_known_cause(tables, reports):
    unexplained = [
        (cls, v.invariant, v.cells, v.detail)
        for cls, rep in reports.items()
        for v in rep.violations
        if not _explained(cls, tables[cls], v)
    ]
    assert unexplained == []


def test_no_nan_scf_or_thickness_break(reports):
    for rep in reports.values():
        counts = rep.counts()
        assert counts["no NaN"] == 0
        for name, n in counts.items():
            if "in SCF" in name or "in thickness" in name:
                assert n == 0, name


# Hand calculations from the 2011 tabulated values (docs/lookup/sn_c203/README.md, Table 3).
HAND = [
    # class, env key, stress, t, scf, log10 N by hand
    ("F", "air", 100.0, 25.0, 1.0, 11.855 - 3 * 2.0),
    ("D", "cp", 39.810717, 50.0, 1.5, 15.606 - 5 * math.log10(39.810717 * 1.5 * 2 ** 0.20)),
    ("W3", "fc", 50.118723, 100.0, 1.0, 10.493 - 3 * math.log10(50.118723 * 4 ** 0.25)),
    ("C", "air", 19.952623, 10.0, 2.0, 16.320 - 5 * math.log10(19.952623 * 2.0)),
    ("F1", "air", 31.622777, 200.0, 1.0, 11.699 - 3 * math.log10(31.622777 * 8 ** 0.25)),
]


@pytest.mark.parametrize("cls,key,s,t,scf,log_n", HAND)
def test_hand_calculations(cls, key, s, t, scf, log_n):
    row = sn.sn_cell(s, t, scf, weld_class=cls)
    assert row[f"N_{key}"] == pytest.approx(10 ** log_n, rel=1e-12, abs=0)
    assert row[f"refused_{key}"] is False


def test_below_floor_takes_the_library_curve_and_is_flagged():
    row = sn.sn_cell(630.957344, 25.0, 1.0, weld_class="B1")
    assert row["refused_air"] is True
    assert row["pass_air"] is False
    # log10 N = 15.117 - 4 * log10(630.957344) = 3.917; the MCP tool gives 8260.3795
    assert row["N_air"] == pytest.approx(10 ** (15.117 - 4 * math.log10(630.957344)), rel=1e-12, abs=0)


def test_pass_flag_is_the_module_pass_at_n_design():
    for s in (20.0, 50.0, 100.0):
        row = sn.sn_cell(s, 25.0, 1.0, weld_class="F")
        for key in sn.ENV_KEYS.values():
            if not row[f"refused_{key}"]:
                assert row[f"pass_{key}"] == (row[f"N_{key}"] >= sn.N_DESIGN)


def test_knee_probe_is_on_the_first_segment():
    p = sn.boundary_probes("F")
    row = sn.sn_cell(p["knee_air"], 25.0, 1.0, weld_class="F")
    assert row["N_air"] == pytest.approx(1e7, rel=1e-12, abs=0)
    assert row["second_segment_air"] is False
    below = sn.sn_cell(p["knee_air_below"], 25.0, 1.0, weld_class="F")
    assert below["second_segment_air"] is True


@pytest.mark.parametrize("bad", [math.nan, math.inf, 0.0, -1.0])
@pytest.mark.parametrize("field", ["stress_range", "thickness_mm", "scf"])
def test_cell_refuses_non_finite_and_non_positive(field, bad):
    kw = {"stress_range": 50.0, "thickness_mm": 25.0, "scf": 1.0}
    kw[field] = bad
    with pytest.raises(ValueError):
        sn.sn_cell(**kw, weld_class="F")


def test_cell_accepts_numpy_and_lowercase_inputs():
    ref = sn.sn_cell(50.0, 40.0, 2.0, weld_class="F")
    alt = sn.sn_cell(np.int64(50), np.int64(40), np.float32(2.0), weld_class=np.str_("f"))
    for key in sn.ENV_KEYS.values():
        assert alt[f"N_{key}"] == ref[f"N_{key}"]


def test_cell_refuses_unknown_class():
    with pytest.raises(ValueError):
        sn.sn_cell(50.0, 25.0, 1.0, weld_class="T")


def test_lookup_on_a_node_returns_the_cell(tables):
    lr = sn.sn_lookup(tables, "F", "air", 100.0, 25.0, 1.0)
    assert lr["allowable_cycles"] == pytest.approx(10 ** 5.855, rel=1e-12, abs=0)
    assert lr["outside_grid"] == []


def test_lookup_flags_outside_grid_and_bad_environment(tables):
    lr = sn.sn_lookup(tables, "F", "air", 2000.0, 25.0, 1.0)
    assert lr["trusted"] is False and "stress_range" in lr["outside_grid"]
    with pytest.raises(ValueError):
        sn.sn_lookup(tables, "F", "seawater", 100.0, 25.0, 1.0)
    with pytest.raises(KeyError):
        sn.sn_lookup(tables, "W2", "air", 100.0, 25.0, 1.0)
