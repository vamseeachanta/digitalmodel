"""C203 lookup invariants. Only the B1/B2 free-corrosion crossings below
1e5 cycles can break the proposed environment ordering (#6186).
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
    rows = [_row(table, c) for c in v.cells]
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


F1_AIR_KNEE = 36.84116315316318  # 10**((11.699 - 7) / 3) MPa

# Hand calculations from the 2011 tabulated values (docs/lookup/sn_c203/README.md, Table 3).
HAND = [
    # class, env key, stress, t, scf, log10 N by hand
    ("F", "air", 100.0, 25.0, 1.0, 11.855 - 3 * 2.0),
    ("D", "cp", 39.810717, 50.0, 1.5, 15.606 - 5 * math.log10(39.810717 * 1.5 * 2 ** 0.20)),
    ("W3", "fc", 50.118723, 100.0, 1.0, 10.493 - 3 * math.log10(50.118723 * 4 ** 0.25)),
    ("C", "air", 19.952623, 10.0, 2.0, 16.320 - 5 * math.log10(19.952623 * 2.0)),
    ("F1", "air", 31.622777, 200.0, 1.0, 11.699 - 3 * math.log10(31.622777 * 8 ** 0.25)),
    # G1 and G2: the F1 air knee, where both environments use the second segment (#6185).
    ("F1", "cp", F1_AIR_KNEE, 25.0, 1.0, 14.832 - 5 * math.log10(F1_AIR_KNEE)),
    ("F1", "air", F1_AIR_KNEE, 25.0, 1.0, 14.832 - 5 * math.log10(F1_AIR_KNEE)),
]


def test_g1_g2_equal_the_published_10_007_678():
    """README Table 3, cells G1 and G2: 10,007,678 cycles in both environments."""
    row = sn.sn_cell(F1_AIR_KNEE, 25.0, 1.0, weld_class="F1")
    assert round(row["N_cp"]) == round(row["N_air"]) == 10_007_678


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
    # F still uses m1 just below its nominal knee, down to 41.4954 MPa.
    assert below["second_segment_air"] is False
    assert sn.sn_cell(41.49, 25.0, 1.0, weld_class="F")["second_segment_air"] is True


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


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, 0.0, -1.0])
@pytest.mark.parametrize("field", ["stress_range", "thickness_mm", "scf"])
def test_lookup_refuses_non_finite_and_non_positive(tables, field, bad):
    # Review round 2: a NaN thickness gave allowable_cycles nan with trusted and passes True.
    kw = {"stress_range": 100.0, "thickness_mm": 25.0, "scf": 1.0}
    kw[field] = bad
    with pytest.raises(ValueError, match=field):
        sn.sn_lookup(tables, "F", "air", **kw)


def test_lookup_nan_thickness_repro_from_review():
    t = sn.build_table("F", stress=[1, 2], thickness=[150, 200], scf=[1], probes=False, refine=False)
    with pytest.raises(ValueError):
        sn.sn_lookup({"F": t}, "F", "air", 1, float("nan"))


def test_lookup_accepts_numpy_integer_inputs(tables):
    ref = sn.sn_lookup(tables, "F", "air", 100.0, 25.0, 1.0)
    for alt in (
        sn.sn_lookup(tables, np.str_("f"), "air", np.int32(100), np.int32(25), np.int32(1)),
        sn.sn_lookup(tables, "F", "air", np.int64(100), np.float32(25.0), np.int8(1)),
    ):
        assert alt["log10_N"] == ref["log10_N"]
        assert alt["trusted"] is ref["trusted"] and alt["passes"] == ref["passes"]


def test_lookup_never_trusts_a_non_finite_life(tables):
    # A table with a NaN life (a broken build or a hand-edited CSV) must not give a trusted PASS.
    import copy

    t = copy.deepcopy(tables["F"])
    for row in t:
        row["log10_N_air"] = math.nan
    lr = sn.sn_lookup({"F": t}, "F", "air", 100.0, 25.0, 1.0)
    assert lr["trusted"] is False and lr["passes"] is not True


def test_lookup_with_a_missing_life_column_is_not_trusted(tables):
    import copy

    t = copy.deepcopy(tables["F"])
    for row in t:
        row.pop("log10_N_air")
    lr = sn.sn_lookup({"F": t}, "F", "air", 100.0, 25.0, 1.0)
    assert math.isnan(lr["log10_N"])
    assert lr["trusted"] is False and lr["passes"] is False


def test_build_script_benchmark_samples_only_the_loaded_classes(tables):
    # Review round 2: --classes F sampled all 14 classes and raised KeyError.
    import importlib.util
    from pathlib import Path

    path = Path(__file__).resolve().parents[2] / "scripts" / "lookup" / "build_sn_c203_table.py"
    spec = importlib.util.spec_from_file_location("build_sn_c203_table", path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    out = mod._time_lookups({"F": tables["F"]}, n=20)
    assert out["points"] == 20
    assert mod._benchmark_classes(sn.CLASSES) == list(sn.CLASSES)  # the full run draws the same points


@pytest.mark.parametrize("cls,s,second", [("F", 41.51, False), ("F1", 36.85, True)])
def test_segment_flag_between_nominal_knee_and_intersection(cls, s, second):
    # Table 2-1 intersections are 41.4954 MPa for F and 36.8553 MPa for F1.
    assert sn.sn_cell(s, 25.0, 1.0, weld_class=cls)["second_segment_air"] is second


def test_published_knee_probes_have_no_steps():
    import json
    from pathlib import Path

    summary = json.loads((Path(__file__).resolve().parents[2] / "docs/lookup/sn_c203/summary.json").read_text())
    assert set(summary["classes"]) == set(sn.CLASSES)
    assert summary["violation_totals"]["seawater with CP not above air"] == 0
    for cls, data in summary["classes"].items():
        for key, probe in data["knee_steps"].items():
            assert probe["N_just_below"] >= probe["N_at_knee"], (cls, key)
            assert probe["N_just_below"] / probe["N_at_knee"] - 1 < 1e-7


@pytest.mark.parametrize("bad", [True, np.bool_(True), "50", None])
def test_cell_rejects_non_numeric_stress_before_conversion(bad):
    with pytest.raises((TypeError, ValueError), match="stress_range"):
        sn.sn_cell(bad, 25.0, 1.0, weld_class="F")


def test_cell_accepts_unmasked_numeric_scalars_only():
    values = dict(stress_range=100, thickness_mm=25, scf=1)
    for field, value in values.items():
        inputs = {**values, field: np.array(value, dtype=np.int32)}
        cell = sn.sn_cell(**inputs, weld_class="F")
        assert cell["N_air"] == pytest.approx(10**11.855 / 100**3)
        for bad in (np.ma.array(value, mask=True), np.timedelta64(value, "s"), 1 + 0j):
            with pytest.raises((TypeError, ValueError), match=field):
                sn.sn_cell(**{**values, field: bad}, weld_class="F")
