"""Pressure-containment wall thickness lookup tables and their invariants.

Small grids (2,754 cells in all: 324 + 486 + 3 x 648, a few seconds). On main the B31.4 and
B31.8 tables break no invariant. The DNV tables break one: ``dnv_wall_thickness``
returns walls at or above D/2 without refusing them, and ``dnv_maop`` then
refuses its own sized wall. Any other violation fails these tests. When the
module refuses such walls, ``test_dnv_only_known_break`` will need the
``half_D`` cells to raise instead; see docs/lookup/wall_thickness/README.md.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.lookup import check, lookup
from digitalmodel.lookup import wall_thickness as wt
from digitalmodel.subsea.pipeline.pipeline_pressure import PipeMaterial, dnv_maop

SMALL = {
    "b31_4": {"p_mpa": [0.5, 10.0, 100.0], "d_mm": [10.0, 168.3, 2500.0],
              "smys_mpa": [100.0, 448.0, 1000.0], "design_factor": [0.54, 0.72],
              "joint_factor": [0.6, 1.0], "ca_mm": [0.0, 3.0, 25.0]},
    "b31_8": {"p_mpa": [0.5, 10.0, 100.0], "d_mm": [10.0, 508.0, 2500.0],
              "smys_mpa": [100.0, 448.0, 1000.0], "design_factor": [0.4, 0.72, 0.8],
              "temperature_factor": [0.867, 1.0], "ca_mm": [0.0, 3.0, 25.0]},
    "dnv": {"p_mpa": [1.0, 20.0, 200.0], "d_mm": [10.0, 273.1, 2500.0],
            "smys_mpa": [245.0, 555.0], "uts_ratio": [1.0, 1.15, 1.5],
            "derating_mpa": [0.0, 90.0], "ca_mm": [0.0, 3.0, 25.0], "fab_pct": [0.0, 12.5]},
}


@pytest.fixture(scope="module")
def tables():
    return wt.build_all(refine=False, grids=SMALL)


def _report(name, table):
    code = "dnv" if name.startswith("dnv") else name
    return check(table, wt.wall_invariants(code, table.inputs))


@pytest.mark.parametrize("name", ["b31_4", "b31_8"])
def test_b31_tables_break_no_invariant(tables, name):
    table = tables[name]
    rep = _report(name, table)
    assert rep.ok, rep.violations[:3]
    # Every declared monotone and per-cell rule was exercised.
    assert all(n > 0 for n in rep.checked.values()), rep.checked
    assert any(r["refused"] for r in table) and not all(r["refused"] for r in table)


@pytest.mark.parametrize("sc", wt.DNV_CLASSES)
def test_dnv_only_known_break(tables, sc):
    table = tables[f"dnv_{sc}"]
    rep = _report(f"dnv_{sc}", table)
    assert {v.invariant for v in rep.violations} == {"wall below D/2"}
    for v in rep.violations:
        row = table[table.index[table.key(v.cells[0])]]
        assert row["t_mm"] >= row["d_mm"] / 2.0
        mat = PipeMaterial("x", row["smys_mpa"], row["smys_mpa"] * row["uts_ratio"])
        with pytest.raises(ValueError, match="D/2"):
            dnv_maop(row["d_mm"] / 1e3, row["t_mm"] / 1e3, mat, sc,
                     t_fab_neg=row["fab_pct"], t_corr=row["ca_mm"] / 1e3,
                     temp_derating=row["derating_mpa"])
    # The break includes cells with no corrosion allowance. In low and normal
    # those need the fabrication tolerance; see
    # test_zero_allowance_break_is_not_from_tolerance_alone.
    assert any(c["ca_mm"] == 0.0 for c in rep.cells())


def test_dnv_class_ordering(tables):
    violations, n = wt.check_class_ordering(tables)
    assert n > 0 and violations == []


# Hand calculations (docs/lookup/wall_thickness/README.md, spot-checks S1 to S7).
K = 4.0 / math.sqrt(3.0)


def _dnv_hand(p, d, smys, ratio, f_temp, ca, fab, gsc):
    f_cb = min((smys - f_temp) * 0.96, (smys * ratio - f_temp) * 0.96 / 1.15)
    p_req = p * 1.1 * 1.15 * gsc
    return (p_req * d / (K * f_cb + p_req) + ca) / (1.0 - fab / 100.0)


@pytest.mark.parametrize("kw, hand", [
    (dict(p_mpa=10, d_mm=508, smys_mpa=448, design_factor=0.72, temperature_factor=0.967,
          ca_mm=3, code="b31_8"), 10 * 508 / (2 * 448 * 0.72 * 0.967) + 3),
    (dict(p_mpa=10, d_mm=168.3, smys_mpa=241, design_factor=0.72, joint_factor=0.8,
          ca_mm=3, code="b31_4"), 10 * 168.3 / (2 * 0.72 * 0.8 * 241) + 3),
    (dict(p_mpa=5, d_mm=1016, smys_mpa=552, design_factor=0.40, temperature_factor=0.867,
          code="b31_8"), 5 * 1016 / (2 * 552 * 0.40 * 0.867)),
])
def test_b31_spot_checks(kw, hand):
    assert wt.b31_cell(**kw)["nominal_mm"] == pytest.approx(hand, rel=1e-12, abs=0)


@pytest.mark.parametrize("args, sc, gsc", [
    ((20, 273.1, 415, 1.25, 0, 3, 12.5), "normal", 1.138),
    ((10, 1016, 555, 1.0, 30, 0, 0), "low", 1.046 * 1.03),
    ((50, 50, 245, 1.5, 90, 0, 12.5), "high", 1.308),
    ((200, 50, 245, 1.0, 90, 0, 12.5), "high", 1.308),
])
def test_dnv_spot_checks(args, sc, gsc):
    row = wt.dnv_cell(*args, safety_class=sc)
    assert row["t_mm"] == pytest.approx(_dnv_hand(*args, gsc), rel=1e-12, abs=0)
    if not row["half_D"]:
        assert row["maop_ratio"] == pytest.approx(1.0, rel=1e-12, abs=0)
        assert row["check_utilisation"] == pytest.approx(1.0, rel=1e-12, abs=0)


def test_spot_check_s7_is_beyond_half_d():
    row = wt.dnv_cell(200, 50, 245, 1.0, 90, 0, 12.5, safety_class="high")
    assert row["half_D"] and row["t_mm"] > 25.0 and math.isnan(row["maop_ratio"])


def test_b31_refusal_cell():
    row = wt.b31_cell(100, 10, 100, 0.4, code="b31_8")  # t = 12.5 mm >= D/6
    assert row["refused"] and math.isnan(row["nominal_mm"])


def test_lookup_flags_the_refusal_boundary(tables):
    lr = lookup(tables["b31_8"], {"p_mpa": 50.0, "d_mm": 300.0, "smys_mpa": 300.0,
                                  "design_factor": 0.6, "temperature_factor": 0.9,
                                  "ca_mm": 10.0})
    assert "refused" in lr.flag_boundary and not lr.trusted


# Unusual inputs.
@pytest.mark.parametrize("bad", [math.nan, math.inf, True])
def test_cells_refuse_non_finite_and_bool(bad):
    with pytest.raises(ValueError):
        wt.b31_cell(bad, 508, 448, 0.72, code="b31_8")
    with pytest.raises(ValueError):
        wt.dnv_cell(10, bad, 415, 1.2)


@pytest.mark.parametrize("field", ["p_mpa", "d_mm", "smys_mpa"])
def test_dnv_cell_refuses_zero(field):
    kw = dict(p_mpa=10.0, d_mm=273.1, smys_mpa=415.0, uts_ratio=1.2)
    kw[field] = 0.0
    with pytest.raises(ValueError, match=field):
        wt.dnv_cell(**kw)


def test_b31_cell_refuses_zero_pressure():
    with pytest.raises(ValueError, match="pressure_pa"):
        wt.b31_cell(0.0, 508, 448, 0.72, code="b31_8")


def test_numpy_scalars_match_floats():
    a = wt.b31_cell(np.int64(10), np.int32(508), np.int64(448), np.float64(0.72),
                    ca_mm=np.int64(3), code="b31_8")
    b = wt.b31_cell(10.0, 508.0, 448.0, 0.72, ca_mm=3.0, code="b31_8")
    assert a == b
    c = wt.dnv_cell(np.int64(20), np.int32(273), np.int64(415), np.float32(1.25),
                    np.int64(0), np.int64(3), np.int32(0), safety_class="normal")
    d = wt.dnv_cell(20.0, 273.0, 415.0, 1.25, 0.0, 3.0, 0.0, safety_class="normal")
    assert c == d
    assert isinstance(a["nominal_mm"], float) and isinstance(c["t_mm"], float)


def test_b31_4_rejects_temperature_factor_and_bad_code():
    with pytest.raises(ValueError, match="temperature"):
        wt.b31_cell(10, 508, 448, 0.72, temperature_factor=0.9, code="b31_4")
    with pytest.raises(ValueError, match="code"):
        wt.b31_cell(10, 508, 448, 0.72, code="b31_3")
    with pytest.raises(ValueError, match="code"):
        wt.base_grid("b31_3")


def test_dnv_derating_must_be_below_smys():
    with pytest.raises(ValueError, match="derating"):
        wt.dnv_cell(10, 273.1, 245, 1.2, derating_mpa=245)


# Review round 2 regressions.
def test_exact_rejects_nan_residual_for_accepted_wall():
    # Point 3: a NaN residual is missing evidence, not a pass.
    row = wt.dnv_cell(20, 273.1, 415, 1.25, 0, 3, 12.5)
    assert wt._exact(row, "t_mm")
    row["ca_residual_m"] = float("nan")
    assert not wt._exact(row, "t_mm")
    b31 = wt.b31_cell(10, 508, 448, 0.72, ca_mm=3, code="b31_8")
    b31["ca_residual_m"] = float("nan")
    assert not wt._exact(b31, "nominal_mm")
    # Only an explicitly refused B31 row is exempt.
    assert wt._exact(wt.b31_cell(100, 10, 100, 0.4, code="b31_8"), "nominal_mm")


def test_dnv_half_d_row_still_has_a_finite_residual():
    row = wt.dnv_cell(200, 50, 245, 1.0, 90, 0, 12.5, safety_class="high")
    assert row["half_D"] and math.isfinite(row["ca_residual_m"]) and wt._exact(row, "t_mm")


def test_round_trip_counts_only_rows_it_ran(tables):
    # Point 5: a half_D row is a skipped round trip, not a successful one.
    s7 = wt.dnv_cell(200, 50, 245, 1, 90, 0, 12.5, safety_class="high")
    assert wt._round_trip(s7) is None
    bad = wt.dnv_cell(20, 273.1, 415, 1.25, 0, 3, 12.5)
    bad["maop_ratio"] = float("nan")
    assert wt._round_trip(bad) is False
    for sc in wt.DNV_CLASSES:
        table = tables[f"dnv_{sc}"]
        flagged = sum(1 for r in table if r["half_D"])
        rep = _report(f"dnv_{sc}", table)
        assert flagged > 0
        assert rep.checked[wt.ROUND_TRIP] == len(table) - flagged
        assert wt.round_trip_skipped(table) == flagged


def test_zero_allowance_break_is_not_from_tolerance_alone(tables):
    # Point 2: the low-class case (p 200, D 50, f 90, CA 0) is below D/2 without tolerance;
    # 12.5 % tolerance pushes it over. (S7 is high class and breaks at zero tolerance.)
    no_tol = wt.dnv_cell(200, 50, 245, 1.0, 90, 0, 0, safety_class="low")
    tol = wt.dnv_cell(200, 50, 245, 1.0, 90, 0, 12.5, safety_class="low")
    assert no_tol["t_mm"] == pytest.approx(23.851961, abs=5e-7) and not no_tol["half_D"]
    assert tol["t_mm"] == pytest.approx(23.851961 / 0.875, abs=1e-6) and tol["half_D"]
    # Pressure and derating alone (no allowance, no tolerance) still break it.
    cells = [c for sc in wt.DNV_CLASSES for c in _report(f"dnv_{sc}", tables[f"dnv_{sc}"]).cells()]
    zero = [c for c in cells if c["ca_mm"] == 0.0 and c["fab_pct"] == 0.0]
    assert zero and all(c["derating_mpa"] > 0.0 for c in zero)


def test_cells_accept_numpy_int32_everywhere():
    a = wt.dnv_cell(*(np.int32(v) for v in (20, 273, 415, 1, 30, 3, 0)), safety_class="low")
    b = wt.dnv_cell(20.0, 273.0, 415.0, 1.0, 30.0, 3.0, 0.0, safety_class="low")
    assert a == b


def test_missing_column_is_an_error_not_a_pass():
    row = wt.dnv_cell(20, 273.1, 415, 1.25, 0, 3, 12.5)
    del row["ca_residual_m"]
    with pytest.raises(KeyError):
        wt._exact(row, "t_mm")


def _load_script():
    import importlib.util
    from pathlib import Path

    path = Path(__file__).resolve().parents[2] / "scripts/lookup/build_wall_thickness_table.py"
    spec = importlib.util.spec_from_file_location("_build_wt", path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_error_stats_median_averages_the_two_central_errors():
    # Point 4: an even count takes the mean of the two middle values.
    stats = _load_script()._error_stats([0.4, 0.1, 0.3, 0.2])
    assert stats["rel_error_median"] == pytest.approx(0.25)
    assert stats["rel_error_max"] == 0.4
    assert _load_script()._error_stats([])["rel_error_median"] is None


def test_readme_timing_ranges_match_summary():
    # r2 point 1: the README timing ranges must be the rounded extrema in summary.json.
    import json
    import re
    from pathlib import Path

    doc = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "wall_thickness"
    summary = json.loads((doc / "summary.json").read_text())
    acc = [t["accuracy"] for t in summary["tables"].values()]
    text = " ".join((doc / "README.md").read_text().split())
    m = re.search(r"one lookup took (\d+) to (\d+) us and one direct call (\d+) to (\d+) us", text)
    assert m, "README timing sentence not found"
    got = [int(g) for g in m.groups()]
    want = []
    for key in ("lookup_us", "direct_call_us"):
        vals = [a[key] for a in acc]
        want += [round(min(vals)), round(max(vals))]
    assert got == want
