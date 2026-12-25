"""Mudmat bearing capacity as lookup tables (P14 module 10).

Small grids run in well under a second each. The hand-calculated cells are
worked in docs/lookup/mudmat/README.md. The Deckhand cells are outputs of the
MCP tool ``mudmat_bearing_capacity`` recorded in data/mudmat_deckhand_cells.json.

Two invariant breaks have known causes on main: the drained phi' = 0 branch
(#6300) and the step in Brinch Hansen's depth factor k just above D = B'
(#6027, #6073). The tests check that every break has a known cause, not that
it exists, so they stay green when the module changes.
"""

from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.geotechnical import mudmat
from digitalmodel.lookup import check
from digitalmodel.lookup import mudmat_bearing as mb

DATA = Path(__file__).parent / "data" / "mudmat_deckhand_cells.json"
SUMMARY = Path(__file__).resolve().parents[2] / "docs" / "lookup" / "mudmat" / "summary.json"

SMALL = {
    "B": [0.5, 1.0, 5.0, 20.0],
    "L_B": [1.0, 2.0, 4.0],
    "D": [0.0, 0.5, 0.6, 2.0, 10.0],  # 0.6 on B 0.5: D/B' 1.2, inside (1, tan 1)
    "su": [1.0, 20.0, 200.0],
    "phi": [0.0, 0.1, 1.0, 20.0, 35.0, 45.0],
    "c": [1.0, 20.0],
    "V": [10.0, 1000.0, 100_000.0],
    "h": [0.0, 0.05, 0.25, 1.0],
    "e": [0.0, 0.25, 1.0, 5.0],
}


def _small_grid(name):
    g = {a: v for a, v in SMALL.items() if a in mb.SPECS[name]["axes"]}
    if name != "cphi_loads" and "phi" in g:
        g["phi"] = [p for p in g["phi"] if p >= 1.0]  # c' = 0 tables: the tool's range
    return g


@pytest.fixture(scope="module")
def small():
    return {n: mb.build_table(n, _small_grid(n), refine=False) for n in mb.TABLES}


def _direct(name, **point):
    spec = mb.SPECS[name]
    fixed = {"condition": spec["condition"], **spec["fixed"],
             "gamma": mb.GAMMA["cphi" if name == "cphi_loads" else spec["condition"]]}
    return mb.cell(**fixed, **point)


@pytest.mark.parametrize("name", mb.TABLES)
def test_every_invariant_break_has_a_known_cause(small, name):
    table = small[name]
    report = check(table, mb.invariants(name))
    assert all(n > 0 for n in report.checked.values()), report.checked
    unexplained = [(v.invariant, v.cells, v.detail) for v in report.violations
                   if mb.known_cause(table, v) is None]
    assert not unexplained, unexplained[:5]
    allowed = {"cphi_loads": {"drained_phi_zero_branch"}}.get(name, {"hansen_k_step"})
    causes = {mb.known_cause(table, v) for v in report.violations}
    assert causes <= allowed, (name, causes)


def _k_held():
    return mudmat._depth_factors(0.0, 2.0, 1.0)["dc"] == 1.4


def test_hansen_k_step_is_classified_while_main_has_it(small):
    # Clay, su 200, B 1, L 2, V 1,000 kN: capacity at D = B' = 1 is above the
    # capacity one ulp deeper (dc 1.4 -> 1 + 0.4 pi/4 = 1.314).
    at = mb.cell(condition="undrained", B=1, L_B=2, D=1.0, V=1000, h=0, e=0, su=200)
    above = mb.cell(condition="undrained", B=1, L_B=2, D=math.nextafter(1.0, 2.0), V=1000,
                    h=0, e=0, su=200)
    assert at["dc"] == pytest.approx(1.4, rel=1e-15)
    if _k_held():
        pytest.skip("module holds k at 1 above D = B' (before #6073)")
    assert above["dc"] == pytest.approx(1 + 0.4 * math.pi / 4, rel=1e-12)
    assert above["vcap_kn"] < at["vcap_kn"]
    table = small["clay_footprint"]
    report = check(table, mb.invariants("clay_footprint"))
    d_breaks = [v for v in report.violations if v.invariant == "capacity non-decreasing in D"]
    assert d_breaks, "the SMALL grid must hold a pair across D = B'"
    for v in d_breaks:
        assert mb.known_cause(table, v) == "hansen_k_step"
        lo, hi = v.cells
        assert lo["D"] / lo["B"] <= 1.0 < hi["D"] / hi["B"] < math.tan(1.0)


def test_hansen_k_step_rejects_a_drop_where_k_did_not_fall(small):
    from digitalmodel.lookup.invariants import Violation

    t = small["clay_footprint"]
    base = {"su": 20.0, "B": 1.0, "L_B": 2.0}
    inv = "capacity non-decreasing in D"
    # D/B' 0.5 -> 2.0: k 0.5 -> arctan 2 = 1.107, so k rose.
    assert mb.known_cause(t, Violation(inv, [{**base, "D": 0.5}, {**base, "D": 2.0}], "")) is None
    # Both sides at or below D/B' = 1: no step.
    assert mb.known_cause(t, Violation(inv, [{**base, "D": 0.0}, {**base, "D": 0.5}], "")) is None
    # B 0.5: D/B' 1.0 -> 1.2, k 1 -> arctan 1.2 = 0.876, the step.
    b5 = {**base, "B": 0.5}
    assert mb.known_cause(t, Violation(inv, [{**b5, "D": 0.5}, {**b5, "D": 0.6}], "")) == (
        "hansen_k_step")
    # Same pair under another invariant: not this cause.
    assert mb.known_cause(t, Violation("capacity non-decreasing in B",
                                       [{**b5, "D": 0.5}, {**b5, "D": 0.6}], "")) is None


def test_phi_zero_break_is_classified_while_main_has_it(small):
    table = small["cphi_loads"]
    lo = _direct("cphi_loads", phi=0.0, c=1.0, B=5.0, V=100.0, h=0.05)["vcap_kn"]
    hi = _direct("cphi_loads", phi=0.1, c=1.0, B=5.0, V=100.0, h=0.05)["vcap_kn"]
    report = check(table, mb.invariants("cphi_loads"))
    causes = {mb.known_cause(table, v) for v in report.violations}
    if hi >= lo:
        pytest.skip("drained phi' = 0 branch fixed (#6300)")
    assert causes == {"drained_phi_zero_branch"}
    for v in report.violations:
        assert v.cells[0]["phi"] == 0.0 and v.cells[1]["phi"] > 0.0


def test_known_cause_rejects_other_breaks(small):
    from digitalmodel.lookup.invariants import Violation

    t = small["cphi_loads"]
    cells = [{"phi": 20.0, "h": 0.05, "c": 1.0, "B": 5.0, "V": 1000.0},
             {"phi": 35.0, "h": 0.05, "c": 1.0, "B": 5.0, "V": 1000.0}]
    assert mb.known_cause(t, Violation("capacity non-decreasing in phi", cells, "")) is None
    assert mb.known_cause(t, Violation("capacity non-increasing in h", cells, "")) is None


# Hand calculations (README, section "Hand checks"). All have D <= B', so the
# depth-factor change in #6073 does not move them. The c'-phi cell uses the
# drained dc = 1 + 0.4 k of #6300 (20,872.992 kN before it).
HAND = [
    ("clay_footprint", {"B": 2.0, "L_B": 2.0, "D": 1.0, "su": 20.0}, 1133.904368),
    ("clay_loads_B", {"B": 5.0, "L_B": 2.0, "su": 20.0, "V": 1000.0, "h": 0.25, "e": 0.5},
     4386.006424),
    ("sand_footprint", {"B": 2.0, "L_B": 2.0, "D": 1.0, "phi": 30.0}, 3135.328513),
    ("sand_loads_B", {"B": 5.0, "L_B": 2.0, "phi": 35.0, "V": 10000.0, "h": 0.1, "e": 0.25},
     27431.708377),
    ("cphi_loads", {"phi": 20.0, "c": 20.0, "B": 5.0, "V": 1000.0, "h": 0.1}, 20917.069458),
    ("cphi_loads", {"phi": 0.0, "c": 1.0, "B": 5.0, "V": 100.0, "h": 0.05}, 486.553002),
]


@pytest.mark.parametrize("name,point,hand", HAND)
def test_hand_calculations(name, point, hand):
    table = mb.build_table(name, {a: [v] for a, v in point.items()}, refine=False)
    assert len(table) == 1
    assert table[0]["vcap_kn"] == pytest.approx(hand, rel=1e-8, abs=0)
    assert table[0]["utilisation"] == pytest.approx(table[0]["V"] / hand, rel=1e-8, abs=0)


def test_hand_cell_details():
    h2 = _direct("clay_loads_B", B=5.0, L_B=2.0, su=20.0, V=1000.0, h=0.25, e=0.5)
    assert h2["b_eff_m"] == 4.0 and h2["l_eff_m"] == 10.0
    assert (h2["sc"], h2["dc"]) == (pytest.approx(1.08), pytest.approx(1.05))
    assert h2["ic"] == pytest.approx(0.5 + 0.5 * math.sqrt(1 - 250 / 800), rel=1e-15)
    h4 = _direct("sand_loads_B", B=5.0, L_B=2.0, phi=35.0, V=10000.0, h=0.1, e=0.25)
    assert h4["iq"] == pytest.approx(0.95 ** 5, rel=1e-14)
    assert h4["igamma"] == pytest.approx(0.93 ** 5, rel=1e-14)
    assert h4["Ngamma"] == pytest.approx(1.5 * (h4["Nq"] - 1) * math.tan(math.radians(35)))
    slides = _direct("clay_loads_B", B=1.0, L_B=1.0, su=5.0, V=100.0, h=0.1, e=0.0)
    assert slides["slides"] and slides["vcap_kn"] == 0.0 and math.isinf(slides["utilisation"])
    assert slides["sliding_kn"] == 5.0 and not slides["bearing_ok"]


def test_overturning_cell_is_nan_and_flagged():
    r = _direct("clay_loads_B", B=1.0, L_B=1.0, su=20.0, V=100.0, h=0.0, e=0.5)
    assert r["overturns"] and math.isnan(r["vcap_kn"]) and math.isnan(r["utilisation"])
    assert not r["bearing_ok"]
    near = _direct("clay_loads_B", B=1.0, L_B=1.0, su=20.0, V=100.0, h=0.0, e=0.4999)
    assert not near["overturns"] and near["vcap_kn"] > 0


def test_deckhand_tool_matches_the_table():
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    assert len(doc["cells"]) == 14
    k_held = _k_held()
    pairs = {"vcap_kn": "vertical_capacity_kn", "sliding_kn": "sliding_capacity_kn",
             "q_ult_kpa": "ultimate_bearing_pressure_kpa", "b_eff_m": "effective_width_m",
             "l_eff_m": "effective_length_m"}
    bs = _build_script()
    dc_new = bs._dc_hansen()
    compared = without_dc = 0
    for c in doc["cells"]:
        row = _direct(c["table"], **c["inputs"])
        if row["deep_embedment"] and not k_held:
            continue  # module now uses arctan(D/B') (#6073); the recorded tool output does not
        old_dc = dc_new and bs.recorded_dc_is_old(c)
        if old_dc and bs.recorded_cohesion(c) > 0:
            continue  # module now uses dc = 1 + 0.4 k (#6300); the recorded output does not
        compared += 1
        without_dc += old_dc
        for col, key in pairs.items():
            assert row[col] == pytest.approx(c[key], rel=1e-12, abs=1e-12), (c["inputs"], col)
        for col, key in (("Nc", "nc"), ("Nq", "nq"), ("Ngamma", "ngamma"), ("sc", "sc"),
                         ("sq", "sq"), ("sgamma", "sgamma"), ("dc", "dc"), ("dq", "dq"),
                         ("ic", "ic"), ("iq", "iq"), ("igamma", "igamma")):
            if old_dc and col == "dc":
                continue  # recorded before #6300; c' = 0, so dc does not reach the capacity
            assert row[col] == pytest.approx(c["factors"][key], rel=1e-12, abs=1e-12)
        assert row["slides"] == (c["vertical_capacity_kn"] == 0)
        # The tool's own arguments reach the module with the same capacity.
        direct = mudmat.mudmat_bearing_capacity(**c["tool_args"])
        assert direct.vertical_capacity_kn == pytest.approx(row["vcap_kn"], rel=1e-15, abs=0)
    assert compared >= (10 if dc_new else 12)
    # README and changelog: three drained c' = 0 cells skip dc only; the fourth
    # (sand B 10, D 20) is already left out for D > B' unless the tool holds k = 1.
    assert without_dc == ((4 if k_held else 3) if dc_new else 0)


def test_refinement_adds_nodes_at_the_pass_fail_boundary():
    t = mb.build_table("clay_footprint", {"su": [1.0, 1000.0], "D": [0.5], "B": [2.0],
                                          "L_B": [2.0]}, max_cells=50)
    su = t.axes["su"]
    assert len(su) > 2 and t.meta["refine_passes"] >= 1
    # B 2, L 4, D 0.5: capacity = 8 (su (2 + pi) 1.1 x 1.1 + 3) reaches V = 1000 kN
    # at su = 122 / (1.21 (2 + pi)) = 19.61 kPa.
    su_star = 122.0 / (1.21 * (2 + math.pi))
    flips = [(a, b) for a, b in zip(t, t[1:]) if a["bearing_ok"] != b["bearing_ok"]]
    assert len(flips) == 1
    lo, hi = flips[0][0]["su"], flips[0][1]["su"]
    assert lo < su_star < hi and hi / lo < 1.2


def test_numpy_scalars_give_the_float_result():
    a = _direct("sand_loads_B", B=np.int64(5), L_B=np.int32(2), phi=np.int64(35),
                V=np.int64(10000), h=np.float32(0.1), e=np.float64(0.25))
    b = _direct("sand_loads_B", B=5.0, L_B=2.0, phi=35.0, V=10000.0, h=float(np.float32(0.1)),
                e=0.25)
    assert a["vcap_kn"] == b["vcap_kn"]
    c = _direct("clay_footprint", B=np.int64(2), L_B=np.int64(2), D=np.int64(1), su=np.int64(20))
    assert c["vcap_kn"] == pytest.approx(1133.904368, rel=1e-8, abs=0)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_non_finite_cell_input_is_refused(bad):
    with pytest.raises(ValueError):
        _direct("clay_footprint", B=bad, L_B=2.0, D=1.0, su=20.0)
    with pytest.raises(ValueError):
        _direct("clay_footprint", B=2.0, L_B=2.0, D=1.0, su=bad)
    with pytest.raises(ValueError):
        _direct("sand_loads_B", B=5.0, L_B=2.0, phi=bad, V=1000.0, h=0.0, e=0.0)


@pytest.mark.parametrize("field,value", [("B", 0.0), ("V", 0.0), ("L_B", 0.5)])
def test_zero_and_bad_geometry_are_refused_not_tabulated(field, value):
    point = {"B": 5.0, "L_B": 2.0, "su": 20.0, "V": 1000.0, "h": 0.0, "e": 0.0}
    point[field] = value
    with pytest.raises(ValueError) as exc:
        _direct("clay_loads_B", **point)
    assert "overturns" not in str(exc.value)


def test_zero_loads_and_zero_embedment_are_ordinary_cells():
    r = _direct("clay_footprint", B=2.0, L_B=2.0, D=0.0, su=20.0)
    assert r["vcap_kn"] == pytest.approx(20 * (2 + math.pi) * 1.1 * 8, rel=1e-14)
    s = _direct("clay_loads_B", B=2.0, L_B=2.0, su=20.0, V=1000.0, h=0.0, e=0.0)
    assert s["sliding_utilisation"] == 0.0 and not s["slides"]


def test_build_table_arguments_are_checked():
    with pytest.raises(ValueError, match="name must be one of"):
        mb.build_table("clay_profile")
    with pytest.raises(ValueError, match="not axes of"):
        mb.build_table("clay_footprint", {"phi": [30.0]})


def test_lookup_capacity_refuses_non_finite_and_missing(small):
    t = small["clay_footprint"]
    for bad in (math.nan, math.inf, -math.inf):
        with pytest.raises(ValueError, match="must be finite"):
            mb.lookup_capacity(t, B=bad, L_B=2.0, D=0.5, su=20.0)
    with pytest.raises(KeyError):
        mb.lookup_capacity(t, B=1.0, L_B=2.0, D=0.5)
    node = mb.lookup_capacity(t, B=np.int64(1), L_B=np.int32(2), D=np.float32(0.5), su=20)
    assert node.trusted
    assert node.values["vcap_kn"] == _direct("clay_footprint", B=1.0, L_B=2.0, D=0.5, su=20.0)[
        "vcap_kn"]
    out = mb.lookup_capacity(t, B=50.0, L_B=2.0, D=0.5, su=20.0)
    assert out.outside_grid == ["B"] and not out.trusted


def test_axes_are_finite_and_load_ratios_start_at_zero():
    for name, spec in mb.SPECS.items():
        for a, vals in spec["axes"].items():
            assert vals == sorted(vals) and all(math.isfinite(v) for v in vals), (name, a)
            if a in ("B", "L_B", "su", "V", "c"):
                assert vals[0] > 0, (name, a)
            if a == "L_B":
                assert vals[0] >= 1.0  # the module needs B <= L
        for a in ("h", "e"):
            if a in spec["axes"]:
                assert spec["axes"][a][0] == 0.0


def test_summary_is_consistent():
    doc = json.loads(SUMMARY.read_text(encoding="utf-8"))
    assert set(doc["tables"]) == set(mb.TABLES)
    total = 0
    for name, t in doc["tables"].items():
        base = math.prod(len(v) for v in mb.SPECS[name]["axes"].values())
        assert t["base"]["cells"] == base, name
        assert t["refined"]["cells"] == math.prod(t["refined"]["axes"].values()), name
        assert t["refined"]["cells"] <= mb.MAX_CELLS[name]
        assert t["refined"]["unexplained"] == 0
        total += t["refined"]["cells"]
    assert doc["cells_refined_total"] == total
    assert doc["violations_unexplained"] == 0
    assert doc["deckhand"]["max_rel_diff"] < 1e-12
    assert all(h["rel_diff"] < 1e-6 for h in doc["hand_checks"])


# --- Review round 2 -------------------------------------------------------

def _build_script():
    import importlib.util

    path = Path(__file__).resolve().parents[2] / "scripts" / "lookup" / "build_mudmat_table.py"
    spec = importlib.util.spec_from_file_location("build_mudmat_table", path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_lookup_refuses_a_fixed_input_with_another_value():
    # clay_footprint holds h = 0, e = 0 and V = 1,000 kN. With h = 0.2 the direct
    # call slides (H 200 kN > su A' = 20 x 2 x 4 = 160 kN) and gives capacity 0,
    # so returning the h = 0 node (1,133.904 kN, trusted) would be wrong.
    t = mb.build_table("clay_footprint", {"B": [2.0], "L_B": [2.0], "D": [1.0], "su": [20.0]},
                       refine=False)
    direct = _direct("clay_footprint", B=2.0, L_B=2.0, D=1.0, su=20.0)
    assert direct["vcap_kn"] == pytest.approx(1133.904368, rel=1e-8)
    slid = mb.cell(condition="undrained", B=2.0, L_B=2.0, D=1.0, su=20.0, V=1000.0, h=0.2,
                   e=0.0, gamma=6.0)
    assert slid["slides"] and slid["vcap_kn"] == 0.0 and slid["sliding_kn"] == 160.0
    with pytest.raises(ValueError, match="h is fixed at 0.0"):
        mb.lookup_capacity(t, ["vcap_kn"], B=2, L_B=2, D=1, su=20, h=0.2)
    with pytest.raises(ValueError, match="V is fixed at 1000.0"):
        mb.lookup_capacity(t, ["vcap_kn"], B=2, L_B=2, D=1, su=20, V=2000.0)
    with pytest.raises(ValueError, match="axis is fixed"):
        mb.lookup_capacity(t, ["vcap_kn"], B=2, L_B=2, D=1, su=20, axis="L")
    with pytest.raises(ValueError, match="neither swept inputs"):
        mb.lookup_capacity(t, ["vcap_kn"], B=2, L_B=2, D=1, su=20, H=200.0)
    with pytest.raises(ValueError, match="neither swept inputs"):
        mb.lookup_capacity(t, ["vcap_kn"], B=2, L_B=2, D=1, su=20, phi=30.0)
    with pytest.raises(ValueError, match="must be finite"):
        mb.lookup_capacity(t, ["vcap_kn"], B=2, L_B=2, D=1, su=20, h=math.nan)
    # A fixed input equal to the table's value, also as a NumPy integer, is accepted.
    ok = mb.lookup_capacity(t, ["vcap_kn"], B=2, L_B=2, D=1, su=20, h=0, e=0.0,
                            V=np.int32(1000), condition="undrained", axis="B")
    assert ok.values["vcap_kn"] == direct["vcap_kn"] and ok.trusted


NOT_REAL = [True, np.bool_(True), np.array(True), np.array([True]),
            np.array(True, dtype=object), np.array(False), np.array([2.0]),
            np.array(2.0, dtype=object), np.complex128(2 + 3j), complex(2, 0),
            np.timedelta64(2), np.datetime64("2026-01-01"), "2", None,
            # Masked (missing) NumPy values: .item() would drop the mask.
            np.ma.masked, np.ma.array([0.5, 2.0], mask=[False, True])[1],
            np.ma.array(2.0, mask=True), np.ma.array(2.0)]


@pytest.mark.parametrize("bad", NOT_REAL, ids=lambda b: f"{type(b).__name__}:{b!r}")
def test_inputs_that_are_not_real_numbers_are_refused(small, bad):
    from decimal import Decimal

    with pytest.raises(TypeError):
        _direct("clay_footprint", B=bad, L_B=2.0, D=1.0, su=20.0)
    with pytest.raises(TypeError):
        _direct("clay_footprint", B=1.0, L_B=2.0, D=0.5, su=bad)
    with pytest.raises(TypeError):
        mb.lookup_capacity(small["clay_footprint"], B=1.0, L_B=bad, D=0.5, su=20.0)
    with pytest.raises(TypeError):
        mb.lookup_capacity(small["clay_footprint"], ["vcap_kn"], su=bad, D=0.5, B=1.0, L_B=2.0)
    # A fixed input (h = 0 in clay_footprint) is refused the same way.
    with pytest.raises(TypeError):
        mb.lookup_capacity(small["clay_footprint"], B=1.0, L_B=2.0, D=0.5, su=20.0, h=bad)
    with pytest.raises(TypeError):
        mb.lookup_capacity(small["clay_footprint"], B=1.0, L_B=2.0, D=0.5, su=Decimal("20"))


def test_a_masked_value_is_refused_not_read_as_its_hidden_data(small):
    # r3 read a masked D as 0.0 (np.ma.masked) and returned the D = 0 capacity, trusted.
    t = small["clay_footprint"]
    missing_d = np.ma.array([0.5, 2.0], mask=[False, True])[1]
    with pytest.raises(TypeError):
        mb.lookup_capacity(t, ["vcap_kn"], su=20.0, D=missing_d, B=1.0, L_B=2.0)
    with pytest.raises(TypeError):
        mb.lookup_capacity(t, ["vcap_kn"], su=20.0, D=0.5, B=1.0, L_B=2.0,
                           h=np.ma.masked)
    for name in ("B", "L_B", "D", "V", "h", "e", "su"):
        kw = dict(condition="undrained", B=2.0, L_B=2.0, D=1.0, V=1000.0, h=0.0, e=0.0,
                  su=20.0)
        kw[name] = np.ma.array(kw[name], mask=True)
        with pytest.raises(TypeError):
            mb.cell(**kw)
    # An unmasked element of a masked array is a plain NumPy scalar and is accepted.
    present_d = np.ma.array([0.5, 2.0], mask=[False, True])[0]
    assert mb.lookup_capacity(t, ["vcap_kn"], su=20.0, D=present_d, B=1.0, L_B=2.0).trusted


def test_a_0d_real_array_is_its_value(small):
    t = small["clay_footprint"]
    a = mb.lookup_capacity(t, ["vcap_kn"], su=np.array(20.0), D=np.array(0.5, dtype=np.float32),
                           B=np.array(1, dtype=np.int32), L_B=2.0, h=np.array(0))
    b = mb.lookup_capacity(t, ["vcap_kn"], su=20.0, D=0.5, B=1.0, L_B=2.0)
    assert a.values == b.values and a.trusted
    assert _direct("clay_footprint", B=np.array(1.0), L_B=2, D=0.5, su=np.int32(20))[
        "vcap_kn"] == _direct("clay_footprint", B=1.0, L_B=2.0, D=0.5, su=20.0)["vcap_kn"]


@pytest.mark.parametrize("col", ["vcap_kn", "q_ult_kpa", "sliding_kn"])
@pytest.mark.parametrize("bad", [-1.0, math.nan, math.inf])
def test_row_check_refuses_negative_or_non_finite_outputs(col, bad):
    t = mb.build_table("clay_footprint", {"B": [2.0], "L_B": [2.0], "D": [1.0], "su": [20.0]},
                       refine=False)
    assert check(t, mb.invariants("clay_footprint")).ok
    t[0][col] = bad
    assert not check(t, mb.invariants("clay_footprint")).ok


def test_overturning_threshold_is_half_the_original_dimension():
    # Across B: B 1 m refuses e = 0.5 = B/2 only; e = 0.25 = B/4 (where B' = 0.5 and
    # e = B'/2) still has a capacity.
    quarter = _direct("clay_loads_B", B=1.0, L_B=1.0, su=20.0, V=100.0, h=0.0, e=0.25)
    assert not quarter["overturns"] and quarter["b_eff_m"] == 0.5 and quarter["vcap_kn"] > 0
    # Along L: L 2 m refuses e = 1.0 = L/2, not e = 0.999.
    near = _direct("clay_loads_L", B=1.0, L_B=2.0, su=20.0, V=100.0, h=0.0, e=0.999)
    assert not near["overturns"] and near["vcap_kn"] > 0
    edge = _direct("clay_loads_L", B=1.0, L_B=2.0, su=20.0, V=100.0, h=0.0, e=1.0)
    assert edge["overturns"] and math.isnan(edge["vcap_kn"])


def test_error_sample_leaves_out_a_sliding_corner():
    bs = _build_script()
    g = {"su": [20.0], "e": [0.0], "B": [2.0], "h": [0.0, 0.2], "L_B": [2.0], "V": [1000.0]}
    t = mb.build_table("clay_loads_B", g, refine=False)
    # h = 0.1: H 100 kN < su A' = 160 kN, so the direct call has a capacity, but the
    # h = 0.2 corner slides (200 > 160) and holds capacity 0.
    lr = mb.lookup_capacity(t, ["vcap_kn"], su=20, e=0, B=2, h=0.1, L_B=2, V=1000)
    q = _direct("clay_loads_B", su=20.0, e=0.0, B=2.0, h=0.1, L_B=2.0, V=1000.0)["vcap_kn"]
    assert q > 0 and math.isfinite(lr.values["vcap_kn"]) and "slides" in lr.flag_boundary
    assert not bs._comparable(lr, q)
    node = mb.lookup_capacity(t, ["vcap_kn"], su=20, e=0, B=2, h=0.0, L_B=2, V=1000)
    assert bs._comparable(node, node.values["vcap_kn"])


def test_breaks_counts_a_row_rule_failure_without_a_pair():
    bs = _build_script()
    t = mb.build_table("clay_footprint", {"B": [2.0, 5.0], "L_B": [2.0], "D": [1.0],
                                          "su": [20.0]}, refine=False)
    t[0]["utilisation"] = 0.0
    rep = check(t, mb.invariants("clay_footprint"))
    causes, worst = bs._breaks(t, rep)
    assert causes == {"finite and utilisation = V / capacity | None": 1} and worst is None


def test_deckhand_summary_skips_deep_cells_once_k_follows_arctan():
    bs = _build_script()
    doc = json.loads(DATA.read_text(encoding="utf-8"))
    rows = {(c["table"], tuple(sorted(c["inputs"].items()))): _direct(c["table"], **c["inputs"])
            for c in doc["cells"]}
    deep = sum(1 for r in rows.values() if r["deep_embedment"])
    assert deep >= 1
    res = bs._deckhand(rows)
    assert res["k_held_at_1"] == _k_held()
    assert res["max_rel_diff"] < 1e-12
    moved = sum(1 for c in doc["cells"] if bs._dc_hansen() and bs.recorded_dc_is_old(c)
                and bs.recorded_cohesion(c) > 0 and not rows[(c["table"], tuple(sorted(
                    c["inputs"].items())))]["deep_embedment"])
    if not _k_held():
        assert len(res["skipped"]) == deep + moved and len(res["cells"]) == 14 - deep - moved
        assert sum(s["reason"].startswith("D >= B'") for s in res["skipped"]) == deep
        assert sum(s["reason"].startswith("c' > 0") for s in res["skipped"]) == moved
