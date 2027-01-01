# ABOUTME: Tests for the uniform FFS query router + indexed lookup
# ABOUTME: (ffs_lookup.py): routing, index round-trip, monotonicity, IO.
"""Tests for digitalmodel.asset_integrity.ffs_lookup."""

import importlib.util
import itertools
import json
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.ffs_lookup import (
    KEY_FORMAT,
    barlow_maop_psi,
    build_lookup,
    evaluate_query,
    query_index,
    record_from_assessment,
    signature,
    write_lookup,
)


# --- router ----------------------------------------------------------------
@pytest.mark.parametrize("method, metric_name", [
    ("b31g", "safe_pressure_psi"),
    ("modified_b31g", "safe_pressure_psi"),
    ("rstreng", "safe_pressure_psi"),
    ("dnv_f101", "allowable_pressure_psi"),
])
def test_pipe_router_methods(method, metric_name):
    r = evaluate_query(
        "pipe_corroded_strength", method=method, grade="X52",
        D_in=20.0, t_in=0.5, d_in=0.15, L_in=6.0, maop_psi=900.0,
    )
    assert r["domain"] == "pipe_corroded_strength"
    assert r["metric_name"] == metric_name
    assert r["metric"] > 0
    assert isinstance(r["acceptable"], bool)
    assert r["verdict"] in ("ACCEPTABLE", "UNACCEPTABLE")


@pytest.mark.parametrize("method, safe_psi", [
    # X52 (SMYS 52,000 psi), D 20 in, t 0.5 in, d 0.15 in (d/t 0.3), L 6 in,
    # z = L^2/(D t) = 3.6, safety factor 1.39 (ORNL Pub126720 eqs. 8, 10, 12;
    # PHMSA corrosion-assessment report).
    # B31G: M = sqrt(1 + 0.8 z) = 1.96977; flow stress 1.1 SMYS; area 2/3 d L:
    # Pf = 1.1 x 52,000 x (2 t / D) x (1 - 0.2) / (1 - 0.2 / M) = 2546.56 psi,
    # safe = 2546.56 / 1.39 = 1832.06 psi.
    ("b31g", 1832.06),
    # Modified B31G: M = sqrt(1 + 0.6275 z - 0.003375 z^2) = 1.79311; flow stress
    # SMYS + 10,000 psi; area 0.85 d L:
    # Pf = 62,000 x 0.05 x (1 - 0.255) / (1 - 0.255 / M) = 2692.39 psi, safe = 1936.97 psi.
    ("modified_b31g", 1936.97),
])
def test_pipe_router_b31g_hand_values(method, safe_psi):
    # The checks above hold for any positive pressure, so they could not tell
    # the two B31G methods apart.
    r = evaluate_query(
        "pipe_corroded_strength", method=method, grade="X52",
        D_in=20.0, t_in=0.5, d_in=0.15, L_in=6.0, maop_psi=900.0,
    )
    assert r["metric"] == pytest.approx(safe_psi, rel=1e-5)
    assert r["acceptable"] is True  # 900 psi MAOP is below the safe pressure


def test_plate_router():
    r = evaluate_query(
        "plate_metal_loss", grade="AH36", length_mm=2400.0, width_mm=800.0,
        thickness_mm=16.0, sigma_x_mpa=150.0, metal_loss_mm=2.0,
    )
    assert r["domain"] == "plate_metal_loss"
    assert r["metric_name"] == "utilization"
    assert r["metric"] > 0
    assert "capacity_retained_frac" in r


def test_unknown_domain_and_method_raise():
    with pytest.raises(ValueError):
        evaluate_query("nope", x=1)
    with pytest.raises(ValueError):
        evaluate_query("pipe_corroded_strength", method="bogus", grade="X52",
                       D_in=20.0, t_in=0.5, d_in=0.1, L_in=4.0, maop_psi=900.0)


# --- physics sanity (monotonicity) ----------------------------------------
def test_deeper_defect_lowers_safe_pressure():
    base = dict(method="modified_b31g", grade="X52", D_in=20.0, t_in=0.5,
                L_in=6.0, maop_psi=900.0)
    shallow = evaluate_query("pipe_corroded_strength", d_in=0.10, **base)["metric"]
    deep = evaluate_query("pipe_corroded_strength", d_in=0.30, **base)["metric"]
    assert deep < shallow


def test_more_metal_loss_raises_plate_utilisation():
    base = dict(grade="AH36", length_mm=2400.0, width_mm=800.0,
                thickness_mm=16.0, sigma_x_mpa=150.0)
    low = evaluate_query("plate_metal_loss", metal_loss_mm=1.0, **base)["metric"]
    high = evaluate_query("plate_metal_loss", metal_loss_mm=4.0, **base)["metric"]
    assert high > low


def test_barlow_maop():
    # 0.72 * 2 * 52000 * 0.5 / 20 = 1872 psi
    assert barlow_maop_psi(20.0, 0.5, 52000.0) == pytest.approx(1872.0, rel=1e-6)


# --- index round-trip ------------------------------------------------------
def test_index_round_trip():
    recs = [
        evaluate_query("pipe_corroded_strength", method="modified_b31g",
                       grade="X52", D_in=20.0, t_in=0.5, d_in=d, L_in=6.0,
                       maop_psi=900.0)
        for d in (0.10, 0.20, 0.30)
    ]
    lookup = build_lookup(recs)
    assert lookup["meta"]["n_records"] == 3
    hit = query_index(lookup, "pipe_corroded_strength", method="modified_b31g",
                      grade="X52", D_in=20.0, t_in=0.5, d_in=0.20, L_in=6.0,
                      maop_psi=900.0)  # #3279 A49: demand is part of the key
    assert hit is not None
    # matches the record's metric
    rec = next(r for r in recs if r["inputs"]["d_in"] == 0.20)
    assert hit["metric"] == pytest.approx(rec["metric"])


def test_query_index_miss_returns_none():
    lookup = build_lookup([evaluate_query(
        "plate_metal_loss", grade="AH36", length_mm=2400.0, width_mm=800.0,
        thickness_mm=16.0, sigma_x_mpa=150.0, metal_loss_mm=2.0)])
    assert query_index(lookup, "plate_metal_loss", grade="EH40",
                       length_mm=2400.0, width_mm=800.0, thickness_mm=16.0,
                       sigma_x_mpa=150.0, metal_loss_mm=2.0) is None


def test_query_index_rejects_lookup_with_other_key_format():
    lookup = build_lookup([evaluate_query(
        "plate_metal_loss", grade="AH36", length_mm=2400.0, width_mm=800.0,
        thickness_mm=16.0, sigma_x_mpa=150.0, metal_loss_mm=2.0)])
    assert lookup["meta"]["key_format"] == KEY_FORMAT
    q = dict(grade="AH36", length_mm=2400.0, width_mm=800.0, thickness_mm=16.0,
             sigma_x_mpa=150.0, metal_loss_mm=2.0)
    assert query_index(lookup, "plate_metal_loss", **q) is not None
    stale = dict(lookup, meta={k: v for k, v in lookup["meta"].items()
                               if k != "key_format"})
    with pytest.raises(ValueError, match="key format"):
        query_index(stale, "plate_metal_loss", **q)
    with pytest.raises(ValueError, match="rebuild"):
        query_index(dict(lookup, meta=dict(lookup["meta"], key_format="old")),
                    "plate_metal_loss", **q)


# --- committed demo artifact ----------------------------------------------
_DEMO_DIR = (Path(__file__).resolve().parents[2]
             / "examples" / "demos" / "asset_integrity")


def _load_builder():
    spec = importlib.util.spec_from_file_location(
        "ffs_lookup_build", _DEMO_DIR / "ffs_lookup_build.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_committed_ffs_results_answers_builder_grid():
    """The committed lookup is current: every builder grid point is a hit."""
    b = _load_builder()
    lookup = json.loads((_DEMO_DIR / "output" / "ffs_results.json")
                        .read_text(encoding="utf-8"))
    assert lookup["meta"]["key_format"] == KEY_FORMAT
    queries = [
        ("pipe_corroded_strength",
         dict(method=m, grade=g, D_in=b.PIPE_D_IN, t_in=b.PIPE_T_IN,
              d_in=round(f * b.PIPE_T_IN, 4), L_in=L))
        for m, g, f, L in itertools.product(
            b.PIPE_METHODS, b.PIPE_GRADES, b.PIPE_DEPTH_FRAC, b.PIPE_LENGTHS_IN)
    ] + [
        ("plate_metal_loss",
         dict(grade=g, length_mm=b.PLATE_L, width_mm=b.PLATE_W, thickness_mm=t,
              sigma_x_mpa=sx, metal_loss_mm=loss))
        for g, t, sx, loss in itertools.product(
            b.PLATE_GRADES, b.PLATE_THICK_MM, b.PLATE_SIGMA_X, b.PLATE_METAL_LOSS)
    ]
    assert len(queries) == len(lookup["index"]) == lookup["meta"]["n_records"]
    for domain, q in queries:
        hit = query_index(lookup, domain, **q)
        assert hit is not None, (domain, q)
    # A representative hit agrees with a fresh evaluation of the same scenario.
    domain, q = queries[0]
    fresh = evaluate_query(domain, **q)
    hit = query_index(lookup, domain, **q)
    assert hit["verdict"] == fresh["verdict"]
    assert hit["metric"] == pytest.approx(fresh["metric"])


# --- IO --------------------------------------------------------------------
def test_write_lookup(tmp_path):
    recs = [evaluate_query("pipe_corroded_strength", method="b31g", grade="X52",
                           D_in=20.0, t_in=0.5, d_in=0.15, L_in=6.0, maop_psi=900.0)]
    lookup = build_lookup(recs)
    paths = write_lookup(lookup, tmp_path)
    d = json.loads(open(paths["json"], encoding="utf-8").read())
    assert set(d.keys()) >= {"meta", "lookup", "index"}
    assert len(d["index"]) == 1
    df = pd.read_csv(paths["csv"])
    assert len(df) == 1 and "verdict" in df.columns


# --- coordinator bridge ----------------------------------------------------
def test_record_from_assessment():
    from digitalmodel.asset_integrity.assessment import FFSComponent, assess_component
    comp = FFSComponent(component_id="L-9", design_code="B31.8",
                        nominal_od_in=12.75, nominal_wt_in=0.5,
                        design_pressure_psi=1000.0, smys_psi=52000.0)
    res = assess_component(comp, pd.DataFrame([[0.47] * 5 for _ in range(5)]))
    rec = record_from_assessment(res)
    assert rec["key"] == "component|L-9"
    assert rec["metric_name"] == "rsf"
    assert isinstance(rec["acceptable"], bool)


_PIPE = dict(method="b31g", grade="X52", D_in=20, t_in=0.5, d_in=0.15,
             L_in=6, maop_psi=1500)
_PLATE = dict(grade="AH36", length_mm=2400, width_mm=800, thickness_mm=16,
              sigma_x_mpa=150, metal_loss_mm=2)


def test_pipe_length_square_does_not_wrap():
    # B31G long flaw: 16²/(20*0.5)=25.6 > 20, remaining fraction 1-0.3/0.5.
    case = dict(_PIPE, L_in=np.uint8(16), d_in=0.3)
    record = evaluate_query("pipe_corroded_strength", **case)
    assert record["metric"] == pytest.approx(2 * 1.1 * 52000 * 0.5 / 20 * 0.4 / 1.39)
    assert record["verdict"] == "UNACCEPTABLE"


def test_plate_loss_cannot_wrap_to_a_thicker_plate():
    # Remaining wall = 16 - 17 = -1 mm. No section remains to buckle.
    case = dict(_PLATE, thickness_mm=np.uint16(16), metal_loss_mm=np.uint16(17))
    with pytest.raises(ValueError, match="remaining thickness"):
        evaluate_query("plate_metal_loss", **case)


@pytest.mark.parametrize("diameter", [1.0, 0.8])
def test_pressure_requires_open_bore(diameter):
    # ID = OD - 2 * 0.5 in, with and without a supplied demand.
    with pytest.raises(ValueError, match="D_in"):
        barlow_maop_psi(diameter, 0.5, 52000)
    with pytest.raises(ValueError, match="D_in"):
        evaluate_query("pipe_corroded_strength", **dict(_PIPE, D_in=diameter))


@pytest.mark.parametrize("factor", [-1, 0, "1.39", 2.5])
def test_part_b_cannot_silently_ignore_a_safety_factor(factor):
    # The router uses fixed Part B factors, 0.9 * 0.72 = 0.648.
    case = dict(_PIPE, method="dnv")
    record = evaluate_query("pipe_corroded_strength", **case)
    assert record["total_usage_factor"] == pytest.approx(0.648)
    with pytest.raises(ValueError, match="safety_factor"):
        evaluate_query("pipe_corroded_strength", **case, safety_factor=factor)


@pytest.mark.parametrize("domain,case,field,bad", [
    ("plate_metal_loss", _PLATE, "sigma_x_mpa", "150.0"),
    ("pipe_corroded_strength", dict(_PIPE, maop_psi=1), "maop_psi", True),
])
def test_cached_pass_requires_numeric_inputs(domain, case, field, bad):
    lookup = build_lookup([evaluate_query(domain, **case)])
    assert query_index(lookup, domain, **case)["acceptable"]
    with pytest.raises(ValueError, match=field):
        query_index(lookup, domain, **{**case, field: bad})


def test_unknown_demand_cannot_select_a_lower_default():
    domain = "pipe_corroded_strength"
    case = dict(_PIPE, d_in=0.1, L_in=2, maop_psi=None)
    record = evaluate_query(domain, **case)
    assert record["maop_psi"] == 1872  # 0.72 * 2 * 52000 * 0.5 / 20
    assert 1872 < record["metric"] < 3000
    with pytest.raises(ValueError, match="maop"):
        query_index(build_lookup([record]), domain, **case, maop=3000)


@pytest.mark.parametrize("domain,case,field,bad", [
    ("pipe_corroded_strength", _PIPE, "method", None),
    ("pipe_corroded_strength", _PIPE, "grade", ""),
    ("plate_metal_loss", _PLATE, "grade", None),
])
def test_invalid_ffs_selector(domain, case, field, bad):
    with pytest.raises(ValueError, match=field):
        evaluate_query(domain, **{**case, field: bad})


@pytest.mark.parametrize("stress", [0, 150])
def test_plate_decimal_losses_consume_full_wall(stress):
    # 10.000 - 9.700 - 0.300 = 0.000 mm. No section remains at any load.
    case = dict(_PLATE, thickness_mm=10, metal_loss_mm=9.7, fca_mm=0.3,
                sigma_x_mpa=stress)
    with pytest.raises(ValueError, match="remaining thickness"):
        evaluate_query("plate_metal_loss", **case)


@pytest.mark.parametrize("stress,expected", [(0.005, 2.65146795565e-5), (188.58, 1.00002765415)])
def test_plate_index_preserves_utilization(stress, expected):
    # Simply supported AH36, aspect ratio 3. Euler plate stress
    # 4*pi²*206000/(12*(1-0.3²))*(14/800)² = 228.076435 MPa.
    # Johnson-Ostenfeld gives 355*(1-355/(4*228.076435)) = 216.861003 MPa.
    # Utilization = stress * 1.15 / 216.861003.
    case = dict(_PLATE, sigma_x_mpa=stress)
    record = evaluate_query("plate_metal_loss", **case)
    hit = query_index(build_lookup([record]), "plate_metal_loss", **case)
    assert hit["metric"] == pytest.approx(expected, rel=1e-9)
    assert hit["acceptable"] is (expected <= 1)


def test_plate_lookup_preserves_small_positive_ligament_and_capacity():
    # AH36 as above. At 16.000 mm, Euler stress 297.895752 MPa gives
    # Johnson-Ostenfeld stress 249.237330 MPa. At 16 - 15.9746 = 0.0254 mm
    # the elastic ratio is 297.895752*(0.0254/16)² / 249.237330.
    record = evaluate_query("plate_metal_loss", **dict(_PLATE, metal_loss_mm=15.9746))
    assert record["capacity_retained_frac"] == pytest.approx(3.01216451e-6)
    assert record["remaining_thickness_mm"] == pytest.approx(0.0254)
