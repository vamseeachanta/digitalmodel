"""Equipment support load screen (#8061, item 1).

Hand checks using ASCE 7-16 ASD seismic combinations 2.4.5 (8) and (10)
(California HCAI OPM-0747, p. 4), assumed Eq. 13.3-1 to 13.3-3 and 2.4.1,
beam moments by statics, AISC 360-16 F2.1 with
Omega_b = 1.67 and Table B4.1b flange and web limits; ASCE 7-16 Eq. 26.10-1
and 29.4-1 for the wind force.
"""

import math
from datetime import datetime, timedelta
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.structural.equipment_support import (
    _shortlist,
    equipment_support_load_screen,
    wind_force_on_equipment,
)

CATALOG = Path(__file__).resolve().parents[2] / "data" / "aisc_shapes.yaml"
IN3 = 0.0254**3


def _base(**kw):
    args = dict(
        equipment_weight_kn=100.0, footprint_m=(2.0, 1.5), span_m=4.0, sds=1.0,
        importance_factor=1.0, wind_speed_ms=0.0, attachment_height_ratio=0.0,
        ap=1.0, rp=2.5, cg_height_m=1.0, catalog_path=CATALOG,
    )
    args.update(kw)
    return equipment_support_load_screen(**args)


def test_seismic_combination_governs_beam_moment():
    r = _base()
    # Fp = max(0.4*1*1*100/2.5, 0.3*1*1*100) = 30 kN (Eq. 13.3-3 assumed)
    assert r["seismic"]["fp_kn"] == pytest.approx(30.0)
    gov = r["governing"]
    assert gov["combination"] == "ASCE 7-16 2.4.5 (8): (1.0 + 0.14 SDS) D + 0.7 Eh"
    # per beam: 1.14*100/2 + 0.7*30*1.0/1.5 = 57 + 14 = 71 kN over a 2 m patch
    assert gov["beam_load_kn"] == pytest.approx(71.0)
    # M = P (2 L - a) / 8 = 71 * 6 / 8
    assert gov["beam_moment_knm"] == pytest.approx(53.25)
    assert gov["max_reaction_kn"] == pytest.approx(35.5)
    # Z_req = 1.67 * 53.25 kN m / 50 ksi
    fy_pa = 50.0 * 6.894757293168361e6
    assert r["beam"]["required_zx_in3"] == pytest.approx(1.67 * 53.25e3 / fy_pa / IN3)


def test_screen_identifies_assumed_code_readings():
    r = _base(wind_speed_ms=40.0, kz=1.0, kd=0.9, cf=1.3, projected_area_m2=3.0)
    basis = r["edition_basis"]["load_combinations"]
    assert "2.4.5 (8) and (10)" in basis
    assert "12.4.2.3" not in basis
    for key in ("seismic_force", "load_combinations", "beam", "wind"):
        assert "assumed" in r["edition_basis"][key]
    assert "assumed" in r["wind"]["edition_basis"]
    assert "assumed" in r["seismic"]["edition_basis"]


def test_screen_reports_wind_from_speed():
    r = _base(wind_speed_ms=40.0, kz=1.0, kd=0.9, cf=1.3, projected_area_m2=3.0)
    assert r["wind"]["force_kn"] == pytest.approx(2.927856, rel=1e-6)
    assert "wind speed" in r["notice"]
    assert "wind force are user inputs" not in r["notice"]


@pytest.mark.parametrize("field", ["bf", "tf", "d", "k_des", "tw", "Zx"])
@pytest.mark.parametrize("bad", [float("nan"), float("inf"), 0.0, -1.0, None])
def test_shortlist_requires_positive_finite_properties(tmp_path, field, bad):
    catalog = yaml.safe_load(CATALOG.read_text(encoding="utf-8"))
    catalog["shapes"]["W8x31"][field] = bad
    path = tmp_path / "shapes.yaml"
    path.write_text(yaml.safe_dump(catalog), encoding="utf-8")
    with pytest.raises((TypeError, ValueError), match=f"W8x31 {field}"):
        _base(catalog_path=path)


def test_shortlist_accepts_uppercase_designation(tmp_path):
    path = tmp_path / "shapes.yaml"
    path.write_text(CATALOG.read_text(encoding="utf-8").replace("W14x22:", "W14X22:"), encoding="utf-8")
    first = _base(catalog_path=path)["beam"]["shortlist"][0]
    assert first["designation"] == "W14x22"
    assert first["weight_lb_per_ft"] == 22
    assert first["utilisation"] == pytest.approx(15.7415 / 33.2, rel=1e-5)


def test_shortlist_is_compact_lightest_first():
    r = _base()
    names = [s["designation"] for s in r["beam"]["shortlist"]]
    assert names == ["W14x22", "W21x44", "W14x48"]
    # Assumed AISC 360-16 Table B4.1b case 10: bf/2tf <= 0.38 sqrt(E/Fy) = 9.15 at 50 ksi
    excluded = {s["designation"] for s in r["beam"]["noncompact_excluded"]}
    assert {"W14x90", "W12x65", "W8x31"} <= excluded


def test_overturning_uplift_by_statics():
    r = _base(cg_height_m=5.0)
    stab = min(r["combinations"], key=lambda row: row["min_reaction_kn"])
    assert stab["combination"] == "ASCE 7-16 2.4.5 (10): (0.6 - 0.14 SDS) D + 0.7 Eh"
    # light beam: (0.6 - 0.14) * 100 / 2 - 0.7 * 30 * 5 / 1.5 = 23 - 70 = -47 kN
    assert stab["light_beam_load_kn"] == pytest.approx(-47.0)
    assert stab["min_reaction_kn"] == pytest.approx(-23.5)
    assert r["uplift"] is True


@pytest.mark.parametrize("weight", [100.0, 1.9, 1e-12])
def test_uplift_changes_only_above_balance(weight):
    # (0.6 - 0.14*1.2)*100/2 = 21.6 kN. Transfer = 0.7*36*h/1.4 = 18*h.
    # A 1 µm change gives 9e-6 kN per end at 100 kN, scaling with weight.
    for height, reaction in [(1.2, 0.0), (1.199999, 9e-8 * weight), (1.200001, -9e-8 * weight)]:
        r = _base(equipment_weight_kn=weight, sds=1.2, footprint_m=(2, 1.4), cg_height_m=height)
        stab = min(r["combinations"], key=lambda row: row["min_reaction_kn"])
        assert stab["min_reaction_kn"] == pytest.approx(reaction, rel=1e-8, abs=0)
        assert stab["light_beam_load_kn"] == pytest.approx(2 * reaction, rel=1e-8, abs=0)
        assert r["uplift"] is (reaction < 0)


def test_last_adequate_shape_at_adjacent_weights():
    # M = W*(2*6 - 2)/16 = 0.625 W. AISC 360-16 F1, F2.1, 1 kip in =
    # 0.1129848290276167 kN m. Z = 1.67 M / (65 * 0.1129848290276167).
    # This demand and the next larger one round to the same float but straddle 581 in^3.
    weight = 4088.021143212402
    for w, passes in [(weight, True), (math.nextafter(weight, 0), True),
                      (math.nextafter(weight, math.inf), False)]:
        r = _base(equipment_weight_kn=w, span_m=6, sds=0, fy_ksi=65)
        beam = r["beam"]
        assert [s["designation"] for s in beam["shortlist"]] == (["W36x150"] if passes else [])
        assert any("no compact shape" in note for note in r["not_established"]) is not passes
        if w == weight:
            assert beam["required_zx_in3"] == 581.0
            assert beam["shortlist"][0]["utilisation"] == 1.0


def test_decimal_demand_compares_before_conversion_to_float():
    for demand in ("580.99999999999999", "581", "581.00000000000001"):
        rows = _shortlist(CATALOG, Decimal(demand), 65, 1)["shortlist"]
        assert [r["designation"] for r in rows] == (["W36x150"] if Decimal(demand) <= 581 else [])


@pytest.mark.parametrize("field, boundary, limit", [("d", 39.6, 75.2), ("bf", 5.32, 7.6)])
def test_compactness_includes_equality_only_up_to_limit(tmp_path, field, boundary, limit):
    # Synthetic AISC 360-16 Table B4.1b cases 15 and 10, sqrt(29000/72.5) = 20.
    # (39.6 - 2)/0.5 = 75.2 = 3.76*20. 5.32/(2*0.35) = 7.6 = 0.38*20.
    row = dict(d=30, k_des=1, tw=0.5, tf=0.5 if field == "d" else 0.35, bf=7.5, Zx=33.2)
    path = tmp_path / "shapes.yaml"
    part = "web" if field == "d" else "flange"
    for value in (boundary, math.nextafter(boundary, 0), math.nextafter(boundary, math.inf)):
        row[field] = value
        path.write_text(yaml.safe_dump({"shapes": {"W14x22": row}}))
        beam = _shortlist(path, 33.2, 72.5, 1)
        assert beam[f"{part}_limit"] == limit
        assert bool(beam["shortlist"]) is (value <= boundary)
        assert bool(beam["noncompact_excluded"]) is (value > boundary)
        if value == boundary:
            assert beam["shortlist"][0][f"{part}_ratio"] == limit


def test_wind_force_from_speed():
    # qz = 0.00256 Kz Kzt Kd Ke V^2 [psf, mph]; 0.613 V^2 in SI to 0.1 %
    w = wind_force_on_equipment(40.0, kz=1.0, kd=0.9, cf=1.3, projected_area_m2=3.0)
    q_si = w["qz_kpa"] * 1000.0 / (0.9 * 40.0**2)
    assert q_si == pytest.approx(0.613, rel=1e-3)
    assert w["force_kn"] == pytest.approx(w["qz_kpa"] * 0.85 * 1.3 * 3.0)


def test_wind_inputs_required_with_speed():
    with pytest.raises(ValueError, match="kz"):
        _base(wind_speed_ms=40.0)


def test_wind_combinations_added():
    r = _base(sds=0.0, wind_speed_ms=40.0, kz=1.0, kd=0.9, cf=1.3, projected_area_m2=3.0)
    names = [c["combination"] for c in r["combinations"]]
    assert any(n.startswith("ASCE 7-16 2.4.1 (5)") for n in names)
    assert r["seismic"] is None


def test_footprint_longer_than_span_rejected():
    with pytest.raises(ValueError, match="span"):
        _base(footprint_m=(5.0, 1.5))


@pytest.mark.parametrize("count", [0, -1, True, None, 1.5, "2"])
def test_invalid_shortlist_count_cannot_hide_capacity(count):
    # D only, P = 50 kN. M = 50(8 - 1)/8 = 43.75 kN m.
    with pytest.raises(ValueError, match="shortlist_count"):
        _base(sds=0, footprint_m=(1, 2), shortlist_count=count)


def test_one_shape_for_gravity_patch():
    beam = _base(sds=0, footprint_m=(1, 2), shortlist_count=1)["beam"]
    assert beam["required_zx_in3"] == pytest.approx(1.67 * 43750 / (50 * 6.894757293e6 * IN3))
    assert [s["zx_in3"] for s in beam["shortlist"]] == [33.2]


@pytest.mark.parametrize("name", ["W14", "W14xNaN", "W14x0", "W14x-2", "HSS4x4x1/2"])
def test_shortlist_requires_w_shape_weight(tmp_path, name):
    path = tmp_path / "shapes.yaml"
    path.write_text(CATALOG.read_text().replace("W14x22:", f"{name}:"))
    with pytest.raises(ValueError, match="designation"):
        _base(catalog_path=path)


@pytest.mark.parametrize("bad", [{"k_des": 7}, {"k_des": 0.2}, {"tw": 5}])
def test_shortlist_requires_physical_web(tmp_path, bad):
    # Clear depth 13.7 - 2(7) = -0.3 in cannot satisfy a compactness check.
    shapes = yaml.safe_load(CATALOG.read_text())["shapes"]
    shapes["W14x22"].update(bad)
    path = tmp_path / "shapes.yaml"
    path.write_text(yaml.safe_dump({"shapes": shapes}))
    with pytest.raises(ValueError, match="W14x22"):
        _base(catalog_path=path)


INVALID_NUMBERS = (
    True, np.bool_(True), np.ma.masked, np.ma.array(1, mask=True), float("nan"),
    float("inf"), None, timedelta(days=1), datetime(2026, 1, 1), np.timedelta64(1),
    np.datetime64("2026-01-01"), 1 + 0j, np.complex128(1), "1", "bad",
)


def test_screen_checks_inputs_even_when_hazards_are_inactive():
    fields = (
        "ap", "rp", "importance_factor", "kz", "kd", "cf", "projected_area_m2", "kzt",
        "ke", "gust_factor", "equipment_weight_kn", "span_m", "sds", "wind_speed_ms",
        "attachment_height_ratio", "cg_height_m", "fy_ksi", "shortlist_count",
    )
    for field in fields:
        for bad in INVALID_NUMBERS:
            with pytest.raises((ValueError, TypeError), match=field):
                _base(**{"sds": 0, field: bad})
    with pytest.raises(ValueError, match="importance_factor"):
        _base(sds=0, importance_factor=1.25)
    for bad in (True, np.bool_(True), 1, np.int64(1), np.ma.masked, None, "", "   ", "bad\0name"):
        with pytest.raises((TypeError, ValueError), match="catalog_path"):
            _base(catalog_path=bad)


def test_footprint_requires_two_positive_real_entries():
    for bad in (*INVALID_NUMBERS, 0, -1):
        for dims in ((bad, 1.5), (2, bad)):
            with pytest.raises(ValueError, match="footprint_m"):
                _base(footprint_m=dims)
    for dims in (None, (), (2,), (2, 1, 1), [[2, 1]], np.ma.array([2, 1], mask=[0, 1])):
        with pytest.raises(ValueError, match="footprint_m"):
            _base(footprint_m=dims)


def test_shortlist_validates_demand_yield_and_count():
    for bad in (*INVALID_NUMBERS, -1):
        with pytest.raises((ValueError, TypeError), match="z_req_in3"):
            _shortlist(CATALOG, bad, 50, 1)
        with pytest.raises((ValueError, TypeError), match="fy_ksi"):
            _shortlist(CATALOG, 0, bad, 1)
        with pytest.raises(ValueError, match="shortlist_count"):
            _shortlist(CATALOG, 0, 50, bad)
    with pytest.raises(ValueError, match="fy_ksi"):
        _shortlist(CATALOG, 0, 0, 1)


def test_catalogue_cannot_omit_a_whole_property_column(tmp_path):
    catalog = yaml.safe_load(CATALOG.read_text())
    for row in catalog["shapes"].values():
        del row["Zx"]
    path = tmp_path / "shapes.yaml"
    path.write_text(yaml.safe_dump(catalog))
    with pytest.raises((ValueError, TypeError), match="Zx"):
        _base(catalog_path=path)


def test_numpy_integers_give_the_same_beam_screen():
    wind = dict(wind_speed_ms=40, kz=1, kd=1, cf=1, projected_area_m2=3)
    actual = _base(
        equipment_weight_kn=np.int64(100), footprint_m=np.array([2, 1], dtype=np.int32),
        span_m=np.uint32(4), sds=np.int16(1), importance_factor=np.uint8(1),
        attachment_height_ratio=np.int32(0), ap=np.int64(1), rp=np.int32(3),
        cg_height_m=np.uint64(1), fy_ksi=np.int32(50), shortlist_count=np.int64(1),
        kzt=np.int32(1), ke=np.int32(1), gust_factor=np.uint8(1),
        **{key: np.uint32(value) for key, value in wind.items()},
    )
    assert actual == _base(footprint_m=(2, 1), rp=3, shortlist_count=1, gust_factor=1, **wind)
