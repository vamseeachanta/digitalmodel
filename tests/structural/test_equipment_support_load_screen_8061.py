"""Equipment support load screen (#8061, item 1).

Hand checks using assumed readings of ASCE 7-16 Eq. 13.3-1 to 13.3-3 and the ASD combinations of
2.4.1 and 12.4.2.3; beam moments by statics; AISC 360-16 F2.1 with
Omega_b = 1.67 and Table B4.1b flange and web limits; ASCE 7-16 Eq. 26.10-1
and 29.4-1 for the wind force.
"""

from pathlib import Path

import pytest
import yaml

from digitalmodel.structural.equipment_support import (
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
    assert gov["combination"].startswith("ASCE 7-16 12.4.2.3 (5)")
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
    stab = next(c for c in r["combinations"] if c["combination"].startswith("ASCE 7-16 12.4.2.3 (8)"))
    # light beam: (0.6 - 0.14) * 100 / 2 - 0.7 * 30 * 5 / 1.5 = 23 - 70 = -47 kN
    assert stab["light_beam_load_kn"] == pytest.approx(-47.0)
    assert stab["min_reaction_kn"] == pytest.approx(-23.5)
    assert r["uplift"] is True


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
