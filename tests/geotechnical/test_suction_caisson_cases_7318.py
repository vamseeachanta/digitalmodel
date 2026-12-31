"""Plain-skirt case matrix, DNV-RP-E303 (October 2005), Appendix A."""

import math
import runpy
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.geotechnical.anchor_cases import write_case_specs
from digitalmodel.geotechnical.suction_caisson_cases import (
    suction_caisson_case_matrix,
    write_suction_caisson_cases,
)

EXAMPLE = Path(__file__).resolve().parents[2] / "examples/geotechnical/suction_caisson_matrix.py"
SKIRT = dict(diameter_m=3, wall_thickness_m=0.03, skirt_length_m=10)
BASE = dict(caissons=[SKIRT], penetrations_m=[9.144], alphas=[0.5], water_depth_m=1000,
            submerged_unit_weight_kn_m3=6, nc_tip=7.5, nc_heave=6.2)


def matrix(**changes):
    return suction_caisson_case_matrix(**(BASE | changes))


def test_worked_matrix_and_yaml(tmp_path):
    cases = runpy.run_path(str(EXAMPLE))["worked_matrix"]()
    assert len(cases) == 2 * 3 * 3
    assert sum(c["result"]["pressure_limit_exceeded"] for c in cases) == 4
    assert all(not c["result"]["plug_reaches_lid"] for c in cases)
    paths = write_case_specs(cases, tmp_path)
    assert len(set(paths)) == 18
    assert [yaml.safe_load(path.read_text()) for path in paths] == cases
    assert cases[0]["method"]["source_id"] == "dnv_rp_e303"
    assert "A2.4" in cases[0]["method"]["locator"]
    assert "October 2005" in cases[0]["result"]["reference"]
    assert cases[0]["load_case"]["submerged_weight_kn"] == 0
    assert cases[0]["environment"]["water_depth_m"] == 1000
    assert "assumed" in cases[0]["materials"]["skirt"]
    assert cases[0]["result"]["installation_status"] == "not established"


def test_published_profile_and_hand_checks():
    # OTRC 6/06B171 (June 2006), Fig. 3. At 30 ft the wall mean is
    # 80 + 10*15 = 230 psf and the tip is 80 + 10*30 = 380 psf.
    small, large = matrix(caissons=[SKIRT, SKIRT | dict(diameter_m=5, wall_thickness_m=0.025)])
    soil = small["soil"]
    assert soil["su_mudline_kpa"]["row_id"] == "P30"
    assert soil["su_mudline_kpa"]["value"] == pytest.approx(80 * 0.047880259)
    assert soil["su_gradient_kpa_per_m"]["row_id"] == "P31"
    assert soil["su_gradient_kpa_per_m"]["value"] == pytest.approx(10 * 0.047880259 / 0.3048)
    assert soil["su_dss_avg_kpa"] == pytest.approx(230 * 0.047880259)
    assert soil["su_tip_avg_kpa"] == pytest.approx(380 * 0.047880259)

    # Independent arithmetic in examples/geotechnical/suction_caisson_matrix.py.
    a = small["result"]
    assert a["penetration_resistance_kn"] == pytest.approx(993.119355)
    assert a["required_underpressure_kpa"] == pytest.approx(146.290763)
    assert a["allowable_underpressure_kpa"] == pytest.approx(143.705920)
    assert a["pressure_margin_kpa"] == pytest.approx(-2.584842)
    assert a["plug_heave_m"] == pytest.approx(0.3770329)
    assert a["plug_clearance_m"] == pytest.approx(0.4789671)
    assert a["pressure_limit_exceeded"] is True
    assert a["installation_status"] == "screen failed"
    b = large["result"]
    assert b["penetration_resistance_kn"] == pytest.approx(1648.607195)
    assert b["required_underpressure_kpa"] == pytest.approx(85.667661)
    assert b["allowable_underpressure_kpa"] == pytest.approx(115.889959)
    assert b["pressure_margin_kpa"] == pytest.approx(30.222298)
    assert b["plug_heave_m"] == pytest.approx(0.18566024)
    assert b["pressure_limit_exceeded"] is False
    assert b["installation_status"] == "not established"


def test_small_exceedance_is_still_a_failure():
    # The margin is affine in alpha. Step just beyond its zero.
    left, right = matrix(alphas=[0.25, 0.5])
    lo, hi = [c["result"]["pressure_margin_kpa"] for c in (left, right)]
    limit = 0.25 + 0.25 * lo / (lo - hi)
    result = matrix(alphas=[limit + 1e-11])[0]["result"]
    assert -1e-8 < result["pressure_margin_kpa"] < 0
    assert result["pressure_limit_exceeded"] is True
    assert result["installation_status"] == "screen failed"


def test_plug_contact_fails_even_with_pressure_reserve():
    result = matrix(penetrations_m=[10], alphas=[0.25])[0]["result"]
    assert result["pressure_margin_kpa"] > 0
    assert result["plug_reaches_lid"] is True
    assert result["installation_status"] == "screen failed"


def test_exact_plug_contact_fails_with_pressure_reserve():
    # Full crane support, A2.4: z + heave = z * (5 / 4.95)^2 = 10 m.
    skirt = SKIRT | dict(diameter_m=5, wall_thickness_m=0.025)
    before, at, after = [case["result"] for case in matrix(
        caissons=[skirt], penetrations_m=[9.800999, 9.801, 9.801001])]
    assert before["plug_clearance_m"] > 0 and not before["plug_reaches_lid"]
    assert at["pressure_margin_kpa"] > 0
    assert at["plug_heave_m"] == pytest.approx(0.199)
    assert at["plug_clearance_m"] == 0
    assert at["plug_reaches_lid"] is True
    assert at["installation_status"] == "screen failed"
    assert after["plug_clearance_m"] < 0 and after["plug_reaches_lid"]


def test_lid_at_waterline_is_not_submerged():
    # The lid is 10 - 8.3 = 1.7 m above the mudline.
    assert matrix(penetrations_m=[8.3], water_depth_m=1.700001)
    with pytest.raises(ValueError, match="water_depth_m"):
        matrix(penetrations_m=[8.3], water_depth_m=1.7)
    with pytest.raises(ValueError, match="water_depth_m"):
        matrix(penetrations_m=[8.3], water_depth_m=1.699999)


@pytest.mark.parametrize("name", [*SKIRT, "penetrations_m", "alphas", "water_depth_m",
                                  "submerged_unit_weight_kn_m3", "nc_tip", "nc_heave"])
@pytest.mark.parametrize("bad", [math.nan, math.inf, None, True, np.bool_(False), "5",
                                 2j, 0, -1, 10**500])
def test_numeric_domains(name, bad):
    if name in SKIRT:
        changes = {"caissons": [SKIRT | {name: bad}]}
    elif name in ("penetrations_m", "alphas"):
        changes = {name: [bad]}
    else:
        changes = {name: bad}
    with pytest.raises(ValueError, match=name):
        matrix(**changes)


@pytest.mark.parametrize("name", ["caissons", "penetrations_m", "alphas"])
@pytest.mark.parametrize("bad", [None, True, "5", [], [None]])
def test_bad_axes(name, bad):
    with pytest.raises(ValueError):
        matrix(**{name: bad})


@pytest.mark.parametrize("changes", [
    dict(caissons=[SKIRT, SKIRT.copy()]), dict(alphas=[0.5, 0.5]),
    dict(caissons=[SKIRT | {"extra": 1}]), dict(caissons=[{"diameter_m": 3}]),
    dict(caissons=[SKIRT | dict(wall_thickness_m=1.5)]),
    dict(caissons=[SKIRT | dict(wall_thickness_m=1e-25)]),
    dict(penetrations_m=[10.01]), dict(water_depth_m=0.8),
    dict(alphas=[1 + 1e-12]), dict(nc_heave=6.2 - 1e-12), dict(nc_heave=9 + 1e-12),
    dict(nc_tip=1e308), dict(caissons=[SKIRT | dict(diameter_m=1e200, wall_thickness_m=1e198)]),
    dict(caissons=[SKIRT | dict(diameter_m=1e-200, wall_thickness_m=1e-202)]),
])
def test_invalid_geometry_limits_duplicates_and_numerical_range(changes):
    with pytest.raises(ValueError):
        matrix(**changes)


@pytest.mark.parametrize("name, other", [
    ("water_depth_m", 2000), ("submerged_unit_weight_kn_m3", 7), ("nc_tip", 9),
    ("nc_heave", 9), ("nc_heave", np.int32(9)),
])
def test_case_id_includes_every_independent_input(name, other):
    first, second = matrix()[0], matrix(**{name: other})[0]
    assert first["case_id"] != second["case_id"]
    assert first["result"] != second["result"] or name == "water_depth_m"


@pytest.mark.parametrize("writer", [write_case_specs, write_suction_caisson_cases])
def test_consecutive_writes_never_replace_an_earlier_screen(tmp_path, writer):
    failed = matrix(nc_heave=6.2)
    paths = writer(failed, tmp_path)
    assert failed[0]["result"]["pressure_margin_kpa"] == pytest.approx(-2.584842)
    other = matrix(nc_heave=9)
    assert other[0]["result"]["pressure_margin_kpa"] == pytest.approx(31.378221)
    assert len(writer(other, tmp_path) + paths) == 2
    before = {p.name: p.read_text() for p in tmp_path.iterdir()}
    with pytest.raises(ValueError, match="already exists"):
        writer(matrix(nc_heave=8) + failed, tmp_path)
    upper = [failed[0] | {"case_id": failed[0]["case_id"].upper()}]
    with pytest.raises(ValueError, match="already exists"):
        writer(upper, tmp_path)
    assert {p.name: p.read_text() for p in tmp_path.iterdir()} == before
    assert yaml.safe_load(paths[0].read_text()) == failed[0]


def test_example_refuses_an_existing_directory_of_cases(tmp_path):
    import subprocess
    import sys
    run = [sys.executable, str(EXAMPLE), str(tmp_path)]
    assert subprocess.run(run, capture_output=True).returncode == 0
    before = {p.name: p.read_text() for p in tmp_path.iterdir()}
    again = subprocess.run(run, capture_output=True, text=True)
    assert again.returncode != 0 and "already exists" in again.stderr
    assert {p.name: p.read_text() for p in tmp_path.iterdir()} == before


@pytest.mark.parametrize("bad", [None, True, 5, b"out"])
def test_writer_refuses_a_bad_directory(bad):
    with pytest.raises(ValueError, match="directory"):
        write_suction_caisson_cases(matrix(), bad)
