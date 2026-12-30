# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Ranked-table and validity-boundary contracts."""

import importlib
import json

import pytest


def workflow():
    assert importlib.util.find_spec("digitalmodel.riser_configuration_screen.workflow") is not None
    return importlib.import_module("digitalmodel.riser_configuration_screen.workflow")


def settings(kind="SCR"):
    return {
        "riser_type": kind, "water_depth_m": 1500.0,
        "submerged_weight_n_m": 1000.0, "grounded_length_m": 500.0,
        "offsets_m": [-50.0, 0.0, 50.0],
        "pipe": {"outer_diameter_m": 0.3, "wall_thickness_m": 0.025,
                 "youngs_modulus_pa": 2.07e11, "yield_strength_pa": 4.5e8,
                 "internal_pressure_pa": 0.0, "external_pressure_pa": 0.0},
        "constraints": {"max_top_tension_n": 1e7, "min_bend_radius_m": 1.0,
                        "min_hog_clearance_m": 1.0, "max_static_utilisation": 10.0},
        "axes": {"hangoff_angle_deg": [8.0, 20.0]},
        "provisional": True,
    }


def test_two_configuration_ranking():
    result = workflow().screen(settings())
    assert [row["configuration"]["hangoff_angle_deg"] for row in result["ranked_candidates"]] == [20.0, 8.0]
    assert result["ranked_candidates"][0]["curvature_range_per_m"] < result["ranked_candidates"][1]["curvature_range_per_m"]


def test_violation_is_retained_with_margin():
    data = settings("SLWR")
    data["axes"] = {"hangoff_angle_deg": [10.0], "buoyancy_factor": [0.5, 2.0],
                    "sag_fraction": [0.1], "hog_fraction": [0.4]}
    result = workflow().screen(data)
    assert len(result["ranked_candidates"]) == 2
    bad = next(row for row in result["ranked_candidates"] if not row["feasible"])
    assert bad["constraints"]["net_buoyancy"]["margin"] == -0.5
    assert bad["curvature_range_per_m"] is None
    assert len(result["solver_candidates"]) == 1


def test_tables_keep_screen_boundary(tmp_path):
    cfg = {"riser_configuration_screen": settings(), "Analysis": {"result_folder": str(tmp_path)}}
    workflow().router(cfg)
    result = json.loads((tmp_path / "ranked_candidates.json").read_text())
    assert result["tier"] == "SCREEN"
    assert "not computed" in result["fatigue_statement"]
    assert result["provisional"] is True
    assert len(result["solver_candidates"]) == 2
    csv = (tmp_path / "ranked_candidates.csv").read_text()
    assert "SCREEN" in csv and "not computed" in csv
    assert "constraints" in csv
    assert result["selection_rule"]


def test_zero_excursion_flat_objective_stops():
    data = settings()
    data["offsets_m"] = [0.0]
    with pytest.raises(ValueError, match="flat"):
        workflow().screen(data)


@pytest.mark.parametrize("value", [float("nan"), float("inf"), -1.0])
def test_nonfinite_or_negative_depth_is_rejected(value):
    data = settings()
    data["water_depth_m"] = value
    with pytest.raises(ValueError, match="water_depth"):
        workflow().screen(data)


def test_cli_avoids_licensed_interface(tmp_path):
    import subprocess
    import sys
    import yaml
    cfg = {"basename": "riser_configuration_screen", "riser_configuration_screen": settings(),
           "Analysis": {"result_folder": str(tmp_path / "output")}}
    source = tmp_path / "input.yml"
    source.write_text(yaml.safe_dump(cfg))
    script = """
import runpy, sys

def guard(event, arguments):
    if event == 'import' and arguments[0].startswith('OrcFxAPI'):
        raise AssertionError('licensed interface import attempted')
sys.addaudithook(guard)
sys.argv = ['digitalmodel', sys.argv[1]]
runpy.run_module('digitalmodel', run_name='__main__')
"""
    result = subprocess.run([sys.executable, "-c", script, str(source)], capture_output=True, text=True)
    assert result.returncode == 0, result.stderr
    assert (tmp_path / "output" / "ranked_candidates.json").exists()


def test_neutral_buoyancy_is_reported_as_a_violation():
    data = settings("SLWR")
    data["axes"] = {"hangoff_angle_deg": [10.0], "buoyancy_factor": [1.0],
                    "sag_fraction": [0.1], "hog_fraction": [0.4]}
    row = workflow().screen(data)["ranked_candidates"][0]
    assert row["constraints"]["net_buoyancy"]["status"] == "violation"
    assert row["constraints"]["net_buoyancy"]["margin"] == 0.0


def test_static_utilisation_includes_touchdown_bending():
    import math
    data = settings()
    data["axes"]["hangoff_angle_deg"] = [8.0]
    data["offsets_m"] = [0.0]
    row = workflow().screen(data)["ranked_candidates"][0]["offset_results"][0]
    pipe = data["pipe"]
    diameter, thickness = pipe["outer_diameter_m"], pipe["wall_thickness_m"]
    area = math.pi * (diameter**2 - (diameter - 2 * thickness)**2) / 4
    axial = row["horizontal_tension_n"] / area
    bending = pipe["youngs_modulus_pa"] * diameter * row["touchdown_curvature_per_m"] / 2
    expected_touchdown = (axial + bending) / pipe["yield_strength_pa"]
    assert row["static_von_mises_utilisation"] >= expected_touchdown * (1 - 1e-7)


def test_equal_hog_and_sag_is_reported_as_violation():
    data = settings("SLWR")
    data["axes"] = {"hangoff_angle_deg": [10.0], "buoyancy_factor": [2.0],
                    "sag_fraction": [0.1], "hog_fraction": [0.1]}
    check = workflow().screen(data)["ranked_candidates"][0]["constraints"]["hog_above_sag"]
    assert check["status"] == "violation"
    assert check["margin"] == 0.0


def test_constraint_margin_units_are_explicit():
    checks = workflow().screen(settings())["ranked_candidates"][0]["constraints"]
    assert checks["top_tension_n"].get("unit") == "N"
    assert checks["bend_radius_m"].get("unit") == "m"
    assert checks["static_von_mises_utilisation"].get("unit") == "1"


def test_csv_preserves_provisional_synthetic_basis(tmp_path):
    import csv
    data = settings()
    data["data_basis"] = "synthetic assumptions for software qualification"
    data["criteria_revision"] = "synthetic-screen-1"
    workflow().router({"riser_configuration_screen": data,
                       "Analysis": {"result_folder": str(tmp_path)}})
    with (tmp_path / "ranked_candidates.csv").open() as stream:
        row = next(csv.DictReader(stream))
    assert row.get("provisional") == "True"
    assert row.get("data_basis") == data["data_basis"]
    assert row.get("criteria_revision") == data["criteria_revision"]


def test_static_utilisation_with_pressure_matches_hand_stress():
    """One straight station: H = 3000 kN, V = 4000 kN gives T_eff = 5000 kN.

    OD 0.30 m, wall 0.025 m: Ai = pi*0.25**2/4, Ao = pi*0.30**2/4, steel area Ao - Ai.
    Wall force = T_eff + pi*Ai - pe*Ao (Sparks 1984). Shift axial stress by pe
    to match the hoop reference (pi - pe)*OD/(2t). The resulting
    von Mises = sqrt(a**2 - a*h + h**2) (Barlow membrane stress). Curvature w*H/T**2
    = 1000*3e6/25e12 = 1.2e-4 1/m, so the outer fibre adds +/- E*OD*k/2 = 3.726 MPa.
    """
    import math
    pipe = {**settings()["pipe"], "internal_pressure_pa": 30e6, "external_pressure_pa": 10e6}
    row = {"horizontal_tension_n": 3.0e6, "top_tension_n": 5.0e6, "shape": [[0.0, 0.0, 0.0]],
           "buoyed_start_m": None, "buoyed_length_m": 0.0}
    inner, outer = math.pi * 0.25**2 / 4, math.pi * 0.30**2 / 4
    wall = (5.0e6 + 30e6 * inner - 10e6 * outer) / (outer - inner)
    hoop = 20e6 * 0.30 / 0.05
    fibres = [wall + 10e6 + sign * 3.726e6 for sign in (-1, 1)]
    expected = max(math.sqrt(a**2 - a * hoop + hoop**2) for a in fibres) / 4.5e8
    assert workflow()._utilisation(pipe, {"submerged_weight_n_m": 1000.0}, row) == pytest.approx(
        expected, rel=1e-12)


@pytest.mark.parametrize("path, value, message", [
    (("riser_type",), "TTR", "SCR or SLWR"),
    (("offsets_m",), [], "offsets_m"),
    (("offsets_m",), "100", "offsets_m"),
    (("axes", "hangoff_angle_deg"), "15", "grid values"),
    (("pipe", "youngs_modulus_pa"), True, "youngs_modulus_pa"),
    (("water_depth_m",), None, "water_depth_m"),
    (("offsets_m",), [None], "offsets_m"),
    (("offsets_m",), [float("nan")], "offsets_m"),
    (("offsets_m",), [{"x_m": 1.0}], "x_m and y_m"),
    (("axes",), {"buoyancy_factor": [2.0]}, "axes do not match"),
    (("axes", "hangoff_angle_deg"), [], "grid values"),
    (("axes", "hangoff_angle_deg"), [float("inf")], "grid values"),
    (("pipe", "yield_strength_pa"), 0.0, "yield_strength_pa"),
    (("pipe", "wall_thickness_m"), 0.15, "positive bore"),
    (("pipe", "internal_pressure_pa"), -1.0, "internal_pressure_pa"),
    (("constraints", "min_bend_radius_m"), 0.0, "min_bend_radius_m"),
])
def test_invalid_settings_stop_before_any_solve(path, value, message):
    data = settings()
    target = data
    for key in path[:-1]:
        target = target[key]
    target[path[-1]] = value
    with pytest.raises(ValueError, match=message):
        workflow().screen(data)


def test_hydrostatic_invariance():
    data = settings()
    data.update(axes={"hangoff_angle_deg": [4]}, offsets_m=[0])
    data["constraints"]["max_static_utilisation"] = 0.8
    for pressure in (0, 15e6):
        data["pipe"].update(wall_thickness_m=0.012, yield_strength_pa=355e6,
                            internal_pressure_pa=pressure, external_pressure_pa=pressure)
        row = workflow().screen(data)["ranked_candidates"][0]
        # H/A + E*D/(2R) at R = 1500 sin(4 deg)/(1-sin(4 deg)).
        assert row["offset_results"][0]["static_von_mises_utilisation"] == pytest.approx(0.806779)
        assert not row["feasible"]


def test_emerged_hog():
    data = settings("SLWR")
    data.update(axes={"hangoff_angle_deg": [10], "buoyancy_factor": [2],
                      "sag_fraction": [0.1], "hog_fraction": [1.05]}, offsets_m=[0])
    assert not workflow().screen(data)["ranked_candidates"][0]["feasible"]


def test_quoted_negative_bore():
    data = settings()
    data["pipe"].update(outer_diameter_m="0.30", wall_thickness_m="0.16")
    with pytest.raises(ValueError, match="bore"):
        workflow().screen(data)


def test_scr_redundant_buoyancy():
    data = settings()
    data.update(axes={"hangoff_angle_deg": [10]}, offsets_m=[0], buoyancy_factor=0)
    row = workflow().screen(data)["ranked_candidates"][0]
    assert row["feasible"]
    assert row["offset_results"][0]["top_tension_n"] == pytest.approx(1815207, abs=1)
