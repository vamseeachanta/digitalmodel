"""Scoring helpers of the ONERA M6 OpenFOAM benchmark (#6302).

The CFD run itself is not repeated here; these tests pin the reference data
reading and the scoring definitions used in benchmarks/cfd/onera_m6/README.md.
"""
from __future__ import annotations

import importlib.util
import json
import math
import os
import subprocess
import sys
from pathlib import Path

import numpy as np
import pytest

SCRIPT = Path(__file__).resolve().parents[2] / "benchmarks" / "cfd" / "onera_m6" / "scripts" / "postprocess.py"


@pytest.fixture(scope="module")
def pp():
    spec = importlib.util.spec_from_file_location("onera_m6_postprocess", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_critical_pressure_coefficient_at_m084(pp):
    # Isentropic Cp* = 2/(gamma M^2) [((2 + (gamma-1) M^2)/(gamma+1))^(gamma/(gamma-1)) - 1]
    assert pp.CP_STAR == pytest.approx(-0.326889, abs=1e-6)


def test_experiment_has_seven_stations_with_tmr_tap_counts(pp):
    exp = pp.read_experiment()
    assert sorted(exp) == pp.ETAS
    assert [len(exp[e]) for e in pp.ETAS] == [34, 34, 34, 34, 45, 45, 45]
    # Station 1, tap 12 (lower surface, x/c 0.9503): Cp 0.10141 in case_2308.dat
    row = exp[0.20][0]
    assert row[0] == pytest.approx(0.95030) and row[2] == pytest.approx(0.10141)


def test_nasa_reference_is_cfl3d_finest_grid(pp):
    ref = pp.nasa_reference()
    assert ref["CL"] == pytest.approx(0.26931537285)
    assert ref["CD"] == pytest.approx(0.016956187479)
    assert ref["finest_by_code"]["CFL3D"]["N"] == 69206016
    assert ref["band_CD"] == pytest.approx([0.0169473249, 0.0170497])


def test_shock_position_is_aft_most_rise_through_cp_star(pp):
    x = np.array([0.1, 0.2, 0.3, 0.4, 0.5, 0.6])
    cp = np.array([-1.0, -0.5, -0.2, -0.9, -0.9, -0.1])  # two compressions, the aft one at 0.5-0.6
    expected = 0.5 + (pp.CP_STAR + 0.9) / 0.8 * 0.1
    assert pp.shock_position(x, cp) == pytest.approx(expected)
    assert pp.shock_position(x, np.full(6, -0.1)) is None  # subcritical: no shock


def test_station_cut_recovers_a_flat_section(pp):
    # A swept, closed thin section of unit chord (z = +/-0.05 sin(pi x/c)), cut at y = 0.5.
    pts, polys = [], []
    for sign in (1.0, -1.0):
        base = len(pts)
        for y in (0.0, 1.0):
            for xc in np.linspace(0, 1, 11):
                pts.append((0.3 * y + xc, y, sign * 0.05 * math.sin(math.pi * xc)))
        for i in range(10):
            polys.append([base + i, base + i + 1, base + 11 + i + 1, base + 11 + i])
    pts = np.array(pts)
    cp = -pts[:, 0]
    cut, chord = pp.cut_station(pts, polys, cp, 0.5)
    assert chord == pytest.approx(1.0)
    for surface in ("upper", "lower"):
        xs, cs = cut[surface]
        assert np.allclose(cs, -(xs + 0.15))
    assert cut["upper"][0].max() == pytest.approx(1.0)
    assert len(cut["lower"][0]) >= 9


CASE_DIR = SCRIPT.parents[1]


def _pr_modified_eucken(cp: float, mol_weight: float) -> float:
    # OpenFOAM sutherlandTransport::kappa = mu Cv (1.32 + 1.77 R/Cv), so Pr = mu Cp/kappa
    if any(type(v) not in (float, int) or not 0 < v <= sys.float_info.max for v in (cp, mol_weight)):
        raise ValueError("expected finite positive Cp and molar mass")
    r = 8314.47 / mol_weight
    cv = cp - r
    if not 0 < cv < cp:
        raise ValueError("expected 0 < Cv < Cp")
    return cp / (cv * (1.32 + 1.77 * r / cv))


def test_stated_prandtl_number_matches_openfoam_modified_eucken():
    import re

    text = (CASE_DIR / "case_template" / "constant" / "thermophysicalProperties").read_text(encoding="utf-8")
    cp = float(re.search(r"Cp\s+([0-9.eE+-]+);", text).group(1))
    mw = float(re.search(r"molWeight\s+([0-9.eE+-]+);", text).group(1))
    pr = _pr_modified_eucken(cp, mw)
    assert pr == pytest.approx(1.4 / 2.028, abs=1e-4)  # 0.6903, independent of T
    stated = [float(v) for v in re.findall(r"Pr about ([0-9.]+)", text)]
    readme = (CASE_DIR / "README.md").read_text(encoding="utf-8")
    stated += [float(v) for v in re.findall(r"Pr about ([0-9.]+)", readme)]
    assert len(stated) == 2 and all(v == round(pr, 2) for v in stated)


def test_stated_solver_wall_time_matches_its_components():
    import re

    readme = (CASE_DIR / "README.md").read_text(encoding="utf-8").replace("\n", " ")
    summed, overlap, total = (int(v.replace(",", "")) for v in re.search(
        r"([0-9,]+) s summed over all runs, less ([0-9,]+) s .*? gives ([0-9,]+) s", readme).groups())
    assert summed - overlap == total == 6648
    minutes = float(re.search(r"= ([0-9.]+) min", readme).group(1))
    assert minutes == round(total / 60, 1)
    h, m = (int(v) for v in re.search(r"Solver wall time was about (\d) h (\d+) min", readme).groups())
    assert 60 * h + m == round(total / 60)


def test_nasa_cd_range_near_the_medium_size(pp):
    # README: "At about the same size (0.96 M to 1.08 M nodes or cells) NASA's codes give CD 0.0171 to 0.0177."
    ref = pp.nasa_reference()
    cds = [r["CD"] for rows in ref["all_levels"].values() for r in rows if 0.9e6 <= r["N"] <= 1.1e6]
    assert len(cds) == 4
    assert (round(min(cds), 4), round(max(cds), 4)) == (0.0171, 0.0177)
    assert "CD 0.0171 to 0.0177" in (CASE_DIR / "README.md").read_text(encoding="utf-8").replace("\n", " ")


@pytest.mark.parametrize("cells_type", [int, np.int32, np.int64])
def test_scorecard_three_levels_uses_grid_convergence(pp, tmp_path, cells_type):
    levels = []
    for name, cells in (("coarse", 456192), ("medium", 1081344), ("fine", 2444904)):
        h = cells ** (-1 / 3)
        cl, cd = 0.27 - 50.0 * h**2, 0.017 + 40.0 * h**2
        score = {"coefficients": {"CL": cl, "CD": cd, "CL_half_amplitude": 0.0, "CD_half_amplitude": 0.0,
                                  "CL_drift_pct": 0.0, "CD_drift_pct": 0.0, "last_step": 100},
                 "cp_rms_all_stations_mean": 0.1, "stations": {}}
        path = tmp_path / f"{name}.json"
        path.write_text(json.dumps(score), encoding="utf-8")
        levels.append((name, cells_type(cells), path))
    sc = pp.scorecard(levels)
    for q, f_ext in (("CL", 0.27), ("CD", 0.017)):
        g = sc["mesh_convergence"][q]
        assert g["p"] == pytest.approx(2.0, rel=1e-6)
        assert g["f_ext"] == pytest.approx(f_ext, rel=1e-9)
        assert g["monotone"] is True
    assert sc["levels"][0]["h"] == pytest.approx(456192 ** (-1 / 3))


def test_scorecard_rejects_a_level_with_nan_coefficient(pp, tmp_path):
    levels = []
    for name, cells, cd in (("coarse", 456192, 0.02), ("medium", 1081344, float("nan"))):
        score = {"coefficients": {"CL": 0.26, "CD": cd, "CL_half_amplitude": 0.0, "CD_half_amplitude": 0.0,
                                  "CL_drift_pct": 0.0, "CD_drift_pct": 0.0, "last_step": 100},
                 "cp_rms_all_stations_mean": 0.1, "stations": {}}
        path = tmp_path / f"{name}.json"
        path.write_text(json.dumps(score), encoding="utf-8")
        levels.append((name, cells, path))
    with pytest.raises(ValueError, match="not finite"):
        pp.scorecard(levels)


@pytest.mark.parametrize("bounds, expected", [
    ((0.02, 0.04), 0.03), ((0.0, 0.06), 0.03),
    ((0.0, 0.04), None), ((0.97, 0.99), None), ((0.97, 1.0), None),
])
def test_shock_limits_apply_to_interpolated_crossing(pp, bounds, expected):
    cp = np.array([pp.CP_STAR - 0.1, pp.CP_STAR + 0.1])
    assert pp.shock_position(bounds, cp) == pytest.approx(expected)


@pytest.mark.parametrize("x, cp", [
    ([], []), ([0.1, 0.2], [1]), ([0.2, 0.1], [-1, 0]),
    ([0.1, 0.2], [np.nan, 0]), ([0.1, 0.2], [True, False]),
    ([0, True], [-1, 0]), ([0, 1], [-1, True]),
])
def test_bad_samples_cannot_mean_no_shock(pp, x, cp):
    with pytest.raises(ValueError):
        pp.shock_position(x, cp)


@pytest.fixture
def score_file(tmp_path):
    def write(**overrides):
        c = dict(CL=0.25, CD=0.02, CL_half_amplitude=0, CD_half_amplitude=0,
                 CL_drift_pct=0, CD_drift_pct=0, last_step=400)
        c.update(overrides)
        path = tmp_path / "score.json"
        path.write_text(json.dumps(dict(coefficients=c, cp_rms_all_stations_mean=0.1,
                                        stations={})), encoding="utf-8")
        return path
    return write


@pytest.mark.parametrize("cells", [True, np.bool_(True), "100", None, 1.9, np.inf, 10**400])
def test_scorecard_needs_integer_counts(pp, score_file, cells):
    with pytest.raises(ValueError, match="cell"):
        pp.scorecard([("coarse", cells, score_file())])


@pytest.mark.parametrize("data", [
    {"CL": True}, {"CD": None}, {"CD": "0.02"}, {"CD": 1e308},
    {"CL_drift_pct": np.nan}, {"CD_half_amplitude": -1}, {"CD_pressure": np.inf},
])
def test_scorecard_rejects_unusable_metrics(pp, score_file, data):
    with pytest.raises(ValueError):
        pp.scorecard([("coarse", 10, score_file(**data))])


@pytest.mark.parametrize("counts", [[], [10, 9], [10, 10]])
def test_scorecard_needs_increasing_levels(pp, score_file, counts):
    with pytest.raises(ValueError):
        pp.scorecard([(str(i), n, score_file()) for i, n in enumerate(counts)])


def test_zero_denominator_has_no_relative_change(pp, score_file):
    path = score_file(CD=0)
    with pytest.raises(ValueError, match="CD"):
        pp.scorecard([("coarse", 10, path), ("medium", 80, path)])


def history(case, name, start, data):
    folder = case / "postProcessing" / name / str(start)
    folder.mkdir(parents=True, exist_ok=True)
    file = "coefficient.dat" if name == "forceCoeffs" else "force.dat"
    (folder / file).write_text(data, encoding="utf-8")


def test_restart_histories_follow_numeric_time(pp, tmp_path):
    (tmp_path / "flowConditions").write_text("rhoInf 2;\nmagUInf 1;\n", encoding="utf-8")
    for start, end, cl in [(900, 1100, 0.2), (1000, 1100, 0.3)]:
        history(tmp_path, "forceCoeffs", start, "# Time Cd Cl\n" + "".join(
            f"{i} 0.02 {cl}\n" for i in range(start + 1, end + 1)))
        history(tmp_path, "forces", start, f"{start+50} (3 0 0) (2 0 0) (1 0 0)\n")
    result = pp.coeff_window(tmp_path, 100)
    assert result["CL"] == pytest.approx(0.3)
    assert result["CL_drift_pct"] == pytest.approx(100 / 3)
    assert result["split_step"] == 1050
    assert result["CD_pressure"] == pytest.approx(2 * math.cos(math.radians(3.06)) / pp.AREF)


@pytest.mark.parametrize("window", [True, 0, -1, None, 0.5, 2])
def test_drift_requires_two_complete_windows(pp, tmp_path, window):
    history(tmp_path, "forceCoeffs", 0, "# Time Cd Cl\n1 0.02 0.3\n2 0.02 0.3\n")
    with pytest.raises(ValueError):
        pp.coeff_window(tmp_path, window)


@pytest.mark.parametrize("row", ["2 nan 0.3", "2 0.02 0", "3 0.02 0.3", "2.1 0.02 0.3"])
def test_drift_needs_finite_consecutive_steps(pp, tmp_path, row):
    history(tmp_path, "forceCoeffs", 0, f"# Time Cd Cl\n1 0.02 0.3\n{row}\n")
    with pytest.raises(ValueError):
        pp.coeff_window(tmp_path, 1)


@pytest.mark.parametrize("value", ["nan", "-1", "0", "invalid"])
def test_bad_freestream_cannot_normalize_forces(pp, tmp_path, value):
    (tmp_path / "flowConditions").write_text(f"rhoInf {value};\nmagUInf 1;\n", encoding="utf-8")
    with pytest.raises(ValueError, match="rhoInf"):
        pp.flow_conditions(tmp_path)


@pytest.mark.parametrize("index, cp", [("-1", "0"), ("3", "0"), ("2", "nan")])
def test_bad_vtk_data(pp, tmp_path, index, cp):
    path = tmp_path / "wing.vtk"
    path.write_text(f"POINTS 3 float\n0 0 0 1 0 0 0 1 0\nPOLYGONS 1 4\n3 0 1 {index}\n"
                    f"POINT_DATA 3\nFIELD fields 1\nCp 1 3 float\n0 0 {cp}\n", encoding="utf-8")
    with pytest.raises(ValueError):
        pp.read_vtk(path)


def test_empty_surface_cannot_score_zero_force(pp):
    with pytest.raises(ValueError):
        pp.integrate(np.empty((0, 3)), [], {}, {"rhoInf": 1, "magUInf": 1})


def test_plot_needs_a_run_and_creates_its_directory(pp, tmp_path):
    with pytest.raises(ValueError):
        pp.plot(tmp_path, [])
    pp.plot_convergence(tmp_path / "plots", CASE_DIR / "scorecard.json")
    assert (tmp_path / "plots/forces_vs_h.png").is_file()


@pytest.fixture(scope="module")
def converter():
    spec = importlib.util.spec_from_file_location("ugrid2msh", SCRIPT.with_name("ugrid2msh.py"))
    converter = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(converter)
    return converter


@pytest.mark.parametrize("scale", [True, 0, -1, np.nan, np.inf, None, "1", 1e308])
def test_mesh_scale(tmp_path, scale, converter):
    grid, tags = tmp_path / "grid", tmp_path / "tags"
    tags.write_text("1\n1 4000 wing\n", encoding="utf-8")
    grid.write_text("4 1 0 1 0 0 0\n0 0 0\n2 0 0\n0 1 0\n0 0 1\n1 2 3\n1\n1 2 3 4\n", encoding="utf-8")
    with pytest.raises(ValueError):
        converter.main(grid, tags, tmp_path / "out", scale)


@pytest.mark.skipif(sys.platform == "win32", reason="OpenFOAM Bash workflow")
def test_documented_grid_and_solve_commands(tmp_path):
    exe = tmp_path / "hcf_wing"
    exe.write_text("#!/bin/sh\ntest -s input.nml\n", encoding="utf-8")
    exe.chmod(0o755)
    (tmp_path / "foil.dat").touch()
    subprocess.run(["bash", SCRIPT.with_name("make_grid.sh"), "./hcf_wing", "foil.dat",
                    "L3c", "12", "36", "132", "1.75"], cwd=tmp_path, check=True)
    readme = (CASE_DIR / "README.md").read_text(encoding="utf-8")
    for level, end in [("L3c", 3500), ("L2m", 1700)]:
        assert f"scripts/ugrid2msh.py {level}/" in readme
        assert f"scripts/run_case.sh mesh cases/{level} " in readme
        assert any(f"solve cases/{level} " in line and f"{end}:1:2" in line for line in readme.splitlines())


@pytest.fixture
def surface_case(pp, tmp_path):
    # Unit chord, constant Cp, span covering all seven cuts.
    folder = tmp_path / "postProcessing/wingSurface/400"
    folder.mkdir(parents=True)
    points = [(x, y, z) for y in (0, 2) for x, z in ((0, 0), (.5, .1), (1, 0), (.5, -.1))]
    (folder / "wing.vtk").write_text(
        "POINTS 8 float\n" + "".join(f"{x} {y} {z}\n" for x, y, z in points) +
        "POLYGONS 4 20\n4 0 1 5 4\n4 1 2 6 5\n4 2 3 7 6\n4 3 0 4 7\n"
        "POINT_DATA 8\nFIELD attributes 2\nCp 1 8 float\n" + "0 " * 8 +
        "\nwallShearStress 3 8 float\n" + "0 " * 24, encoding="utf-8")
    (tmp_path / "flowConditions").write_text("rhoInf 2;\nmagUInf 1;\n", encoding="utf-8")
    history(tmp_path, "forceCoeffs", 0, "# Time Cd Cl\n" + "".join(
        f"{step} 0.02 0.25\n" for step in range(1, 401)) + "401 0.04 0.5\n")
    history(tmp_path, "forces", 0, "400 (3 0 0) (2 0 0) (1 0 0)\n450 (0 0 0) (0 0 0) (0 0 0)\n")
    return tmp_path


def test_plot_includes_all_requested_runs(pp, surface_case, monkeypatch):
    from matplotlib.axes import Axes

    labels = []
    original = Axes.plot

    def record(ax, *args, **kwargs):
        labels.append(kwargs.get("label"))
        return original(ax, *args, **kwargs)

    monkeypatch.setattr(Axes, "plot", record)
    pp.plot(surface_case, [f"run{i}={surface_case}:400" for i in range(5)])
    assert labels.count("run4") == 7


@pytest.mark.parametrize("field", ["Cp", "wallShearStress"])
def test_surface_fields_have_numeric_components(pp, surface_case, field):
    pts, polys, fields = pp.read_vtk(surface_case / "postProcessing/wingSurface/400/wing.vtk")
    fc = pp.flow_conditions(surface_case)
    for values in (fields[field].astype(bool), np.zeros((len(pts), 2))):
        fields[field] = values
        with pytest.raises(ValueError, match=field):
            pp.integrate(pts, polys, fields, fc)
        if field == "Cp":
            with pytest.raises(ValueError, match=field):
                pp.cut_station(pts, polys, values, 0.5)


def test_score_uses_surface_time_for_both_histories(pp, surface_case):
    result = pp.score(surface_case, "400")
    assert result["coefficients"]["last_step"] == result["coefficients"]["split_step"] == 400
    assert result["coefficients"]["CL"] == 0.25
    # RMS of the 34 Test 2308 station 1 taps against zero.
    assert result["stations"]["0.20"]["cp_rms"] == pytest.approx(
        math.sqrt(sum(c**2 for _, _, c in pp.read_experiment()[0.2]) / 34))


def test_friction_comparison_is_a_snapshot():
    medium = json.loads((CASE_DIR / "scorecard.json").read_text(encoding="utf-8"))["levels"][1]
    delta = 100 * (medium["CD_viscous"] / 0.0053026082347 - 1)
    assert delta == pytest.approx(2.084627, abs=1e-6)
    assert f"{delta:.1f} % above" in (CASE_DIR / "README.md").read_text(encoding="utf-8")


@pytest.mark.skipif(sys.platform == "win32", reason="OpenFOAM Bash workflow")
@pytest.mark.parametrize("plan, ranks", [
    ("", "1"), ("0:1:1", "1"), ("50:0:2", "1"), ("50:nan:2", "1"), ("50:1:3", "1"),
    ("100:1:2 50:1:2", "1"), ("50:1:1:", "1"), ("50:1:1\nbad", "1"),
    (f"{2**64 + 50}:1:1", "1"), ("50:1:1", ""), ("50:1:1", str(2**31)),
])
def test_invalid_ramp_never_starts_solver(tmp_path, plan, ranks):
    init = tmp_path / "bashrc"
    init.write_text("foamDictionary() { touch started; }\n", encoding="utf-8")
    (tmp_path / "0.orig").mkdir()
    result = subprocess.run(["bash", SCRIPT.with_name("run_case.sh"), "solve", tmp_path, plan, ranks],
                            env={**os.environ, "OPENFOAM_BASHRC": str(init)})
    assert result.returncode == 2 and not (tmp_path / "started").exists()


# v2606 primitiveMesh::checkClosedCells reports open cells first. Even on
# that path checkGeometry can still write the highAspectRatioCells set.
_HIGH_ASPECT = " ***High aspect ratio cells found, Max aspect ratio: 12227, number of cells 1\n"
_ONE_FAILED = "Failed 1 mesh checks.\n"


@pytest.mark.skipif(sys.platform == "win32", reason="OpenFOAM Bash workflow")
@pytest.mark.parametrize("log, status, allowed", [
    ("    Max aspect ratio = 1000 OK.\nMesh OK.\n", 0, True),
    (_HIGH_ASPECT + _ONE_FAILED, 0, True),
    (_HIGH_ASPECT.replace("12227", "6.911e+03") + _ONE_FAILED, 0, True),
    (_ONE_FAILED, 0, False),
    (" ***Open cells found, max cell openness: 1, number of open cells 1\n"
     "  <<Writing 1 cells with high aspect ratio to set highAspectRatioCells\n" + _ONE_FAILED, 0, False),
    (_HIGH_ASPECT + "Failed 2 mesh checks.\n", 0, False),
    (_HIGH_ASPECT, 0, False),
    (_HIGH_ASPECT + _ONE_FAILED, 1, False),
    (_ONE_FAILED + "Mesh OK.\n", 0, False),
])
def test_mesh_only_allows_isolated_aspect_failure(tmp_path, log, status, allowed):
    init = tmp_path / "bashrc"
    init.write_text("gmshToFoam() { :; }\nfoamDictionary() { :; }\n"
                    'checkMesh() { cat "$CHECK_LOG"; return "$CHECK_STATUS"; }\n', encoding="utf-8")
    report = tmp_path / "report"
    report.write_text(log, encoding="utf-8")
    result = subprocess.run(["bash", SCRIPT.with_name("run_case.sh"), "mesh", tmp_path, "wing.msh"],
                            env={**os.environ, "OPENFOAM_BASHRC": str(init),
                                 "CHECK_LOG": str(report), "CHECK_STATUS": str(status)})
    assert (result.returncode == 0) is allowed


def test_shock_large_opposing_pressures(pp):
    # Equal and opposite values place Cp* at the midpoint to double precision.
    assert pp.shock_position([0.1, 0.9], [-1e308, 1e308]) == pytest.approx(0.5)


@pytest.mark.parametrize("value", [True, np.nan, 0, -1, 1e308])
def test_pr_requires_physical_heat_capacity_and_molar_mass(value):
    with pytest.raises(ValueError):
        _pr_modified_eucken(value, 28.97)
    with pytest.raises(ValueError):
        _pr_modified_eucken(1004.5088, value)


@pytest.mark.parametrize("header", ["4 1 0 0 0 0 0", "4 1 0 0 1 0 0"])
def test_converter_refuses_empty_volume_or_unordered_pyramids(tmp_path, converter, header):
    grid, tags = tmp_path / "grid", tmp_path / "tags"
    tags.write_text("1\n1 4000 wing\n", encoding="utf-8")
    grid.write_text(header + "\n0 0 0\n2 0 0\n0 1 0\n0 0 1\n1 2 3\n1\n1 2 3 4 5\n", encoding="utf-8")
    with pytest.raises(ValueError):
        converter.main(grid, tags, tmp_path / "out")


def test_station_cut_requires_both_sides(pp):
    points = np.array([[0, 0, 0], [0, 1, 0], [1, 1, 0], [1, 0, 0]])
    with pytest.raises(ValueError):
        pp.cut_station(points, [[0, 1, 2, 3]], np.ones(4), .5)


def test_convergence_plot_needs_levels(pp, tmp_path):
    path = tmp_path / "empty.json"
    path.write_text('{"levels": []}', encoding="utf-8")
    with pytest.raises(ValueError):
        pp.plot_convergence(tmp_path, path)
