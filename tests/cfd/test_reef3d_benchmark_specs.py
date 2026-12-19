"""The REEF3D benchmark decks and their reference numbers agree (issue 4811).

No solver runs here: the decks are read as text, and the references are
recomputed with the closed forms already in digitalmodel.
"""
from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2] / "docs/domains/cfd/reef3d-benchmarks"
SPEC = yaml.safe_load((ROOT / "benchmarks.yml").read_text(encoding="utf-8"))["benchmarks"]
CYLINDER = SPEC["a-cylinder-wave-load"]
DECAY = SPEC["b-tank-sloshing"]["free_decay"]
ROLL = SPEC["b-tank-sloshing"]["forced_roll"]
CASES = sorted(p.parent for p in ROOT.rglob("ctrl.txt"))


def read_deck(path: Path) -> dict[str, list[list[float]]]:
    """Command -> list of value lists. Everything after a slash is a comment."""
    deck: dict[str, list[list[float]]] = {}
    for raw in path.read_text(encoding="utf-8").splitlines():
        words = raw.split("/", 1)[0].split()
        if words:
            deck.setdefault(f"{words[0]} {int(words[1])}", []).append([float(v) for v in words[2:]])
    return deck


def load(case: Path) -> tuple[dict, dict]:
    return read_deck(case / "control.txt"), read_deck(case / "ctrl.txt")


def cells(grid: dict) -> int:
    return int(math.prod(grid["B 2"][0]))


def test_every_specified_run_has_decks() -> None:
    expected = {f"a-cylinder-wave-load/{r}" for r in CYLINDER["runs"]}
    expected |= {f"b-tank-sloshing/free-decay-{r}" for r in DECAY["runs"]}
    expected |= {f"b-tank-sloshing/forced-roll-{f}-{r}" for f in ("water", "oil") for r in ROLL["runs"]}
    assert {c.relative_to(ROOT).as_posix() for c in CASES} == expected


@pytest.mark.parametrize("case", CASES, ids=lambda c: c.name)
def test_deck_is_consistent(case: Path) -> None:
    grid, run = load(case)
    assert grid["M 10"] == run["M 10"]  # REEF3D stops when they differ
    assert run["A 10"] == [[6.0]]
    x0, x1, y0, y1, z0, z1 = grid["B 10"][0]
    for x, y, *z in run["P 51"] + run.get("P 64", []):
        assert x0 < x < x1 and y0 < y < y1
        assert not z or z0 < z[0] < z1
    # 26.12 refined patches never receive the tank motion
    assert not ("G 1" in run and any(f"B {n}" in run for n in (180, 181, 182, 183, 191, 192)))


@pytest.mark.parametrize("run_name", list(CYLINDER["runs"]))
def test_cylinder_deck_matches_spec(run_name: str) -> None:
    spec, case = CYLINDER["runs"][run_name], CYLINDER["case"]
    grid, run = load(ROOT / "a-cylinder-wave-load" / run_name)
    assert cells(grid) == spec["cells"]
    assert run["B 93"] == [[case["wave_height_m"], case["wave_period_s"]]]
    assert run["F 60"] == [[case["depth_m"]]]
    (cx, cy, radius), = grid["S 33"]
    assert (cx, 2 * radius) == (case["cylinder_x_m"], case["diameter_m"])
    fx0, fx1, fy0, fy1, *_ = run["P 81"][0]
    assert fx0 < cx - radius and cx + radius < fx1 and fy0 < cy - radius and cy + radius < fy1
    box = grid["B 10"][0]
    level = 1 if spec["amr"] else 0
    size = [(box[2 * i + 1] - box[2 * i]) / grid["B 2"][0][i] / 2**level for i in range(3)]
    assert size == pytest.approx(spec["finest_cell_m"])
    assert ("G 1" in run) is spec["amr"]
    # still water lies on a cell face
    faces = case["depth_m"] / size[2]
    assert faces == pytest.approx(round(faces))
    assert spec["finest_cell_m"][2] <= case["wave_height_m"] / 2


def test_cylinder_refinement_holds_the_wetted_cylinder() -> None:
    grid, run = load(ROOT / "a-cylinder-wave-load/amr")
    band, column = run["G 15"]
    (cx, cy, radius), = grid["S 33"]
    depth, height = CYLINDER["case"]["depth_m"], CYLINDER["case"]["wave_height_m"]
    assert grid["B 10"][0][0] < band[0] and band[1] < grid["B 10"][0][1]  # clear of inlet and beach end
    assert band[4] < depth - height and band[5] > depth + height
    assert column[0] < cx - radius and column[1] > cx + radius
    assert column[2] < cy - radius and column[3] > cy + radius
    assert column[4] == 0.0 and column[5] > depth + height


def test_cylinder_references() -> None:
    from digitalmodel.solvers.openfoam.validation.maccamy_fuchs import (
        maccamy_fuchs_force,
        morison_inertia_force,
    )

    case, ref, measured = CYLINDER["case"], CYLINDER["closed_form"], CYLINDER["measured"]
    args = (case["wave_height_m"], case["wave_period_s"], case["depth_m"], case["diameter_m"])
    fluid = {"rho": case["density_kg_m3"], "g": case["gravity_m_s2"]}
    mf = maccamy_fuchs_force(*args, **fluid)
    assert mf["F_amplitude"] == pytest.approx(ref["maccamy_fuchs_n"], abs=0.01)
    assert morison_inertia_force(*args, **fluid) == pytest.approx(ref["morison_inertia_cm2_n"], abs=0.01)
    assert mf["ka"] == pytest.approx(ref["ka"], abs=1e-4)
    assert mf["wavelength"] == pytest.approx(ref["wavelength_m"], abs=1e-3)
    assert mf["phase_lead_velocity_deg"] == pytest.approx(ref["force_lead_over_velocity_deg"], abs=0.1)
    per_height = measured["force_per_wave_height_n_per_m"]
    assert measured["first_harmonic_force_n"] / measured["wave_height_at_gauge_m"] == pytest.approx(per_height, abs=1)
    # the closed form lies inside the band set around the measurement
    band = CYLINDER["pass"]["force_per_wave_height_rel_to_measured"]
    assert abs(mf["F_amplitude"] / case["wave_height_m"] / per_height - 1) < band


def test_openfoam_twin_builds(tmp_path: Path) -> None:
    from digitalmodel.solvers.openfoam.validation.maccamy_fuchs import (
        CylinderWaveLoadingConfig,
        build_maccamy_fuchs_case,
    )

    twin = dict(CYLINDER["openfoam_twin"])
    config = CylinderWaveLoadingConfig(
        **{k: tuple(v) if isinstance(v, list) else v for k, v in twin.items()}
    )
    assert config.ka == pytest.approx(CYLINDER["closed_form"]["ka"], abs=1e-3)
    case_dir = build_maccamy_fuchs_case(config, tmp_path)
    assert "(280 30 40)" in (case_dir / "system/blockMeshDict").read_text(encoding="utf-8")


def test_free_decay_reference_and_decks() -> None:
    from digitalmodel.hydrodynamics.sloshing import rectangular_tank_periods

    period = rectangular_tank_periods(DECAY["breadth_m"], DECAY["fill_depth_m"], 1, DECAY["gravity_m_s2"])[0]
    assert 1 / period == pytest.approx(DECAY["first_mode_frequency_hz"], abs=1e-6)
    for name, spec in DECAY["runs"].items():
        grid, run = load(ROOT / "b-tank-sloshing" / f"free-decay-{name}")
        assert cells(grid) == spec["cells"]
        a, _, c, d = run["F 57"][0]
        tilt = a / c * DECAY["breadth_m"] / 2  # surface is h + tilt - 2 tilt x / L
        assert d / c - tilt == pytest.approx(DECAY["fill_depth_m"], abs=1e-6)
        # first cosine coefficient of a plane tilt is 8/pi^2 of the tilt
        assert 8 / math.pi**2 * tilt == pytest.approx(DECAY["first_mode_amplitude_m"], abs=1e-5)
        assert ("G 1" in run) is spec["amr"]


@pytest.mark.parametrize("fluid", ["water", "oil"])
def test_forced_roll_decks(fluid: str) -> None:
    spec = ROLL[fluid]
    for name, mesh in ROLL["runs"].items():
        grid, run = load(ROOT / "b-tank-sloshing" / f"forced-roll-{fluid}-{name}")
        assert cells(grid) == mesh["cells"]
        assert run["B 180"] == [[1.0]]
        assert run["B 192"] == [[spec["roll_amplitude_deg"], spec["roll_frequency_hz"], *ROLL["rotation_axis_m"]]]
        assert (run["W 1"], run["W 2"], run["W 5"]) == (
            [[spec["density_kg_m3"]]], [[float(spec["kinematic_viscosity_m2_s"])]], [[spec["surface_tension_n_m"]]])
        assert run["P 64"][0][2] == ROLL["sensor_1_m"][1]
        # P 101 takes the cell size squared as face area: cells must be near cubes
        _, x1, _, y1, _, z1 = grid["B 10"][0]
        nx, _, nz = grid["B 2"][0]
        assert x1 / nx == pytest.approx(y1) and z1 / nz == pytest.approx(y1, rel=0.005)
    low, high = spec["pass"]["first_peak_mbar"]
    assert low < spec["first_four_peaks_mbar"]["mean"][0] < high
