"""Unmocked checks of the shipped rectangular UTH configurations (#2136).

The UTH1 and UTH2 inputs and the lookup tables are read from the shipped
base configurations and passed through the real rectangular solver in memory.
No file is written and no licensed solver runs.

Each result is recomputed independently: numpy.interp replaces the solver's
scipy interp1d, and the projected-face geometry comes from the qualification
API. The checks then apply dimensional and axis-permutation invariants.
They establish arithmetic and dimensional consistency with the shipped tables.
They do not validate the hydrodynamics: no experimental or independent force
benchmark is compared, and physical qualification remains NOT_EVALUATED.
"""

import math
from copy import deepcopy
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.rectangular_h103_qualification import (
    qualify_rectangular_h103,
)
from digitalmodel.infrastructure.base_solvers.hydrodynamics.code_dnvrph103_hydrodynamics_rectangular import (
    DNVRPH103_hydrodynamics_rectangular,
)

CONFIG_DIR = (
    Path(__file__).resolve().parents[3]
    / "src" / "digitalmodel" / "base_configs" / "modules" / "code_dnvrph103"
)
CASES = ["code_dnvrph103_rectangular_uth1.yml", "code_dnvrph103_rectangular_uth2.yml"]


def _load(name):
    return yaml.safe_load((CONFIG_DIR / name).read_text(encoding="utf-8"))


def _shipped_cfg(case):
    """Base module config with the case's top-level keys laid over it."""
    cfg = _load("code_dnvrph103.yml")
    cfg.update(_load(case))
    return cfg


def _properties(cfg):
    return DNVRPH103_hydrodynamics_rectangular().get_properties(deepcopy(cfg))


def _interp(table, ratio):
    """Independent linear interpolation; refuses the extrapolation interp1d refuses."""
    assert table["ratio"][0] <= ratio <= table["ratio"][-1]
    return float(np.interp(ratio, table["ratio"], table["value"]))


@pytest.fixture(params=CASES)
def cfg(request):
    return _shipped_cfg(request.param)


def test_shipped_case_runs_through_the_real_solver(cfg):
    props = _properties(cfg)
    translational = props["translational"]
    for axis in "xyz":
        for key in ("added_mass", "ca", "area_drag"):
            value = translational[key][axis]
            assert math.isfinite(value) and value > 0
        for zone in ("deep", "splash"):
            assert math.isfinite(translational["cd"][zone][axis])
            assert translational["cd"][zone][axis] > 0


def test_translational_results_match_independent_recomputation(cfg):
    inputs, rho, look_up = cfg["inputs"], cfg["rho_water"], cfg["look_up"]
    volume = (inputs["m_air"] - inputs["m_water"]) / rho
    geometry = qualify_rectangular_h103(
        length_m=inputs["l"], width_m=inputs["w"], height_m=inputs["h"]
    )["axes"]
    translational = _properties(cfg)["translational"]
    for axis in "xyz":
        record = geometry[axis]
        # Recover the sorted face (a <= b) from area and b/a.
        b_over_a = record["projected_aspect_ratio"]
        a = math.sqrt(record["projected_area_m2"] / b_over_a)
        b = a * b_over_a
        c = record["streamwise_aspect_ratio"] * record["equivalent_width_m"]
        # Shipped configurations have no perforation.
        assert inputs["perforation_ratio"][axis] == 0
        assert translational["area_drag"][axis] == pytest.approx(a * b, rel=1e-12)

        if record["drag_branch"] == "plate":
            deep = _interp(look_up["plate"]["drag"], b_over_a)
        else:
            deep = _interp(look_up["prism"]["drag"], record["streamwise_aspect_ratio"])
        assert translational["cd"]["deep"][axis] == pytest.approx(deep, rel=1e-12)
        assert translational["cd"]["splash"][axis] == pytest.approx(
            max(3 * deep, 2.5), rel=1e-12
        )

        lam = math.sqrt(a * b) / (c + math.sqrt(a * b))
        added = (
            _interp(look_up["plate"]["added_mass"], b_over_a)
            * math.pi / 4 * rho * a**2 * b
            * (1 + math.sqrt((1 - lam**2) / (2 * (1 + lam**2))))
        )
        assert translational["added_mass"][axis] == pytest.approx(added, rel=1e-12)
        # The qualification API reports the same finite-height factor.
        uncorrected = (
            _interp(look_up["plate"]["added_mass"], b_over_a)
            * math.pi / 4 * rho * a**2 * b
        )
        assert translational["added_mass"][axis] / uncorrected == pytest.approx(
            record["heave_correction_factor"], rel=1e-12
        )
        assert translational["ca"][axis] == pytest.approx(
            added / (rho * volume), rel=1e-12
        )


@pytest.mark.parametrize("scale", [0.5, 2.0])
def test_geometric_scaling_keeps_coefficients_dimensionless(cfg, scale):
    base = _properties(cfg)["translational"]
    scaled_cfg = deepcopy(cfg)
    for key in ("l", "w", "h"):
        scaled_cfg["inputs"][key] *= scale
    for key in ("m_air", "m_water"):
        scaled_cfg["inputs"][key] *= scale**3
    scaled = _properties(scaled_cfg)["translational"]
    for axis in "xyz":
        assert scaled["area_drag"][axis] == pytest.approx(scale**2 * base["area_drag"][axis])
        assert scaled["added_mass"][axis] == pytest.approx(scale**3 * base["added_mass"][axis])
        assert scaled["ca"][axis] == pytest.approx(base["ca"][axis])
        for zone in ("deep", "splash"):
            assert scaled["cd"][zone][axis] == pytest.approx(base["cd"][zone][axis])


def test_swapping_length_and_width_swaps_x_and_y(cfg):
    base = _properties(cfg)["translational"]
    swapped_cfg = deepcopy(cfg)
    inputs = swapped_cfg["inputs"]
    inputs["l"], inputs["w"] = inputs["w"], inputs["l"]
    swapped = _properties(swapped_cfg)["translational"]
    for key in ("added_mass", "ca", "area_drag"):
        assert swapped[key]["x"] == pytest.approx(base[key]["y"])
        assert swapped[key]["y"] == pytest.approx(base[key]["x"])
        assert swapped[key]["z"] == pytest.approx(base[key]["z"])
    assert swapped["cd"]["deep"]["x"] == pytest.approx(base["cd"]["deep"]["y"])
    assert swapped["cd"]["deep"]["y"] == pytest.approx(base["cd"]["deep"]["x"])


def test_numpy_int32_and_float64_inputs_match_python_floats(cfg):
    base = _properties(cfg)["translational"]
    typed_cfg = deepcopy(cfg)
    inputs = typed_cfg["inputs"]
    # Millimetre int32 dimensions converted back to metres must agree.
    for key in ("l", "w", "h"):
        inputs[key] = np.int32(round(inputs[key] * 1000)) / np.int32(1000)
    inputs["m_air"] = np.float64(inputs["m_air"])
    typed = _properties(typed_cfg)["translational"]
    for axis in "xyz":
        assert typed["added_mass"][axis] == pytest.approx(base["added_mass"][axis])
        assert typed["cd"]["deep"][axis] == pytest.approx(base["cd"]["deep"][axis])


def test_property_run_writes_no_file_and_keeps_input(cfg, tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    original = deepcopy(cfg)
    _properties(cfg)
    assert cfg == original
    assert list(tmp_path.iterdir()) == []
