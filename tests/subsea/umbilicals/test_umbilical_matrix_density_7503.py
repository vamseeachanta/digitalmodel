# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Sea water density axes and derived paths of ``umbilical_catalogue.expand_matrix``
(follow-up to #7503, the after-merge read).

Hand values at 1000 kg/m^3 (tolerance: half a unit in the last stated digit):

- A04 umbilical, OD 0.248 m, 110.7072 kg/m: 1000 pi/4 = 785.3982;
  0.248^2 = 0.061504; displaced 785.3982 x 0.061504 = 48.3051 kg/m;
  submerged 110.7072 - 48.3051 = 62.4021 kg/m.
- A04 buoyancy section, OD 0.58497 m, 209.303974 kg/m: 0.58497^2 = 0.342190;
  displaced 785.3982 x 0.342190 = 268.755 kg/m; submerged -59.451 kg/m.
- A02 arch buoy, 147 m^3 and 99 000 kg: net buoyancy 1000 x 147 - 99 000
  = 48 000 kg. Its chain, OD 0.0945 m, 54.75 kg/m: 0.0945^2 = 0.00893025;
  displaced 785.3982 x 0.00893025 = 7.0138 kg/m; submerged 47.7362 kg/m.
"""

import datetime
import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.parametrics.case_spec import CaseSpecError, validate_case_spec
from digitalmodel.subsea.umbilicals import umbilical_catalogue as uc

DENSITY = "environment.seawater_density_kg_per_m3"
DEPTH = "environment.water_depth_m"


WAVE = {"type": "JONSWAP", "hs_m": 2.0, "tp_s": 8.0}


def _environment(**changes):
    """The a04-umb environment with a wave (an axis value may not hold None)."""
    env = {**uc.base_case_spec("a04-umb")["environment"], "wave": WAVE, "current": {}}
    env.update(changes)
    return env


def _masses(case):
    return {lt["name"]: (lt["displaced_mass_kg_per_m"], lt["submerged_mass_kg_per_m"])
            for lt in case["line_types"]}


def _check_a04_at_1000(case):
    validate_case_spec(case)
    assert case["environment"]["seawater_density_kg_per_m3"] == 1000
    masses = _masses(case)
    displaced, submerged = masses["a04-umbilical"]
    assert displaced == pytest.approx(48.3051, abs=5e-5)
    assert submerged == pytest.approx(62.4021, abs=5e-5)
    assert masses["a04-umbilical-buoyancy"][0] == pytest.approx(268.755, abs=5e-4)
    assert masses["a04-umbilical-buoyancy"][1] == pytest.approx(-59.451, abs=5e-4)


@pytest.mark.parametrize("rho", [1000.0, 1000, np.float64(1000.0), np.int64(1000),
                                 np.int32(1000), Decimal("1000")])
def test_density_axis_reworks_line_type_masses(rho):
    (case,) = uc.expand_matrix("a04-umb", {DENSITY: [rho]})
    _check_a04_at_1000(case)


def test_environment_axis_density_reworks_line_type_masses():
    env = _environment(seawater_density_kg_per_m3=1000.0)
    (case,) = uc.expand_matrix("a04-umb", {"environment": [env]})
    _check_a04_at_1000(case)


def test_density_axis_reworks_arch_buoy_and_chain():
    cases = uc.expand_matrix("a02-umb-upper", {DENSITY: [1000.0, 1025.0]})
    arch = cases[0]["structure"]["arch_buoy"]
    assert arch["displaced_mass_kg"] == pytest.approx(147_000.0, abs=0.5)
    assert arch["net_buoyancy_kg"] == pytest.approx(48_000.0, abs=0.5)
    chain = arch["tether_line_type"]
    assert chain["displaced_mass_kg_per_m"] == pytest.approx(7.0138, abs=5e-5)
    assert chain["submerged_mass_kg_per_m"] == pytest.approx(47.7362, abs=5e-5)
    # At the cited 1025 kg/m^3 the case carries the base spec's values.
    base = uc.base_case_spec("a02-umb-upper")
    assert cases[1]["structure"]["arch_buoy"] == base["structure"]["arch_buoy"]
    assert cases[1]["line_types"] == base["line_types"]


def test_depth_axis_keeps_the_cited_masses():
    base = uc.base_case_spec("a04-umb")
    for case in uc.expand_matrix("a04-umb", {DEPTH: [150.0, 250]}):
        assert case["line_types"] == base["line_types"]
        assert case["structure"]["total_length_m"] is None


@pytest.mark.parametrize("path", [
    "line_types", "line_types.0", "line_types.0.outer_diameter_m",
    "line_types.1.submerged_mass_kg_per_m", "structure", "structure.sections",
    "structure.sections.0.length_m", "structure.total_length_m",
])
def test_axes_on_derived_paths_are_refused(path):
    base = uc.base_case_spec("a04-umb")
    node = base
    for part in path.split("."):
        node = node[int(part)] if isinstance(node, list) else node[part]
    with pytest.raises(CaseSpecError, match="cannot be varied"):
        uc.expand_matrix("a04-umb", {path: [node]})


@pytest.mark.parametrize("path", ["structure.arch_buoy", "structure.arch_buoy.volume_m3",
                                  "structure.arch_buoy.net_buoyancy_kg"])
def test_axes_on_arch_buoy_are_refused(path):
    with pytest.raises(CaseSpecError, match="cannot be varied"):
        uc.expand_matrix("a02-umb-upper", {path: [1.0]})


BAD_SCALARS = [
    0, 0.0, -1.0, -1025, math.nan, math.inf, -math.inf, None, True, False, np.bool_(True),
    np.timedelta64(1000, "s"), datetime.timedelta(seconds=1000), datetime.date(2026, 1, 1),
    datetime.datetime(2026, 1, 1), 1000 + 0j, np.complex128(1000), np.float64("nan"),
    np.ma.masked, np.ma.masked_array([1000.0], mask=[True])[0], "1025", "dense", " ",
    "", np.int64(0), np.float64(-2.0),
]


@pytest.mark.parametrize("path", [DENSITY, DEPTH])
@pytest.mark.parametrize("value", BAD_SCALARS, ids=repr)
def test_bad_density_and_depth_axis_values_are_refused(path, value):
    with pytest.raises((CaseSpecError, TypeError, ValueError)):
        uc.expand_matrix("a04-umb", {path: [value]})


@pytest.mark.parametrize("value", BAD_SCALARS, ids=repr)
def test_bad_density_in_an_environment_axis_is_refused(value):
    env = _environment(seawater_density_kg_per_m3=value)
    with pytest.raises((CaseSpecError, TypeError, ValueError)):
        uc.expand_matrix("a04-umb", {"environment": [env]})


def test_environment_axis_without_density_is_refused():
    env = _environment()
    del env["seawater_density_kg_per_m3"]
    with pytest.raises(TypeError, match="seawater_density"):
        uc.expand_matrix("a04-umb", {"environment": [env]})


@pytest.mark.parametrize("value", BAD_SCALARS, ids=repr)
def test_line_type_refuses_bad_density(value):
    row = uc.load_umbilicals()["line_types"]["a04-umbilical"]
    with pytest.raises((TypeError, ValueError)):
        uc.line_type(row, value)


@pytest.mark.parametrize("rho", [1025, 1025.0, np.int64(1025), np.float32(1025.0),
                                 Decimal("1025"), np.array(1025.0)])
def test_line_type_accepts_real_density(rho):
    row = uc.load_umbilicals()["line_types"]["a04-umbilical"]
    props = uc.line_type(row, rho)
    assert props["submerged_mass_kg_per_m"] == pytest.approx(61.1944, abs=5e-5)


def test_axes_that_are_not_a_dict_are_refused():
    with pytest.raises(CaseSpecError, match="dict"):
        uc.expand_matrix("a04-umb", [(DENSITY, [1000.0])])


# Second reader, round 2. Hand value at 1025 kg/m^3: A02 arch buoy net
# buoyancy 1025 x 147 - 99 000 = 150 675 - 99 000 = 51 675 kg.
@pytest.mark.parametrize("inner", [DENSITY, DEPTH, "environment.wave"])
@pytest.mark.parametrize("densities", [[1025, 1000], [0, 1000]])
def test_overlapping_environment_axes_are_refused(inner, densities):
    env = {"water_depth_m": 100, "seawater_density_kg_per_m3": 1025}
    values = densities if inner == DENSITY else ([100, 200] if inner == DEPTH else [WAVE])
    with pytest.raises(CaseSpecError, match="overlap"):
        uc.expand_matrix("a02-umb-upper", {"environment": [env], inner: values})
    with pytest.raises(CaseSpecError, match="overlap"):  # either axis order
        uc.expand_matrix("a02-umb-upper", {inner: values, "environment": [env]})


def test_overlap_inside_the_wave_mapping_is_refused():
    with pytest.raises(CaseSpecError, match="overlap"):
        uc.expand_matrix("a04-umb", {"environment.wave": [WAVE],
                                     "environment.wave.hs_m": [1.0, 2.0]})


@pytest.mark.parametrize("make", [int, float, np.int32, np.float64])
def test_each_density_case_gets_its_own_arch_buoyancy(make):
    cases = uc.expand_matrix("a02-umb-upper", {DENSITY: [make(1025), make(1000)]})
    nets = [c["structure"]["arch_buoy"]["net_buoyancy_kg"] for c in cases]
    assert nets[0] == pytest.approx(51675, abs=0.5)
    assert nets[1] == pytest.approx(48000, abs=0.5)


def test_editing_one_case_leaves_the_other_cases_arch_data():
    a, b = uc.expand_matrix("a02-umb-upper", {DENSITY: [1000, 1025]})
    arch_a, arch_b = a["structure"]["arch_buoy"], b["structure"]["arch_buoy"]
    original = arch_b["tethers"][0]["length_m"]
    arch_a["tethers"][0]["length_m"] = original + 8
    assert arch_b["tethers"][0]["length_m"] == original
    for key, value in arch_a.items():
        if isinstance(value, (dict, list)):
            assert value is not arch_b[key], key


@pytest.mark.parametrize("rho", [np.int32(1025), Decimal("1025")], ids=repr)
@pytest.mark.parametrize("field", ["outer_diameter_m", "mass_per_length_kg_m"])
@pytest.mark.parametrize("bad", [float("nan"), None, 0, True], ids=repr)
def test_line_type_checks_row_with_any_real_density(rho, field, bad):
    """Main's row checks (#9203) and this change's density check both hold."""
    row = uc.load_umbilicals()["line_types"]["a04-umbilical"]
    with pytest.raises((TypeError, ValueError), match=field):
        uc.line_type({**row, field: bad}, rho)
