"""FAD equivalent buoyancy section of the Task 49 array cable cases (#7296).

Comparator: FAD-Toolset 487f901e ``dynamic_cable.py`` ``calcEquivBuoyancy``
(L303–318) and the section lengths of ``makeCableSubsystem`` (L486–530):
L = (N - 1) s, d = sqrt(4 N V / (pi L) + d0^2), m = m0 + rho_b N V / L,
w = m g - rho pi d^2 / 4 g with g = 9.81 m/s^2. Task 49 ``buoy_0`` gives
N = 2, s = 64.5 m, V = 5.99 m^3 and density 0 (L974–980).
"""

import copy
import math

import numpy as np
import pytest

from digitalmodel.subsea.umbilicals.array_cable_cases import (
    equivalent_buoyancy_sections,
    expand_cases,
)


def _case(size=630):
    return next(c for c in expand_cases(bend_radii_m=[3.0])
                if c["line_types"][0]["conductor_mm2"] == size)


def test_630_hand_check_density_zero():
    # d = sqrt(4 * 11.98 / (pi * 64.5) + 0.1839994024^2) = 0.519945 m
    # w = 55.760325 * 9.81 - 1025 * pi / 4 * 0.519945^2 * 9.81 = -1587.99 N/m
    out = equivalent_buoyancy_sections(_case(), module_density_kg_m3=0)
    bare, buoyed = out["line_types"]
    assert buoyed["volume_diameter_m"] == pytest.approx(0.519945, abs=5e-7)
    assert buoyed["mass_in_air_kg_m"] == bare["mass_in_air_kg_m"] == 55.76032503534361
    assert buoyed["submerged_weight_n_m"] == pytest.approx(-1587.99, abs=5e-3)
    assert bare["submerged_weight_n_m"] == 279.6370013719994
    for key in ("axial_stiffness_n", "bending_stiffness_n_m2", "minimum_bend_radius_m"):
        assert buoyed[key] == bare[key]
    # 339.5 - 64.5 / 2 = 307.25 m; 486 - 339.5 - 64.5 / 2 = 114.25 m
    assert [(s["line_type"], s["start_from_a_m"], s["length_m"]) for s in out["sections"]] == [
        ("dyn_cab_630", 0.0, 307.25), ("dyn_cab_630_buoy0", 307.25, 64.5),
        ("dyn_cab_630", 371.75, 114.25)]
    assert sum(s["length_m"] for s in out["sections"]) == 486.0
    assert "not established" in out["basis"]


def test_module_density_adds_spread_mass():
    # 1000 * 11.98 / 64.5 = 185.736434 kg/m on the buoyed section only.
    np_density = np.int32(1000)
    out = equivalent_buoyancy_sections(_case(300), module_density_kg_m3=np_density)
    bare, buoyed = out["line_types"]
    assert buoyed["mass_in_air_kg_m"] - bare["mass_in_air_kg_m"] == pytest.approx(
        185.736434, abs=5e-7)
    d = buoyed["volume_diameter_m"]
    w = buoyed["mass_in_air_kg_m"] * 9.81 - 1025 * math.pi / 4 * d**2 * 9.81
    assert buoyed["submerged_weight_n_m"] == pytest.approx(w, rel=1e-12)


@pytest.mark.parametrize("bad", [True, np.bool_(False), None, float("nan"), -1.0,
                                 float("inf"), 1j, "0", np.ma.masked])
def test_refuses_bad_density(bad):
    with pytest.raises(ValueError):
        equivalent_buoyancy_sections(_case(), module_density_kg_m3=bad)


def _edit(path, value):
    case = copy.deepcopy(_case())
    node = case
    *head, last = path
    for key in head:
        node = node[key]
    node[last] = value
    return case


@pytest.mark.parametrize("path, value", [
    (("structure", "buoyancy", "count"), 1),          # L = 0: FAD divides by L
    (("structure", "buoyancy", "count"), True),
    (("structure", "buoyancy", "count"), 2.0),
    (("structure", "buoyancy", "spacing_m"), float("nan")),
    (("structure", "buoyancy", "module_volume_m3"), 0),
    (("structure", "buoyancy", "midpoint_from_a_m"), 32.25),   # bare length exactly 0
    (("structure", "buoyancy", "midpoint_from_a_m"), 453.75),  # end bare length 0
    (("structure", "total_length_m"), None),
    (("environment", "seawater_density_kg_per_m3"), np.nan),
])
def test_refuses_bad_case(path, value):
    with pytest.raises(ValueError):
        equivalent_buoyancy_sections(_edit(path, value), module_density_kg_m3=0)


def test_refuses_bare_length_within_roundoff_of_zero():
    # A midpoint 1e-12 m past 32.25 m leaves a roundoff-sized first bare
    # section; it counts as on the edge (zero length), not as a section.
    case = _edit(("structure", "buoyancy", "midpoint_from_a_m"), 32.25 + 1e-12)
    with pytest.raises(ValueError, match="first bare"):
        equivalent_buoyancy_sections(case, module_density_kg_m3=0)


def test_accepts_numpy_integer_count_and_first_last_rows():
    case = _edit(("structure", "buoyancy", "count"), np.int32(2))
    out = equivalent_buoyancy_sections(case, module_density_kg_m3=0.0)
    assert out["sections"][1]["length_m"] == 64.5
    for size in (300, 1000):  # first and last catalogue rows
        sections = equivalent_buoyancy_sections(_case(size), module_density_kg_m3=0)["sections"]
        assert sections[0]["line_type"] == f"dyn_cab_{size}"
        assert sections[-1]["start_from_a_m"] + sections[-1]["length_m"] == 486.0


def test_refuses_non_case():
    with pytest.raises(ValueError):
        equivalent_buoyancy_sections({"line_types": []}, module_density_kg_m3=0)
