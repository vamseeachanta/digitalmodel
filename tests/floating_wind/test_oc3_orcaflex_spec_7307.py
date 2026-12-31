"""OC3-Hywind spar: OrcaFlex generator spec from basis, system and generator data (#7307).

``docs/domains/orcaflex/wind/fowt-oc3-hywind/system.yml`` is written by
``scripts/fowt/extract_oc3_system_data.py`` from the OpenFAST/r-test inputs of
case 5MW_OC3Spar_DLL_WTurb_WavesIrr at commit dd5feaaa (ElastoDyn, tower,
blade, HydroDyn and MAP). ``build_oc3_spec`` joins it with ``basis.yml`` and
``generator_data.yml`` through the shared semi-submersible builder.

Comparators, none importing the extraction script:
- the system mass against ``basis.yml`` ``published.system_mass``, the sum of the
  ElastoDyn masses checked in test_platform_system_mass_7307.py;
- centre of gravity and inertia against a hand-written mass-moment and
  parallel-axis sum over the listed components;
- the centre of buoyancy of the member geometry against the one implied by the
  WAMIT roll stiffness, C44/(rho g) = I_wp + V z_B (``Spar.hst``), within the
  2.5e-3 panel-discretisation tolerance of test_oc3_generator_data_7307.py;
- still-water equilibrium: the mooring vertical load against buoyancy minus
  weight, rho g V - M g;
- the member drag damping against a hand strip-theory integral (below).
"""
from __future__ import annotations

import copy
import importlib.util
import math
import os
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.floating_wind.fowt_static_checks import (
    equilibrium,
    model_from_spec,
    mooring_stiffness,
    natural_periods,
)
from digitalmodel.floating_wind.oc3_orcaflex_spec import (
    FOLDER,
    build_oc3_spec,
    load_sources,
    member_quadratic_damping,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "fowt" / "extract_oc3_system_data.py"
COMMIT = "dd5feaaaa500ba7283140107806300d551cff0a7"
RAW_ENV = "DIGITALMODEL_OC3_RAW"
G = 9.80665


@pytest.fixture(scope="module")
def system():
    return yaml.safe_load((FOLDER / "system.yml").read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def sources():
    return load_sources()


@pytest.fixture(scope="module")
def spec(sources):
    return build_oc3_spec(*sources)


def _module():
    spec = importlib.util.spec_from_file_location("extract_oc3_system", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_every_value_carries_unit_and_pinned_source(system):
    assert system["reference_commit"] == COMMIT
    for key in ("center_of_buoyancy", "fairleads", "anchors", "hull_length"):
        assert system[key]["unit"] == "m" and COMMIT in system[key]["source"], key
    for key in ("mass", "center_of_gravity", "inertia_cg"):
        assert system["system"][key]["unit"] and "aggregation" in system["system"][key]["source"]
    for part in system["system"]["components"]:
        assert COMMIT in part["source"], part["name"]


def test_platform_component_spot_values_from_elastodyn(system):
    platform = system["system"]["components"][0]
    # ElastoDyn lines 94-96 give all three products as zero.
    assert "PtfmXYIner, PtfmYZIner and PtfmXZIner are zero" in platform["source"]
    assert platform["mass"] == 7466330.0  # PtfmMass, ElastoDyn line 90
    assert platform["centre"] == [0.0, 0.0, -89.9155]  # PtfmCMzt, line 69
    assert platform["inertia"] == [[4.22923e9, 0, 0], [0, 4.22923e9, 0], [0, 0, 164230000.0]]


def test_system_mass_equals_the_sum_of_the_elastodyn_masses(system, sources):
    basis, _ = sources
    published = yaml.safe_load((FOLDER / "basis.yml").read_text(encoding="utf-8"))
    assert system["system"]["mass"]["value"] == pytest.approx(
        published["published"]["system_mass"]["value"], rel=1e-9)
    assert basis["system"]["mass"]["value"] == system["system"]["mass"]["value"]


def test_centre_of_gravity_and_inertia_against_a_hand_sum(system):
    parts = system["system"]["components"]
    mass = sum(p["mass"] for p in parts)
    centre = [sum(p["mass"] * p["centre"][k] for p in parts) / mass for k in range(3)]
    assert system["system"]["center_of_gravity"]["value"] == pytest.approx(centre, rel=1e-12)
    inertia = system["system"]["inertia_cg"]["value"]
    for k, (a, b) in enumerate(((1, 2), (0, 2), (0, 1))):
        expected = sum(p["inertia"][k][k] + p["mass"] * ((p["centre"][a] - centre[a]) ** 2
                                                         + (p["centre"][b] - centre[b]) ** 2)
                       for p in parts)
        assert inertia[k][k] == pytest.approx(expected, rel=1e-12)
    xz = -sum(p["mass"] * (p["centre"][0] - centre[0]) * (p["centre"][2] - centre[2])
              for p in parts)
    assert inertia[0][2] == inertia[2][0] == pytest.approx(xz, rel=1e-9)


def test_centre_of_buoyancy_against_the_wamit_roll_stiffness(system, sources):
    _, data = sources
    hst = data["hydrodynamics"]["hydrostatic_stiffness_nondimensional"]["value"]
    volume = data["hydrodynamics"]["reference_volume"]["value"]
    z_b = (hst[3][3] - math.pi * 6.5 ** 4 / 64) / volume
    assert system["center_of_buoyancy"]["value"][2] == pytest.approx(z_b, rel=2.5e-3)
    assert "8029.2092" in system["center_of_buoyancy"]["source"]


def test_three_lines_at_120_degree_from_the_map_input(system):
    fairleads, anchors = system["fairleads"]["value"], system["anchors"]["value"]
    assert len(fairleads) == len(anchors) == 3
    assert fairleads[0] == [5.2, 0.0, -70.0] and anchors[0] == [853.87, 0.0, -320.0]
    for fair, anchor in zip(fairleads, anchors):
        assert math.hypot(fair[0], fair[1]) == pytest.approx(5.2, rel=1e-12)
        assert math.hypot(anchor[0], anchor[1]) == pytest.approx(853.87, rel=1e-12)
        assert math.atan2(fair[1], fair[0]) == pytest.approx(math.atan2(anchor[1], anchor[0]))
    azimuths = sorted(math.degrees(math.atan2(a[1], a[0])) % 360 for a in anchors)
    assert azimuths == pytest.approx([0.0, 120.0, 240.0], abs=1e-9)


@pytest.mark.parametrize("endpoints", ["anchors", "fairleads"])
def test_missing_line_endpoint_is_refused(sources, endpoints):
    basis, data = copy.deepcopy(sources)
    basis["mooring"][endpoints]["value"].pop(0)
    with pytest.raises(ValueError, match=endpoints):
        build_oc3_spec(basis, data)


def test_spec_carries_the_sources(spec, system):
    hull = spec["fowt"]["hull"]
    assert hull["name"] == "OC3-Hywind" and hull["length"] == 9.4
    assert hull["mass"] == pytest.approx(system["system"]["mass"]["value"] / 1000.0)
    assert hull["displaced_volume"] == 8029.21
    assert hull["other_linear_damping"] == [100.0, 100.0, 130.0, 0.0, 0.0, 13000.0]
    assert spec["environment"]["water"]["depth"] == 320.0
    lines = spec["fowt"]["mooring_lines"]
    assert [line["length"] for line in lines] == [902.2] * 3
    assert all(line["anchor_height_above_seabed"] == 0.0 for line in lines)
    assert spec["fowt"]["mooring_line_types"][0]["minimum_breaking_load"] is None


def test_source_note_states_the_yaw_spring_departure(spec, sources):
    model = model_from_spec(spec)
    # Jonkman (2010), Eq. 5-3, C66 at zero offset, without the Table 5-1 spring.
    stiffness = mooring_stiffness(model, np.zeros(6))[5, 5]
    assert stiffness == pytest.approx(11_560_000, rel=1e-3)
    q = equilibrium(model)["position"]
    assert natural_periods(model, sources[1], q)["periods"]["yaw"] > 0
    note = spec["fowt"]["source_note"]
    assert "9.834e+07 N m/rad, is not modelled" in note
    assert "not established" in note and "dd5feaa" in note
    for text in (note, (FOLDER / "SOURCES.md").read_text(encoding="utf-8")):
        assert "additional HydroDyn AddCLin yaw spring" in text
        assert "three mooring lines still provide yaw stiffness" in text
        assert "does not reproduce the reference yaw period" in text


def test_finite_period_radiation_symmetry_is_disclosed(spec):
    note = spec["fowt"]["source_note"]
    row = spec["fowt"]["hull"]["radiation"][1]
    assert row["period"] == 1.25664
    assert row["added_mass"][1][1] == pytest.approx(1.025 * 7550.665)
    assert "assumed symmetry for both A and B" in note
    assert "22 = 11, 44 = 55, 24 = -15" in note


def test_extracted_wave_loads_are_omitted(spec, sources):
    _, data = sources
    headings = data["hydrodynamics"]["wave_excitation_by_heading_nondimensional"]["value"]
    assert len(headings) == 7 and all(len(row["value"]) == 100 for row in headings)
    assert "Spar.3 is extracted" in spec["fowt"]["source_note"]
    assert "omits first-order wave loads" in spec["fowt"]["source_note"]


def test_spec_validates_and_generates(spec, tmp_path):
    ModularModelGenerator.from_spec(ProjectInputSpec(**copy.deepcopy(spec))).generate(tmp_path)
    assert (tmp_path / "master.yml").exists()


def test_still_water_mooring_load_equals_buoyancy_minus_weight(spec, system, sources):
    basis, _ = sources
    still = equilibrium(model_from_spec(spec))
    q = still["position"]
    # Zero offset is not a published result; the bound is a check that the
    # system mass and mooring weight are consistent with the displacement.
    assert abs(q[2]) < 0.1 and abs(math.degrees(q[4])) < 0.2
    rho = basis["environment"]["water_density"]["value"]
    surplus = (rho * 8029.21 - system["system"]["mass"]["value"]) * G
    heave = rho * G * 33.12247 * q[2]  # restoring change from the heave offset
    assert -still["mooring_load"][2] == pytest.approx(surplus - heave, rel=1e-6)


def test_off_diagonal_linear_damping_is_refused(sources):
    basis, data = copy.deepcopy(sources)
    data["hydrodynamics"]["additional_linear_damping"]["value"][0][4] = 1.0
    with pytest.raises(ValueError, match="off-diagonal AddBLin"):
        build_oc3_spec(basis, data)


@pytest.mark.parametrize("axis", range(3))
def test_parallel_preserves_small_perpendicular_offsets(axis):
    # The axial offset squared is large enough to absorb both transverse squares.
    centre = np.roll([2**30, 3, 4], axis)
    shifted = _module().parallel(np.int64(2), centre, np.eye(3), np.zeros(3))
    assert shifted[axis, axis] == 1 + 2 * (3**2 + 4**2)


@pytest.mark.parametrize("case", ["oc3-hywind", "iti-barge", "mit-nrel-tlp"])
def test_aggregate_yaw_matches_decimal_mass_moments(case):
    # All three extractors use the same shift. Check the pinned ElastoDyn
    # components independently via I_origin - M * (x_cg² + y_cg²).
    path = FOLDER.parent / f"fowt-{case}" / "system.yml"
    system = yaml.safe_load(path.read_text(encoding="utf-8"))["system"]
    parts = system["components"]
    masses = [Decimal(str(p["mass"])) for p in parts]
    yaw = sum(Decimal(str(p["inertia"][2][2])) for p in parts)
    for axis in (0, 1):
        offsets = [Decimal(str(p["centre"][axis])) for p in parts]
        yaw += sum(m * r * r for m, r in zip(masses, offsets))
        yaw -= sum(m * r for m, r in zip(masses, offsets)) ** 2 / sum(masses)
    expected = float(round(yaw, 6))
    assert _module().aggregate(parts)["inertia"][2, 2] == expected
    assert system["inertia_cg"]["value"][2][2] == expected


@pytest.mark.parametrize("field", ["mass", "centre", "inertia", "about"])
def test_parallel_rejects_invalid_entries_before_conversion(field):
    module = _module()
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, np.inf, None,
                np.timedelta64(1, "s"), np.datetime64("2000-01-01"), 1j, "bad", "1"):
        args = dict(mass=2, centre=np.ones(3, dtype=object),
                    inertia=np.eye(3, dtype=object), about=np.zeros(3, dtype=object))
        if field == "mass":
            args[field] = bad
        elif field == "inertia":
            args[field][0][1] = bad
        else:
            args[field][1] = bad
        with pytest.raises(ValueError, match=field):
            module.parallel(**args)
        if field != "about":
            with pytest.raises(ValueError, match=field):
                module.aggregate([{k: args[k] for k in ("mass", "centre", "inertia")}])


def test_parallel_rejects_incomplete_inputs_and_nonpositive_mass():
    module = _module()
    for inertia in (np.ones((3, 1)), np.ones((3, 2)), np.ma.masked_all((3, 3)),
                    [[1, None, 0], [0, None, 0], [0, None, 1]]):
        with pytest.raises(ValueError, match="inertia"):
            module.parallel(1, np.zeros(3), inertia, np.zeros(3))
    for mass in (0, -1):
        with pytest.raises(ValueError, match="mass"):
            module.parallel(mass, np.zeros(3), np.eye(3), np.zeros(3))
    with pytest.raises(ValueError, match="centre"):
        module.parallel(1, np.zeros(1), np.eye(3), np.zeros(3))
    with pytest.raises(ValueError, match="about"):
        module.parallel(1, np.zeros(3), np.eye(3), np.zeros((1, 3)))
    with pytest.raises(ValueError, match="parts"):
        module.aggregate([])


def test_extraction_pins_recorded_source_digests(system):
    module = _module()
    assert set(module.EXPECTED_SHA256) == set(module.FILES)
    assert {module.FILES[k]: v for k, v in module.EXPECTED_SHA256.items()} == system["source_sha256"]


def test_extraction_rejects_unpinned_source_before_parsing(tmp_path):
    module = _module()
    for path in module.FILES.values():
        (tmp_path / Path(path).name).write_bytes(b"not the pinned r-test file\n")
    with pytest.raises(ValueError, match="source digest mismatch"):
        module.build(tmp_path)


@pytest.mark.skipif(not os.environ.get(RAW_ENV), reason=f"raw r-test files not present; set {RAW_ENV}")
def test_extraction_reproduces_committed_file(tmp_path):
    _module().main(["x", os.environ[RAW_ENV], str(tmp_path)])
    assert (tmp_path / "system.yml").read_bytes() == (FOLDER / "system.yml").read_bytes()


# Member drag as hull quadratic damping. The HydroDyn input holds three vertical
# members on the hull axis: 9.4 m diameter from z = -120 m to -12 m, a taper to
# 6.5 m at z = -4 m, and 6.5 m up to z = 10 m, SimplCd 0.6 and SimplAxCd 0.
# Comparator, with math only: calm-water strip-theory drag of the column moving
# with the hull about its origin at still water level, F = 0.5 rho Cd |v| v int D dz
# in surge and M = 0.5 rho Cd |w| w int D |z|^3 dz in pitch; constant sections in
# closed form, the taper by a 20,000-strip midpoint sum.


def _hand(rho_te_m3: float) -> tuple[float, float]:
    cd = 0.6
    area = 9.4 * 108.0 + 6.5 * 4.0
    inertia = 9.4 * (120.0**4 - 12.0**4) / 4.0 + 6.5 * 4.0**4 / 4.0
    n = 20000
    for i in range(n):
        z = -12.0 + 8.0 * (i + 0.5) / n
        d = 9.4 + (6.5 - 9.4) * (z + 12.0) / 8.0
        area += d * 8.0 / n
        inertia += d * abs(z) ** 3 * 8.0 / n
    k = 0.5 * rho_te_m3 * cd
    return k * area, k * inertia


def test_surge_and_pitch_damping_match_strip_theory_by_hand(sources):
    basis, data = sources
    rho = basis["environment"]["water_density"]["value"] / 1000.0
    surge, pitch = _hand(rho)
    b = member_quadratic_damping(data, rho)
    assert b[0] == pytest.approx(surge, rel=1e-8)
    assert b[4] == pytest.approx(pitch, rel=1e-6)
    assert b[1] == b[0] and b[3] == b[4]
    assert b[2] == 0.0 and b[5] == 0.0


def test_member_drag_adds_to_existing_quadratic_damping(sources):
    basis, data = copy.deepcopy(sources)
    data["hydrodynamics"]["additional_quadratic_damping"]["value"][0][0] = 100000
    spec = build_oc3_spec(basis, data)
    surge, _ = _hand(spec["environment"]["water"]["density"])
    damping = spec["fowt"]["hull"]["other_quadratic_damping"]
    assert damping[:2] == pytest.approx([surge + 100.0, surge])


def test_spec_carries_the_member_drag(sources):
    basis, data = sources
    spec = build_oc3_spec(basis, data)
    rho = spec["environment"]["water"]["density"]
    surge, pitch = _hand(rho)
    q = spec["fowt"]["hull"]["other_quadratic_damping"]
    assert q[0] == pytest.approx(surge, rel=1e-8) and q[4] == pytest.approx(pitch, rel=1e-6)
    note = spec["fowt"]["source_note"]
    assert "other quadratic damping" in note and "surge-pitch coupling" in note
    assert "drag are not extracted" not in note


def test_member_above_still_water_adds_no_drag(sources):
    _, data = copy.deepcopy(sources)
    base = member_quadratic_damping(data, 1.025)
    # extend the top member (z -4 to 10 m) to 30 m: only its dry part grows
    data["hydrodynamics"]["member_joints"]["value"][3][3] = 30.0
    assert member_quadratic_damping(data, 1.025) == base


def test_off_axis_member_and_axial_drag_are_refused(sources):
    _, data = copy.deepcopy(sources)
    data["hydrodynamics"]["member_joints"]["value"][0][1] = 5.0
    with pytest.raises(ValueError, match="not on the vertical hull axis"):
        member_quadratic_damping(data, 1.025)
    _, data = copy.deepcopy(sources)
    data["hydrodynamics"]["member_simple_coefficients"]["value"]["SimplAxCd"] = 0.2
    with pytest.raises(ValueError, match="axial or marine-growth"):
        member_quadratic_damping(data, 1.025)
