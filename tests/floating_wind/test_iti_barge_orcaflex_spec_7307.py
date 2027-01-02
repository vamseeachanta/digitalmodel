"""ITI Energy barge: OrcaFlex generator spec from basis, system and generator data (#7307).

``docs/domains/orcaflex/wind/fowt-iti-barge/system.yml`` is written by
``scripts/fowt/extract_iti_barge_system_data.py`` from the OpenFAST/r-test
inputs of case 5MW_ITIBarge_DLL_WTurb_WavesIrr at commit dd5feaaa (ElastoDyn,
tower, blade, HydroDyn and MAP). ``build_iti_barge_spec`` joins it with
``basis.yml`` and ``generator_data.yml`` through the shared builder.

Comparators, none importing the extraction script:
- the system mass against ``basis.yml`` ``published.system_mass``, the sum of the
  ElastoDyn masses;
- centre of gravity and inertia against a hand-written mass-moment and
  parallel-axis sum over the listed components;
- the centre of buoyancy against the closed form of the one member, a
  45.1352 m cylinder from z = -4 m to 0: z_B = -2 m, volume pi D^2/4 x 4 m;
- the eight MAP lines against the printed node coordinates and the repeat
  angles 90, 180 and 270 degree;
- still-water equilibrium: the mooring vertical load against buoyancy minus
  weight, rho g V - M g, less the heave restoring force.
"""
from __future__ import annotations

import copy
import importlib.util
import math
import os
from pathlib import Path

import pytest
import yaml

from digitalmodel.floating_wind.fowt_static_checks import equilibrium, model_from_spec
from digitalmodel.floating_wind.iti_barge_orcaflex_spec import (
    FOLDER,
    build_iti_barge_spec,
    load_sources,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "fowt" / "extract_iti_barge_system_data.py"
COMMIT = "dd5feaaaa500ba7283140107806300d551cff0a7"
RAW_ENV = "DIGITALMODEL_ITI_BARGE_RAW"
G = 9.80665


@pytest.fixture(scope="module")
def system():
    return yaml.safe_load((FOLDER / "system.yml").read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def sources():
    return load_sources()


@pytest.fixture(scope="module")
def spec(sources):
    return build_iti_barge_spec(*sources)


def _module():
    spec = importlib.util.spec_from_file_location("extract_iti_barge_system", SCRIPT)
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
        assert COMMIT in part["source"] and "ITIBarge4" in part["source"] or \
            "5MW_Baseline" in part["source"], part["name"]


def test_platform_component_spot_values_from_elastodyn(system):
    platform = system["system"]["components"][0]
    # ElastoDyn lines 94-96 give all three products as zero.
    assert "PtfmXYIner, PtfmYZIner and PtfmXZIner are zero" in platform["source"]
    assert platform["mass"] == 5452000.0  # PtfmMass, ElastoDyn line 90
    assert platform["centre"] == [0.0, 0.0, -0.281768]  # PtfmCMzt, line 69
    assert platform["inertia"] == [[726900000.0, 0, 0], [0, 726900000.0, 0],
                                   [0, 0, 1453900000.0]]  # lines 91-93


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


def test_centre_of_buoyancy_of_the_member_cylinder(system):
    assert system["center_of_buoyancy"]["value"] == pytest.approx([0.0, 0.0, -2.0], abs=1e-12)
    volume = math.pi * 45.1352 ** 2 / 4 * 4.0
    assert f"{volume:.4f}" in system["center_of_buoyancy"]["source"]
    assert "not established" in system["center_of_buoyancy"]["source"]
    assert system["hull_length"]["value"] == 45.1352


def test_eight_lines_from_the_map_input(system):
    fairleads, anchors = system["fairleads"]["value"], system["anchors"]["value"]
    assert len(fairleads) == len(anchors) == 8
    # MAP lines 8-11: node 1 (386.92, 171.985), node 3 (171.985, 386.95), both
    # fairleads at (20, 20, -4); the second anchor is printed 386.95, not 386.92.
    assert fairleads[0] == fairleads[1] == [20.0, 20.0, -4.0]
    assert anchors[0] == [386.92, 171.985, -150.0]
    assert anchors[1] == [171.985, 386.95, -150.0]
    for k, (fair, anchor) in enumerate(zip(fairleads, anchors)):
        a = math.radians(90.0 * (k // 2))
        assert fair[0] == pytest.approx(20 * math.cos(a) - 20 * math.sin(a), abs=1e-9)
        assert fair[1] == pytest.approx(20 * math.sin(a) + 20 * math.cos(a), abs=1e-9)
        assert fair[2] == -4.0 and anchor[2] == -150.0
        radius = math.hypot(386.92, 171.985) if k % 2 == 0 else math.hypot(171.985, 386.95)
        assert math.hypot(anchor[0], anchor[1]) == pytest.approx(radius, rel=1e-12)


def test_spec_carries_the_sources(spec, system):
    hull = spec["fowt"]["hull"]
    assert hull["name"] == "ITI Energy barge" and hull["length"] == 45.1352
    assert hull["mass"] == pytest.approx(system["system"]["mass"]["value"] / 1000.0)
    assert hull["displaced_volume"] == 6000.0
    assert hull["centre_of_buoyancy"] == pytest.approx([0.0, 0.0, -2.0])
    # Member drag only (AddBQuad is zero); values in test_barge_tlp_member_drag_7307.py.
    assert hull["other_quadratic_damping"][2] == hull["other_quadratic_damping"][5] == 0.0
    assert spec["environment"]["water"]["depth"] == 150.0
    lines = spec["fowt"]["mooring_lines"]
    assert len(lines) == 8
    assert [line["length"] for line in lines] == [473.312] * 8
    assert all(line["anchor_height_above_seabed"] == 0.0 for line in lines)
    line_type = spec["fowt"]["mooring_line_types"][0]
    assert line_type["minimum_breaking_load"] is None
    assert line_type["axial_stiffness"] == 589000.0 and line_type["mass_per_length"] == 0.130403


def test_barge_radiation_note_quantifies_symmetry_assumption(spec):
    # Pinned Barge.1 lines 27 and 29. Undo the dimensional damping conversion.
    hull = spec["fowt"]["hull"]
    b44 = hull["radiation"][-1]["damping"][3][3] * 125.664 / (2 * math.pi * 1.025)
    assert b44 == pytest.approx(0.1771003)
    note = spec["fowt"]["source_note"]
    assert "22 = 11, 44 = 55, 24 = -15" in note
    assert "B44" in note and "0.1920742" in note and f"{b44:.7f}" in note


def test_source_note_states_the_departures(spec):
    note = spec["fowt"]["source_note"]
    assert "dd5feaa" in note and "not established" in note
    assert "member strip-theory drag (SimplCd 1.0 on the PropPot member" in note
    assert "member axial drag (SimplAxCd 1.0) acts only where the member diameter changes" in note
    assert "6400" in note and "6000" in note


def test_spec_validates_and_generates(spec, tmp_path):
    ModularModelGenerator.from_spec(ProjectInputSpec(**copy.deepcopy(spec))).generate(tmp_path)
    assert (tmp_path / "master.yml").exists()


def test_still_water_mooring_load_equals_buoyancy_minus_weight(spec, system, sources):
    basis, data = sources
    still = equilibrium(model_from_spec(spec))
    q = still["position"]
    # Zero offset is not a published result; the bound is a check that the
    # system mass and mooring weight are consistent with the displacement.
    assert abs(q[2]) < 0.5 and abs(math.degrees(q[4])) < 0.5
    rho = basis["environment"]["water_density"]["value"]
    c33 = data["hydrodynamics"]["hydrostatic_stiffness_nondimensional"]["value"][2][2]
    surplus = (rho * 6000.0 - system["system"]["mass"]["value"]) * G
    heave = rho * G * c33 * q[2]  # restoring change from the heave offset
    assert -still["mooring_load"][2] == pytest.approx(surplus - heave, rel=1e-6)
    # SOURCES.md (Vertical balance) records an elastic catenary solve at the
    # undisplaced position: 257.3 kN vertical per line. The 1e-2 bound covers
    # the 0.13 m settlement, which shortens the suspended length.
    assert -still["mooring_load"][2] == pytest.approx(8 * 257.3e3, rel=1e-2)


def test_non_zero_member_drag_or_added_terms_are_refused(sources):
    basis, data = copy.deepcopy(sources)
    data["hydrodynamics"]["additional_linear_stiffness"]["value"][0][0] = 1.0
    with pytest.raises(ValueError, match="AddCLin"):
        build_iti_barge_spec(basis, data)
    basis, data = copy.deepcopy(sources)
    data["hydrodynamics"]["additional_linear_damping"]["value"][0][4] = 1.0
    with pytest.raises(ValueError, match="off-diagonal AddBLin"):
        build_iti_barge_spec(basis, data)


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
