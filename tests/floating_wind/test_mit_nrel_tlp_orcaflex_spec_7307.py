"""MIT/NREL TLP: OrcaFlex generator spec from basis, system and generator data (#7307).

``docs/domains/orcaflex/wind/fowt-mit-nrel-tlp/system.yml`` is written by
``scripts/fowt/extract_mit_nrel_tlp_system_data.py`` from the OpenFAST/r-test
inputs of case 5MW_TLP_DLL_WTurb_WavesIrr_WavesMulti at commit dd5feaaa
(ElastoDyn, tower, blade, HydroDyn and MAP). ``build_mit_nrel_tlp_spec`` joins
it with ``basis.yml`` and ``generator_data.yml`` through the shared builder.

Comparators, none importing the extraction script:
- the system mass against ``basis.yml`` ``published.system_mass``, the sum of the
  ElastoDyn masses;
- centre of gravity and inertia against a hand-written mass-moment and
  parallel-axis sum over the listed components;
- the centre of buoyancy against the closed form of the one member, an 18 m
  cylinder from z = -47.89 m to 0: z_B = -23.945 m;
- the eight MAP tendons against the printed node coordinates and the repeat
  angles 270 180 90 0 270 180 90;
- vertical balance by hand: eight elastic bars (EA, unstretched length, wet
  weight) against buoyancy minus weight. The still-water solve of
  ``fowt_static_checks`` is checked against the same balance in
  test_fowt_vertical_tendon_7307.py.
"""
from __future__ import annotations

import copy
import importlib.util
import math
import os
from pathlib import Path

import pytest
import yaml

from digitalmodel.floating_wind.mit_nrel_tlp_orcaflex_spec import (
    FOLDER,
    build_mit_nrel_tlp_spec,
    load_sources,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "fowt" / "extract_mit_nrel_tlp_system_data.py"
COMMIT = "dd5feaaaa500ba7283140107806300d551cff0a7"
RAW_ENV = "DIGITALMODEL_MIT_NREL_TLP_RAW"
G = 9.80665


@pytest.fixture(scope="module")
def system():
    return yaml.safe_load((FOLDER / "system.yml").read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def sources():
    return load_sources()


@pytest.fixture(scope="module")
def spec(sources):
    return build_mit_nrel_tlp_spec(*sources)


def _module():
    spec = importlib.util.spec_from_file_location("extract_mit_nrel_tlp_system", SCRIPT)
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
        assert COMMIT in part["source"] and ("MIT_NREL_TLP" in part["source"]
                                             or "5MW_Baseline" in part["source"]), part["name"]


def test_platform_component_spot_values_from_elastodyn(system):
    platform = system["system"]["components"][0]
    # ElastoDyn lines 94-96 give all three products as zero.
    assert "PtfmXYIner, PtfmYZIner and PtfmXZIner are zero" in platform["source"]
    assert platform["mass"] == 8600410.0  # PtfmMass, ElastoDyn line 90
    assert platform["centre"] == [0.0, 0.0, -40.612]  # PtfmCMzt, line 69
    assert platform["inertia"] == [[571624000.0, 0, 0], [0, 571624000.0, 0],
                                   [0, 0, 361408000.0]]  # lines 91-93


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
    assert system["center_of_buoyancy"]["value"] == pytest.approx([0.0, 0.0, -23.945], abs=1e-12)
    volume = math.pi * 18.0 ** 2 / 4 * 47.89
    assert f"{volume:.4f}" in system["center_of_buoyancy"]["source"]
    assert system["hull_length"]["value"] == 18.0


def test_eight_tendons_from_the_map_input(system):
    fairleads, anchors = system["fairleads"]["value"], system["anchors"]["value"]
    assert len(fairleads) == len(anchors) == 8
    # MAP lines 8-9: node 1 (27, 0, depth), node 2 (27, 0, -47.89); repeat
    # 270 180 90 0 270 180 90 gives two tendons at each of 0, 90, 180, 270 deg.
    assert fairleads[0] == [27.0, 0.0, -47.89] and anchors[0] == [27.0, 0.0, -200.0]
    for k, (fair, anchor) in enumerate(zip(fairleads, anchors)):
        a = math.radians(90.0 * (k // 2))
        assert fair[:2] == pytest.approx([27 * math.cos(a), 27 * math.sin(a)], abs=1e-9)
        assert anchor[:2] == pytest.approx(fair[:2], abs=1e-9)  # vertical tendon
        assert fair[2] == -47.89 and anchor[2] == -200.0


@pytest.mark.parametrize("missing", [("anchors",), ("fairleads",), ("anchors", "fairleads")])
def test_tlp_requires_eight_tendon_pairs(sources, missing):
    basis, data = copy.deepcopy(sources)
    for endpoints in missing:
        basis["mooring"][endpoints]["value"].pop()
    with pytest.raises(ValueError, match="eight"):
        build_mit_nrel_tlp_spec(basis, data)


def test_spec_carries_the_sources(spec, system):
    hull = spec["fowt"]["hull"]
    assert hull["name"] == "MIT-NREL TLP" and hull["length"] == 18.0
    assert hull["mass"] == pytest.approx(system["system"]["mass"]["value"] / 1000.0)
    assert hull["displaced_volume"] == 12179.6
    assert hull["centre_of_buoyancy"] == pytest.approx([0.0, 0.0, -23.945])
    # Member drag only (AddBQuad is zero); values in test_barge_tlp_member_drag_7307.py.
    assert hull["other_quadratic_damping"][2] == hull["other_quadratic_damping"][5] == 0.0
    assert spec["environment"]["water"]["depth"] == 200.0
    lines = spec["fowt"]["mooring_lines"]
    assert len(lines) == 8
    assert [line["length"] for line in lines] == [151.73] * 8
    assert all(line["anchor_height_above_seabed"] == 0.0 for line in lines)
    line_type = spec["fowt"]["mooring_line_types"][0]
    assert line_type["minimum_breaking_load"] is None
    assert line_type["axial_stiffness"] == 1500000.0 and line_type["mass_per_length"] == 0.116027


def test_source_note_states_the_departures(spec):
    note = spec["fowt"]["source_note"]
    assert "dd5feaa" in note and "not established" in note
    assert "member strip-theory drag (SimplCd 0.6 on the PropPot member" in note
    assert "member axial drag (SimplAxCd 1.0) acts only where the member diameter changes" in note
    assert "two at each azimuth" in note


def test_spec_validates_and_generates(spec, tmp_path):
    ModularModelGenerator.from_spec(ProjectInputSpec(**copy.deepcopy(spec))).generate(tmp_path)
    assert (tmp_path / "master.yml").exists()


def test_tendons_carry_the_buoyancy_surplus_by_hand(spec, sources):
    """Vertical balance with the tendons as elastic bars, from the spec values.

    Each tendon spans 200 - 47.89 = 152.11 m against an unstretched 151.73 m.
    Top tension = EA (L - L0) / L0 + w L0 / 2 with w the wet weight per metre
    (mass less displaced water of the 0.127 m volume-equivalent diameter). The
    heave offset that closes the balance, with the waterplane and tendon
    stiffness, is bounded at 0.05 m; this is a data-consistency check of the
    source inputs, not a published result.
    """
    basis, data = sources
    fowt = spec["fowt"]
    rho = spec["environment"]["water"]["density"]  # te/m^3
    line_type = fowt["mooring_line_types"][0]
    ea, mass = line_type["axial_stiffness"], line_type["mass_per_length"]  # kN, te/m
    wet = (mass - rho * math.pi * line_type["outer_diameter"] ** 2 / 4) * G  # kN/m
    lines = fowt["mooring_lines"]
    span = lines[0]["fairlead"][2] + spec["environment"]["water"]["depth"]
    assert span == pytest.approx(152.11, abs=1e-9)
    l0 = lines[0]["length"]
    top = ea * (span - l0) / l0 + wet * l0 / 2
    surplus = (rho * fowt["hull"]["displaced_volume"] - fowt["hull"]["mass"]) * G
    c33 = data["hydrodynamics"]["hydrostatic_stiffness_nondimensional"]["value"][2][2]
    stiffness = len(lines) * ea / l0 + rho * G * c33
    offset = (surplus - len(lines) * top) / stiffness
    assert top == pytest.approx(3833.33, rel=1e-5)  # kN per tendon, from the values above
    assert surplus == pytest.approx(31250.0, rel=1e-6)  # kN, buoyancy less weight
    assert abs(offset) < 0.05


def test_non_zero_added_terms_are_refused(sources):
    basis, data = copy.deepcopy(sources)
    data["hydrodynamics"]["additional_linear_stiffness"]["value"][0][0] = 1.0
    with pytest.raises(ValueError, match="AddCLin"):
        build_mit_nrel_tlp_spec(basis, data)
    basis, data = copy.deepcopy(sources)
    data["hydrodynamics"]["additional_linear_damping"]["value"][0][4] = 1.0
    with pytest.raises(ValueError, match="off-diagonal AddBLin"):
        build_mit_nrel_tlp_spec(basis, data)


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
