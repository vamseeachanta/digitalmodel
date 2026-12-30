"""Matched case for SECT WF groups converted in General mode (#6154).

The General line type of a wide flange carries EA, mass per metre, GJ and two
bending stiffnesses instead of a tube OD and ID. Hand values for
``sacs_examples/wf_local`` (README "Sections by hand"), E = 200 GPa,
G = 77.34 GPa, 7.85 t/m3:

- DIM: A = 57 cm2, Iy = 5334.75 cm4, Iz = 433.75 cm4, J = 34 cm4 give
  EA 1,140,000 kN, 0.044745 t/m, GJ 26.2956 kN m2, E Iy 10,669.5 kN m2 and
  E Iz 867.5 kN m2.
- PRP: A = 28.5 cm2, Iy = 1943 cm4, Iz = 142 cm4, J = 6.98 cm4 give
  EA 570,000 kN, 0.0223725 t/m, GJ 5.398332 kN m2, 3,886 and 284 kN m2.
"""

import copy
from ast import literal_eval
from pathlib import Path

import pytest

from digitalmodel.orcaflex.sacs_input import parse_sacinp
from digitalmodel.orcaflex.sacs_matched_case import check_model, load_orcaflex_yml, tally

CASE = Path(__file__).resolve().parents[2] / "src/digitalmodel/orcaflex/data/sacs_examples/wf_local"
SACINP = CASE / "sacinp.wf_local"
GENERAL = CASE / "wf_local_general.yml"


def _checks(edit=None):
    doc = load_orcaflex_yml(GENERAL)
    if edit is not None:
        doc = copy.deepcopy(doc)
        edit({t["Name"]: t for t in doc["LineTypes"]})
    return {c.name: c for c in check_model(parse_sacinp(SACINP), doc)}


def test_general_wf_conversion_passes_every_check():
    checks = check_model(parse_sacinp(SACINP), load_orcaflex_yml(GENERAL))
    assert tally(checks) == {"passed": 21, "failed": 0, "unsupported": 0}


@pytest.mark.parametrize("gid, expected", [
    ("DIM", (1_140_000.0, 0.044745, 26.2956, 0.2930)),
    ("PRP", (570_000.0, 0.0223725, 5.398332, 0.2930)),
])
def test_general_wf_axial_mass_torsion_hand_values(gid, expected):
    check = _checks()[f"GRUP {gid} General EA, mass per m, GJ, Poisson ratio"]
    assert check.status == "passed"
    ea, mass, gj, nu = literal_eval(check.expected)
    assert (ea, mass, gj) == pytest.approx(expected[:3], rel=1e-9)
    assert nu == pytest.approx(expected[3], abs=5e-5)


@pytest.mark.parametrize("gid, expected", [("DIM", (867.5, 10_669.5)), ("PRP", (284.0, 3_886.0))])
def test_general_wf_bending_pair_hand_values(gid, expected):
    check = _checks()[f"GRUP {gid} General bending stiffnesses EIx, EIy (as a pair)"]
    assert check.status == "passed"
    assert literal_eval(check.expected) == pytest.approx(expected, rel=1e-9)
    assert "not established" in check.note


@pytest.mark.parametrize("key, name", [
    ("EA", "EA, mass per m, GJ"),
    ("MassPerUnitLength", "EA, mass per m, GJ"),
    ("GJ", "EA, mass per m, GJ"),
    ("EIy", "bending stiffnesses"),
])
def test_general_wf_wrong_value_fails(key, name):
    def edit(types):
        types["DIM"][key] *= 1.01

    checks = _checks(edit)
    (check,) = [c for n, c in checks.items() if n.startswith("GRUP DIM General") and name in n]
    assert check.status == "failed"


@pytest.mark.parametrize("value", [None, "x", float("nan"), -867.5])
def test_general_wf_missing_or_invalid_stiffness_fails(value):
    def edit(types):
        types["PRP"]["EIy"] = value

    assert _checks(edit)["GRUP PRP General bending stiffnesses EIx, EIy (as a pair)"].status == "failed"


def test_bending_axis_assignment_is_not_checked():
    # Swapping EIx and EIy keeps the pair; the axis orientation is not established.
    def edit(types):
        types["DIM"]["EIx"], types["DIM"]["EIy"] = types["DIM"]["EIy"], types["DIM"]["EIx"]

    assert _checks(edit)["GRUP DIM General bending stiffnesses EIx, EIy (as a pair)"].status == "passed"


def test_registry_lists_the_wf_local_general_conversion():
    from digitalmodel.orcaflex.structural_model_registry import entry_file, get_entry, verify_entry

    entry = get_entry("sacs-wf-local")
    assert entry_file(entry, "orcaflex_yml") == GENERAL
    assert entry["checks"]["matched_case"] == {"passed": 21, "failed": 0, "unsupported": 0}
    # 0.044745 t/m x sqrt(20.30) m + 0.0223725 t/m x 4 m = 0.29109 t (README "Sections by hand")
    assert entry["member_mass_t"] == pytest.approx(0.2911, abs=5e-5)
    assert verify_entry(entry) == []


@pytest.mark.parametrize("key,value", [
    ("OD", 0.17), ("OD", float("nan")), ("OD", 0), ("OD", "0.085191"),
    ("ID", -1), ("ID", False), ("ID", None),
])
def test_general_wf_requires_solid_equal_area_diameter(key, value):
    # DIM's solid circle has D = sqrt(4 x 0.0057 / pi) = 0.085191 m to six decimals.
    checks = _checks(lambda types: types["DIM"].update({key: value}))
    assert any(c.name.startswith("GRUP DIM") and not c.passed for c in checks.values())


def test_zero_net_vertical_axial_load_is_still_missing():
    # Two triangles each carry 2 m x 10 kN/m / 2. Both force and moment cancel.
    card = "LOAD Z  102 103       0    -10      4     10                GLOB UNIF"
    model = parse_sacinp(SACINP.read_text().replace("END", f"LOADCN   1\n{card}\nEND"))
    assert model.load_resultant("1") == ((0, 0, 0), (0, 0, 0))
    checks = check_model(model, load_orcaflex_yml(GENERAL))
    assert any(c.status == "unsupported" and c.expected == 20 for c in checks)


def test_tube_frame_refuses_wf_before_selecting_inertia():
    pytest.importorskip("Pynite")
    from digitalmodel.orcaflex.sacs_frame_analysis import build_frame
    from digitalmodel.orcaflex.sacs_input import SacsInputError

    with pytest.raises(SacsInputError, match="DIM"):
        build_frame(parse_sacinp(SACINP))
