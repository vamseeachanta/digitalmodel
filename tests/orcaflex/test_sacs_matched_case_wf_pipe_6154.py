"""Matched case for SECT WF groups converted in pipe mode (#6154).

SACS2OrcaFlex 2978783b replaces a wide flange by the annulus with the same
area A and the inertia I = sqrt(Iy Iz) (wf_local README, "Sections by hand"):
OD^2 - ID^2 = 4 A / pi and (OD^2 + ID^2) / 16 = I / A. It writes OD and ID to
six decimals, so area and mass carry a rounding error of up to
pi / 2 (OD + ID) x 0.0000005 m per metre of A; the checker allows that bound.

Hand values: DIM (A 57 cm2, Iy 5334.75, Iz 433.75 cm4) gives OD 0.158046 m and
ID 0.133120 m; PRP (A 28.5 cm2, Iy 1943, Iz 142 cm4) gives 0.128681 and
0.113710 m.
"""

import copy
import math
from pathlib import Path

import pytest

from digitalmodel.orcaflex.sacs_input import parse_sacinp
from digitalmodel.orcaflex.sacs_matched_case import (
    check_converted_model, check_model, load_orcaflex_yml, tally,
)

CASE = Path(__file__).resolve().parents[2] / "src/digitalmodel/orcaflex/data/sacs_examples/wf_local"
SACINP = CASE / "sacinp.wf_local"
PIPE = CASE / "wf_local_pipe.yml"


def _annulus(area_m2, iy_m4, iz_m4):
    inertia = math.sqrt(iy_m4 * iz_m4)
    s, d = 16 * inertia / area_m2, 4 * area_m2 / math.pi  # OD2 + ID2, OD2 - ID2
    return math.sqrt((s + d) / 2), math.sqrt((s - d) / 2)


def _checks(edit=None):
    doc = load_orcaflex_yml(PIPE)
    if edit is not None:
        doc = copy.deepcopy(doc)
        edit({t["Name"]: t for t in doc["LineTypes"]})
    return {c.name: c for c in check_model(parse_sacinp(SACINP), doc)}


def test_hand_annulus_matches_the_written_six_decimals():
    assert [round(x, 6) for x in _annulus(57e-4, 5334.75e-8, 433.75e-8)] == [0.158046, 0.133120]
    assert [round(x, 6) for x in _annulus(28.5e-4, 1943e-8, 142e-8)] == [0.128681, 0.113710]


def test_pipe_wf_conversion_passes_every_check():
    checks = check_model(parse_sacinp(SACINP), load_orcaflex_yml(PIPE))
    failed = [c for c in checks if c.status != "passed"]
    assert failed == []
    assert tally(checks)["failed"] == 0


def test_impossible_wf_annulus_fails_without_aborting_other_checks(tmp_path):
    deck = tmp_path / SACINP.name
    deck.write_text(SACINP.read_text().replace("28.50", "82.50"))
    checks = check_converted_model(deck, PIPE)
    # ID² = 8 sqrt(1943 × 142) / 82.5 - 2 × 82.5 / pi = -1.586096 cm².
    failure = next(c for c in checks if c.name.startswith("GRUP PRP equivalent pipe"))
    assert failure.status == "failed" and "ID" in failure.note
    assert failure.actual == pytest.approx(-1.586096e-4)
    assert any(c.name.startswith("member mass") and c.status == "failed" for c in checks)


def test_pipe_wf_checks_name_the_equivalent_annulus():
    checks = _checks()
    dim = checks["GRUP DIM equivalent pipe OD, ID (A, sqrt(Iy Iz)), density, E, Poisson ratio"]
    assert dim.status == "passed" and "0.158046" in dim.actual
    assert checks["GRUP DIM area (m2)"].status == "passed"


@pytest.mark.parametrize("key, delta", [("OD", 2e-6), ("ID", -2e-6)])
def test_a_diameter_off_by_more_than_half_a_digit_fails(key, delta):
    def edit(types):
        types["DIM"][key] = types["DIM"][key] + delta
    checks = _checks(edit)
    assert checks["GRUP DIM equivalent pipe OD, ID (A, sqrt(Iy Iz)), density, E, Poisson ratio"].status == "failed"


def test_geometric_mean_inertia_is_what_is_checked():
    # An annulus from the major inertia Iy alone is wider than the 0.158046 m one.
    od_arith, id_arith = _annulus(57e-4, 5334.75e-8, 5334.75e-8)
    def edit(types):
        types["DIM"]["OD"], types["DIM"]["ID"] = round(od_arith, 6), round(id_arith, 6)
    checks = _checks(edit)
    assert checks["GRUP DIM equivalent pipe OD, ID (A, sqrt(Iy Iz)), density, E, Poisson ratio"].status == "failed"


def test_member_mass_allows_only_the_diameter_rounding():
    checks = _checks()
    assert checks["member mass vs converted line mass (t)"].status == "passed"

    def edit(types):  # density 1e-4 high: 29 g on 291 kg, above the rounding bound
        types["DIM"]["MaterialDensity"] = types["DIM"]["MaterialDensity"] * (1 + 1e-4)
        types["PRP"]["MaterialDensity"] = types["PRP"]["MaterialDensity"] * (1 + 1e-4)
    assert _checks(edit)["member mass vs converted line mass (t)"].status == "failed"
