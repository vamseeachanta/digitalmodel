"""Pile axial clay profiles resolved from the geotechnical database (#7316).

The Gulf of Mexico generic normally consolidated clay rows P30 and P31 come
from the OTRC / MMS Project 362 report (June 2006), Fig. 3: su = 80 psf at the
mudline, increasing at 10 psf/ft. 1 psf = 47.880 Pa and 1 ft = 0.3048 m, so
su = 3.830 kPa + 1.571 kPa/m * z.
"""

from __future__ import annotations

import json
import shutil

import pytest

from digitalmodel.geotechnical.pile_axial_cases import evaluate_case, expand_cases
from digitalmodel.geotechnical.pile_axial_soil import (
    PileAxialSoilError,
    load_pile_axial_soils,
    pile_axial_soil_profile,
)

# Caller input for these tests only; not a sourced value of the module.
GAMMA_SUB = 6.0
GAMMA_SUB_SOURCE = "test input"


def test_gom_clay_values_come_from_their_database_rows():
    gom = load_pile_axial_soils()["gom_generic_nc_clay"]
    su0 = gom.values["su_mudline_pa"]
    grad = gom.values["su_gradient_pa_per_m"]
    assert (su0.row_id, su0.locator) == ("P30", "Fig. 3")
    assert su0.value == pytest.approx(80 * 47.880259, rel=1e-6)
    assert (grad.row_id, grad.locator) == ("P31", "Fig. 3 and text")
    assert grad.value == pytest.approx(10 * 47.880259 / 0.3048, rel=1e-6)


def test_profile_is_an_axial_case_clay_profile_with_provenance():
    profile = pile_axial_soil_profile("gom_generic_nc_clay",
                                      submerged_unit_weight_kn_m3=GAMMA_SUB,
                                      submerged_unit_weight_source=GAMMA_SUB_SOURCE)
    assert profile["type"] == "clay"
    assert profile["su_mudline_kpa"] == pytest.approx(3.830, abs=5e-4)
    assert profile["su_gradient_kpa_per_m"] == pytest.approx(1.571, abs=5e-4)
    assert profile["submerged_unit_weight_kn_m3"] == GAMMA_SUB
    assert profile["provenance"]["su_mudline_kpa"]["row_id"] == "P30"
    assert profile["provenance"]["su_gradient_kpa_per_m"]["row_id"] == "P31"
    assert profile["provenance"]["submerged_unit_weight_kn_m3"]["source"] == GAMMA_SUB_SOURCE
    assert "submerged_unit_weight" in profile["gaps"]


def test_database_profile_gives_the_same_capacity_as_the_same_values_typed_in():
    profile = pile_axial_soil_profile("gom_generic_nc_clay",
                                      submerged_unit_weight_kn_m3=GAMMA_SUB,
                                      submerged_unit_weight_source=GAMMA_SUB_SOURCE)
    typed = {"name": "typed", "status": "synthetic", "basis": "same values typed in",
             "type": "clay", "submerged_unit_weight_kn_m3": GAMMA_SUB,
             "su_mudline_kpa": 80 * 0.047880259,
             "su_gradient_kpa_per_m": 10 * 0.047880259 / 0.3048}
    kwargs = dict(water_depths_m=[1000.0], diameters_m=[1.0], penetrations_m=[40.0],
                  tip_condition="closed")
    from_db = evaluate_case(expand_cases(soil_profiles=[profile], **kwargs)[0])
    by_hand = evaluate_case(expand_cases(soil_profiles=[typed], **kwargs)[0])
    assert from_db["total_capacity_kn"] == pytest.approx(by_hand["total_capacity_kn"], rel=1e-9)
    assert from_db["total_capacity_kn"] > 0


def test_onsoy_is_refused_because_no_su_law_covers_the_pile():
    with pytest.raises(PileAxialSoilError, match="not established.*su_mudline_pa"):
        pile_axial_soil_profile("onsoy_soft_clay_unit_ii",
                                submerged_unit_weight_kn_m3=GAMMA_SUB,
                                submerged_unit_weight_source=GAMMA_SUB_SOURCE)


def test_unknown_profile_is_refused():
    with pytest.raises(PileAxialSoilError, match="unknown"):
        pile_axial_soil_profile("nowhere", submerged_unit_weight_kn_m3=GAMMA_SUB,
                                submerged_unit_weight_source=GAMMA_SUB_SOURCE)


@pytest.mark.parametrize("bad", [0.0, -1.0, float("nan"), float("inf"), True, "6"])
def test_submerged_unit_weight_must_be_a_positive_number(bad):
    with pytest.raises(PileAxialSoilError, match="submerged_unit_weight_kn_m3"):
        pile_axial_soil_profile("gom_generic_nc_clay", submerged_unit_weight_kn_m3=bad,
                                submerged_unit_weight_source=GAMMA_SUB_SOURCE)


@pytest.mark.parametrize("bad", [None, "", "  "])
def test_submerged_unit_weight_needs_a_source(bad):
    with pytest.raises(PileAxialSoilError, match="source"):
        pile_axial_soil_profile("gom_generic_nc_clay", submerged_unit_weight_kn_m3=GAMMA_SUB,
                                submerged_unit_weight_source=bad)


def test_a_locator_that_disagrees_with_the_database_is_refused(tmp_path):
    from digitalmodel.geotechnical import pile_axial_soil

    copy = tmp_path / "pile_axial_soil"
    shutil.copytree(pile_axial_soil.DATA_DIR, copy)
    sources = (copy / "sources.yml").read_text(encoding="utf-8")
    (copy / "sources.yml").write_text(sources.replace("P30: Fig. 3,", "P30: Fig. 9,"),
                                      encoding="utf-8")
    with pytest.raises(PileAxialSoilError, match="locator"):
        load_pile_axial_soils(copy)


def test_schema_refuses_an_unknown_parameter(tmp_path):
    from digitalmodel.geotechnical import pile_axial_soil

    copy = tmp_path / "pile_axial_soil"
    shutil.copytree(pile_axial_soil.DATA_DIR, copy)
    data = json.loads((copy / "data.json").read_text(encoding="utf-8"))
    data["soils"][0]["parameters"]["friction_angle_deg"] = "P26"
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(PileAxialSoilError, match="validation failed"):
        load_pile_axial_soils(copy)


def test_an_unread_clause_locator_is_marked_assumed():
    # API RP 2GEO (2011) is paywalled; its Sec. 8 numbering has not been read
    # (after-merge read of #7431). A clause locator stated in the module text
    # must say so instead of being stated as fact.
    import re

    import digitalmodel.geotechnical.pile_axial_soil as module

    doc = " ".join(module.__doc__.split())
    hits = list(re.finditer(r"Sec\. 8\.1\.3", doc))
    assert hits, "the module text names the API alpha method's clause"
    for hit in hits:
        assert doc[hit.end():].startswith(", locator assumed, not read"), doc[hit.start():hit.end() + 40]
    assert "piles.skin_friction_clay" in doc
