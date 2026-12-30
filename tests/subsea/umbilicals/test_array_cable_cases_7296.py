"""Independent Task 49 intermediate array checks, revision fe881630 (#7296)."""

import json
import math
import shutil

import pytest
import yaml

from digitalmodel.parametrics.case_spec import dump_yaml, validate_case_spec
from digitalmodel.subsea.umbilicals.array_cable_cases import (
    DEFAULT_DIRECTORY,
    expand_cases,
    load_catalogue,
)


def test_published_dynamic_types_and_hand_check():
    # task49_intermediate_depth_array.yaml L878–908, L939–953, excluding static types.
    data = load_catalogue()
    rows = {r["conductor_mm2"]: r for r in data["records"]}
    assert {
        size: (row["bending_stiffness_n_m2"], row["minimum_bend_radius_m"])
        for size, row in rows.items()
    } == {
        300: (19916.10897643939, 2.4099228634059946),
        630: (42465.860390790636, 2.759991035821002),
        1000: (68729.18743088475, 3.0535249470757706),
    }
    # FAD 487f901e dynamic_cable_66 L53–60. For 630 mm², D = 183.9994024 mm.
    # 0.00876 D² - 2.053 D + 123.64 = 42.4658604 kN.m², MBR = 15 diameters.
    cable = rows[630]
    assert cable["volume_diameter_m"] == pytest.approx(0.1839994024, abs=5e-11)
    assert cable["bending_stiffness_n_m2"] / 1000 == pytest.approx(42.4658604, abs=5e-8)
    assert cable["minimum_bend_radius_m"] == pytest.approx(15 * 0.1839994024, abs=1e-9)
    assert cable["mass_in_air_kg_m"] == 55.76032503534361
    assert cable["submerged_weight_n_m"] == 279.6370013719994
    assert cable["axial_stiffness_n"] == 658013418.058403
    assert data["citations"]["task49"]["revision"].startswith("fe881630")
    assert data["citations"]["fad"]["revision"].startswith("487f901e")


def test_published_wet_weight_implies_getcableprops_default_gravity():
    # Task 49 fe881630 published (m, w, d_vol): L881/884/893, L896/899/908,
    # L941/944/953. FAD 487f901e cable_properties.py L68 defaults g=9.81 and
    # L119 gives w = (m - pi/4 d^2 rho) g with rho = 1025.
    published = [
        (36.66419531336287, 155.82772548702889, 0.1606615242270663),
        (55.76032503534361, 279.6370013719994, 0.1839994023880668),
        (75.7440231734922, 415.78113966445324, 0.20356832980505138),
    ]
    for m, w, d in published:
        g = w / (m - math.pi / 4 * d**2 * 1025)
        assert g == pytest.approx(9.81, rel=1e-12)
        assert g != pytest.approx(9.80665, rel=1e-6)
    rows = sorted(load_catalogue()["records"], key=lambda r: r["conductor_mm2"])
    assert [r["submerged_weight_n_m"] for r in rows] == [w for _, w, _ in published]


def test_layout_and_three_by_three_matrix_round_trip(tmp_path):
    cases = expand_cases(bend_radii_m=[2.5, 3, 3.5])
    assert len(cases) == len({c["case_id"] for c in cases}) == 9
    assert yaml.safe_load(dump_yaml(cases, tmp_path / "cases.yml").read_text()) == cases
    for case in cases:
        validate_case_spec(case)
        assert case["basis"]["status"] == "synthetic"
        assert "assumed" in case["basis"]["statement"]
        assert case["analysis"]["design_acceptance"] == "not evaluated"
        # Task 49 L833–875 and L974–1009. Two centres at 339.5 ± 64.5/2 m.
        assert case["environment"]["water_depth_m"] == 300
        layout = case["structure"]
        assert (layout["voltage_kv"], layout["span_m"], layout["total_length_m"]) == (66, 300, 486)
        assert layout["bend_stiffener_at_a"] == {
            "material": "polyurethane", "length_m": 4, "base_diameter_m": 0.7, "tip_diameter_m": 0.38,
        }
        assert layout["buoyancy"] == {
            "count": 2, "midpoint_from_a_m": 339.5, "spacing_m": 64.5,
            "module_length_m": 64.5, "module_diameter_m": 0.39, "module_volume_m3": 5.99,
            "centres_from_a_m": [307.25, 371.75],
        }
    assert [case["analysis"]["status"] for case in cases] == [
        "incomplete", "incomplete", "incomplete",
        "fail", "incomplete", "incomplete",
        "fail", "fail", "incomplete",
    ]
    # 630 mm² at 2.5 m and 1000 mm² at 3 m, assumed radii minus published MBR.
    assert cases[3]["analysis"]["radius_margin_m"] == pytest.approx(-0.259991, abs=5e-7)
    assert cases[7]["analysis"]["radius_margin_m"] == pytest.approx(-0.053525, abs=5e-7)


def test_no_rounding_away_a_failure_or_design_pass_at_equality():
    limit = 2.4099228634059946
    below, equal = expand_cases(bend_radii_m=[math.nextafter(limit, 0), limit])[:2]
    assert below["analysis"]["status"] == "fail"
    assert equal["analysis"]["radius_margin_m"] == 0
    assert equal["analysis"]["status"] == "incomplete"


@pytest.mark.parametrize("bad", [
    None, True, "2", [], [2, 2.0], [0], [-1], [None], [True], ["3"], [math.nan],
    [math.inf], [-math.inf], [10**400],
])
def test_bad_radius_axis_refused(bad):
    with pytest.raises(ValueError):
        expand_cases(bend_radii_m=bad)


@pytest.fixture
def catalogue(tmp_path):
    return shutil.copytree(DEFAULT_DIRECTORY, tmp_path / "catalogue")


@pytest.mark.parametrize("field,bad", [
    ("bending_stiffness_n_m2", bad) for bad in
    [None, True, "19916", math.nan, math.inf, -1, 0, 19.91610897643939]
] + [
    ("minimum_bend_radius_m", 0.1), ("conductor_mm2", 150), ("id", "dyn_cab_630"),
    ("citation_ids", ["unknown"]), ("submerged_weight_n_m", 10**400),
])
def test_inconsistent_or_invalid_properties_refused(catalogue, field, bad):
    path = catalogue / "data.json"
    data = json.loads(path.read_text())
    data["records"][0][field] = bad
    path.write_text(json.dumps(data))
    with pytest.raises(ValueError):
        expand_cases(directory=catalogue, bend_radii_m=[3])


@pytest.mark.parametrize("defect", ["spacing", "taper", "duplicate", "source"])
def test_invalid_layout_or_provenance_refused(catalogue, defect):
    path = catalogue / "data.json"
    data = json.loads(path.read_text())
    if defect == "spacing":
        data["layout"]["buoyancy"]["spacing_m"] = 500
    elif defect == "taper":
        data["layout"]["bend_stiffener"]["length_m"] = None
    elif defect == "duplicate":
        data["records"][1] = data["records"][0]
    else:
        sources = catalogue / "sources.yml"
        sources.write_text(sources.read_text().replace("  fad:", "  unknown:"))
    path.write_text(json.dumps(data))
    with pytest.raises(ValueError):
        load_catalogue(catalogue)


def test_three_cited_designs_in_generated_register():
    path = DEFAULT_DIRECTORY.parents[1] / "docs/domains/risers/riser-input-database-register.json"
    row, = [r for r in json.loads(path.read_text())["rows"]
            if r["path"] == "data/dynamic_cables/data.json"]
    assert row["count"] == 3
    assert row["provenance"] == "citation_ids per row resolved in sources.yml"


def test_below_limit_decimal_cannot_be_exported_as_equality():
    from decimal import Decimal

    # Task 49 fe881630, dyn_cab_300. A 1e-16 m shortfall rounds to zero
    # in the float case format. Refuse the unrepresentable load case.
    limit = Decimal("2.4099228634059946")
    with pytest.raises(ValueError, match="bend_radii_m"):
        expand_cases(bend_radii_m=[limit - Decimal("1e-16")])
    assert expand_cases(bend_radii_m=[limit])[0]["analysis"]["radius_margin_m"] == 0
