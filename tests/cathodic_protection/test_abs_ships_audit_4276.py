"""Regression for the ABS Ships short-flush final resistance (audit item 10)."""

import math
from pathlib import Path

import pytest

from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from tests.cathodic_protection.test_abs_ships_rebuild import _cfg, _write_citation_page


@pytest.fixture
def cfg(tmp_path: Path) -> dict:
    config = _cfg()
    _write_citation_page(tmp_path, revision="2017-12")
    config["citation_repo_root"] = str(tmp_path)
    return config


@pytest.fixture
def short_flush(cfg: dict) -> dict:
    cfg["inputs"]["anode"]["geometry"] = {
        "type": "short_flush",
        "exposed_area_m2": 0.25,
    }
    return cfg


@pytest.mark.parametrize(
    "flag", [{}, {"constant_exposed_area": False}], ids=["omitted", "false"]
)
def test_unequal_exposed_areas(short_flush: dict, flag: dict) -> None:
    geometry = short_flush["inputs"]["anode"]["geometry"]
    geometry.update(final_exposed_area_m2=0.16, **flag)
    result = run_cathodic_protection(short_flush)["results"]
    # ABS 2/6.3, rho = 0.325 ohm m. Final is 0.255938 ohm to six decimals.
    assert result["anode_performance"]["resistance_ohm"] == pytest.approx(
        {"initial": 0.204750, "final": 0.2559375}, rel=0, abs=1e-12
    )
    assert any(
        "short-flush depletion model" in note for note in result["model_assumptions"]
    )


@pytest.mark.parametrize(
    "geometry, field",
    [
        pytest.param({"final_exposed_area_m2": 0}, "final_exposed_area_m2", id="zero"),
        pytest.param(
            {"final_exposed_area_m2": -0.1}, "final_exposed_area_m2", id="negative"
        ),
        pytest.param(
            {"final_exposed_area_m2": 0.25000000001},
            "short-flush depletion model.*final_exposed_area_m2",
            id="area-growth-outside-depletion-model",
        ),
        pytest.param(
            {"constant_exposed_area": "true"},
            "constant_exposed_area must be a boolean",
            id="string-opt-in",
        ),
        pytest.param(
            {"constant_exposed_area": 1},
            "constant_exposed_area must be a boolean",
            id="numeric-opt-in",
        ),
        pytest.param(
            {"constant_exposed_area": False}, "final_exposed_area_m2", id="false-opt-in"
        ),
        pytest.param(
            {"exposed_area_m2": True, "final_exposed_area_m2": 0.16},
            "exposed_area_m2",
            id="boolean-initial",
        ),
        pytest.param(
            {"exposed_area_m2": 2.0, "final_exposed_area_m2": True},
            "final_exposed_area_m2",
            id="boolean-final",
        ),
        pytest.param(
            {"constant_exposed_area": True, "final_exposed_area_m2": 0.16},
            "final_exposed_area_m2",
            id="contradiction",
        ),
    ],
)
def test_invalid_short_flush_input(
    short_flush: dict, geometry: dict, field: str
) -> None:
    short_flush["inputs"]["anode"]["geometry"].update(geometry)
    with pytest.raises(ValueError, match=field):
        run_cathodic_protection(short_flush)


@pytest.mark.parametrize("flag", ["true", 1, None], ids=["string", "integer", "null"])
def test_explicit_final_area_requires_boolean_flag(
    short_flush: dict, flag: object
) -> None:
    short_flush["inputs"]["anode"]["geometry"].update(
        final_exposed_area_m2=0.16, constant_exposed_area=flag
    )
    with pytest.raises(ValueError, match="constant_exposed_area must be a boolean"):
        run_cathodic_protection(short_flush)


@pytest.mark.parametrize(
    "area", [{}, {"final_exposed_area_m2": None}], ids=["missing", "null"]
)
def test_default_resistance_is_unchanged_at_end_of_life(
    short_flush: dict, area: dict
) -> None:
    short_flush["inputs"]["anode"]["geometry"].update(area)
    result = run_cathodic_protection(short_flush)["results"]
    # ABS Sec. 2/7.5.2(c): final resistance equals R = 0.315 * 0.325 / sqrt(0.25).
    assert result["anode_performance"]["resistance_ohm"] == pytest.approx(
        {"initial": 0.204750, "final": 0.204750}
    )
    assert any("2/7.5.2(c)" in note for note in result["model_assumptions"])


@pytest.mark.parametrize(
    "area",
    [{}, {"final_exposed_area_m2": None}, {"final_exposed_area_m2": 0.25}],
    ids=["missing", "null", "equal"],
)
def test_constant_area_basis(short_flush: dict, area: dict) -> None:
    geometry = short_flush["inputs"]["anode"]["geometry"]
    geometry.update(constant_exposed_area=True, **area)
    result = run_cathodic_protection(short_flush)["results"]
    assert result["anode_performance"]["resistance_ohm"] == pytest.approx(
        {"initial": 0.204750, "final": 0.204750}
    )
    assert any(
        "constant exposed area" in note.lower() for note in result["model_assumptions"]
    )


def test_explicit_equal_areas(short_flush: dict) -> None:
    short_flush["inputs"]["anode"]["geometry"]["final_exposed_area_m2"] = 0.25
    result = run_cathodic_protection(short_flush)["results"]
    assert result["anode_performance"]["resistance_ohm"] == pytest.approx(
        {"initial": 0.204750, "final": 0.204750}
    )
    assert not any(
        "constant exposed area" in note.lower() for note in result["model_assumptions"]
    )


def test_long_flush_resistances(cfg: dict) -> None:
    result = run_cathodic_protection(cfg)["results"]
    # Fresh length and width are 0.65 m and 0.125 m. The depleted dimensions
    # follow test_abs_rebuild_depleted_long_flush_geometry_and_output in
    # test_abs_ships_rebuild.py (depleted length plus twice the final radius).
    assert result["anode_performance"]["resistance_ohm"] == pytest.approx(
        {"initial": 0.325 / (0.65 + 0.125), "final": 0.39715442265019724}
    )


@pytest.fixture
def hull(short_flush):
    inputs = short_flush["inputs"]
    inputs["structure"].update(steel_total_area=1000, steel_coated_area=1000,
                               coating_initial_breakdown_factor=2,
                               coating_breakdown_factor_max=6)
    inputs["design_current"].update(dynamic_bare_steel_mA_m2=250, static_bare_steel_mA_m2=250)
    inputs["anode"].pop("protection_potential")
    inputs["anode"]["anode_Utilisation_factor"] = 0.85
    inputs["anode"]["physical_properties"]["net_weight"] = 10
    inputs["layout"].update(actual_max_spacing_m=5, selected_locations=21, anodes_per_location=1)
    return short_flush


def test_partial_coating(hull):
    structure = hull["inputs"]["structure"]
    structure["steel_coated_area"] = 800
    structure.pop("area_coverage")
    result = run_cathodic_protection(hull)["results"]
    assert result["anode_requirements"]["mean_current_A"] == pytest.approx((800 * .04 + 200) * .25)
    assert result["anode_requirements"]["mass_count"] == 120
    assert result["status"]["result"] == "FAIL"
    structure["area_coverage"] = 100
    with pytest.raises(ValueError):
        run_cathodic_protection(hull)


def test_depleted_volume(hull):
    inputs = hull["inputs"]
    inputs["layout"]["selected_locations"] = 25
    inputs["anode"]["geometry"] = dict(type="long_flush", length_m=.65, width_m=.10)
    inputs["anode"]["physical_properties"].update(height=.06, core_cross_section_m2=.0004)
    result = run_cathodic_protection(hull)["results"]
    # ABS Ships (Dec 2017) 2/7.5.1 excludes the steel core from the 10 kg.
    # Recover alloy mass from the reported semi-cylinder, independently
    # of the assumed area calculation. The printed multiplier in 2/7.5.2(a)
    # carried into (b) would imply 1.5π kg and let 25 anodes pass at 15.3066 A.
    geometry = result["anode_performance"]["depleted_geometry"]
    assert geometry["length_m"] == pytest.approx(0.59475)
    alloy_area = math.pi * geometry["radius_m"] ** 2 / 2 - 0.0004
    recovered_kg = alloy_area * geometry["length_m"] * 2750
    assert recovered_kg == pytest.approx(10 * (1 - 0.85))
    assert result["current_demand_A"]["totals"]["final"] == pytest.approx(15)
    assert result["anode_performance"]["current_output_A"]["final_total"] == pytest.approx(14.559, abs=.001)
    assert result["anode_requirements"]["final_output_count"] == 26
    assert result["status"]["result"] == "FAIL"


def test_anaerobic_token(hull):
    inputs = hull["inputs"]
    inputs["design_data"].update(design_life=2, biofouling={"type": "Anaerobic "})
    inputs["layout"]["selected_locations"] = 12
    result = run_cathodic_protection(hull)["results"]
    # ABS Ships 2017, section 2 table 1 and A1 potential.
    assert result["anode_performance"]["current_output_A"]["final_total"] == pytest.approx(12 * .19 / .20475)
    assert result["anode_requirements"]["final_output_count"] == 17
    assert result["status"]["result"] == "FAIL"
    inputs["design_data"]["biofouling"]["type"] = "unknown"
    with pytest.raises(ValueError):
        run_cathodic_protection(hull)


@pytest.mark.parametrize("group,key,value", [
    ("anode", "anode_Utilisation_factor", 1.0),
    ("design_data", "seawater_max_temperature", float("nan")),
    ("layout", "actual_max_spacing_m", True),
])
def test_hull_input_limits(hull, group, key, value):
    hull["inputs"][group][key] = value
    with pytest.raises(ValueError):
        run_cathodic_protection(hull)


@pytest.mark.parametrize("checks", [
    {},
    dict(mass="False", initial_current_output=True, mean_current_output=True,
         final_current_output=True, layout=True),
])
def test_incomplete_verification(hull, monkeypatch, checks):
    from digitalmodel.cathodic_protection import abs_ships

    monkeypatch.setattr(abs_ships, "_checks", lambda *_: checks)
    assert run_cathodic_protection(hull)["results"]["status"]["result"] == "FAIL"
