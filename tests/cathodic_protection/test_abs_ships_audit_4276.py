"""Regression for the ABS Ships short-flush final resistance (audit item 10)."""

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
        {"initial": 0.325 / (0.65 + 0.125), "final": 0.38076535924753835}
    )
