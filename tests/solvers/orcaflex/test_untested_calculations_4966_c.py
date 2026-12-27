"""Remaining value tests for the #4966 items: tensioner refusals, the riser
support spring and OrcFxAPI detection in the Level 2 validator.

The other functions of these items are covered by
``test_reporting_validation_values_4966.py`` and
``test_opp_and_components_values_4966.py``. No licensed solver is run: the
OrcFxAPI module and the riser model are small stand-ins, and each expected
value is worked by hand in the test.
"""
from __future__ import annotations

import sys
from types import SimpleNamespace

import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.modular_input_validation.level_2_orcaflex import (
    Level2OrcaFlexValidator,
)
from digitalmodel.solvers.orcaflex.orcaflex_model_components import (
    OrcaflexModelComponents,
)

NAN = float("nan")
FT = 0.3048  # m per ft, exact by definition


def _components(n_tensioners=6, stroke_range=30.0, support_tension=2500.0):
    comp = OrcaflexModelComponents()
    comp.riser_model = SimpleNamespace(
        project_tensioners=pd.DataFrame({
            "Row length": [20.0], "Separation between rows": [10.0],
            "vertical_length_of_tensioner": [50.0], "No.of Tensioners": [n_tensioners],
            "stroke_range": [stroke_range], "Tensioner system stiffness": [600.0],
        }),
        stack_up_table=pd.DataFrame({"Component": ["Tensioners", "Joint"]}),
        initial_down_stroke=0.25,
        total_tensioners_tension=6000.0,
        total_support_tension=support_tension,
        model_stroke_in_and_out_limits=False,
        host_name="host", riser_name="riser",
    )
    comp.stack_up_properties_df = pd.DataFrame({
        "elevation_above_MSL": [10.0, -100.0],
        "axial_stretch": [0.1, 0.2],
        "component_bottom_elevation_from_end_A": [400.0, 0.0],
    })
    comp.links = []
    return comp


# --- orcaflex_model_components: support spring ------------------------------


def test_support_spring_link_by_hand():
    comp = _components(support_tension=2500.0)
    comp.add_support_spring()
    # Hang-off: x = y = 0, z = highest stack-up elevation + 30 m = 10 + 30 = 40 m.
    assert comp.tensioner_vessel_hang_off_locations == [[0, 0, 40.0]]
    (link,) = comp.links
    vessel, riser = link[
        "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"
    ]
    # The link adds a further 40 m to the hang-off z: 40 + 40 = 80 m.
    assert vessel == ["host_vessel", 0, 0, 80.0]
    assert riser == ["riser", 0, 0, 0, "End A"]
    # Constant-tension spring: 2500 at 0 m and at 50 m.
    assert link["SpringLength, SpringTension"] == [[0, 2500.0], [50, 2500.0]]
    assert link["LinkType"] == "Spring/Damper" and link["LinearSpring"] == "No"


@pytest.mark.parametrize("bad", [NAN, float("inf")])
def test_support_spring_non_finite_tension_is_refused(bad):
    # Before this fix a NaN tension went into the link table without notice.
    comp = _components(support_tension=bad)
    with pytest.raises(ValueError, match="total_support_tension"):
        comp.add_support_spring()
    assert comp.links == []


# --- orcaflex_model_components: tensioner refusals --------------------------


def test_six_tensioner_count_and_hang_off_height():
    comp = _components()
    comp.tensioner_vessel_locations()
    # z = 10 m + 50 ft * 0.3048 = 10 + 15.24 = 25.24 m for all six.
    assert len(comp.tensioner_vessel_hang_off_locations) == 6
    assert [p[2] for p in comp.tensioner_vessel_hang_off_locations] == pytest.approx([25.24] * 6)


@pytest.mark.parametrize("n", [4, 8])
def test_tensioner_count_other_than_six_is_refused(n):
    comp = _components(n_tensioners=n)
    with pytest.raises(NotImplementedError, match="6 tensioners only"):
        comp.tensioner_vessel_locations()


@pytest.mark.parametrize("stroke", [0.0, -30.0, NAN])
def test_non_positive_stroke_range_is_refused(stroke):
    comp = _components(stroke_range=stroke)
    comp.tensioner_vessel_locations()
    with pytest.raises(ValueError, match="stroke_range"):
        comp.spring_properties()


def test_stroke_range_converted_from_feet():
    # 30 ft * 0.3048 = 9.144 m; 1/4 down-stroke: collapsed = L0 - 2.286 m,
    # extended = L0 + 6.858 m, so extended - collapsed = 9.144 m.
    comp = _components(stroke_range=30.0)
    comp.tensioner_vessel_locations()
    comp.spring_properties()
    assert (comp.tensioner_spring_extended_length
            - comp.tensioner_spring_collapsed_length) == pytest.approx(30 * FT)
    assert (comp.tensioner_spring_initial_length
            - comp.tensioner_spring_collapsed_length) == pytest.approx(2.286)


# --- level_2_orcaflex: OrcFxAPI detection ----------------------------------


def test_orcfxapi_found_with_its_version(monkeypatch):
    monkeypatch.setitem(sys.modules, "OrcFxAPI", SimpleNamespace(Version=lambda: "11.5e"))
    v = Level2OrcaFlexValidator()
    assert (v.orcaflex_available, v.orcaflex_version) == (True, "11.5e")
    assert v.OrcFxAPI is sys.modules["OrcFxAPI"]


def test_orcfxapi_version_unreadable_is_unknown(monkeypatch):
    def version():
        raise RuntimeError("no DLL version")

    monkeypatch.setitem(sys.modules, "OrcFxAPI", SimpleNamespace(Version=version))
    v = Level2OrcaFlexValidator()
    assert (v.orcaflex_available, v.orcaflex_version) == (True, "Unknown")


def test_orcfxapi_missing_is_not_available(monkeypatch):
    # A None entry in sys.modules makes ``import OrcFxAPI`` raise ImportError.
    monkeypatch.setitem(sys.modules, "OrcFxAPI", None)
    v = Level2OrcaFlexValidator()
    assert (v.orcaflex_available, v.orcaflex_version, v.OrcFxAPI) == (False, None, None)
    assert v.get_software_info()["available"] is False


def test_orcfxapi_import_error_other_than_missing_is_not_available(monkeypatch, capsys):
    import builtins

    real_import = builtins.__import__

    def fake_import(name, *args, **kwargs):
        if name == "OrcFxAPI":
            raise OSError("licence DLL failed to load")
        return real_import(name, *args, **kwargs)

    monkeypatch.delitem(sys.modules, "OrcFxAPI", raising=False)
    monkeypatch.setattr(builtins, "__import__", fake_import)
    v = Level2OrcaFlexValidator()
    assert (v.orcaflex_available, v.orcaflex_version) == (False, None)
    assert "licence DLL failed to load" in capsys.readouterr().out


def test_middle_preload():
    comp = _components()
    comp.riser_model.project_tensioners["Separation between rows"] = 20.
    comp.riser_model.project_tensioners["vertical_length_of_tensioner"] = 30.
    comp.stack_up_properties_df["axial_stretch"] = 0.
    comp.add_tensioners()
    for point, link in zip(comp.tensioner_vessel_hang_off_locations, comp.links):
        # 6000 kN / 6 at the actual installed length, including both middle links.
        length = (point[0]**2 + point[1]**2 + (30 * FT)**2)**.5
        rows = link["SpringLength, SpringTension"]
        assert any(x == pytest.approx(length) and force == pytest.approx(1000)
                   for x, force in rows)
