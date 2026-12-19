"""Line type properties are shown in the units the report states (#5071)."""

from types import SimpleNamespace

import pytest

from digitalmodel.solvers.orcaflex.reporting.extractors import materials_extractor
from digitalmodel.solvers.orcaflex.reporting.models import OrcaFlexAnalysisReport
from digitalmodel.solvers.orcaflex.reporting.section_builders.materials import (
    _build_materials_html,
)

PIPE = dict(OD=1.0, ID=0.9, EA=100.0, EIx=10.0, MassPerUnitLength=0.2)


class _Model(dict):
    """Stand-in for an OrcaFlex model: general data and a line type by name."""


def _materials(monkeypatch, pipe=None, **general):
    monkeypatch.setattr(materials_extractor, "ofx", object())
    model = _Model(Pipe=SimpleNamespace(**(PIPE if pipe is None else pipe)))
    model.general = SimpleNamespace(**general)
    return materials_extractor.extract_materials(
        SimpleNamespace(LineType="Pipe", model=model)
    )


def _html(materials):
    return _build_materials_html(
        OrcaFlexAnalysisReport(
            project_name="P", structure_id="S", structure_type="riser", materials=materials
        ),
        include_plotlyjs=False,
    )


def test_si_model_is_unchanged(monkeypatch):
    (lt,) = _materials(monkeypatch, UnitsSystem="SI").line_types
    assert (lt.od, lt.id, lt.ea_kn, lt.ei_knm2) == (1.0, 0.9, 100.0, 10.0)


def test_us_model_is_converted(monkeypatch):
    """1 ft = 0.3048 m; 100 kips = 444.822 kN; 10 kip·ft² = 44.4822 x 0.092903 = 4.13253 kN·m²."""
    materials = _materials(monkeypatch, UnitsSystem="US")
    (lt,) = materials.line_types
    assert lt.od == pytest.approx(0.3048)
    assert lt.wt == pytest.approx(0.01524)
    assert lt.ea_kn == pytest.approx(444.8222, rel=1e-6)
    assert lt.ei_knm2 == pytest.approx(4.13253, rel=1e-5)
    html = _html(materials)
    assert "304.8" in html  # OD in mm
    assert "1000.0" not in html
    assert "0.2 kips/ft" in html  # mass per length keeps the model's units


@pytest.mark.parametrize(
    "force, length, kilonewtons, metres",
    [("N", "mm", 1e-3, 1e-3), ("lbf", "in", 4.4482216152605e-3, 0.0254), ("te", "m", 9.80665, 1.0)],
)
def test_user_model_is_converted(monkeypatch, force, length, kilonewtons, metres):
    (lt,) = _materials(
        monkeypatch, UnitsSystem="User", ForceUnits=force, LengthUnits=length, MassUnits="kg"
    ).line_types
    assert lt.od == pytest.approx(metres)
    assert lt.ea_kn == pytest.approx(100.0 * kilonewtons)
    assert lt.ei_knm2 == pytest.approx(10.0 * kilonewtons * metres**2)


@pytest.mark.parametrize(
    "general", [{}, {"UnitsSystem": "User", "ForceUnits": "furlong", "LengthUnits": "cubit"}]
)
def test_unknown_units_are_not_available(monkeypatch, general):
    materials = _materials(monkeypatch, **general)
    (lt,) = materials.line_types
    assert (lt.od, lt.id, lt.wt, lt.ea_kn, lt.ei_knm2) == (None,) * 5
    assert "Not available: Pipe (EA, EI)." in _html(materials)


def test_missing_stiffness_is_not_drawn_as_zero(monkeypatch):
    pipe = {k: v for k, v in PIPE.items() if k != "EIx"}
    html = _html(_materials(monkeypatch, pipe, UnitsSystem="SI"))
    assert '"y":[100.0]' in html.replace(" ", "")
    assert '"y":[null]' in html.replace(" ", "")
    assert "Not available: Pipe (EI)." in html


def test_zero_stiffness_is_a_value(monkeypatch):
    html = _html(_materials(monkeypatch, {**PIPE, "EIx": 0.0}, UnitsSystem="SI"))
    assert "Not available" not in html
