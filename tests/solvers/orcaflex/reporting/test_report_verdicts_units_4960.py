"""Regression tests for #4960: report verdicts, units and missing values.

No licensed solver is used: OrcaFlex objects are stand-in ``MagicMock``
objects, as in ``test_extractors.py``.
"""
import logging
from unittest.mock import MagicMock, patch

import pytest

from digitalmodel.solvers.orcaflex.reporting.models.design_checks import (
    DesignCheckData,
    UtilizationData,
)
from digitalmodel.solvers.orcaflex.reporting.models.mesh import (
    MeshData,
    MeshQualityData,
)
from digitalmodel.solvers.orcaflex.reporting.models.report import OrcaFlexAnalysisReport
from digitalmodel.solvers.orcaflex.reporting.models.results import ExtremeResultsData

PKG = "digitalmodel.solvers.orcaflex.reporting"


def _report(**kwargs):
    return OrcaFlexAnalysisReport(
        project_name="P", structure_id="S", structure_type="riser", **kwargs
    )


def _line(force_units=None, length_units=None, mass_units=None, z=None):
    line = MagicMock()
    line.Name = "L1"
    line.NodeArclengths = [0.0, 10.0, 20.0, 30.0]
    line.LineType = "LT"
    z = z if z is not None else [-100.0, -150.0, -120.0, -10.0]
    coords = {"X": [0.0, 10.0, 20.0, 30.0], "Y": [0.0] * 4, "Z": z}

    calls = {"X": 0, "Y": 0, "Z": 0}

    def static_result_counted(var, oe):
        if var in coords:
            val = coords[var][calls[var]]
            calls[var] += 1
            return val
        return 1000.0

    line.StaticResult = MagicMock(side_effect=static_result_counted)
    rg = MagicMock()
    rg.Max = [1100.0, 1200.0, 1150.0, 1000.0]
    rg.Min = [900.0] * 4
    line.RangeGraph = MagicMock(return_value=rg)
    line.TimeHistory = MagicMock(return_value=[1.0, 2.0])

    model = MagicMock()
    general = MagicMock(spec=[])  # attributes absent unless set below
    general.RampDuration = 10.0
    if force_units is not None:
        general.ForceUnits = force_units
    if length_units is not None:
        general.LengthUnits = length_units
    if mass_units is not None:
        general.MassUnits = mass_units
    model.general = general
    model.environment.WaterDepth = 200.0
    model.SampleTimes = MagicMock(return_value=[0.0, 1.0])
    lt = MagicMock()
    lt.OD = 0.25
    lt.ID = 0.20
    lt.MassPerUnitLength = 0.15
    lt.EA = 1e6
    lt.EIx = 5e4
    model.__getitem__ = MagicMock(return_value=lt)
    line.model = model
    return line


# ---------------------------------------------------------------------------
# Item 1: overall verdict and per-check status
# ---------------------------------------------------------------------------

class TestVerdicts:
    def test_supplied_pass_with_uc_above_one_is_not_overall_pass(self):
        dc = DesignCheckData(
            code="API RP 2RD",
            checks=[UtilizationData(name="vm", uc=1.5, pass_fail=True)],
        )
        assert dc.overall_pass is False

    def test_supplied_fail_with_uc_below_one_is_not_overall_pass(self):
        dc = DesignCheckData(
            code="API RP 2RD",
            checks=[UtilizationData(name="vm", uc=0.5, pass_fail=False)],
        )
        assert dc.overall_pass is False

    def test_consistent_passing_checks_pass(self):
        dc = DesignCheckData(
            code="API RP 2RD",
            checks=[UtilizationData(name="vm", uc=0.9, pass_fail=True),
                    UtilizationData(name="t", uc=1.0)],
        )
        assert dc.overall_pass is True

    def test_shown_status_never_pass_above_one(self):
        u = UtilizationData(name="vm", uc=1.5, pass_fail=True)
        assert u.shown_pass is False
        assert u.has_conflict is True

    def test_executive_summary_not_compliant_with_conflict(self):
        from digitalmodel.solvers.orcaflex.reporting.section_builders.executive_summary import (
            _build_executive_summary_html,
        )
        r = _report(design_checks=DesignCheckData(
            code="API", checks=[UtilizationData(name="vm", uc=1.5, pass_fail=True)]))
        html = _build_executive_summary_html(r, include_plotlyjs=False)
        assert "<strong>COMPLIANT</strong>" not in html
        assert "NON-COMPLIANT" in html
        assert "ALL PASS" not in html

    def test_design_check_row_shows_fail_above_one(self):
        from digitalmodel.solvers.orcaflex.reporting.section_builders.design_checks import (
            _build_design_checks_html,
        )
        r = _report(design_checks=DesignCheckData(
            code="API", checks=[UtilizationData(name="vm", uc=1.5, pass_fail=True)]))
        html = _build_design_checks_html(r, include_plotlyjs=False)
        assert ">PASS<" not in html
        assert ">FAIL<" in html
        assert "CONFLICT" in html


# ---------------------------------------------------------------------------
# Item 2: force units come from the model
# ---------------------------------------------------------------------------

class TestUnits:
    def test_dynamic_units_from_model(self):
        from digitalmodel.solvers.orcaflex.reporting.extractors.results_extractor import (
            extract_dynamic_results,
        )
        line = _line(force_units="kips", length_units="ft")
        with patch(f"{PKG}.extractors.results_extractor.ofx", MagicMock()):
            res = extract_dynamic_results(line, period=1)
        units = {e.id: e.units for e in res.envelopes}
        assert units == {"te_envelope": "kips", "bm_envelope": "kips·ft"}
        assert res.time_series[0].units == "kips"

    def test_dynamic_units_unknown_when_model_silent(self):
        from digitalmodel.solvers.orcaflex.reporting.extractors.results_extractor import (
            extract_dynamic_results,
        )
        line = _line()
        with patch(f"{PKG}.extractors.results_extractor.ofx", MagicMock()):
            res = extract_dynamic_results(line, period=1)
        assert {e.units for e in res.envelopes} == {"unknown"}

    @pytest.mark.parametrize(
        "system, force, moment, mass_per_length",
        [("SI", "kN", "kN·m", "te/m"), ("US", "kips", "kips·ft", "kips/ft")],
    )
    def test_units_fixed_by_units_system(self, system, force, moment, mass_per_length):
        """An SI or US model gives UnitsSystem only, not the single unit names."""
        from digitalmodel.solvers.orcaflex.reporting.extractors.materials_extractor import (
            extract_materials,
        )
        from digitalmodel.solvers.orcaflex.reporting.extractors.results_extractor import (
            extract_dynamic_results,
        )
        line = _line()
        line.model.general.UnitsSystem = system
        assert not hasattr(line.model.general, "ForceUnits")
        with patch(f"{PKG}.extractors.results_extractor.ofx", MagicMock()):
            res = extract_dynamic_results(line, period=1)
        with patch(f"{PKG}.extractors.materials_extractor.ofx", MagicMock()):
            lt = extract_materials(line).line_types[0]
        assert [e.units for e in res.envelopes] == [force, moment]
        assert lt.mass_per_length_units == mass_per_length

    def test_user_units_system_reads_single_unit_names(self):
        from digitalmodel.solvers.orcaflex.reporting.extractors.model_units import (
            model_units,
        )
        line = _line(force_units="lbf", length_units="ft", mass_units="lbm")
        line.model.general.UnitsSystem = "User"
        assert model_units(line.model) == {"force": "lbf", "length": "ft", "mass": "lbm"}
        assert model_units(line.model, force="N")["force"] == "N"

    def test_static_units_from_model_shown_in_report(self):
        from digitalmodel.solvers.orcaflex.reporting.extractors.results_extractor import (
            extract_static_results,
        )
        from digitalmodel.solvers.orcaflex.reporting.section_builders.results_static import (
            _build_static_results_html,
        )
        line = _line(force_units="kips", length_units="ft")
        with patch(f"{PKG}.extractors.results_extractor.ofx", MagicMock()):
            res = extract_static_results(line)
        assert res.force_units == "kips"
        html = _build_static_results_html(_report(static_results=res), include_plotlyjs=False)
        assert "kips" in html
        assert " kN" not in html and "[kN" not in html

    def test_aggregator_envelope_units_from_model(self):
        from digitalmodel.solvers.orcaflex.reporting.extractors import aggregator
        line = _line(force_units="kips")
        with patch(f"{PKG}.extractors.aggregator.ofx", MagicMock()):
            res = aggregator._extract_dynamic_results_all([line], line.model)
        assert [e.units for e in res.envelopes] == ["kips"]


# ---------------------------------------------------------------------------
# Item 3: mass per length is not density; units from the model
# ---------------------------------------------------------------------------

class TestMaterials:
    def test_mass_per_length_not_density(self):
        from digitalmodel.solvers.orcaflex.reporting.extractors.materials_extractor import (
            extract_materials,
        )
        line = _line(mass_units="te", length_units="m")
        with patch(f"{PKG}.extractors.materials_extractor.ofx", MagicMock()):
            lt = extract_materials(line).line_types[0]
        assert lt.density_kg_m3 is None
        assert lt.mass_per_m_kg_m is None  # model gives te/m, not kg/m
        assert lt.mass_per_length == pytest.approx(0.15)
        assert lt.mass_per_length_units == "te/m"

    def test_materials_table_shows_missing_not_zero(self):
        from digitalmodel.solvers.orcaflex.reporting.models.materials import (
            LineTypeData,
            MaterialData,
        )
        from digitalmodel.solvers.orcaflex.reporting.section_builders.materials import (
            _build_materials_html,
        )
        lt = LineTypeData(name="LT", od=0.25, id=0.2, wt=0.025,
                          mass_per_length=0.15, mass_per_length_units="te/m")
        html = _build_materials_html(_report(materials=MaterialData(line_types=[lt])),
                                     include_plotlyjs=False)
        assert "0.15 te/m" in html or "0.150 te/m" in html
        assert "Density [kg/m³]" not in html or ">-<" in html


# ---------------------------------------------------------------------------
# Item 4: lowest node is not called the touchdown point
# ---------------------------------------------------------------------------

def test_lowest_node_not_labelled_tdp():
    from digitalmodel.solvers.orcaflex.reporting.extractors.geometry_extractor import (
        extract_geometry,
    )
    line = _line()
    with patch(f"{PKG}.extractors.geometry_extractor.ofx", MagicMock()):
        geo = extract_geometry(line)
    labels = [k.label for k in geo.key_points]
    assert not any("TDP" in lbl or "ouchdown" in lbl for lbl in labels)


# ---------------------------------------------------------------------------
# Item 5: mesh verdict compared with its ratio
# ---------------------------------------------------------------------------

def test_mesh_verdict_compared_with_ratio():
    from digitalmodel.solvers.orcaflex.reporting.section_builders.mesh import _build_mesh_html
    mesh = MeshData(total_segment_count=3, quality=MeshQualityData(
        max_adjacent_ratio=4.0, worst_ratio_arc_length_m=1.0, verdict="PASS"))
    assert mesh.quality.has_conflict is True
    html = _build_mesh_html(_report(mesh=mesh), include_plotlyjs=False)
    assert "badge-pass" not in html
    assert "CONFLICT" in html


# ---------------------------------------------------------------------------
# Item 6: missing extreme value is not drawn as zero
# ---------------------------------------------------------------------------

def test_missing_extreme_value_not_zero():
    from digitalmodel.solvers.orcaflex.reporting.section_builders.results_extreme import (
        _build_extreme_results_html,
        _split_mpm_values,
    )
    vals = [{"label": "Te", "value": 1500.0}, {"label": "BM"}, {"label": "C", "value": None}]
    labels, values, missing = _split_mpm_values(vals)
    assert (labels, values, missing) == (["Te"], [1500.0], ["BM", "C"])
    r = _report(extreme_results=ExtremeResultsData(mpm_values=vals))
    html = _build_extreme_results_html(r, include_plotlyjs=False)
    assert "missing" in html.lower() and "BM" in html


# ---------------------------------------------------------------------------
# Item 7: failed per-line extraction produces a message
# ---------------------------------------------------------------------------

def test_failed_line_extraction_is_reported(caplog):
    from digitalmodel.solvers.orcaflex.reporting.extractors import aggregator
    good = _line()
    bad = _line()
    bad.Name = "BadLine"
    bad.RangeGraph = MagicMock(side_effect=RuntimeError("no dynamics"))
    bad.NumberOfSegments = 2
    bad.SegmentLength = MagicMock(side_effect=RuntimeError("no mesh"))
    with patch(f"{PKG}.extractors.aggregator.ofx", MagicMock()), \
            patch(f"{PKG}.extractors.mesh_extractor.ofx", MagicMock()), \
            caplog.at_level(logging.WARNING):
        dyn = aggregator._extract_dynamic_results_all([good, bad], good.model)
        aggregator.extract_mesh_all_lines([bad])
    assert len(dyn.envelopes) == 1
    msgs = " ".join(r.getMessage() for r in caplog.records)
    assert msgs.count("BadLine") >= 2
