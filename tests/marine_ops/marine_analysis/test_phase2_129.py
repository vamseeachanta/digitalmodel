"""Synthetic validation references and elastic equilibrium."""

import inspect
import json

import numpy as np
import pytest
from matplotlib.axes import Axes

from digitalmodel.marine_ops.marine_analysis.validation import validate_catenary as cat
from digitalmodel.marine_ops.marine_analysis.validation import validate_phase2 as phase


@pytest.fixture
def case(tmp_path, monkeypatch):
    validator = phase.Phase2Validator(tmp_path)
    monkeypatch.setattr(phase.plt, "savefig", lambda *a, **kw: None)
    return validator, validator.generate_excel_reference_data()


def test_frequency_coverage(case):
    validator, refs = case
    ref = refs["hydro"]
    ref["frequencies"] = np.round(ref["frequencies"], 3)
    for kind in ["added_mass", "damping"]:
        ref[kind] = {round(w, 3): x for w, x in ref[kind].items()}
    ref["added_mass"][0.135][0, 0] *= 2
    assert not validator.validate_hydro_coefficients(ref)["passed"]


@pytest.mark.parametrize("module", ["ocimf", "hydro"])
def test_latest_verdict(case, module):
    v, refs = case
    check = v.validate_ocimf_module if module == "ocimf" else v.validate_hydro_coefficients
    ref = refs[module]
    assert check(ref)["passed"]
    ref["headings" if module == "ocimf" else "frequencies"] = []
    assert not check(ref)["passed"]
    v.export_json_summary()
    assert not json.loads((v.output_dir / "validation_summary.json").read_text())[module]["passed"]
    assert "PASSED" not in v.generate_html_dashboard(refs).read_text()


def test_governing_coefficients(case):
    v, refs = case
    ref = refs["ocimf"]
    ref["wind"]["CXw"][0] = ref["current"]["CXc"][0] = 0.5
    result = v.validate_ocimf_module(ref)
    assert not result["passed"]
    assert result["coefficient_errors"]["CXw"][0] == pytest.approx(90)
    assert result["coefficient_errors"]["CXc"][0] == pytest.approx(110)
    assert all(len(errors) == 13 for errors in result["coefficient_errors"].values())


def test_missing_coefficient(case):
    v, refs = case
    refs["ocimf"]["wind"]["CXw"][0] = np.nan
    assert not v.validate_ocimf_module(refs["ocimf"])["passed"]


def test_heatmaps(case, monkeypatch):
    v, refs = case
    for key in ["added_mass", "damping"]:
        refs["hydro"][key][0.1][0, 0] *= 2
    assert not v.validate_hydro_coefficients(refs["hydro"])["passed"]
    cells = []
    monkeypatch.setattr(phase.sns, "heatmap", lambda matrix, **kw: cells.append(matrix[0, 0]))
    v._create_hydro_error_heatmaps(refs)
    assert cells[0] == pytest.approx(50)
    assert cells[5] == pytest.approx(50)


def test_small_nonzero_reference(case):
    v, refs = case
    refs["hydro"]["damping"][3][2, 2] *= 1.08
    result = v.validate_hydro_coefficients(refs["hydro"])
    assert not result["passed"]
    assert result["statistics"]["damping"]["max_error"] == pytest.approx(100*8/108)


def test_force_pairs(case, monkeypatch):
    v, refs = case
    v.validate_ocimf_module(refs["ocimf"])
    points = []
    monkeypatch.setattr(Axes, "scatter", lambda ax, x, y, **kw: points.append((x, y)))
    v._create_scatter_correlation_charts(refs)
    x, y = points[0]
    assert x[0] == pytest.approx(139.65)
    np.testing.assert_allclose(x, y, atol=1e-9)
    html = v.generate_html_dashboard(refs).read_text().lower()
    assert "synthetic" in html and "excel/aqwa" not in html


def test_unstretched_length(capsys):
    assert cat.test_physical_properties()
    assert "900.000000 m" in capsys.readouterr().out


def test_analytical_fixture():
    source = inspect.getsource(cat.validate_excel_reference_case)
    assert "76mm" not in source and "studlink" not in source


def test_single_heading_correlation(case, monkeypatch):
    v, refs = case
    refs["ocimf"]["headings"] = refs["ocimf"]["headings"][:1]
    assert v.validate_ocimf_module(refs["ocimf"])["passed"]
    labels = []
    monkeypatch.setattr(Axes, "text", lambda ax, x, y, text, **kw: labels.append(text))
    v._create_scatter_correlation_charts(refs)
    assert labels.count("R² undefined") == 6
