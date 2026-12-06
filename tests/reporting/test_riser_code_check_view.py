# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Synthetic code-check views reject incomplete or conflicting evidence."""
import copy
import math

import numpy as np
import pytest

from digitalmodel.reporting import Provenance, ProvenanceError
from digitalmodel.riser_reporting import canonical_digest, render_code_check_view
from digitalmodel.riser_reporting import code_check

KEYS = ("method", "references", "assumptions", "workflow_version", "utilisation_limit")


def bind(results, inputs, options):
    metadata = {key: options[key] for key in KEYS}
    provenance = Provenance(code_edition="synthetic-v1", validated_path="screening")
    for kind, identifier, payload in (("spec", "input-record", inputs),
                                     ("workflow_results", "result-record", results),
                                     ("metadata", "method-record", metadata)):
        provenance.add(kind, identifier, digest=canonical_digest(payload))
    options["provenance"] = provenance


def make(code="API_RP_2RD", utilisations=(0.45, 0.82)):
    rows = [dict(arc_length=10.0 + 15.0 * i, tension_kN=1200.5, bending_moment_kNm=85.25,
                 pressure_diff_MPa=0.5, utilisation=u, **{"pass": u <= 1.0})
            for i, u in enumerate(utilisations)]
    if code == "DNV_OS_F201":
        for row in rows:
            del row["pressure_diff_MPa"]
    governing = max(rows, key=lambda row: row["utilisation"])
    results = {"code": code, "points": len(rows), "governing_utilisation": governing["utilisation"],
               "pass": all(row["pass"] for row in rows), "governing_result": dict(governing),
               "results": rows, "results_csv": "/synthetic/run/<i>x.csv"}
    inputs = {"code": code, "inputs": {"arc_lengths": [10.0, 25.0]}}
    options = dict(method="Synthetic supplied-result method", assumptions=None, utilisation_limit=1.0,
                   references=[dict(identifier="Synthetic reference", title="Synthetic code method",
                                    edition="test", locator="test clause", qualification="unverified")],
                   workflow_version="synthetic-v1")
    bind(results, inputs, options)
    return results, inputs, options


@pytest.fixture
def case():
    return make()


def render(results, inputs, options, **extra):
    return render_code_check_view(results, inputs, **options, **extra)


@pytest.mark.parametrize("code", ["API_RP_2RD", "DNV_OS_F201"])
@pytest.mark.parametrize("utilisations", [(0.45, 0.82), (0.45, 1.2)])
def test_order_values_units_and_readback(tmp_path, code, utilisations):
    results, inputs, options = make(code, utilisations)
    before = copy.deepcopy((results, inputs, options))
    html = render(results, inputs, options)
    headings = ("Executive summary", "Inputs and assumptions", "Method and standards",
                "Results", "Critical-location findings", "Conclusions", "Data provenance")
    positions = [html.index(f"<h2>{heading}</h2>") for heading in headings]
    assert positions == sorted(positions)
    passed = utilisations[1] <= 1.0
    for text in ("PASS" if passed else "FAIL", "SCREENING", "Arc length (m)", "Utilisation (1)",
                 f"Governing arc length (m): 25.0; utilisation (1): {utilisations[1]} "
                 + ("&lt;=" if passed else "&gt;") + " 1.0 (supplied limit)",
                 "1200.5", "85.25", "unverified", "input-record", "result-record", "method-record",
                 "Effective tension (kN)" if code == "API_RP_2RD" else "Design tension (kN)",
                 "No plot is rendered"):
        assert text in html
    assert ("Pressure difference (MPa)" in html) == (code == "API_RP_2RD")
    assert html == render(results, inputs, options)
    assert (results, inputs, options) == before
    assert not any(text in html for text in ("<script", "cdn.", "src=", 'href="http'))
    output = tmp_path / "report.html"
    assert render(results, inputs, options, output_path=output) == output
    assert output.read_text(encoding="utf-8") == html


def test_exact_section_reads(case, monkeypatch):
    real = code_check.assemble_report
    def inspect(*args, **kwargs):
        for section in kwargs["sections"]:
            expected = {"result-record", "method-record"}
            if section.key == "inputs":
                expected = {"input-record", "method-record"}
            if section.key == "method":
                expected = {"method-record"}
            assert set(section.reads) == expected
        return real(*args, **kwargs)
    monkeypatch.setattr(code_check, "assemble_report", inspect)
    render(*case)


def test_text_is_escaped_and_csv_shows_only_a_label(case):
    results, inputs, options = case
    payload = '<script>alert("x")</script>'
    inputs["inputs"]["note"] = "<b>x</b>"
    options.update(method=payload, assumptions=[payload], workflow_version=payload)
    options["references"][0].update(identifier=payload, title=payload)
    bind(results, inputs, options)
    html = render(results, inputs, options, title=payload)
    assert payload not in html and "&lt;script&gt;" in html
    section = html[html.index('id="inputs"'):html.index('id="method"')]
    assert "<b>x</b>" not in html and "&lt;b&gt;x&lt;/b&gt;" in section
    assert "&lt;i&gt;x.csv" in html and "/synthetic/run" not in html


@pytest.mark.parametrize("kind", ["spec", "workflow_results", "metadata"])
@pytest.mark.parametrize("defect", ["missing", "digest", "duplicate", "changed"])
def test_evidence_fails_before_write(case, tmp_path, kind, defect):
    results, inputs, options = case
    source = next(s for s in options["provenance"].sources if s.kind == kind)
    if defect == "missing":
        options["provenance"].sources.remove(source)
    elif defect == "digest":
        source.digest = "sha256:" + "0" * 64
    elif defect == "duplicate":
        options["provenance"].sources.append(source.model_copy())
    elif kind == "metadata":
        options["method"] += " changed"
    else:
        {"spec": inputs, "workflow_results": results}[kind]["new"] = 1
    output = tmp_path / "absent.html"
    with pytest.raises((ValueError, ProvenanceError)):
        render(results, inputs, options, output_path=output)
    assert not output.exists()


def _row(results):
    return results["results"][0]


@pytest.mark.parametrize("mutate", [
    lambda r: r.update(code="API_RP_2SK"), lambda r: r.update(code="api_rp_2rd"),
    lambda r: r.update(results=[]), lambda r: r.update(results=None),
    lambda r: _row(r).pop("tension_kN"), lambda r: _row(r).update(extra=1),
    lambda r: r.update(points=3), lambda r: r.update(points=2.0), lambda r: r.update(**{"pass": 1}),
    lambda r: r.update(**{"pass": False}), lambda r: r.update(governing_utilisation=0.45),
    lambda r: r.update(governing_result=dict(_row(r))), lambda r: r.update(**{"pass": False}) or _row(r).update(**{"pass": False}),
    lambda r: r.update(results_csv=""), lambda r: _row(r).update(utilisation=-0.1),
])
def test_invalid_results_fail_before_write(case, tmp_path, mutate):
    results, inputs, options = case
    mutate(results)
    bind(results, inputs, options)
    with pytest.raises(ValueError):
        render(results, inputs, options, output_path=tmp_path / "bad.html")
    assert not (tmp_path / "bad.html").exists()


def test_points_boolean_rejected():
    results, inputs, options = make(utilisations=(0.45,))
    results["points"] = True
    bind(results, inputs, options)
    with pytest.raises(ValueError, match="points"):
        render(results, inputs, options)


def test_governing_row_is_first_maximum():
    results, inputs, options = make(utilisations=(0.82, 0.82))
    results["governing_result"] = dict(results["results"][1])
    bind(results, inputs, options)
    with pytest.raises(ValueError, match="Governing"):
        render(results, inputs, options)


@pytest.mark.parametrize("limit", [1.5, 0.9, None, True, "1.0", float("nan"), float("inf")])
def test_only_tracked_limit_accepted(tmp_path, limit):
    results, inputs, options = make(utilisations=(1.2,))
    _row(results)["pass"] = results["pass"] = results["governing_result"]["pass"] = True
    options["utilisation_limit"] = limit
    if not (isinstance(limit, float) and not math.isfinite(limit)):
        bind(results, inputs, options)
    output = tmp_path / "limit.html"
    with pytest.raises(ValueError, match="utilisation_limit"):
        render(results, inputs, options, output_path=output)
    assert not output.exists()


def test_pass_at_exactly_the_limit():
    results, inputs, options = make(utilisations=(0.5, 1.0))
    assert "PASS" in render(results, inputs, options)


@pytest.mark.parametrize("field", ["arc_length", "tension_kN", "bending_moment_kNm",
                                   "pressure_diff_MPa", "utilisation"])
@pytest.mark.parametrize("value", [None, True, "1,000", float("nan"), float("inf")])
def test_bad_row_numbers(case, tmp_path, field, value):
    results, inputs, options = case
    _row(results)[field] = value
    with pytest.raises((ValueError, ProvenanceError)):
        render(results, inputs, options, output_path=tmp_path / "bad.html")
    assert not (tmp_path / "bad.html").exists()


@pytest.mark.parametrize("status", ["validated", None, "screening", "unvalidated"])
def test_provenance_status(case, status):
    results, inputs, options = case
    options["provenance"].validated_path = status
    if status in ("screening", "unvalidated"):
        assert status.upper() in render(results, inputs, options)
    else:
        with pytest.raises(ProvenanceError):
            render(results, inputs, options)


def test_numpy_real_scalars_render(case):
    results, inputs, options = case
    for row in results["results"] + [results["governing_result"]]:
        row.update(utilisation=np.float64(row["utilisation"]), arc_length=np.float64(row["arc_length"]))
    results["governing_utilisation"] = np.float64(0.82)
    bind(results, inputs, options)
    assert "Governing arc length (m): 25.0" in render(results, inputs, options)
