"""Synthetic inputs and worked cases from the public function contracts."""

from pathlib import Path

import pytest
import yaml

from scripts.reusable import calc_page as page

ROOT = Path(__file__).resolve().parents[2]
EMBEDMENT = "digitalmodel.geotechnical.pipe_embedment.static_embedment"
LAY = "digitalmodel.installation.pipelay.as_laid.touchdown_state"
FOOTING = "digitalmodel.geotechnical.spudcan_tool.spudcan_punch_through"
EXAMPLE = ROOT / "examples/reporting/static_embedment.json"


def case(path):
    file = ROOT / "tests/contracts/mcp_candidate_functions.yaml"
    entries = yaml.safe_load(file.read_text(encoding="utf-8"))["functions"]
    return next(row for row in entries if row["path"] == path)


def test_example_dry_run_and_identical_repeat(tmp_path, capsys):
    stem = tmp_path / "out" / "page"
    args = [EMBEDMENT, str(EXAMPLE), "--out", str(stem)]
    page.main([*args, "--dry"])
    preview = capsys.readouterr().out
    assert not stem.parent.exists()
    page.main(args)
    files = [stem.with_suffix(ext) for ext in (".html", ".md")]
    first = [file.read_bytes() for file in files]
    assert preview == first[1].decode()
    for report in first:
        text = report.decode()
        # Generic undrained example checked by the second implementation in the registry.
        assert "0.05673272689978148" in text
        assert "kN/m" in text and "DNV-RP-F114" in text and "bisection" in text
        assert "Matched the registered worked case" in text
        assert "not established (no utilisation returned)" in text
        assert "Assumptions" in text and "Warnings" in text and page.NOTICE in text
        assert "<script" not in text
    page.main(args)
    assert first == [file.read_bytes() for file in files]


def test_different_input_recomputes_without_claiming_reference():
    inputs = case(EMBEDMENT)["inputs"]
    inputs["submerged_weight_kn_per_m"] *= 2
    rows, _, notes = page.calculate(EMBEDMENT, inputs)
    assert float(rows[0][1]) > case(EMBEDMENT)["expected"][0]
    assert "not evaluated" in notes["Checks"]


def test_nested_result_and_units():
    # Hand calculation in the as-laid guide, horizontal component = 0.8 of tension.
    rows, _, notes = page.calculate(LAY, case(LAY)["inputs"])
    assert rows[0] == ("line.horizontal_tension_n", "400000.0", "N")
    assert rows[-1][-1] == "1/m"
    assert "Matched" in notes["Checks"]


def test_screen_reports_computed_utilisation_and_defaults():
    entry = case(FOOTING)
    rows, inputs, notes = page.calculate(FOOTING, entry["inputs"])
    assert float(rows[0][1]) == pytest.approx(entry["expected"][0])
    ratio = entry["inputs"]["preload_kn"] / float(rows[0][1])
    assert str(ratio) in notes["Utilisation"]
    assert "punch_through_flag = false" in notes["Checks"]
    assert any(row[-1] == "Default" for row in inputs)
    assert "no safety factor" in notes["Assumptions and limits"]


@pytest.mark.parametrize(
    ("data", "reason"),
    [
        ("{}", "diameter_m"),
        ('{"diameter_m": 1e999}', "finite"),
        ('{"diameter_m": NaN}', "finite"),
        ('{"diameter_m": 1, "diameter_m": 2}', "duplicate"),
        ('{"diameter_m": null}', "missing"),
        ("[]", "JSON object"),
        (EXAMPLE.read_text(encoding="utf-8").replace("0.5", "-1"), "diameter_m"),
        (EXAMPLE.read_text(encoding="utf-8").replace("0.5", "true"), "diameter_m"),
    ],
)
def test_bad_input_refused_before_writing(tmp_path, capsys, data, reason):
    file = tmp_path / "bad.json"
    file.write_text(data, encoding="utf-8")
    with pytest.raises(SystemExit) as err:
        page.main([EMBEDMENT, str(file), "--out", str(tmp_path / "page")])
    assert err.value.code != 0 and reason in capsys.readouterr().err
    assert list(tmp_path.iterdir()) == [file]


@pytest.mark.parametrize(
    "path", ["os.system", "digitalmodel._internal.run", "digitalmodel.unknown.call"]
)
def test_untrusted_path_never_imported(path, monkeypatch):
    monkeypatch.setattr(page.importlib, "import_module", lambda name: pytest.fail(name))
    with pytest.raises(ValueError):
        page.calculate(path, {})


@pytest.mark.parametrize(
    "missing", ["standard", "source", "diameter_m", "output", "docstring"]
)
def test_missing_evidence(monkeypatch, missing):
    entry = case(EMBEDMENT)
    monkeypatch.setattr(page, "contract", lambda path: (entry, "contract.yaml"))
    if missing == "docstring":
        monkeypatch.setattr(page.inspect, "getdoc", lambda fn: None)
    elif missing in {"standard", "source"}:
        entry[missing] = ""
    else:
        entry["units"].pop(missing)
    with pytest.raises(ValueError, match="missing"):
        page.calculate(EMBEDMENT, entry["inputs"])


def test_wrong_reference_is_never_copied(monkeypatch):
    entry = case(EMBEDMENT)
    entry["expected"][0] = -1
    monkeypatch.setattr(page, "contract", lambda path: (entry, "contract.yaml"))
    with pytest.raises(ValueError, match="differs"):
        page.calculate(EMBEDMENT, entry["inputs"])


def test_both_outputs_preflighted(tmp_path):
    existing = tmp_path / "report.md"
    existing.write_text("keep", encoding="utf-8")
    with pytest.raises(ValueError, match="overwrite"):
        page.write_reports(tmp_path / "report", "html", "markdown")
    assert existing.read_text(encoding="utf-8") == "keep"
    assert not (tmp_path / "report.html").exists()


def test_escaped_output():
    html, md = page.render(
        "screen", [], [], {"Warnings": "<script> | [link](x)\n# title"}
    )
    assert "<script>" not in html + md
    assert "[link](x)" not in md and "\n# title" not in md


def test_no_unit_inferred_from_an_output_name():
    with pytest.raises(ValueError, match="unit"):
        page.output_units(
            {"output": ["load", "rate"], "units": {"output": "load N; rate"}}
        )


def test_non_finite_result_is_refused(monkeypatch):
    from digitalmodel.geotechnical import pipe_embedment

    original = pipe_embedment.static_embedment

    def broken(**kwargs):
        return {"penetration_m": float("nan"), "z_over_d": 0.0}

    broken.__module__ = original.__module__
    broken.__wrapped__ = original
    broken.__doc__ = original.__doc__
    monkeypatch.setattr(pipe_embedment, "static_embedment", broken)
    with pytest.raises(ValueError, match="finite scalar"):
        page.calculate(EMBEDMENT, case(EMBEDMENT)["inputs"])
