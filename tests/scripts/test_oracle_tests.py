"""Negative controls must fail for the intended reason only."""

from runpy import run_path

import pytest

from scripts.reusable import oracle_tests

EXAMPLE = oracle_tests.ROOT / "examples/oracle_tests/oracle_mutations.yml"


def generate(source, output, *options):
    oracle_tests.main(
        [oracle_tests.COMMAND, str(source), "--output", str(output), *options]
    )


def test_reviewed_examples_and_second_run(tmp_path, capsys):
    output = tmp_path / "test_controls.py"
    generate(EXAMPLE, output, "--dry")
    preview = capsys.readouterr().out
    assert not output.exists()
    generate(EXAMPLE, output)
    assert output.read_bytes() == preview.encode("utf-8")
    stamp = output.stat().st_mtime_ns
    generate(EXAMPLE, output)
    assert output.stat().st_mtime_ns == stamp
    assert output.read_bytes() == preview.encode("utf-8")

    cases = run_path(str(output))
    cases["test_oracle_pressure_hold"]()
    cases["test_oracle_depth_verdict"]()
    cases["test_oracle_catenary_span"](tmp_path)


def test_only_the_mutated_assertion_counts(tmp_path, monkeypatch):
    from tests.reporting import test_well_barriers_module_report as report

    output = tmp_path / "test_controls.py"
    generate(EXAMPLE, output)
    case = run_path(str(output))["test_oracle_pressure_hold"]

    def broken(result):
        raise AssertionError("baseline failed")

    monkeypatch.setattr(report, "assert_oracle", broken)
    with pytest.raises(AssertionError, match="baseline failed"):
        case()

    monkeypatch.setattr(report, "assert_oracle", lambda result: None)
    with pytest.raises(pytest.fail.Exception, match="DID NOT RAISE"):
        case()


def test_shared_plug_inputs_only_change_on_selected_path():
    from scripts.reports.build_well_barriers_module_report import calculate
    from tests.reporting.test_well_barriers_module_report import assert_plug_oracle

    result = calculate()
    path = ["inputs", "plug_placement", "zones", 0, "reference_md_m"]
    changed = oracle_tests.mutated_copy(result, path, "add", 100)
    assert changed["inputs"]["plug_placement"]["zones"][0]["reference_md_m"] == 3100
    assert changed["plug_placement"]["inputs"]["zones"][0]["reference_md_m"] == 3000
    # The oracle reads only the second path, so this change must go undetected.
    assert_plug_oracle(changed)


def test_mutation_is_isolated():
    reference = {"rows": [{"value": 3}]}
    changed = oracle_tests.mutated_copy(reference, ["rows", 0, "value"], "multiply", 2)
    assert changed == {"rows": [{"value": 6}]}
    assert reference == {"rows": [{"value": 3}]}


@pytest.mark.parametrize(
    "path, operation, operand, error",
    [
        (["missing"], "replace", "ok", "missing result path"),
        (["rows", 1], "add", 1, "missing result path"),
        (["rows", 0], "add", 1, "finite number"),
        (["rows", 0], "replace", 1, "changes the type"),
        (["rows", 0], "replace", True, "unchanged"),
        (["value"], "multiply", 2, "non-finite"),
    ],
)
def test_invalid_live_result(path, operation, operand, error):
    with pytest.raises(ValueError, match=error):
        oracle_tests.mutated_copy(
            {"rows": [True], "value": 1e308}, path, operation, operand
        )


@pytest.mark.parametrize(
    "original, invalid",
    [
        ("depth_verdict", "pressure_hold"),
        ("depth_verdict", "bad(): pass"),
        (":assert_hand_values", ":missing"),
        (":assert_hand_values", ":assert_hand_values()"),
        ("scripts.reports.build_marine_analysis_module_report:calculate", "os:system"),
        ("replace: optimal", "replace: optimal\n    waiver: true"),
        ("replace: optimal", "replace: optimal\n    add: 1"),
        ("replace: optimal", "replace: optimal\n    replace: marginal"),
        ("replace: optimal", "replace: !!python/name:builtins.print"),
        ("[map, 1, status]", "[map, true, status]"),
        ("[map, 1, status]", "[]"),
        ("add: 0.01", "add: 0"),
        ("add: 0.01", "add: .inf"),
        ("add: 0.01", "add: true"),
    ],
)
def test_bad_row_writes_nothing(tmp_path, capsys, original, invalid):
    source = tmp_path / "oracle_mutations.yml"
    source.write_text(
        EXAMPLE.read_text(encoding="utf-8").replace(original, invalid), encoding="utf-8"
    )
    output = tmp_path / "test_controls.py"
    with pytest.raises(SystemExit) as exc:
        generate(source, output)
    assert exc.value.code != 0
    assert "error:" in capsys.readouterr().err
    assert not output.exists()


def test_missing_input_and_existing_tests(tmp_path):
    output = tmp_path / "test_existing.py"
    with pytest.raises(SystemExit):
        generate(tmp_path / "missing.yml", output)
    assert not output.exists()
    output.write_text("# hand written", encoding="utf-8")
    with pytest.raises(SystemExit):
        generate(EXAMPLE, output)
    assert output.read_text(encoding="utf-8") == "# hand written"
