"""Replay reviewed examples against isolated copies of the real MCP contracts."""

import importlib.util
import runpy
import sys
import textwrap
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reusable/mcp_bindings.py"
EXAMPLE = ROOT / "examples/mcp_bindings/port-contract.yaml"
spec = importlib.util.spec_from_file_location("mcp_bindings", SCRIPT)
bindings = importlib.util.module_from_spec(spec)
spec.loader.exec_module(bindings)


def isolate(tmp_path, monkeypatch, kind, name):
    """Start just before a registration, retaining the test's authored assertions."""
    table = tmp_path / f"mcp_{kind}_functions.yaml"
    test = tmp_path / f"test_{table.stem}.py"
    original = bindings.CONTRACTS
    monkeypatch.setattr(bindings, "CONTRACTS", tmp_path)
    entries = yaml.safe_load((original / table.name).read_text(encoding="utf-8"))[
        "functions"
    ]
    (row,) = [e for e in entries if e["path"].endswith("." + name)]
    entries.remove(row)
    data = yaml.safe_dump(entries, sort_keys=False)
    table.write_text(
        "# Keep this note\nfunctions:\n" + textwrap.indent(data, "  "), encoding="utf-8"
    )
    source = (original / test.name).read_text(encoding="utf-8")
    if kind == "ported":
        start = source.index(f"def _{name}(fn):")
        source = source[:start] + source[source.index("\n\n\n", start) + 3 :]
    else:
        source = "".join(
            line
            for line in source.splitlines(True)
            if not line.startswith(f'    "{name}":')
        )
    test.write_text(source, encoding="utf-8")
    return table, test, row


def save_case(tmp_path, row, **changes):
    case = tmp_path / (
        "port-contract.yaml" if "tool_file" in row else "mcp_candidate.yaml"
    )
    data = {**row, "reviewed": True, **changes}
    data.pop("parameters", None)
    case.write_text(yaml.safe_dump(data), encoding="utf-8")
    return case


@pytest.mark.parametrize(
    ("kind", "name", "fields"),
    [
        ("ported", "absolute_stability_margin", None),
        (
            "ported",
            "monthly_rate",
            {"args": [1000.0, 0.4, 0.5], "kwargs": {"month": 12}},
        ),
        (
            "candidate",
            "line_pressure_drop",
            {
                "selectors": [
                    'result["velocity_m_s"]',
                    'result["friction_factor"]',
                    'result["head_loss_m"]',
                    'result["pressure_drop_kpa"]',
                ]
            },
        ),
        (
            "candidate",
            "touchdown_state",
            {
                "selectors": [
                    "result.line.horizontal_tension_n",
                    "result.line.lift_off_angle_rad",
                    "result.residual_tension_N",
                    "result.residual_curvature_per_m",
                ]
            },
        ),
        (
            "candidate",
            "dirlik_damage",
            {"prepare": "_dirlik_inputs", "reduce": "_dirlik_damage"},
        ),
    ],
)
def test_replay_real_cases(tmp_path, monkeypatch, capsys, kind, name, fields):
    table, test, row = isolate(tmp_path, monkeypatch, kind, name)
    case = EXAMPLE if fields is None else save_case(tmp_path, row, **fields)
    before = table.read_bytes(), test.read_bytes()
    bindings.generate(case, dry=True)
    assert (table.read_bytes(), test.read_bytes()) == before
    diff = capsys.readouterr().out
    assert table.name in diff and test.name in diff

    bindings.generate(case, dry=False)
    after = table.read_bytes(), test.read_bytes()
    assert after[0].startswith(before[0])
    lines = iter(after[1].splitlines())
    assert all(line in lines for line in before[1].splitlines())
    module = runpy.run_path(str(test))
    assert module["ENTRIES"][-1] == row
    if kind == "ported":
        module["test_parameter_names_are_unchanged"](row)
        module["test_reference_value_is_unchanged"](row)
    else:
        assert name in module["PREPARE"] and name in module["REDUCE"]
        module["test_signature_is_stable"](row)
        module["test_worked_case"](row)

    bindings.generate(case, dry=False)
    assert (table.read_bytes(), test.read_bytes()) == after


@pytest.mark.parametrize(
    ("changes", "message"),
    [
        ({"reviewed": False}, "reviewed"),
        ({"source": ""}, "source"),
        ({"path": "os.system"}, "digitalmodel"),
        ({"call": "monthly_rate"}, "duplicate call"),
        ({"call": "x(): pass"}, "identifier"),
        ({"waiver": True}, "unknown fields"),
        ({"expected": float("inf")}, "non-finite"),
        ({"expected": 0}, "pinned"),
        ({"args": []}, "missing a required argument"),
    ],
)
def test_cli_rejects_bad_case_without_writing(
    tmp_path, monkeypatch, capsys, changes, message
):
    table, test, _ = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    before = table.read_bytes(), test.read_bytes()
    case = save_case(
        tmp_path, yaml.safe_load(EXAMPLE.read_text(encoding="utf-8")), **changes
    )
    monkeypatch.setattr(sys, "argv", [str(SCRIPT), "generate", str(case)])
    with pytest.raises(SystemExit) as error:
        bindings.main()
    assert error.value.code != 0
    assert message in capsys.readouterr().err
    assert (table.read_bytes(), test.read_bytes()) == before


def test_duplicate_yaml_key(tmp_path):
    case = tmp_path / "port-contract.yaml"
    case.write_text("reviewed: false\nreviewed: true\n", encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate YAML key"):
        bindings.generate(case, dry=False)


def test_refuse_change_to_pinned_number(tmp_path, monkeypatch):
    table, test, row = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    bindings.generate(EXAMPLE, dry=False)
    before = table.read_bytes(), test.read_bytes()
    replay = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))
    case = save_case(tmp_path, replay, expected=row["expected"] + 1)
    with pytest.raises(ValueError, match="changed contract"):
        bindings.generate(case, dry=False)
    assert (table.read_bytes(), test.read_bytes()) == before


@pytest.mark.parametrize(
    "changes",
    [
        {"selectors": "result.__class__"},
        {"selectors": "result.run()"},
        {"selectors": "result[fn()]"},
        {"reduce": "_missing"},
        {"prepare": "dict()", "selectors": "result.damage_rate"},
    ],
)
def test_refuse_unsafe_candidate(tmp_path, monkeypatch, changes):
    table, test, row = isolate(tmp_path, monkeypatch, "candidate", "dirlik_damage")
    before = table.read_bytes(), test.read_bytes()
    with pytest.raises(ValueError, match="selector|adapter"):
        bindings.generate(save_case(tmp_path, row, **changes), dry=False)
    assert (table.read_bytes(), test.read_bytes()) == before


def test_restore_table_if_second_replacement_fails(tmp_path, monkeypatch):
    table, test, _ = isolate(tmp_path, monkeypatch, "ported", "monthly_rate")
    before = {p: p.read_text(encoding="utf-8") for p in (table, test)}
    replace = Path.replace

    def fail_second(path, target):
        if target == test:
            raise OSError("cannot replace test")
        return replace(path, target)

    monkeypatch.setattr(Path, "replace", fail_second)
    with pytest.raises(OSError, match="cannot replace test"):
        bindings.write_pair(before, {p: "replacement" for p in before})
    assert all(p.read_text(encoding="utf-8") == before[p] for p in before)
