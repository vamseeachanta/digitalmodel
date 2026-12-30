"""Replay reviewed examples against isolated copies of the real MCP contracts."""

import errno
import importlib.util
import os
import runpy
import sys
import textwrap
import threading
from pathlib import Path

import numpy as np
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
    for path in (table, test):
        path.write_bytes(
            path.read_text(encoding="utf-8").replace("\n", "\r\n").encode()
        )
    raw = {p: p.read_bytes() for p in (table, test)}
    before = {p: data.decode("utf-8") for p, data in raw.items()}
    link = os.link

    def fail_second(source, target):
        if Path(target) == test and Path(source).name == test.name:
            raise OSError("cannot replace test")
        return link(source, target)

    monkeypatch.setattr(os, "link", fail_second)
    with pytest.raises(OSError, match="cannot replace test"):
        bindings.write_pair(before, {p: "replacement" for p in before})
    assert {p: p.read_bytes() for p in raw} == raw
    (recovery,) = tmp_path.glob(".mcp_bindings-*")
    assert (recovery / (table.name + ".withdrawn")).is_file()


def save_during_install(monkeypatch, after, edit):
    """Run edit() once, right after write_pair links the draft for the file `after`."""
    link = os.link

    def link_then_edit(source, target):
        link(source, target)
        if Path(target) == after and not edit.done:
            edit.done = True
            edit()

    edit.done = False
    monkeypatch.setattr(os, "link", link_then_edit)


def test_no_hard_links_leaves_originals_in_place(tmp_path, monkeypatch):
    table, test, _ = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    table.write_bytes(table.read_bytes() + b"# unpublished work\n")
    before = {p: p.read_bytes() for p in (table, test)}
    replace = os.replace
    moved = []

    def record_move(source, target):
        if Path(source) in before:
            moved.append(source)
        replace(source, target)

    def unsupported(source, target):
        raise OSError(errno.EOPNOTSUPP, "no hard links")

    monkeypatch.setattr(os, "replace", record_move)
    monkeypatch.setattr(os, "link", unsupported)
    with pytest.raises(OSError, match="no hard links"):
        bindings.generate(EXAMPLE, dry=False)
    assert not moved
    assert {p: p.read_bytes() for p in before} == before


def test_failed_recovery_keeps_unpublished_original(tmp_path, monkeypatch):
    table, test, _ = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    unpublished = table.read_bytes() + b"# unpublished work\n"
    table.write_bytes(unpublished)
    before = test.read_bytes()
    link = os.link

    def fail_at_target(source, target):
        if Path(target) == table:
            raise OSError("cannot link here")
        link(source, target)

    monkeypatch.setattr(os, "link", fail_at_target)
    with pytest.raises(ValueError, match="kept other versions") as error:
        bindings.generate(EXAMPLE, dry=False)
    (saved,) = tmp_path.glob(f".mcp_bindings-*/{table.name}.original")
    assert str(saved) in str(error.value)
    assert saved.read_bytes() == unpublished
    assert test.read_bytes() == before


@pytest.mark.parametrize("window", ["withdraw", "restore"])
def test_atomic_save_during_rollback_survives(tmp_path, monkeypatch, window):
    table, test, _ = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    before = table.read_bytes(), test.read_bytes()
    edit = tmp_path / "editor-save"
    saved = before[0] + b"# saved during rollback\n"
    edit.write_bytes(saved)
    link, replace = os.link, os.replace
    rolling_back = False

    def save_at_boundary(source, target):
        if (
            rolling_back
            and edit.exists()
            and (
                Path(target) == table
                or (window == "withdraw" and Path(source) == table)
            )
        ):
            replace(edit, table)

    def fail_second(source, target):
        nonlocal rolling_back
        if Path(target) == test and Path(source).name == test.name:
            rolling_back = True
            raise OSError("second install failed")
        save_at_boundary(source, target)
        link(source, target)

    def intercept_move(source, target):
        save_at_boundary(source, target)
        replace(source, target)

    monkeypatch.setattr(os, "link", fail_second)
    monkeypatch.setattr(os, "replace", intercept_move)
    with pytest.raises((OSError, ValueError), match="second install failed"):
        bindings.generate(EXAMPLE, dry=False)
    assert not edit.exists()
    versions = [
        table.read_bytes(),
        *(p.read_bytes() for p in tmp_path.glob(f".mcp_bindings-*/{table.name}.*")),
    ]
    assert saved in versions
    (original,) = tmp_path.glob(f".mcp_bindings-*/{table.name}.original")
    assert original.read_bytes() == before[0]
    assert test.read_bytes() == before[1]


@pytest.mark.parametrize("atomic", [True, False])
@pytest.mark.parametrize("kind", ["yaml", "python"])
def test_save_to_installed_contract_stops_generation(
    tmp_path, monkeypatch, capsys, atomic, kind
):
    table, test, _ = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    target, other = (table, test) if kind == "yaml" else (test, table)
    before = other.read_bytes()
    original = target.read_bytes()
    saved = original + b"\n# saved after installation\n"

    def save():
        if atomic:
            edit = tmp_path / "editor-save"
            edit.write_bytes(saved)
            os.replace(edit, target)
        else:
            target.write_bytes(saved)

    save_during_install(monkeypatch, target, save)
    with pytest.raises(ValueError, match="changed during generation"):
        bindings.generate(EXAMPLE, dry=False)
    assert "Added" not in capsys.readouterr().out
    assert saved in [
        target.read_bytes(),
        *(p.read_bytes() for p in tmp_path.glob(f".mcp_bindings-*/{target.name}.*")),
    ]
    (backup,) = tmp_path.glob(f".mcp_bindings-*/{target.name}.original")
    assert backup.read_bytes() == original
    assert other.read_bytes() == before
    runpy.run_path(str(test))["test_table_and_calls_cover_the_same_functions"]()


def test_manual_save_between_replacements_is_kept(tmp_path, monkeypatch):
    """Second reader, round 3: an assertion saved after the YAML swap was erased."""
    table, test, _ = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    before = table.read_bytes()
    authored = b"\n\ndef test_authored():\n    assert True\n"

    def save():
        with open(test, "ab") as handle:
            handle.write(authored)

    saved = test.read_bytes() + authored
    save_during_install(monkeypatch, table, save)
    with pytest.raises(ValueError, match="changed during generation"):
        bindings.generate(EXAMPLE, dry=False)
    assert (table.read_bytes(), test.read_bytes()) == (before, saved)
    (recovery,) = tmp_path.glob(".mcp_bindings-*")
    assert (recovery / (table.name + ".withdrawn")).is_file()


def test_save_to_renamed_original_is_kept(tmp_path, monkeypatch):
    """A second link reaches the old inode without blocking rename on Windows."""
    table, test, _ = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    before = table.read_bytes()
    editor = tmp_path / "editor-view"
    os.link(test, editor)
    authored = b"\n# saved through an open handle\n"
    saved = test.read_bytes() + authored

    def save():
        editor.write_bytes(saved)

    save_during_install(monkeypatch, test, save)
    with pytest.raises(ValueError, match="changed during generation"):
        bindings.generate(EXAMPLE, dry=False)
    assert (table.read_bytes(), test.read_bytes()) == (before, saved)


@pytest.mark.parametrize("when", ["last_read", "after_return"])
def test_late_save_to_original_is_recoverable(tmp_path, monkeypatch, capsys, when):
    """An editor can still write to the renamed original after the last comparison."""
    table, test, _ = isolate(tmp_path, monkeypatch, "ported", "monthly_rate")
    case = save_case(
        tmp_path,
        yaml.safe_load(EXAMPLE.read_text(encoding="utf-8")),
        call="late_example",
    )
    before = {path: path.read_bytes() for path in (table, test)}
    authored = b"\n\ndef test_authored():\n    assert True\n"
    read = Path.read_bytes
    # A second link stands in for a delete-sharing handle on Windows.
    editor = tmp_path / "editor"
    if os.name == "nt":
        os.link(test, editor)
    handle = None if os.name == "nt" else test.open("ab")

    def save():
        if handle is None:
            editor.write_bytes(before[test] + authored)
        else:
            handle.write(authored)
            handle.flush()
            handle.close()

    def read_installed(path):
        if path == table and table.stat().st_size != len(before[table]):
            monkeypatch.setattr(Path, "read_bytes", read)
            save()
        return read(path)

    if when == "last_read":
        monkeypatch.setattr(Path, "read_bytes", read_installed)
    try:
        bindings.generate(case, dry=False)
        if when == "after_return":
            save()
    finally:
        if handle is not None:
            handle.close()
    assert b"late_example" in read(test)
    (recovery,) = tmp_path.glob(".mcp_bindings-*")
    assert str(recovery) in capsys.readouterr().err
    assert read(recovery / (test.name + ".original")) == before[test] + authored
    assert read(recovery / (table.name + ".original")) == before[table]


def test_late_save_to_withdrawn_install_survives_rollback(tmp_path, monkeypatch):
    table, test, _ = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    before = {p: p.read_bytes() for p in (table, test)}
    editor = tmp_path / "editor"

    def edit():
        os.link(table, editor)
        test.write_bytes(before[test] + b"# force rollback\n")

    save_during_install(monkeypatch, table, edit)
    with pytest.raises(ValueError, match="changed during generation"):
        bindings.generate(EXAMPLE, dry=False)
    assert table.read_bytes() == before[table]
    editor.write_bytes(b"# late edit to withdrawn table\n")
    (saved,) = tmp_path.glob(f".mcp_bindings-*/{table.name}.withdrawn")
    assert saved.read_bytes() == editor.read_bytes()


def test_new_file_saved_at_path_is_kept(tmp_path, monkeypatch):
    """A save that recreates the path after the rename is never overwritten."""
    table, test, _ = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    before = table.read_bytes()
    original = test.read_bytes()
    theirs = original + b"\n# saved by an editor that rewrites the file\n"
    replace = os.replace

    def replace_then_save(source, target):
        replace(source, target)
        if Path(source) == test:
            test.write_bytes(theirs)

    monkeypatch.setattr(os, "replace", replace_then_save)
    with pytest.raises(ValueError, match="changed during generation|exists"):
        bindings.generate(EXAMPLE, dry=False)
    assert (table.read_bytes(), test.read_bytes()) == (before, theirs)
    (conflict,) = tmp_path.glob(f".mcp_bindings-*/{test.name}.original")
    assert conflict.read_bytes() == original


def test_edited_original_is_kept_when_path_is_taken(tmp_path, monkeypatch):
    """Both an edited original and a new file at the path survive, one as .original."""
    table, test, _ = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    editor = tmp_path / "editor-view"
    os.link(test, editor)
    replace = os.replace
    theirs = b"# new file\n"

    def replace_then_save(source, target):
        replace(source, target)
        if Path(source) == test:
            editor.write_bytes(editor.read_bytes() + b"# edited original\n")
            test.write_bytes(theirs)

    monkeypatch.setattr(os, "replace", replace_then_save)
    with pytest.raises(ValueError, match="kept other versions"):
        bindings.generate(EXAMPLE, dry=False)
    assert test.read_bytes() == theirs
    (conflict,) = tmp_path.glob(f".mcp_bindings-*/{test.name}.original")
    assert conflict.read_bytes().endswith(b"# edited original\n")


FINITE_VALUES = {
    "path": "digitalmodel.common.validate.finite_values",
    "tool": "finite_values",
    "issue": 1,
    "standard": "none",
    "source": "second reader, round 3",
    "units": {"name": "text", "values": "N/m", "output": "N/m"},
    "limits": {"refused": "NaN"},
    "selectors": "result",
    "output": "loads",
}


@pytest.mark.parametrize("reference", [625, 0, -1000, 12345])
def test_empty_result_fails_any_reference(tmp_path, monkeypatch, reference):
    """Second reader, round 3: an empty array passed against every reference."""
    table, test, row = isolate(tmp_path, monkeypatch, "candidate", "dirlik_damage")
    before = table.read_bytes(), test.read_bytes()
    case = dict(FINITE_VALUES, inputs={"name": "loads", "values": []})
    with pytest.raises(ValueError, match="does not|not one finite number"):
        bindings.generate(save_case(tmp_path, case, expected=reference), dry=False)
    assert (table.read_bytes(), test.read_bytes()) == before


def test_one_value_result_still_generates(tmp_path, monkeypatch):
    """A one-element reference list matches a one-element array result."""
    table, test, _ = isolate(tmp_path, monkeypatch, "candidate", "dirlik_damage")
    case = dict(FINITE_VALUES, inputs={"name": "loads", "values": [625.0]})
    case.update(selectors=["result[0]"], output=["loads"], expected=[625.0])
    bindings.generate(save_case(tmp_path, case), dry=False)
    assert runpy.run_path(str(test))["ENTRIES"][-1]["expected"] == [625.0]


@pytest.mark.parametrize(
    ("got", "expected"),
    [
        (np.array([]), 625),
        ([], [625]),
        (np.array([625.0]), 625),  # one-element array for a scalar
        ([625.0, 1.0], [625]),
        (np.array([[625.0]]), [625]),  # nested
        (None, 625),
        (float("nan"), 625),
        (np.float64("nan"), 625),
        (np.timedelta64(625, "s"), 625),
        (np.datetime64("2026-12-27"), 625),
        (625 + 0j, 625),
        (np.ma.masked, 625),
        (np.ma.array([625.0], mask=[True]), [625]),
        (True, 625),
        (np.bool_(True), 625),
        (625.0, True),
        ("625", 625),
        ({}, {"1": 625}),
        ({2.0: 625}, {"1": 625}),
    ],
)
def test_result_shape_refuses(got, expected):
    with pytest.raises(ValueError):
        bindings.result_shape(got, expected)


@pytest.mark.parametrize(
    ("got", "expected"),
    [
        (np.int32(625), 625),
        (np.float64(625.0), 625),
        (np.array(625.0), 625),  # zero-dimensional
        (np.array([625, 1], dtype=np.int32), [625, 1]),
        ((625.0, False), [625, False]),
        (np.bool_(False), False),
        ({1.0: np.int32(625)}, {"1": 625}),
    ],
)
def test_result_shape_accepts(got, expected):
    bindings.result_shape(got, expected)


@pytest.mark.parametrize(
    ("field", "text"),
    [
        ("expected", "10:25"),  # YAML 1.1 base 60: 10 * 60 + 25 = 625
        ("expected", "1:30.5"),  # 1 * 60 + 30.5 = 90.5
        ("expected", "017"),  # octal: 1 * 8 + 7 = 15
        ("expected", "0x271"),  # hex: 2 * 256 + 7 * 16 + 1 = 625
        ("expected", "6_25"),
        ("expected", "yes"),
        ("args", "[10:00, 200, 100, 0.5, 1.25]"),  # 10 * 60 = 600
    ],
)
def test_refuse_ambiguous_yaml_number(tmp_path, monkeypatch, field, text):
    table, test, _ = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    before = table.read_bytes(), test.read_bytes()
    lines = EXAMPLE.read_text(encoding="utf-8").splitlines()
    lines = [f"{field}: {text}" if s.startswith(f"{field}:") else s for s in lines]
    case = tmp_path / "port-contract.yaml"
    case.write_text("\n".join(lines + ["call: time_probe"]) + "\n", encoding="utf-8")
    with pytest.raises(ValueError, match="ambiguous YAML scalar"):
        bindings.generate(case, dry=False)
    assert (table.read_bytes(), test.read_bytes()) == before


@pytest.mark.parametrize("value", [True, None, "625", [625.0]])
def test_port_expected_must_be_a_number(tmp_path, monkeypatch, value):
    isolate(tmp_path, monkeypatch, "ported", "absolute_stability_margin")
    replay = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))
    with pytest.raises(ValueError, match="expected"):
        bindings.generate(save_case(tmp_path, replay, expected=value), dry=True)


def test_concurrent_generation_keeps_both_additions(tmp_path, monkeypatch):
    """Pause writer A before replacement; writer B must wait, then add on top of A."""
    isolate(tmp_path, monkeypatch, "ported", "monthly_rate")
    table, test, row_a = isolate(
        tmp_path, monkeypatch, "ported", "absolute_stability_margin"
    )
    real = yaml.safe_load(
        (ROOT / "tests/contracts" / table.name).read_text(encoding="utf-8")
    )["functions"]
    (row_b,) = [e for e in real if e["path"].endswith(".monthly_rate")]
    case_b = save_case(tmp_path, row_b, args=[1000.0, 0.4, 0.5], kwargs={"month": 12})
    paused, resume = threading.Event(), threading.Event()
    link = os.link

    def pause_a(*args, **kwargs):
        if threading.current_thread().name == "A" and not paused.is_set():
            paused.set()
            assert resume.wait(30)
        return link(*args, **kwargs)

    monkeypatch.setattr(os, "link", pause_a)
    errors = []

    def run(case):
        try:
            bindings.generate(case, dry=False)
        except BaseException as exc:  # noqa: BLE001 - reported below
            errors.append(exc)

    a = threading.Thread(target=run, args=(EXAMPLE,), name="A")
    b = threading.Thread(target=run, args=(case_b,), name="B")
    a.start()
    assert paused.wait(30)
    b.start()
    b.join(1.0)
    b_waited = b.is_alive()
    resume.set()
    a.join(60)
    b.join(60)
    assert not errors
    assert b_waited, "writer B ran while writer A held the contracts"
    module = runpy.run_path(str(test))
    assert module["ENTRIES"][-2:] == [row_a, row_b]
    module["test_table_and_calls_cover_the_same_functions"]()
    for row in (row_a, row_b):
        module["test_reference_value_is_unchanged"](row)


def test_write_pair_rejects_stale_original(tmp_path, monkeypatch):
    table, test, _ = isolate(tmp_path, monkeypatch, "ported", "monthly_rate")
    before = {p: p.read_bytes().decode("utf-8") for p in (table, test)}
    table.write_bytes(table.read_bytes() + b"# another writer\n")
    changed = table.read_bytes(), test.read_bytes()
    with pytest.raises(ValueError, match="changed during generation"):
        bindings.write_pair(before, {p: "replacement" for p in before})
    assert (table.read_bytes(), test.read_bytes()) == changed
