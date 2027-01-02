"""Synthetic input precedence and invalid inputs for the legacy FFS engine."""

import datetime
import io
import json
import logging
import sys
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.asset_integrity import engine
from digitalmodel.asset_integrity.common import ApplicationManager
from digitalmodel.asset_integrity.common.API579_components import API579_components


@pytest.fixture
def manager(monkeypatch):
    # Supply the repository base configuration in place of external package data.
    base = (Path(__file__).parent / "test_data" / "API579.yml").read_bytes()
    monkeypatch.setattr(ApplicationManager.pkgutil, "get_data", lambda *_: base)
    monkeypatch.setattr(sys, "argv", ["app"])
    return ApplicationManager.ConfigureApplicationInputs("API579")


def check_life(cfg):
    p = cfg["API579Parameters"]
    result = API579_components(cfg).GMLAcceptability({
        "Age": p["Age"], "FCARateFloor": p["FCARateFloor"],
        "FutureCorrosionRate": "Historical", "NominalWT": 0.500,
        "tam": 0.400, "tmm": 0.400, "tmin": 0.300, "FCAml": 0.100,
    })
    # By hand, (0.500 - 0.400) / 5 = 0.020 in/yr, above the base floor.
    # Remaining life = (0.400 - 0.300) / 0.020 = 5 years.
    assert result["futureCorrosionRate"] == pytest.approx(0.020)
    assert result["remainingLife"] == pytest.approx(5.0)


@pytest.mark.parametrize("use_defaults", [False, True])
def test_engine_custom_age_overrides_defaults(manager, tmp_path, use_defaults):
    custom = tmp_path / "case.yml"
    case = {"basename": "API579", "API579Parameters": {"Age": 5}}
    if use_defaults:
        defaults = tmp_path / "defaults.yml"
        defaults.write_text("API579Parameters: {Age: 20, RSFa: 0.85}")
        case["default_yaml"] = str(defaults)
    custom.write_text(yaml.safe_dump(case))
    sys.argv.append(str(custom))
    # engine() passes the decoded case as well as the input file name.
    manager.unify_application_and_default_and_custom_yamls(case)
    check_life(manager.cfg)
    assert manager.cfg["API579Parameters"]["RSFa"] == (0.85 if use_defaults else 0.9)


@pytest.mark.parametrize("launcher", [False, True])
def test_run_uses_its_own_age(manager, tmp_path, launcher):
    if launcher:
        path = tmp_path / "launcher.yml"
        path.write_text("API579Parameters: {Age: 12}")
        sys.argv.append(str(path))
    manager.unify_application_and_default_and_custom_yamls({
        "RunName": "case", "DefaultInputFile": None,
        "CustomInputs": '{"API579Parameters": {"Age": 5}}',
    })
    check_life(manager.cfg)


@pytest.mark.parametrize("contents", ["", "null", ".nan", "true", "0", "-1", "text", "[]", "{}", "["])
def test_invalid_case_does_not_exit_successfully(manager, tmp_path, contents):
    path = tmp_path / "case.yml"
    path.write_text(contents)
    sys.argv.append(str(path))
    with pytest.raises(ValueError, match="case.yml"):
        manager.unify_application_and_default_and_custom_yamls(None)


def test_empty_referenced_defaults_are_rejected(manager, tmp_path):
    defaults = tmp_path / "empty.yml"
    defaults.write_text("")
    path = tmp_path / "case.yml"
    path.write_text(f"default_yaml: {defaults}")
    sys.argv.append(str(path))
    with pytest.raises(ValueError, match="empty.yml"):
        manager.unify_application_and_default_and_custom_yamls(None)


@pytest.mark.parametrize("contents", ["", "false", ".nan", 0, True, float("nan")])
def test_invalid_row_cannot_fall_back_to_base(manager, contents):
    with pytest.raises(ValueError, match="CustomInputs"):
        manager.unify_application_and_default_and_custom_yamls({
            "CustomInputs": contents, "DefaultInputFile": None,
        })


@pytest.mark.parametrize("row", [np.nan, np.ma.masked, np.int32(2), "case", []])
def test_run_record_must_be_a_mapping(manager, row):
    with pytest.raises(ValueError, match="run_dict"):
        manager.configure(row)


@pytest.mark.parametrize("invalid", [None, np.nan, np.ma.masked, np.int32(2)])
def test_mapping_loader_requires_a_document(manager, invalid):
    with pytest.raises(ValueError, match="CustomInputs"):
        manager._load_input_mapping(invalid, "CustomInputs")


@pytest.mark.parametrize("invalid", [None, np.nan, np.ma.masked, np.int32(2)])
def test_mapping_loader_requires_a_name(manager, invalid):
    with pytest.raises(ValueError, match="name"):
        manager._load_input_mapping("basename: API579", invalid)


@pytest.mark.parametrize("value", ["false", "0", "-1", ".nan"])
def test_default_file_must_be_a_path(manager, tmp_path, monkeypatch, value):
    path = tmp_path / "case.yml"
    path.write_text(f"default_yaml: {value}")
    sys.argv.append(str(path))

    # A numeric open() argument would otherwise read or close a process descriptor.
    def open_input(file, *args, **kwargs):
        if isinstance(file, int):
            return io.StringIO("API579Parameters: {Age: 50}")
        return open(file, *args, **kwargs)

    monkeypatch.setattr(ApplicationManager, "open", open_input, raising=False)
    with pytest.raises(ValueError, match="default_yaml"):
        manager.unify_application_and_default_and_custom_yamls(None)


@pytest.fixture
def batch_dir(tmp_path, monkeypatch):
    # configure() writes results and logs below the working directory.
    monkeypatch.chdir(tmp_path)
    root = logging.getLogger()
    handlers = list(root.handlers)
    yield tmp_path
    for handler in root.handlers[len(handlers):]:
        handler.close()
    root.handlers[:] = handlers


def configure_row(manager, custom_inputs, default_input_file=None):
    return manager.configure({
        "RunName": "case", "DefaultInputFile": default_input_file,
        "CustomInputs": custom_inputs,
    })


@pytest.mark.parametrize("launcher", [False, True])
def test_row_applies_its_embedded_defaults(manager, batch_dir, launcher):
    if launcher:
        path = batch_dir / "launcher.yml"
        path.write_text("API579Parameters: {Age: 12}")
        sys.argv.append(str(path))
    defaults = batch_dir / "defaults.yml"
    defaults.write_text("API579Parameters: {Age: 5}")
    cfg = configure_row(manager, json.dumps({
        "basename": "API579", "default_yaml": str(defaults),
        "API579Parameters": {"RSFa": 0.85},
    }))
    check_life(cfg)
    assert cfg["API579Parameters"]["RSFa"] == 0.85
    assert cfg["Analysis"]["DefaultInputFile"] == str(defaults)


def test_row_with_two_different_defaults_is_rejected(manager, batch_dir):
    first, second = batch_dir / "first.yml", batch_dir / "second.yml"
    first.write_text("API579Parameters: {Age: 5}")
    second.write_text("API579Parameters: {Age: 20}")
    with pytest.raises(ValueError, match="different files"):
        configure_row(manager, json.dumps({
            "default_yaml": str(first), "API579Parameters": {"RSFa": 0.85},
        }), default_input_file=str(second))


@pytest.mark.parametrize("launcher", [False, True])
def test_row_configure_creates_its_output_folders(manager, batch_dir, launcher):
    if launcher:
        path = batch_dir / "launcher.yml"
        path.write_text("API579Parameters: {Age: 12}")
        sys.argv.append(str(path))
    cfg = configure_row(manager, '{"API579Parameters":{"Age":5}}')
    check_life(cfg)
    assert Path(cfg["Analysis"]["result_folder"]).is_dir()
    assert Path(cfg["Analysis"]["log_folder"]).is_dir()


def test_json_row_keeps_windows_paths(manager, batch_dir):
    cfg = configure_row(manager, json.dumps({
        "API579Parameters": {"Age": 5},
        "ReadingSets": [{"io": r"C:\new\survey.xlsx"}],
    }))
    check_life(cfg)
    assert cfg["ReadingSets"][0]["io"] == r"C:\new\survey.xlsx"


@pytest.mark.parametrize("quote", ["'", ""])
def test_yaml_row_opens_literal_defaults_path(manager, batch_dir, quote):
    name = r"defaults\new.yml"
    defaults = batch_dir / name
    defaults.parent.mkdir(exist_ok=True)
    defaults.write_text("API579Parameters: {Age: 5}", encoding="utf-8")
    # A newline inserted before YAML parsing folds to a space inside quotes.
    (batch_dir / "defaults ew.yml").write_text(
        "API579Parameters: {Age: 20}", encoding="utf-8"
    )
    row = f"default_yaml: {quote}{name}{quote}\nbasename: API579\n"
    launcher = batch_dir / "launcher.yml"
    launcher.write_text(row, encoding="utf-8")
    sys.argv.append(str(launcher))

    cfg = configure_row(manager, row)
    check_life(cfg)
    assert cfg["Analysis"]["DefaultInputFile"] == name


def test_plain_path_with_adjacent_backslashes_is_not_a_blank_line(manager):
    row = manager._decode_custom_inputs(r"default_yaml: folder\n\new.yml")
    assert row == {"default_yaml": r"folder\n\new.yml"}


def test_yaml_row_keeps_workbook_path(manager, batch_dir):
    cfg = configure_row(manager, r"""
API579Parameters: {Age: 5}
ReadingSets:
  - io: 'C:\new\survey.xlsx'
""")
    check_life(cfg)
    assert cfg["ReadingSets"][0]["io"] == r"C:\new\survey.xlsx"


def test_legacy_escaped_row_still_decodes(manager, batch_dir):
    # Older rows store YAML with literal backslash-n line breaks.
    cfg = configure_row(manager, r"API579Parameters:\n  Age: 5\nNote: \'kept\'")
    check_life(cfg)
    assert cfg["Note"] == "kept"


def test_legacy_escaped_single_field_is_not_a_flat_key(manager, batch_dir):
    cfg = configure_row(manager, r"API579Parameters:\n  Age: 5")
    check_life(cfg)


@pytest.mark.parametrize("row", [
    r"default_yaml: defaults.yml # basis\n'API579Parameters': {Age: 5}",
    r"Note: O'Brien\ndefault_yaml: 'defaults.yml' # basis\nAPI579Parameters: {Age: 5}",
    r"default_yaml: defaults.yml # design basis\nAPI579Parameters: {Age: 5}",
    r"default_yaml: defaults.yml\n\nAPI579Parameters: {Age: 5}",
    r"API579Parameters:\n  Age: 5\n\n  RSFa: 0.85",
    r"API579Parameters:\n  Age: 5\n  # design basis\n  RSFa: 0.85",
    r"default_yaml: \'defaults.yml\' # engineer's basis\nAPI579Parameters: {Age: 5}",
])
def test_legacy_launcher_preserves_age_across_comments_and_blanks(
    manager, batch_dir, monkeypatch, row,
):
    (batch_dir / "defaults.yml").write_text(
        "API579Parameters: {Age: 20, RSFa: 0.85}", encoding="utf-8"
    )
    launcher = batch_dir / "launcher.yml"
    launcher.write_text(
        "basename: API579\nRunName: case\nAPI579Parameters: {Age: 5}\n"
        f"CustomInputs: |-\n  {row}",
        encoding="utf-8",
    )
    monkeypatch.setattr(engine, "API579", lambda cfg: cfg)
    monkeypatch.setattr(engine, "save_cfg", lambda cfg_base: None)
    cfg = engine.engine(str(launcher))
    assert cfg["API579Parameters"]["Age"] == 5
    assert cfg["API579Parameters"]["RSFa"] == 0.85
    check_life(cfg)


def test_legacy_comment_cannot_hide_an_invalid_tab_before_the_colon(manager):
    row = "default_yaml: defaults.yml # basis\\nAPI579Parameters\t: {Age: 5}"
    with pytest.raises(ValueError, match="CustomInputs"):
        manager._decode_custom_inputs(row)


@pytest.mark.parametrize("row, expected_file", [
    (r"default_yaml: defaults.yml # basis\nAPI579Parameters : {Age: 5}", "defaults.yml"),
    (r"API579Parameters:\n  Age : 5", None),
    (r"API579Parameters: {Age: 5}\n", None),
    (r"default_yaml: d5.yml\n", "d5.yml"),
    (r"default_yaml: 'Line\n12.yml'\n", r"Line\n12.yml"),
    (r"default_yaml: \'Line\n12.yml\'\n", r"Line\n12.yml"),
])
def test_legacy_launcher_accepts_spaced_keys_and_row_terminators(
    manager, batch_dir, monkeypatch, row, expected_file,
):
    (batch_dir / "defaults.yml").write_text("API579Parameters: {Age: 20}", encoding="utf-8")
    for name in ("d5.yml", r"Line\n12.yml"):
        path = batch_dir / name
        path.parent.mkdir(exist_ok=True)
        path.write_text("API579Parameters: {Age: 5}", encoding="utf-8")
    launcher = batch_dir / "launcher.yml"
    launcher.write_text(
        "basename: API579\nRunName: case\nAPI579Parameters: {Age: 12}\n"
        f"CustomInputs: |-\n  {row}",
        encoding="utf-8",
    )
    monkeypatch.setattr(engine, "API579", lambda cfg: cfg)
    monkeypatch.setattr(engine, "save_cfg", lambda cfg_base: None)
    cfg = engine.engine(str(launcher))
    assert cfg["API579Parameters"]["Age"] == 5
    assert cfg["Analysis"]["DefaultInputFile"] == expected_file
    check_life(cfg)


@pytest.mark.parametrize("quote", ["'", r"\'"])
def test_legacy_launcher_keeps_literal_defaults_path(manager, batch_dir, monkeypatch, quote):
    name = r"Line\n12.yml"
    defaults = batch_dir / name
    defaults.parent.mkdir(exist_ok=True)
    defaults.write_text("API579Parameters: {Age: 5}", encoding="utf-8")
    (batch_dir / "Line 12.yml").write_text(
        "API579Parameters: {Age: 20}", encoding="utf-8"
    )
    launcher = batch_dir / "launcher.yml"
    launcher.write_text(
        "basename: API579\nRunName: case\nAPI579Parameters: {Age: 5}\n"
        "CustomInputs: |-\n"
        rf"  default_yaml: {quote}{name}{quote}\nAPI579Parameters: {{RSFa: 0.85}}",
        encoding="utf-8",
    )
    # Exercise the launcher and configuration without running a workbook assessment.
    monkeypatch.setattr(engine, "API579", lambda cfg: cfg)
    monkeypatch.setattr(engine, "save_cfg", lambda cfg_base: None)
    cfg = engine.engine(str(launcher))
    assert cfg["Analysis"]["DefaultInputFile"] == name
    assert cfg["API579Parameters"]["RSFa"] == 0.85
    check_life(cfg)


@pytest.mark.parametrize("quote", ["'", r"\'"])
def test_legacy_row_keeps_field_like_text_inside_quotes(manager, batch_dir, quote):
    note = r"Line\nNext: retained"
    cfg = configure_row(manager, rf"Note: {quote}{note}{quote}\nAPI579Parameters: {{Age: 5}}")
    assert cfg["Note"] == note
    check_life(cfg)


def test_legacy_row_keeps_indented_workbook_and_trailing_break(manager, batch_dir):
    cfg = configure_row(
        manager, r"API579Parameters: {Age: 5}\nReadingSets:\n  - io: 'C:\new\survey.xlsx'\n"
    )
    assert cfg["ReadingSets"] == [{"io": r"C:\new\survey.xlsx"}]
    check_life(cfg)


@pytest.mark.parametrize("fields", [{}, {"RunName": None}, {"RunName": "  "}])
def test_unnamed_rows_have_distinct_output_files(manager, batch_dir, fields):
    launcher = batch_dir / "launcher.yml"
    launcher.write_text("API579Parameters: {Age: 5}", encoding="utf-8")
    sys.argv.append(str(launcher))
    row = {**fields, "DefaultInputFile": None, "CustomInputs": '{"API579Parameters":{"Age":5}}'}
    first = manager.configure(row)
    second = manager.configure(row)
    check_life(first)
    check_life(second)
    for key in ("file_name", "file_name_for_overwrite"):
        assert first["Analysis"][key] != second["Analysis"][key]


@pytest.mark.parametrize("name", [0, 2.5, np.int32(7), np.uint64(2**63 + 1)])
def test_numeric_run_name_retains_its_digits(manager, batch_dir, name):
    cfg = manager.configure({"RunName": name, "CustomInputs": "API579Parameters: {Age: 5}"})
    check_life(cfg)
    assert cfg["Analysis"]["file_name"] == f"app_API579_{name}"


@pytest.mark.parametrize("name", [
    True, np.bool_(False), np.nan, np.inf, np.ma.masked, np.ma.array(7, mask=True),
    np.timedelta64(5, "D"), np.datetime64("2026-01-01"), datetime.timedelta(days=1),
    datetime.datetime(2026, 1, 1), 1j, ["case"], "../case", r"a\b", "a\0b", "a\nb",
    "12:30", "2026-01-01 12:30", "a<b", "a>b", 'a"b', "a|b", "a?b", "a*b",
])
def test_invalid_run_name_is_rejected_before_output(manager, batch_dir, name):
    with pytest.raises(ValueError, match="RunName"):
        manager.configure({"RunName": name, "CustomInputs": "API579Parameters: {Age: 5}"})
    assert not list(batch_dir.iterdir())


@pytest.mark.parametrize("text", ["NaN", "null", "0", "true", '"x"', "[]", "{}"])
def test_json_row_that_is_not_a_mapping_is_rejected(manager, text):
    with pytest.raises(ValueError, match="CustomInputs"):
        manager.unify_application_and_default_and_custom_yamls({
            "CustomInputs": text, "DefaultInputFile": None,
        })


@pytest.mark.parametrize("value", [float("nan"), 0, np.int32(0), True, np.bool_(True),
                                   np.timedelta64(0, "s"), datetime.timedelta(0),
                                   datetime.datetime(2026, 1, 1), 1j, ""])
def test_row_default_file_must_be_a_path(manager, value):
    with pytest.raises(ValueError, match="DefaultInputFile"):
        manager.unify_application_and_default_and_custom_yamls({
            "CustomInputs": '{"API579Parameters":{"Age":5}}',
            "DefaultInputFile": value,
        })
