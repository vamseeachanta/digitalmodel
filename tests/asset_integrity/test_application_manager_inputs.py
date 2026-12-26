"""Synthetic input precedence and invalid inputs for the legacy FFS engine."""

import io
import sys
from pathlib import Path

import pytest
import yaml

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
