"""Synthetic configuration checks for repeated asset-integrity calls."""

import sys
from unittest.mock import patch

import pytest

from digitalmodel.asset_integrity.engine import engine


def test_rejected_input_is_not_reused_as_a_command_line_argument(tmp_path, monkeypatch):
    monkeypatch.setattr(sys, "argv", ["engine"])
    path = tmp_path / "empty.yml"
    path.write_text("{}", encoding="utf-8")
    with pytest.raises(ValueError, match="basename"):
        engine(str(path))
    with pytest.raises(ValueError, match="inputfile"):
        engine(None)
    with pytest.raises(ValueError, match="basename"):
        engine(str(path))


def test_configuration_sees_path_only_during_call(tmp_path, monkeypatch):
    monkeypatch.setattr(sys, "argv", ["engine"])
    path = tmp_path / "input.yml"
    path.write_text("basename: API579", encoding="utf-8")

    def stop_at_configuration(cfg):
        assert sys.argv == ["engine", str(path)]
        raise ValueError("synthetic stop")

    with patch("digitalmodel.asset_integrity.engine.ConfigureApplicationInputs") as manager:
        manager.return_value.configure.side_effect = stop_at_configuration
        with pytest.raises(ValueError, match="synthetic stop"):
            engine(str(path))
    assert sys.argv == ["engine"]
