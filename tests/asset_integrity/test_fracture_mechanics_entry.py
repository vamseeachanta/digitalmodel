"""Fracture entry-point control flow; no engineering solver is imported.

Issue 2598 requires an explicit warning or status for a disabled check:
https://github.com/vamseeachanta/digitalmodel/issues/2598
The component double tests dispatch only, not fracture-mechanics calculations.
"""

import sys
import warnings
from copy import deepcopy
from types import ModuleType
from unittest.mock import MagicMock, call

import pytest

from digitalmodel.asset_integrity.fracture_mechanics import fracture_mechanics


@pytest.fixture
def components(monkeypatch):
    """Replace the component import before either branch can load dependencies."""
    name = "digitalmodel.asset_integrity.common.fracture_mechanics_components"
    module = ModuleType(name)
    factory = MagicMock()
    module.FractureMechanicsComponents = factory
    monkeypatch.setitem(sys.modules, name, module)
    return factory


def test_disabled_check_warns_without_initializing_components(components):
    """A disabled check gives NOT_EVALUATED and changes only the Result record."""
    cfg = {"default": {"Analysis": {"fracture_mechanics": {"flaw_limits": False}}}}
    original = deepcopy(cfg)

    with pytest.warns(RuntimeWarning, match="NOT_EVALUATED.*flaw_limits.*disabled"):
        result = fracture_mechanics(cfg)

    assert result is cfg
    record = cfg.pop("Result")["fracture_mechanics_check_status"]["flaw_limits"]
    assert record["status"] == "NOT_EVALUATED"
    assert cfg == original
    components.assert_not_called()


def test_a88_disabled_check_replaces_stale_result(components):
    """#3279 A88: an earlier passing Result is not returned for a disabled check."""
    cfg = {
        "default": {"Analysis": {"fracture_mechanics": {"flaw_limits": False}}},
        "Result": {"acceptable": True},
    }

    with pytest.warns(RuntimeWarning, match="NOT_EVALUATED"):
        fracture_mechanics(cfg)

    assert "acceptable" not in cfg["Result"]
    record = cfg["Result"]["fracture_mechanics_check_status"]["flaw_limits"]
    assert record["status"] == "NOT_EVALUATED"
    assert "flaw_limits disabled" in record["reason"]
    assert len(record["input_digest"]) == 64


def test_disabled_check_does_not_import_components(monkeypatch):
    """Disabled analysis needs no optional calculation or plotting dependencies."""
    name = "digitalmodel.asset_integrity.common.fracture_mechanics_components"
    monkeypatch.setitem(sys.modules, name, None)
    cfg = {"default": {"Analysis": {"fracture_mechanics": {"flaw_limits": False}}}}

    with pytest.warns(RuntimeWarning, match="NOT_EVALUATED"):
        assert fracture_mechanics(cfg) is cfg


def test_enabled_check_preserves_component_order(components):
    """The enabled branch retains the existing six operations and cfg identity."""
    cfg = {"default": {"Analysis": {"fracture_mechanics": {"flaw_limits": True}}}}

    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        result = fracture_mechanics(cfg)

    assert caught == []
    assert result is cfg
    components.assert_called_once_with(cfg)
    assert components.return_value.mock_calls == [
        call.evaluate_FAD(),
        call.critical_flaw_limits(),
        call.get_flaw_growth_for_fatigue_loading(),
        call.get_initial_allowable_flaw_for_life(),
        call.save_result_tables(),
        call.create_visualizations(),
    ]


def test_enabled_check_does_not_hide_component_failure(components):
    """A failed evaluation cannot return the configuration as a completed check."""
    cfg = {"default": {"Analysis": {"fracture_mechanics": {"flaw_limits": True}}}}
    components.return_value.evaluate_FAD.side_effect = RuntimeError("evaluation failed")

    with pytest.raises(RuntimeError, match="evaluation failed"):
        fracture_mechanics(cfg)

    components.return_value.save_result_tables.assert_not_called()


def test_a88_enabled_check_replaces_stale_result_and_records_status(components):
    """Review of #4965: the enabled path clears an old Result and records EVALUATED."""
    cfg = {
        "default": {"Analysis": {"fracture_mechanics": {"flaw_limits": True}}},
        "Result": {"acceptable": True},
    }

    fracture_mechanics(cfg)

    assert "acceptable" not in cfg["Result"]
    record = cfg["Result"]["fracture_mechanics_check_status"]["flaw_limits"]
    assert record["status"] == "EVALUATED"
    assert len(record["input_digest"]) == 64


def test_a88_failed_enabled_check_leaves_no_evaluated_status(components):
    cfg = {
        "default": {"Analysis": {"fracture_mechanics": {"flaw_limits": True}}},
        "Result": {"acceptable": True},
    }
    components.return_value.critical_flaw_limits.side_effect = RuntimeError("failed")

    with pytest.raises(RuntimeError):
        fracture_mechanics(cfg)

    assert cfg["Result"] == {}


@pytest.mark.parametrize("flag", ["false", float("nan"), None, 1])
def test_invalid_flag_never_dispatches_solver(components, flag):
    cfg = {"default": {"Analysis": {"fracture_mechanics": {"flaw_limits": flag}}}}
    with pytest.raises(ValueError, match="flaw_limits"):
        fracture_mechanics(cfg)
    components.assert_not_called()
