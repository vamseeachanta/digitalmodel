"""Mutation checks of the three W5 unit-declaration tests.

Each W5 inventory entry records a point unit map and a range unit map; te, tw
and m appear in both. A unit test that merges the two maps reads only the range
value of a shared key, so a wrong point unit for te, tw or m passes. These
checks hand each unit test a mutated copy of its inventory entry and require it
to fail. Only unit strings are mutated; no engineering value is evaluated.
"""

import copy
import importlib

import numpy as np
import pytest

MODULES = {
    "drilling": (
        "tests.drilling_riser.test_campaign_w5_references",
        "test_units_match_declaration_or_are_marked_undeclared",
    ),
    "open_water": (
        "tests.drilling_riser.test_campaign_w5_open_water_references",
        "test_units_match_declaration_or_are_marked_assumed",
    ),
    "hang_off": (
        "tests.drilling_riser.test_campaign_w5_hang_off_references",
        "test_units_match_declaration_or_are_marked_assumed",
    ),
}


def _set(name, key, value):
    def mutate(s):
        s[name][key] = value

    return mutate


def _drop(name):
    def mutate(s):
        del s[name]

    return mutate


MUTANTS = {
    # The false pass: a wrong point unit for a key shared with the range map.
    "point te kN.m": _set("point_variable_units", "te", "kN.m"),
    "point te N": _set("point_variable_units", "te", "N"),
    "point tw N": _set("point_variable_units", "tw", "N"),
    "point m N": _set("point_variable_units", "m", "N"),
    "point te NaN": _set("point_variable_units", "te", float("nan")),
    "point m numpy int": _set("point_variable_units", "m", np.int64(3)),
    "point tw None": _set("point_variable_units", "tw", None),
    # Controls that main already rejects.
    "point mx N": _set("point_variable_units", "mx", "N"),
    "range te N": _set("range_variable_units", "te", "N"),
    "range m NaN": _set("range_variable_units", "m", float("nan")),
    "point map missing": _drop("point_variable_units"),
    "range map missing": _drop("range_variable_units"),
}


def _bind(entry, monkeypatch, mutate=None):
    path, name = MODULES[entry]
    module = importlib.import_module(path)
    shipped = module.surface()
    if mutate is not None:
        mutate(shipped)
    monkeypatch.setattr(module, "surface", lambda: copy.deepcopy(shipped))
    return getattr(module, name)


@pytest.mark.parametrize("entry", sorted(MODULES))
def test_shipped_entry_passes_unit_check(entry, monkeypatch):
    _bind(entry, monkeypatch)()


@pytest.mark.parametrize("mutant", sorted(MUTANTS))
@pytest.mark.parametrize("entry", sorted(MODULES))
def test_unit_check_rejects_mutated_unit(entry, mutant, monkeypatch):
    check = _bind(entry, monkeypatch, MUTANTS[mutant])
    with pytest.raises((AssertionError, KeyError, TypeError)):
        check()
