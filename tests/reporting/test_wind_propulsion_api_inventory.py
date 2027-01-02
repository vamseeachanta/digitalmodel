# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""The property-aware API table of the wind_propulsion report (#8017 follow-up).

A property is read as an attribute, so a table that prints ``Class.name()``
shows a call that raises ``TypeError``.
"""
from datetime import datetime, timedelta
import html
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/reports"))
import importlib.util  # noqa: E402

import module_report_kit as kit  # noqa: E402

_spec = importlib.util.spec_from_file_location(
    "wind_propulsion_report_inventory", ROOT / "scripts/reports/build_wind_propulsion_module_report.py")
_builder = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_builder)
api_inventory = _builder.api_inventory

SOURCE = '''
import functools
from functools import cached_property


def free(a, b=1, *, c):
    return a


class Thing:
    def method(self, x):
        return x

    @property
    def value(self):
        return 1.0

    @value.setter
    def value(self, v):
        pass

    @cached_property
    def cached(self):
        return 2.0

    @functools.cached_property
    def dotted(self):
        return 3.0

    @staticmethod
    def helper(y):
        return y

    @classmethod
    def build(cls, z):
        return cls()

    def _private(self):
        pass
'''


@pytest.fixture
def package(tmp_path, monkeypatch):
    (tmp_path / "pkg").mkdir()
    (tmp_path / "pkg/mod.py").write_text(SOURCE, encoding="utf-8")
    monkeypatch.setattr(kit, "ROOT", tmp_path)
    return "pkg"


def entries(table):
    cell = table.split("<td><code>", 1)[1].split("</code></td>", 1)[0]
    return [html.unescape(e) for e in cell.split("<br>")]


def test_properties_are_attributes_and_methods_are_calls(package):
    shown = entries(api_inventory(package, [("mod", "m -> N")]))
    assert shown == [
        "free(a, b, c) [line 6]",
        "Thing [line 10]",
        "Thing.method(x) [line 11]",
        "Thing.value (property) [line 15]",
        "Thing.cached (property) [line 23]",
        "Thing.dotted (property) [line 27]",
        "Thing.helper(y) [line 31]",
        "Thing.build(z) [line 35]",
    ]


def test_legacy_inventory_is_unchanged(package):
    # Existing reports rebuild to the same bytes, so the original rendering stays.
    shown = entries(kit.inventory(package, [("mod", "m -> N")]))
    assert "Thing.value() [line 15]" in shown and "Thing.value(v) [line 19]" in shown


INVALID = (
    None, True, False, np.bool_(True), 1, np.int64(1), np.timedelta64(1, "s"), float("nan"),
    np.float64("nan"), 1 + 0j, timedelta(days=1), datetime(2099, 1, 1), np.datetime64("2099-01-01"),
    np.ma.masked, b"pkg",
)


@pytest.mark.parametrize("value", INVALID, ids=repr)
def test_non_text_inputs_are_refused(package, value):
    with pytest.raises(TypeError):
        api_inventory(value, [("mod", "m -> N")])
    with pytest.raises(TypeError):
        api_inventory(package, [(value, "m -> N")])
    with pytest.raises(TypeError):
        api_inventory(package, [("mod", value)])
    with pytest.raises(TypeError):
        api_inventory(package, value)
    with pytest.raises(TypeError):
        api_inventory(package, [value])


@pytest.mark.parametrize("package_text", ["", "  ", "/pkg", "../pkg", "pkg/../pkg", "missing"])
def test_malformed_package_text_is_refused(package, package_text):
    with pytest.raises(ValueError):
        api_inventory(package_text, [("mod", "m -> N")])


@pytest.mark.parametrize("modules", [
    [], (), [("mod",)], [("mod", "m", "extra")],
])
def test_malformed_module_list_is_refused(package, modules):
    with pytest.raises((TypeError, ValueError)):
        api_inventory(package, modules)


@pytest.mark.parametrize("pair", [
    ("", "m -> N"), ("mod.py", "m -> N"), ("../mod", "m -> N"), ("nope", "m -> N"), ("mod", ""),
    ("mod", "   "),
])
def test_malformed_module_text_is_refused(package, pair):
    with pytest.raises(ValueError):
        api_inventory(package, [pair])
