# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""The pipe flexibility screen is importable from the process_piping package (#7112).

pipe_flexibility.py said the screen was not re-exported from the package
``__init__`` yet, because that file's bytes are bound by the module report; the
export was left for the next report revision. These tests hold the export: every
name in ``pipe_flexibility.__all__`` is a package attribute, is the same object
as the module's, and is listed in the package ``__all__``.
"""
import pytest

import digitalmodel.process_piping as package
from digitalmodel.process_piping import pipe_flexibility

NAMES = tuple(pipe_flexibility.__all__)


def test_module_lists_the_screen_names():
    assert "pipe_flexibility_screen" in NAMES
    assert "screen_flexibility" in NAMES
    assert "FlexibilityCase" in NAMES


@pytest.mark.parametrize("name", NAMES)
def test_package_attribute_is_the_module_object(name):
    assert getattr(package, name, None) is getattr(pipe_flexibility, name)


@pytest.mark.parametrize("name", NAMES)
def test_package_all_lists_the_name(name):
    assert name in package.__all__


def test_package_all_has_no_duplicates():
    assert len(package.__all__) == len(set(package.__all__))


def test_flexibility_screen_twin_is_not_shadowed_by_the_export():
    """flexibility_screen.py (#8064) keeps its own function under the same name."""
    from digitalmodel.process_piping import flexibility_screen

    assert flexibility_screen.pipe_flexibility_screen is not package.pipe_flexibility_screen
