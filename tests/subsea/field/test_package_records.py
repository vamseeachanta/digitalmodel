# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Leaf-package docstrings record the delivered field wiring (issue 2006)."""

import importlib
import re

import pytest


def _doc(name):
    return " ".join(importlib.import_module(name).__doc__.split())


def test_manifolds_no_longer_defer_tree_to_flowline_wiring():
    doc = _doc("digitalmodel.subsea.manifolds")
    assert not re.search(r"tree \(17D\) -> manifold -> flowline\b.*wiring", doc)
    assert "digitalmodel.subsea.field" in doc


def test_trees_record_field_wiring_as_delivered():
    doc = _doc("digitalmodel.subsea.trees")
    assert "tree-to-connector/manifold/flowline network wiring" not in doc
    assert "digitalmodel.subsea.field" in doc


@pytest.mark.parametrize(
    "name", ["digitalmodel.subsea.trees", "digitalmodel.subsea.manifolds"]
)
def test_hub_geometry_mechanics_still_named_as_deferred(name):
    doc = _doc(name)
    deferred = doc[doc.index("Deferred:") :]
    assert "hub geometry" in deferred and "2006" in deferred
