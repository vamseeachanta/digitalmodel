# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""The marine_analysis OCIMF module is a deprecated alias of marine_engineering (#1823).

Before consolidation the two modules held separate copies of every class, so a
fix applied to one path left the other path stale.
"""

import importlib
import subprocess
import sys

import pytest

CANONICAL = "digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf"
TWIN = "digitalmodel.marine_ops.marine_analysis.environmental_loading.ocimf"
TWIN_PACKAGE = "digitalmodel.marine_ops.marine_analysis.environmental_loading"
ALIAS_WARNING_AS_ERROR = f"error:{TWIN} is deprecated:DeprecationWarning"


def test_twin_module_exposes_canonical_objects():
    # A fresh process prevents a prior alias import from binding package.ocimf.
    result = subprocess.run(
        [
            sys.executable,
            "-c",
            "import importlib, sys, warnings; "
            f"canonical = importlib.import_module({CANONICAL!r}); "
            f"package = importlib.import_module({TWIN_PACKAGE!r}); "
            f"assert {TWIN!r} not in sys.modules; "
            "assert 'ocimf' not in vars(package); "
            "warnings.simplefilter('error', DeprecationWarning); "
            "assert getattr(package, 'missing_attribute', None) is None; "
            "\nwith warnings.catch_warnings(record=True) as records:\n"
            "    warnings.simplefilter('always', DeprecationWarning)\n"
            "    assert package.ocimf is canonical\n"
            f"assert any(str(w.message).startswith({TWIN!r} + ' is deprecated') "
            "and w.category is DeprecationWarning for w in records)",
        ],
        capture_output=True,
        text=True,
        check=False,
        timeout=60,
    )
    assert result.returncode == 0, result.stderr
    canonical = importlib.import_module(CANONICAL)
    twin = importlib.import_module(TWIN)
    package = importlib.import_module(TWIN_PACKAGE)

    for name in (
        "OCIMFDatabase",
        "OCIMFCoefficients",
        "EnvironmentalForces",
        "EnvironmentalConditions",
        "EnvironmentalForceResults",
        "VesselGeometry",
        "create_sample_database",
        "_CoefficientInterpolator",
    ):
        assert getattr(twin, name) is getattr(canonical, name), name
    assert package.ocimf is canonical
    assert package.OCIMFDatabase is canonical.OCIMFDatabase


def test_twin_workflow_uses_canonical_database():
    canonical = importlib.import_module(CANONICAL)
    workflow = importlib.import_module(f"{TWIN_PACKAGE}.workflow")
    assert workflow.OCIMFDatabase is canonical.OCIMFDatabase


def test_twin_import_emits_deprecation_warning(monkeypatch):
    importlib.import_module(CANONICAL)
    monkeypatch.delitem(sys.modules, TWIN, raising=False)
    with pytest.warns(DeprecationWarning, match="marine_engineering"):
        importlib.import_module(TWIN)


def test_canonical_import_with_deprecation_warnings_as_errors():
    result = subprocess.run(
        [
            sys.executable,
            "-W",
            ALIAS_WARNING_AS_ERROR,
            "-c",
            "import warnings; "
            "warnings.warn('unrelated dependency deprecation', DeprecationWarning); "
            "from digitalmodel.marine_ops.marine_engineering.environmental_loading "
            "import OCIMFDatabase",
        ],
        capture_output=True,
        text=True,
        check=False,
        timeout=60,
    )
    assert result.returncode == 0, result.stderr


def test_alias_import_with_deprecation_warnings_as_errors():
    """The filter used by the canonical-import test must reject the alias."""
    result = subprocess.run(
        [
            sys.executable,
            "-W",
            ALIAS_WARNING_AS_ERROR,
            "-c",
            # Parent imports install blanket warning suppression. Restore the
            # command-line filters before testing the first alias import.
            "import sys, warnings; filters = warnings.filters[:]; "
            f"import {TWIN_PACKAGE}; "
            f"assert {TWIN!r} not in sys.modules; "
            "warnings.filters[:] = filters; "
            f"import {TWIN}",
        ],
        capture_output=True,
        text=True,
        check=False,
        timeout=60,
    )
    assert result.returncode != 0, result.stderr
    assert "DeprecationWarning" in result.stderr
