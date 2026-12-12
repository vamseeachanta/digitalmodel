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


def test_twin_module_exposes_canonical_objects():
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
            "error::DeprecationWarning",
            "-c",
            "from digitalmodel.marine_ops.marine_engineering.environmental_loading "
            "import OCIMFDatabase",
        ],
        capture_output=True,
        text=True,
        check=False,
        timeout=60,
    )
    assert result.returncode == 0, result.stderr
