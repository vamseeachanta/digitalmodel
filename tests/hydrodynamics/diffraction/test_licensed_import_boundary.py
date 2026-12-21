"""Offline diffraction code attempts no import of a licensed interface (#2526).

The PR checks the offline imports together. Nightly also checks each import in
a fresh interpreter. Both use a meta-path finder that records
every attempt to locate ``OrcFxAPI``. The finder only observes: it returns
``None``, so the normal import system still decides whether the module
exists. No interface is stubbed and no check is disabled.

Offline imports must record zero attempts. The explicit licensed path
(reading a solver name) must still record an attempt, so the boundary
defers the interface instead of removing it.
"""
from __future__ import annotations

import json
import subprocess
import sys
import textwrap
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[3]
TESTS_DIR = REPO_ROOT / "tests" / "hydrodynamics" / "diffraction"

LICENSED_TOP_LEVEL = ("OrcFxAPI",)

# Package initializer, the shared test fixtures' imports, and the closed-form,
# parsing and mesh modules named in issue #2526.
OFFLINE_MODULES = (
    "digitalmodel.hydrodynamics.diffraction",
    "digitalmodel.hydrodynamics.diffraction.solver",
    "digitalmodel.hydrodynamics.diffraction.solver.report_extractors",
    "digitalmodel.hydrodynamics.diffraction.benchmark_abscissa",
    "digitalmodel.hydrodynamics.diffraction.orcawave_runner",
    "digitalmodel.hydrodynamics.diffraction.output_schemas",
    "digitalmodel.hydrodynamics.diffraction.analytical_cylinder",
    "digitalmodel.hydrodynamics.diffraction.result_extractor",
    "digitalmodel.hydrodynamics.diffraction.geometry_quality",
    "digitalmodel.hydrodynamics.diffraction.mesh_orientation",
    "digitalmodel.hydrodynamics.diffraction.aqwa_converter",
    "digitalmodel.hydrodynamics.diffraction.cli",
)

_RECORDER = textwrap.dedent(
    """
    import importlib
    import importlib.abc
    import json
    import sys

    LICENSED = set({licensed!r})
    attempts = []

    class Recorder(importlib.abc.MetaPathFinder):
        def find_spec(self, name, path=None, target=None):
            if name.split(".")[0] in LICENSED:
                attempts.append(name)
            return None

    sys.meta_path.insert(0, Recorder())
    """
)


def _run(body: str) -> dict:
    """Run *body* after installing the recorder; return its JSON output."""
    script = _RECORDER.format(licensed=LICENSED_TOP_LEVEL) + textwrap.dedent(body)
    completed = subprocess.run(
        [sys.executable, "-c", script],
        cwd=REPO_ROOT,
        capture_output=True,
        text=True,
        timeout=240,
        check=False,
    )
    assert completed.returncode == 0, completed.stderr
    return json.loads(completed.stdout.strip().splitlines()[-1])


def test_offline_imports_together_attempt_no_licensed_interface() -> None:
    result = _run(
        f"""
        for name in {OFFLINE_MODULES!r}:
            importlib.import_module(name)
        print(json.dumps({{"attempts": attempts}}))
        """
    )
    assert result["attempts"] == []


@pytest.mark.slow
@pytest.mark.parametrize("module_name", OFFLINE_MODULES)
def test_offline_module_import_attempts_no_licensed_interface(
    module_name: str,
) -> None:
    result = _run(
        f"""
        importlib.import_module({module_name!r})
        print(json.dumps({{"attempts": attempts}}))
        """
    )
    assert result["attempts"] == []


def test_offline_test_collection_attempts_no_licensed_interface() -> None:
    """Collecting the closed-form cylinder tests loads the shared conftest."""
    target = TESTS_DIR / "test_analytical_cylinder.py"
    result = _run(
        f"""
        import pytest

        code = pytest.main(
            ["--collect-only", "-q", "-p", "no:cacheprovider",
             "-p", "no:randomly", {str(target)!r}]
        )
        print(json.dumps({{"attempts": attempts, "code": int(code)}}))
        """
    )
    assert result["code"] == 0
    assert result["attempts"] == []


@pytest.mark.parametrize(
    ("module_name", "attribute"),
    [
        ("digitalmodel.hydrodynamics.diffraction.solver", "OrcFxAPI"),
        ("digitalmodel.hydrodynamics.diffraction.solver", "OrcaWaveConverter"),
        ("digitalmodel.hydrodynamics.diffraction", "ORCAWAVE_AVAILABLE"),
        ("digitalmodel.hydrodynamics.diffraction.cli", "ORCAWAVE_AVAILABLE"),
    ],
)
def test_licensed_path_still_attempts_the_interface(
    module_name: str, attribute: str
) -> None:
    result = _run(
        f"""
        module = importlib.import_module({module_name!r})
        before = list(attempts)
        value = getattr(module, {attribute!r})
        after = list(attempts)
        try:
            import OrcFxAPI  # noqa: F401
            installed = True
        except ImportError:
            installed = False
        print(json.dumps({{
            "before": before,
            "after": after,
            "installed": installed,
            "is_none": value is None,
            "is_false": value is False,
        }}))
        """
    )
    assert result["before"] == []
    assert any(name == "OrcFxAPI" for name in result["after"])
    if not result["installed"] and attribute != "ORCAWAVE_AVAILABLE":
        assert result["is_none"]
    if not result["installed"] and attribute == "ORCAWAVE_AVAILABLE":
        assert result["is_false"]
