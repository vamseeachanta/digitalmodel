"""Defect 2 of workspace-hub#3838 -- the OrcaFlex solver version is unpinned.

``OrcFxAPI`` binds to the highest-numbered installed OrcaFlex unless
``OrcFxAPIConfig.setLibPath()`` is called BEFORE ``import OrcFxAPI``. An OrcaFlex
upgrade therefore changes the solver under every campaign with no record of it.

The remedy under test is the facade ``digitalmodel.solvers.orcaflex.orcaflex_api``:
it owns the import, selects the library when a version is requested, and records
what was actually resolved so a run manifest can carry it.

Import state is process-global and cannot be reset inside a pytest session -- a
single earlier ``import OrcFxAPI`` anywhere in the session would decide the
outcome of every case below. Every case that touches ``configure()`` therefore
runs in a fresh subprocess.
"""

from __future__ import annotations

import ast
import importlib.util
import json
import subprocess
import sys
import textwrap
from pathlib import Path

import pytest

REPO_ROOT = Path(__file__).resolve().parents[3]
ORCAFLEX_PKG = REPO_ROOT / "src" / "digitalmodel" / "solvers" / "orcaflex"

ORCFXAPI_INSTALLED = importlib.util.find_spec("OrcFxAPI") is not None
requires_orcfxapi = pytest.mark.skipif(
    not ORCFXAPI_INSTALLED, reason="OrcFxAPI is not installed on this host"
)


def _probe(code: str) -> dict:
    """Run ``code`` in a fresh interpreter and return its RESULT payload.

    The snippet must print exactly one line beginning ``RESULT:`` followed by a
    JSON object. A non-zero exit or a missing marker fails the calling test with
    the full child output attached, so a broken snippet is never read as a pass.
    """
    proc = subprocess.run(
        [sys.executable, "-c", textwrap.dedent(code)],
        capture_output=True,
        text=True,
        timeout=300,
    )
    detail = f"\n--- stdout ---\n{proc.stdout}\n--- stderr ---\n{proc.stderr}"
    assert proc.returncode == 0, f"subprocess exited {proc.returncode}{detail}"
    markers = [ln for ln in proc.stdout.splitlines() if ln.startswith("RESULT:")]
    assert len(markers) == 1, f"expected exactly one RESULT line{detail}"
    return json.loads(markers[0][len("RESULT:") :])


# ---------------------------------------------------------------------------
# Test 8 -- version requested and available
# ---------------------------------------------------------------------------


@pytest.mark.solver
@requires_orcfxapi
def test_requested_version_is_selected_and_recorded():
    out = _probe(
        """
        import json, os
        from digitalmodel.solvers.orcaflex import orcaflex_api

        versions = orcaflex_api.installed_versions()
        if not versions:
            print("RESULT:" + json.dumps({"skip": "no versioned OrcaFlex install"}))
        else:
            wanted = sorted(versions)[-1]
            expected = os.path.normcase(os.path.abspath(versions[wanted]))
            record = orcaflex_api.configure(wanted)
            record["resolved_lib_path"] = os.path.normcase(
                os.path.abspath(record["resolved_lib_path"])
            )
            print("RESULT:" + json.dumps(
                {"record": record, "wanted": wanted, "expected": expected}
            ))
        """
    )
    if "skip" in out:
        pytest.skip(out["skip"])

    record = out["record"]
    assert record["requested"] == out["wanted"]
    assert record["resolved_lib_path"] == out["expected"]
    assert record["resolved_version"], "resolved_version must be populated"


# ---------------------------------------------------------------------------
# Test 9 -- no version requested
# ---------------------------------------------------------------------------


@pytest.mark.solver
@requires_orcfxapi
def test_record_is_complete_when_no_version_is_requested():
    out = _probe(
        """
        import json
        from digitalmodel.solvers.orcaflex import orcaflex_api
        print("RESULT:" + json.dumps({"record": orcaflex_api.configure()}))
        """
    )
    record = out["record"]
    assert record["requested"] is None
    assert record["resolved_lib_path"], "resolved_lib_path must be recorded"
    assert record["resolved_version"], "resolved_version must be recorded"


# ---------------------------------------------------------------------------
# Test 10 -- version requested but absent
# ---------------------------------------------------------------------------


def test_absent_version_raises_naming_the_requested_version():
    out = _probe(
        """
        import json
        from digitalmodel.solvers.orcaflex import orcaflex_api
        try:
            orcaflex_api.configure("99.99-not-installed")
        except Exception as exc:
            print("RESULT:" + json.dumps(
                {"type": type(exc).__name__, "message": str(exc)}
            ))
        else:
            print("RESULT:" + json.dumps({"type": None, "message": ""}))
        """
    )
    assert out["type"] == "OrcaFlexVersionUnavailableError", out
    assert "99.99-not-installed" in out["message"]


# ---------------------------------------------------------------------------
# Test 11 -- configure() after OrcFxAPI is already imported
# ---------------------------------------------------------------------------


def test_configure_after_import_raises_naming_the_earlier_importer():
    """A stand-in module is registered as ``OrcFxAPI`` so this case needs no
    OrcaFlex install and no licence; what is under test is the ordering check,
    not the binding."""
    out = _probe(
        """
        import json, sys, types

        # Import the facade FIRST so the package initialisation is not the thing
        # that trips the check -- the case under test is a LATER importer.
        from digitalmodel.solvers.orcaflex import orcaflex_api

        stand_in = types.ModuleType("OrcFxAPI")
        sys.modules["OrcFxAPI"] = stand_in
        earlier = types.ModuleType("campaign_module_that_imported_first")
        earlier.OrcFxAPI = stand_in
        sys.modules["campaign_module_that_imported_first"] = earlier

        try:
            orcaflex_api.configure("11.6")
        except Exception as exc:
            print("RESULT:" + json.dumps(
                {"type": type(exc).__name__, "message": str(exc)}
            ))
        else:
            print("RESULT:" + json.dumps({"type": None, "message": ""}))
        """
    )
    assert out["type"] == "OrcFxAPIAlreadyImportedError", out
    assert "campaign_module_that_imported_first" in out["message"]


# ---------------------------------------------------------------------------
# Test 12 -- the selected path survives a later module-scope importer
# ---------------------------------------------------------------------------


@pytest.mark.solver
@requires_orcfxapi
def test_selected_lib_path_is_in_force_for_a_later_module_scope_importer():
    out = _probe(
        """
        import json, os
        from digitalmodel.solvers.orcaflex import orcaflex_api

        versions = orcaflex_api.installed_versions()
        if not versions:
            print("RESULT:" + json.dumps({"skip": "no versioned OrcaFlex install"}))
        else:
            wanted = sorted(versions)[-1]
            record = orcaflex_api.configure(wanted)

            # A module that imports OrcFxAPI at module scope, imported AFTER the
            # facade configured the library path.
            from digitalmodel.solvers.orcaflex import run_to_sim  # noqa: F401

            import OrcFxAPIConfig
            print("RESULT:" + json.dumps({
                "selected": os.path.normcase(os.path.abspath(versions[wanted])),
                "in_force": os.path.normcase(
                    os.path.abspath(OrcFxAPIConfig.getLibPath())
                ),
                "recorded": os.path.normcase(
                    os.path.abspath(record["resolved_lib_path"])
                ),
            }))
        """
    )
    if "skip" in out:
        pytest.skip(out["skip"])
    assert out["in_force"] == out["selected"]
    assert out["recorded"] == out["selected"]


# ---------------------------------------------------------------------------
# The ban that makes selection possible at all
# ---------------------------------------------------------------------------


def test_importing_the_orcaflex_package_does_not_import_orcfxapi():
    """The facade can only select a library while ``OrcFxAPI`` is unimported.

    Any module-scope ``import OrcFxAPI`` reachable from the package
    initialisation defeats ``setLibPath()`` for the life of the process, so
    ``import digitalmodel.solvers.orcaflex`` must not pull the binding in.
    """
    out = _probe(
        """
        import json, sys
        import digitalmodel.solvers.orcaflex  # noqa: F401

        binding = sys.modules.get("OrcFxAPI")
        holders = []
        if binding is not None:
            for name, module in list(sys.modules.items()):
                if module is None or module is binding:
                    continue
                namespace = getattr(module, "__dict__", None)
                if not isinstance(namespace, dict):
                    continue
                if any(value is binding for value in list(namespace.values())):
                    holders.append(name)
        print("RESULT:" + json.dumps(
            {"imported": binding is not None, "holders": sorted(holders)}
        ))
        """
    )
    assert out["imported"] is False, (
        "importing the orcaflex package imported OrcFxAPI at module scope via: "
        f"{out['holders']}"
    )


def test_importing_the_facade_does_not_import_orcfxapi():
    out = _probe(
        """
        import json, sys
        from digitalmodel.solvers.orcaflex import orcaflex_api  # noqa: F401
        print("RESULT:" + json.dumps({"imported": "OrcFxAPI" in sys.modules}))
        """
    )
    assert out["imported"] is False


SRC_ROOT = REPO_ROOT / "src"
FACADE = ORCAFLEX_PKG / "orcaflex_api.py"

# #5219: no module in src/ may import OrcFxAPI at module scope. The facade is
# the one exception, and it imports only inside functions. This set stays empty;
# a module that needs the binding reaches it through orcaflex_api.api(),
# lazy_api() or available().
KNOWN_MODULE_SCOPE_IMPORTERS: set = set()

# The 21 modules migrated onto the gate in #5219.
MIGRATED_5219 = (
    "digitalmodel.structural.parametric_coordinator",
    "digitalmodel.hydrodynamics.diffraction.solver.orcawave_converter",
    "digitalmodel.hydrodynamics.diffraction.solver.orcawave_data_extraction",
    "digitalmodel.solvers.orcaflex.post_results.postProcess",
    "digitalmodel.solvers.orcaflex.reporting.extractors.geometry_extractor",
    "digitalmodel.solvers.orcaflex.reporting.extractors.boundary_conditions_extractor",
    "digitalmodel.solvers.orcaflex.reporting.extractors.aggregator",
    "digitalmodel.solvers.orcaflex.reporting.extractors.loads_extractor",
    "digitalmodel.solvers.orcaflex.reporting.extractors.results_extractor",
    "digitalmodel.solvers.orcaflex.reporting.extractors.materials_extractor",
    "digitalmodel.solvers.orcaflex.reporting.extractors.mesh_extractor",
    "digitalmodel.solvers.orcaflex.orcaflex_modal_analysis",
    "digitalmodel.solvers.orcaflex.orcaflex_optimized_parallel_v2",
    "digitalmodel.solvers.orcaflex.orcaflex_custom_analysis",
    "digitalmodel.solvers.orcaflex.OrcaFlexAnalysis",
    "digitalmodel.solvers.orcaflex.orcaflex_iterative_runs",
    "digitalmodel.solvers.orcaflex.orcaflex_yml_converter",
    "digitalmodel.solvers.orcaflex.orcaflex_optimized_parallel",
    "digitalmodel.solvers.orcaflex.opp_time_series_v2",
    "digitalmodel.solvers.orcaflex.comprehensive_benchmark",
    "digitalmodel.solvers.orcaflex.all_vars",
)

# Two of them did not import on main before #5219 either, for reasons that do
# not involve OrcFxAPI: ``OrcaFlexAnalysis`` imports a top-level ``common``
# package that does not exist (the module is listed for deletion in #4964), and
# ``all_vars`` imports ``assetutilities.common.path_resolver``, which the
# installed assetutilities does not provide. The import test below accepts their
# failure only when the missing module is not OrcFxAPI.
PRE_EXISTING_IMPORT_FAILURES = {
    "digitalmodel.solvers.orcaflex.OrcaFlexAnalysis",
    "digitalmodel.solvers.orcaflex.all_vars",
}

_FUNCTION_NODES = (ast.FunctionDef, ast.AsyncFunctionDef, ast.Lambda)


def _imports_orcfxapi_at_module_scope(tree: ast.Module) -> bool:
    """Whether the module body executes ``import OrcFxAPI`` at import time.

    A ``try:``/``if:``/``with:`` wrapper is still module scope -- the import
    still runs when the module is imported. Only a function body defers it.
    """
    stack = list(tree.body)
    while stack:
        node = stack.pop()
        if isinstance(node, _FUNCTION_NODES):
            continue
        if isinstance(node, ast.Import):
            if any(alias.name.split(".")[0] == "OrcFxAPI" for alias in node.names):
                return True
        elif isinstance(node, ast.ImportFrom):
            if (node.module or "").split(".")[0] == "OrcFxAPI":
                return True
        stack.extend(ast.iter_child_nodes(node))
    return False


def _module_scope_importers(root: Path) -> set:
    found = set()
    for path in sorted(root.rglob("*.py")):
        if path == FACADE:
            continue
        source = path.read_text(encoding="utf-8", errors="replace")
        if "OrcFxAPI" not in source:
            continue
        if _imports_orcfxapi_at_module_scope(ast.parse(source)):
            found.add(path.relative_to(root).as_posix())
    return found


@pytest.mark.parametrize(
    "source, expected",
    [
        ("import OrcFxAPI\n", True),
        ("import OrcFxAPI as ofx\n", True),
        ("from OrcFxAPI import Model\n", True),
        ("try:\n    import OrcFxAPI\nexcept ImportError:\n    pass\n", True),
        ("if True:\n    import OrcFxAPI\n", True),
        ("class A:\n    import OrcFxAPI\n", True),
        ("def f():\n    import OrcFxAPI\n", False),
        ("from digitalmodel.solvers.orcaflex.orcaflex_api import lazy_api\n", False),
        ("import OrcFxAPIConfig\n", False),
    ],
)
def test_module_scope_detector(source, expected):
    """The detector the ban relies on finds wrapped imports and skips deferred ones."""
    assert _imports_orcfxapi_at_module_scope(ast.parse(source)) is expected


def test_no_module_in_src_imports_orcfxapi_at_module_scope():
    """#5219: every module in src/ reaches the binding through the gate."""
    found = _module_scope_importers(SRC_ROOT)
    new = found - KNOWN_MODULE_SCOPE_IMPORTERS
    assert not new, (
        f"module-scope `import OrcFxAPI` in src/: {sorted(new)} -- route access "
        "through digitalmodel.solvers.orcaflex.orcaflex_api (api(), lazy_api() "
        "or available()) instead"
    )


def test_module_scope_ban_catches_a_new_importer(tmp_path):
    """The scan reports a planted module-scope import, so it cannot pass vacuously."""
    package = tmp_path / "pkg"
    package.mkdir()
    (package / "clean.py").write_text(
        "def f():\n    import OrcFxAPI\n", encoding="utf-8"
    )
    (package / "rogue.py").write_text(
        "try:\n    import OrcFxAPI\nexcept ImportError:\n    OrcFxAPI = None\n",
        encoding="utf-8",
    )
    assert _module_scope_importers(package) == {"rogue.py"}


# A finder that offers a stand-in OrcFxAPI whose loader records and refuses
# execution. available() then reports True (find_spec succeeds) while any real
# import of the binding is caught, without a licence or the vendor library.
_SENTINEL_FINDER = """
import importlib.abc, importlib.machinery, sys
EXECUTED = []
class _Loader(importlib.abc.Loader):
    def create_module(self, spec):
        return None
    def exec_module(self, module):
        EXECUTED.append(module.__name__)
        raise ImportError("sentinel: OrcFxAPI import attempted")
class _Finder(importlib.abc.MetaPathFinder):
    def find_spec(self, name, path=None, target=None):
        if name == "OrcFxAPI":
            return importlib.machinery.ModuleSpec(name, _Loader())
        return None
sys.meta_path.insert(0, _Finder())
"""


def test_package_import_does_not_execute_orcfxapi_with_sentinel_finder():
    """#5219: importing the package never executes an OrcFxAPI import."""
    out = _probe(
        _SENTINEL_FINDER
        + """
import json
import digitalmodel.solvers.orcaflex  # noqa: F401
from digitalmodel.solvers.orcaflex import orcaflex_api
print("RESULT:" + json.dumps({
    "executed": EXECUTED,
    "loaded": "OrcFxAPI" in sys.modules,
    "available": orcaflex_api.available(),
}))
"""
    )
    assert out == {"executed": [], "loaded": False, "available": True}


@pytest.mark.parametrize("binding", ["sentinel", "blocked"])
def test_migrated_modules_import_without_the_binding(binding):
    """#5219: each migrated module imports without loading OrcFxAPI.

    ``sentinel`` offers a findable binding whose execution is recorded and
    refused; ``blocked`` sets ``sys.modules["OrcFxAPI"] = None`` so the binding
    is absent, as on a host without the licensed library.
    """
    setup = (
        _SENTINEL_FINDER
        if binding == "sentinel"
        else "import sys\nsys.modules['OrcFxAPI'] = None\nEXECUTED = []\n"
    )
    out = _probe(
        setup
        + f"""
import importlib, json
results = {{}}
for name in {list(MIGRATED_5219)!r}:
    try:
        importlib.import_module(name)
        results[name] = "ok"
    except ModuleNotFoundError as exc:
        results[name] = "missing:" + str(exc.name)
    except Exception as exc:
        results[name] = "error:" + type(exc).__name__ + ": " + str(exc)
print("RESULT:" + json.dumps({{
    "results": results,
    "executed": EXECUTED,
    "loaded": sys.modules.get("OrcFxAPI") is not None,
}}))
"""
    )
    assert out["executed"] == []
    assert out["loaded"] is False
    for name, result in out["results"].items():
        if name in PRE_EXISTING_IMPORT_FAILURES and result.startswith("missing:"):
            assert result != "missing:OrcFxAPI", name
            continue
        assert result == "ok", f"{name}: {result}"


def test_available_is_false_when_the_import_is_blocked(monkeypatch):
    """``sys.modules[name] = None`` blocks an import, so the gate reports absent."""
    from digitalmodel.solvers.orcaflex import orcaflex_api

    monkeypatch.setitem(sys.modules, "OrcFxAPI", None)
    assert orcaflex_api.available() is False


def test_api_records_a_binding_imported_before_the_gate_without_raising():
    """A caller's own ``import OrcFxAPI`` before any configure() is recorded.

    No version was requested, so no selection was defeated: api() returns the
    loaded binding and the record names the earlier importer. An explicit
    configure() in that state still raises. A stand-in module plays the
    binding; no licence or vendor library is involved.
    """
    out = _probe(
        """
        import json, sys, types
        stand_in = types.ModuleType("OrcFxAPI")
        stand_in.DLLVersion = lambda: "stand-in 0.0"
        sys.modules["OrcFxAPI"] = stand_in
        caller = types.ModuleType("caller_script")
        caller.OrcFxAPI = stand_in
        sys.modules["caller_script"] = caller

        from digitalmodel.solvers.orcaflex import orcaflex_api
        returned = orcaflex_api.api() is stand_in
        proxied = orcaflex_api.lazy_api().DLLVersion() == "stand-in 0.0"
        record = orcaflex_api.record()
        try:
            orcaflex_api.configure("11.6")
            pinned = "no error"
        except orcaflex_api.OrcFxAPIAlreadyImportedError:
            pinned = "OrcFxAPIAlreadyImportedError"
        print("RESULT:" + json.dumps({
            "returned": returned, "proxied": proxied,
            "record": record, "pinned": pinned,
        }))
        """
    )
    assert out["returned"] is True
    assert out["proxied"] is True
    assert out["record"]["requested"] is None
    assert out["record"]["resolved_version"] == "stand-in 0.0"
    # The probe script itself (``__main__``) also binds the name.
    assert "caller_script" in out["record"]["imported_before_gate"]
    assert out["pinned"] == "OrcFxAPIAlreadyImportedError"
