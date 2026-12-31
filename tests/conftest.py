# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Pytest configuration for marine engineering tests."""
import gc
import os
import re
import sys
import importlib.util
from pathlib import Path
from unittest.mock import MagicMock

import pytest

# One BLAS thread in every pytest process. Each pytest-xdist worker otherwise
# starts one BLAS thread per core, so four workers run sixteen threads on four
# cores. A run in one process (a local check, or a fast-gate group of up to eight
# files) otherwise sums in another order than the xdist workers, the nightly
# shards (scripts/ci/full_suite.py) and the recorded outputs: a byte-exact
# reproduction check failed in one process and passed under xdist. Set before
# numpy is imported; an explicit setting in the environment wins.
for _name in ("OPENBLAS_NUM_THREADS", "OMP_NUM_THREADS", "MKL_NUM_THREADS"):
    os.environ.setdefault(_name, "1")

# One capytaine tabulation cache per pytest process (#9503). capytaine 3.1.0
# writes its Green-function tabulation straight to a shared ``.npz`` under the
# user cache directory, and on load catches only EOFError, FileNotFoundError,
# KeyError and ValueError (green_functions/delhommeau.py,
# ``_create_or_load_tabulation``). An xdist worker that finds the file while
# another worker is still writing it reads a truncated archive, and numpy raises
# zipfile.BadZipFile, which escapes. capytaine reads the variable when it is
# imported (``tabulation_cache_dir=cache_directory()`` is a default argument),
# so it is set here, before any test module imports capytaine. The xdist
# controller loads this file before it starts the workers, which inherit its
# environment, so the owning process id is recorded beside the directory and a
# process that inherited another's directory makes its own. An explicit
# setting in the environment (no owner recorded) wins.
CAPYTAINE_CACHE_OWNER = "DIGITALMODEL_CAPYTAINE_CACHE_PID"
_cache_owner = os.environ.get(CAPYTAINE_CACHE_OWNER)
if "CAPYTAINE_CACHE_DIR" not in os.environ or (
        _cache_owner is not None and _cache_owner != str(os.getpid())):
    import atexit
    import shutil
    import tempfile

    _capytaine_cache = tempfile.mkdtemp(prefix="capytaine-cache-")
    os.environ["CAPYTAINE_CACHE_DIR"] = _capytaine_cache
    os.environ[CAPYTAINE_CACHE_OWNER] = str(os.getpid())
    atexit.register(shutil.rmtree, _capytaine_cache, ignore_errors=True)

@pytest.hookimpl(wrapper=True)
def pytest_collection(session):
    """Pause garbage collection while the items are created, then freeze them.

    The items live until the session ends. Otherwise every full collection in a
    test walks all of them (0.6 s each time in a full run).
    """
    was_enabled = gc.isenabled()
    gc.disable()
    try:
        return (yield)
    finally:
        if was_enabled:
            gc.enable()
        gc.collect()
        gc.freeze()


@pytest.hookimpl(tryfirst=True)
def pytest_sessionfinish(session):
    """Unfreeze before reporting: hypothesis inspects referrers when it is first imported."""
    gc.unfreeze()


def pytest_unconfigure(config):
    """Freeze again: pytest and the interpreter collect garbage several times on the way out."""
    gc.freeze()


@pytest.fixture
def freeze_before_yaml_scan():
    """Keep full collections during large YAML scans off earlier tests' objects.

    As at collection time, pytest_sessionfinish unfreezes the objects. The
    parser's own allocations remain subject to normal garbage collection.
    """
    gc.collect()
    gc.freeze()


@pytest.fixture
def store_file():
    """Return a fetch helper that skips only when store data is unavailable."""
    root = Path(__file__).resolve().parent.parent
    spec = importlib.util.spec_from_file_location("store_fetch", root / "scripts/data/fetch.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)

    def fetch(store_id):
        reason = (f"store_data: {store_id} not available (store not reachable); "
                  f"run scripts/data/fetch.py {store_id}")
        if not module.store_configured():
            pytest.skip(reason)
        try:
            rows = module.select_rows(module.read_manifest(root), store_id)
            return module.fetch_row(root, rows[0])
        except module.StoreUnavailable:
            pytest.skip(reason)

    return fetch


@pytest.fixture(autouse=True)
def store_data_marker(request):
    """Fetch the optional store identifier attached to a store_data marker."""
    marker = request.node.get_closest_marker("store_data")
    if marker and marker.args:
        request.getfixturevalue("store_file")(marker.args[0])
    elif marker:
        pytest.skip(
            "store_data: <id> not available (store not reachable); "
            "run scripts/data/fetch.py <id>"
        )


@pytest.fixture(scope="module", autouse=True)
def default_matplotlib_settings():
    """Start every test module from the matplotlib defaults.

    Several modules set a global style when they are imported or called (for
    example ``hydrodynamics/passing_ship/visualization.py``), which changed the
    charts of every later test module in the same process. The backend is kept.
    """
    matplotlib = sys.modules.get("matplotlib")
    if matplotlib is not None and hasattr(matplotlib, "rc_file_defaults"):
        matplotlib.rc_file_defaults()


# pytest's ``-m`` lexer (``_pytest.mark.expression``) reads a marker identifier
# as one run of word characters and ``: + - . [ ] \ /``, so ``slow-solver`` and
# ``solver.extra`` are whole identifiers that do not name ``solver``.
_MARK_TOKEN = re.compile(
    r"""[ \t]*(?:(?P<punct>[()=,])|(?P<string>'[^']*'|"[^"]*")|(?P<ident>[\w:+\-.\[\]\\/]+))"""
)
_MARK_KEYWORDS = frozenset({"and", "or", "not"})


def _marker_names(markexpr):
    """Marker identifiers a ``-m`` expression names; None when it does not lex.

    In ``marker(name=value)`` the keyword names and values are arguments, not
    marker names, and a string literal is never an identifier.
    """
    text = (markexpr or "").strip(" \t")
    names, pos, in_call, after_marker = set(), 0, False, False
    while pos < len(text):
        match = _MARK_TOKEN.match(text, pos)
        if not match:
            return None
        pos = match.end()
        punct, ident = match.group("punct"), match.group("ident")
        if in_call:
            in_call = punct != ")"
        elif punct == "(" and after_marker:
            in_call = True
        elif ident is not None and ident not in _MARK_KEYWORDS:
            names.add(ident)
        after_marker = ident is not None and ident not in _MARK_KEYWORDS and not in_call
    return names


def selects_solver(markexpr: str) -> bool:
    """True when a ``-m`` expression names the ``solver`` marker explicitly.

    Only a complete marker identifier counts: ``slow-solver``, ``solver.extra``
    and ``solvers`` do not name ``solver``, nor does a keyword argument or a
    string.  An expression that does not lex leaves the guard on; pytest then
    rejects it.
    """
    return "solver" in (_marker_names(markexpr) or ())


NETWORK_OPT_IN_ENV = "DIGITALMODEL_NETWORK_TESTS"


def network_tests_opted_in(config):
    """Tests marked ``network`` make live requests; they run only on an explicit opt-in.

    Opt in with ``DIGITALMODEL_NETWORK_TESTS=1`` or by passing exactly ``-m network``
    (the scheduled capability-card-links workflow does the latter).
    """
    if os.environ.get(NETWORK_OPT_IN_ENV) == "1":
        return True
    return (getattr(config.option, "markexpr", "") or "").strip() == "network"


# Tests that took over 5 s in a measured run (scripts/ci/slow_tests.txt) carry the
# ``slow`` marker. The pull request gate deselects them (scripts/ci/fast_gate.py
# run, -m "not slow"); the nightly full run keeps them.
_SLOW_LIST = Path(__file__).resolve().parents[1] / "scripts" / "ci" / "slow_tests.txt"
SLOW_TESTS = frozenset(
    line.strip()
    for line in (_SLOW_LIST.read_text(encoding="utf-8").splitlines() if _SLOW_LIST.is_file() else [])
    if line.strip() and not line.lstrip().startswith("#")
)


def pytest_itemcollected(item):
    if item.nodeid in SLOW_TESTS:
        item.add_marker(pytest.mark.slow)
    # JUnit normally omits pytest marks. Carry the category across shard jobs.
    if item.get_closest_marker("security") or item.get_closest_marker("slow"):
        item.user_properties.append(("test_budget_kind", "keep"))
    elif item.get_closest_marker("integration"):
        item.user_properties.append(("test_budget_kind", "integration"))


def pytest_runtest_setup(item):
    if item.get_closest_marker("network") is not None and not network_tests_opted_in(item.config):
        pytest.skip(f"live network test: set {NETWORK_OPT_IN_ENV}=1 or pass -m network to run")


def plain_property_value(value):
    """Return ``value`` with numpy scalars replaced by the Python number they hold.

    pytest-xdist sends each report to the controller through execnet, which
    serialises only built-in types. A numpy scalar passed to ``record_property``
    raised ``DumpError: can't serialize <class 'numpy.float64'>`` and stopped the
    whole ``-n`` run (#5108). The value and its JUnit text are unchanged.
    """
    item = getattr(value, "item", None)
    if callable(item) and type(value).__module__ == "numpy" and getattr(value, "ndim", 1) == 0:
        return item()
    return value


@pytest.hookimpl(hookwrapper=True)
def pytest_runtest_makereport(item, call):
    """Keep recorded properties serialisable for pytest-xdist."""
    outcome = yield
    report = outcome.get_result()
    report.user_properties = [
        (name, plain_property_value(value)) for name, value in report.user_properties
    ]


def pytest_collection_modifyitems(config, items):
    """Deselect ``solver``-marked tests unless ``-m`` names ``solver``.

    A ``solver`` test drives the licensed OrcFxAPI (OrcaFlex / OrcaWave).  On a
    host where the API is installed an availability ``skipif`` does not stop it,
    so a plain ``pytest`` must never select one.  ``pytest -m solver`` (or any
    expression naming ``solver``) leaves selection to pytest's own ``-m``
    handling.  ``tests/contracts/test_solver_marker_coverage.py`` checks that
    every test reaching OrcFxAPI carries the marker.
    """
    if selects_solver(config.getoption("markexpr")):
        return
    kept, dropped = [], []
    for item in items:
        (dropped if item.get_closest_marker("solver") else kept).append(item)
    if dropped:
        config.hook.pytest_deselected(items=dropped)
        items[:] = kept


# Test modules excluded from recursive runs. Each entry either fails at
# collection or collects but is red for a measured reason named beside it.
# tests/contracts/test_collect_ignore_honesty.py enforces this: an entry that
# skips itself, or collects without a recorded reason, fails that guard (#1923).
_tests_dir = Path(__file__).parent
collect_ignore = [
    # Not missing modules: stale test APIs (#1923, measured). Each entry needs a
    # migration, not an import repoint. tests/contracts/
    # test_collect_ignore_honesty.py fails if an entry here starts collecting.
    # The first #4982 entries were migrated or deleted (#5368).
    # The two OrcaWave MCP modules were repointed and collect again (#4980).
    #
    # Collects 26 tests; all are red (21 failed, 5 errors) because the WRK-110
    # hull profiles, panels and catalog entries were never added under
    # data/hull_library/. This is undelivered data, not a collection failure (#4981).
    str(_tests_dir / "hydrodynamics/hull_library/test_hull_library_expansion.py"),
    # tests/workflows/integration: these modules collect but are red under the
    # root config (measured, #4982). Most patch modules that do not exist
    # (digitalmodel.analysis, .migration, .preprocessing, .stress_testing,
    # infrastructure.validation attributes); test_template_validation also asks
    # for fixtures defined nowhere. test_cross_module_integration was rewritten
    # against the real go_by_folder scanner and analyzer and collects again;
    # test_legacy_compatibility was rewritten against the real legacy adapters.
    str(_tests_dir / "workflows/integration/test_full_pipeline_workflow.py"),  # 9 failed
    str(_tests_dir / "workflows/integration/test_integration_performance.py"),  # 11 failed
    str(_tests_dir / "workflows/integration/test_multi_module_interaction.py"),  # 10 failed
    str(_tests_dir / "workflows/integration/test_template_validation.py"),  # 7 failed, 2 errors
]

# Add src/ to Python path
repo_root = Path(__file__).parent.parent
src_path = repo_root / "src"
if str(src_path) not in sys.path:
    sys.path.insert(0, str(src_path))

assetutilities_path = (repo_root.parent / "assetutilities" / "src").resolve()
if assetutilities_path.exists() and str(assetutilities_path) not in sys.path:
    sys.path.insert(0, str(assetutilities_path))

# Add aceengineercode to path for 'common' module imports
aceengineercode_path = (repo_root.parent / "aceengineercode").resolve()
if aceengineercode_path.exists() and str(aceengineercode_path) not in sys.path:
    sys.path.insert(0, str(aceengineercode_path))


# Mock catenary_riser_summary to prevent module-level code execution during test patching
# The module has module-level code that runs on import and requires config files
def _create_mock_catenary_riser_summary():
    """Create a mock module for catenary_riser_summary."""
    mock_module = MagicMock()
    mock_module.plt = MagicMock()
    mock_module.logging = MagicMock()
    mock_module.CompareTools = MagicMock()
    mock_module.application_configuration = MagicMock(return_value={
        "default": {"config": {"overwrite": {"output": False}}},
        "Analysis": {"file_name": "test", "result_folder": "/tmp/"},
        "ymlFiles": [],
        "plot": {"settings": None}
    })
    return mock_module


# Pre-register the mock module before tests attempt to import via @patch decorators
# This prevents the actual module-level code from running
_mock_catenary_riser_summary = _create_mock_catenary_riser_summary()

# Import the real digitalmodel package first to populate sys.modules properly
# Then only mock the specific module that has problematic module-level code
try:
    import digitalmodel
    import digitalmodel.modules
    import digitalmodel.catenary
except ImportError:
    pass  # Package not installed, tests will fail with clear import errors

# Only register the mock for the specific problematic module
if 'digitalmodel.subsea.catenary_riser.legacy.catenary_riser_summary' not in sys.modules:
    sys.modules['digitalmodel.subsea.catenary_riser.legacy.catenary_riser_summary'] = _mock_catenary_riser_summary
