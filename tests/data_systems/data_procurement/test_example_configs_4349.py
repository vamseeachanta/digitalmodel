"""Credential-free example configurations construct clients without requests."""

import importlib.util
import os
import re
from pathlib import Path
import socket
import subprocess
import sys
from types import SimpleNamespace

import numpy as np
import pytest
import requests

from digitalmodel.data_systems.data_procurement import MetoceanClient, VesselClient
from digitalmodel.data_systems.data_procurement.vessel.api_clients.generic_rao_client import (
    GenericRAOClient,
)


CONFIG_DIR = Path(__file__).resolve().parents[2] / "fixtures" / "data_procurement"


@pytest.fixture(autouse=True)
def forbid_network(monkeypatch):
    def forbidden(*args, **kwargs):
        pytest.fail("Example configuration construction attempted network access")

    monkeypatch.setattr(requests.Session, "request", forbidden)
    monkeypatch.setattr(requests.Session, "send", forbidden)
    monkeypatch.setattr(socket.socket, "connect", forbidden)
    monkeypatch.setattr(socket, "create_connection", forbidden)


def assert_no_credentials(value):
    if isinstance(value, dict):
        for field, item in value.items():
            if any(word in field.lower() for word in ("key", "token", "password", "secret")):
                assert not item, f"Non-empty credential field: {field}"
            assert_no_credentials(item)
    elif isinstance(value, list):
        for item in value:
            assert_no_credentials(item)


def test_metocean_example_config_constructs_without_network():
    client = MetoceanClient.from_config(str(CONFIG_DIR / "metocean_example_config.yml"))

    assert isinstance(client, MetoceanClient)
    assert client.config == {
        "version": "1.0",
        "data_source": "metocean",
        "apis": {
            "primary": "NOAA",
            "fallback": ["Open-Meteo"],
            "NOAA": {"enabled": True},
            "Open-Meteo": {"enabled": True},
        },
    }
    assert client.primary_provider == "NOAA"
    assert client.fallback_providers == ["Open-Meteo"]
    # Only the configured providers are pinned; GEBCO is added by an unrelated condition.
    assert {"NOAA", "Open-Meteo"} <= set(client.clients)
    assert_no_credentials(client.config)
    for provider in client.clients.values():
        assert provider.auth_config == {"method": "none"}
        assert_no_credentials(provider.auth_config)


def test_vessel_example_config_constructs_without_network():
    client = VesselClient.from_config(str(CONFIG_DIR / "vessel_example_config.yml"))

    assert isinstance(client, VesselClient)
    assert client.config == {
        "version": "1.0",
        "data_source": "vessel",
        "apis": {
            "ShipXplorer": {"enabled": True},
            "GenericRAO": {"enabled": True},
        },
    }
    assert set(client.clients) == {"ShipXplorer", "GenericRAO"}
    assert_no_credentials(client.config)
    for provider in client.clients.values():
        assert provider.auth_config == {"method": "none"}
        assert_no_credentials(provider.auth_config)


def test_generic_rao_default_has_no_database():
    with GenericRAOClient() as client:
        assert client.rao_db_path is None


def test_generic_rao_generates_builtin_vessel_without_network():
    with GenericRAOClient() as client:
        raos = client.get_raos(
            "VLCC", draft=20.0, wave_directions=[0],
            frequencies=np.array([0.5, 1.0]), dof=["surge"],
        )

    assert raos["vessel_type"] == "VLCC"
    assert raos["draft"] == 20.0
    np.testing.assert_array_equal(raos["wave_directions"], [0])
    np.testing.assert_array_equal(raos["frequencies"], [0.5, 1.0])
    assert set(raos["raos"]) == {"surge"}
    assert set(raos["raos"]["surge"]) == {0}
    # The existing head-sea surge model has unit amplitude and zero phase.
    np.testing.assert_array_equal(raos["raos"]["surge"][0]["amplitude"], [1.0, 1.0])
    np.testing.assert_array_equal(raos["raos"]["surge"][0]["phase"], [0.0, 0.0])


@pytest.mark.parametrize(
    "supplied_path", ["caller/../generic_raos", Path("caller/../generic_raos")],
    ids=["string", "path"],
)
def test_generic_rao_preserves_supplied_path(supplied_path):
    with GenericRAOClient(rao_database_path=supplied_path) as client:
        assert client.rao_db_path == Path("caller/../generic_raos")
        assert isinstance(client.rao_db_path, Path)


def load_streaming_module():
    """Load fixture definitions without collecting or running live tests."""
    path = Path(__file__).resolve().parents[2] / "workflows" / "integration" / \
        "test_metocean_streaming.py"
    spec = importlib.util.spec_from_file_location("metocean_streaming_4349", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_streaming_fixture_loads_tracked_config_without_network(monkeypatch):
    module = load_streaming_module()
    expected_path = CONFIG_DIR / "metocean_example_config.yml"
    assert expected_path.is_file()
    from_config = MetoceanClient.from_config
    loaded_paths = []

    def load_config(config_path):
        loaded_paths.append(Path(config_path))
        assert Path(config_path) == expected_path
        return from_config(config_path)

    monkeypatch.setattr(module.MetoceanClient, "from_config", load_config)
    # The fixture must resolve its configuration independently of the cwd.
    monkeypatch.chdir(CONFIG_DIR)
    try:
        client = module.TestMetoceanClientIntegration.client.__wrapped__(None)
    except pytest.skip.Exception as exc:
        pytest.fail(f"The tracked streaming configuration must load, not skip: {exc}")

    assert loaded_paths == [expected_path]
    assert isinstance(client, MetoceanClient)
    assert client.primary_provider == "NOAA"
    assert client.fallback_providers == ["Open-Meteo"]
    # Only the configured providers are pinned; GEBCO is added by an unrelated condition.
    assert {"NOAA", "Open-Meteo"} <= set(client.clients)


@pytest.mark.parametrize("test_name", [
    "test_automatic_provider_selection",
    "test_bathymetry_integration",
    "test_quality_control_streaming",
    "test_orcaflex_streaming",
    "test_zero_storage_architecture",
])
def test_streaming_fixture_consumers_are_network_marked(test_name):
    module = load_streaming_module()
    test = getattr(module.TestMetoceanClientIntegration, test_name)
    assert "network" in {marker.name for marker in getattr(test, "pytestmark", [])}


REPO_ROOT = Path(__file__).resolve().parents[3]
STREAMING_NETWORK_TESTS = [
    "test_automatic_provider_selection",
    "test_bathymetry_integration",
    "test_quality_control_streaming",
    "test_orcaflex_streaming",
    "test_zero_storage_architecture",
]


def load_integration_conftest(monkeypatch):
    """Load the integration conftest; its sys.path insert is undone by monkeypatch."""
    monkeypatch.setattr(sys, "path", list(sys.path))
    spec = importlib.util.spec_from_file_location(
        "integration_conftest_4349", REPO_ROOT / "tests" / "workflows" / "integration" / "conftest.py"
    )
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def shared_conftest(request):
    """The tests/conftest.py plugin pytest already loaded for this session."""
    target = REPO_ROOT / "tests" / "conftest.py"
    for plugin in request.config.pluginmanager.get_plugins():
        if Path(getattr(plugin, "__file__", "") or "").resolve() == target:
            return plugin
    raise AssertionError("tests/conftest.py is not loaded")


@pytest.mark.parametrize("which", ["shared", "integration"])
@pytest.mark.parametrize(
    ("env_value", "markexpr", "expected"),
    [
        (None, "", False),
        (None, "not slow", False),
        (None, "not network", False),
        ("0", "", False),
        ("1", "", True),
        (None, "network", True),
        (None, " network ", True),
        # Only the exact expression opts in; these document today's rule (#4448).
        (None, "(network)", False),
        (None, "network and not slow", False),
    ],
)
def test_network_opt_in_rule(request, monkeypatch, which, env_value, markexpr, expected):
    if which == "shared":
        conftest = shared_conftest(request)
    else:
        conftest = load_integration_conftest(monkeypatch)
    assert conftest.NETWORK_OPT_IN_ENV == "DIGITALMODEL_NETWORK_TESTS"
    if env_value is None:
        monkeypatch.delenv("DIGITALMODEL_NETWORK_TESTS", raising=False)
    else:
        monkeypatch.setenv("DIGITALMODEL_NETWORK_TESTS", env_value)
    config = SimpleNamespace(option=SimpleNamespace(markexpr=markexpr))
    assert conftest.network_tests_opted_in(config) is expected


@pytest.mark.parametrize("config_mode", ["root-ini", "nested-ini"])
def test_named_streaming_file_skips_network_tests_without_opt_in(tmp_path, config_mode):
    """Naming the file bypasses norecursedirs; the network gate must still skip live tests.

    RUN_LIVE_METOCEAN=1 lifts the file's own module-level skip so the network gate is
    exercised alone. Without -c the nested pytest.ini becomes rootdir and tests/conftest.py
    is not loaded, so that mode proves the integration conftest's copy of the gate.
    """
    blocker = tmp_path / "block_network_4349.py"
    blocker.write_text(
        "import socket\n"
        "def _blocked(*args, **kwargs):\n"
        "    raise OSError('network blocked by test')\n"
        "socket.socket.connect = _blocked\n"
        "socket.create_connection = _blocked\n"
        "socket.getaddrinfo = _blocked\n",
        encoding="utf-8",
    )
    env = {k: v for k, v in os.environ.items() if k != "DIGITALMODEL_NETWORK_TESTS"}
    env["RUN_LIVE_METOCEAN"] = "1"
    env["PYTHONPATH"] = os.pathsep.join(filter(None, [str(tmp_path), env.get("PYTHONPATH")]))
    env["PYTEST_ADDOPTS"] = ""
    node = "tests/workflows/integration/test_metocean_streaming.py::TestMetoceanClientIntegration::"
    result = subprocess.run(
        [sys.executable, "-B", "-m", "pytest", "-q", "-rs", "-p", "no:cacheprovider",
         "-p", "block_network_4349", "-o", "addopts=",
         *(["-c", "pytest.ini", "--rootdir", str(REPO_ROOT)] if config_mode == "root-ini" else []),
         "--basetemp", str(tmp_path / "inner"),
         *[node + name for name in STREAMING_NETWORK_TESTS]],
        cwd=REPO_ROOT, env=env, capture_output=True, text=True, timeout=300,
    )
    assert result.returncode == 0, result.stdout + result.stderr
    summary = result.stdout.strip().splitlines()[-1]
    # Nothing passed, failed or errored; a warnings count may follow under the nested ini.
    assert re.fullmatch(r"5 skipped(, \d+ warnings?)? in [\d.]+s( \([\d:]+\))?", summary), result.stdout
    assert "set DIGITALMODEL_NETWORK_TESTS=1 or pass -m network" in result.stdout, result.stdout


def test_scheduled_capability_run_opts_in_with_marker(request, monkeypatch):
    """capability-card-links.yml runs `-m network` without the env var; that must opt in."""
    workflow = (REPO_ROOT / ".github" / "workflows" / "capability-card-links.yml").read_text(
        encoding="utf-8"
    )
    assert "-m network -q" in workflow
    assert "DIGITALMODEL_NETWORK_TESTS" not in workflow
    monkeypatch.delenv("DIGITALMODEL_NETWORK_TESTS", raising=False)
    config = SimpleNamespace(option=SimpleNamespace(markexpr="network"))
    assert shared_conftest(request).network_tests_opted_in(config) is True


def test_orcaflex_yaml_structure_is_not_network_marked():
    """It builds YAML from GenericRAO and MooringClient tables only; no request is made."""
    path = REPO_ROOT / "tests" / "workflows" / "integration" / "test_complete_workflow.py"
    spec = importlib.util.spec_from_file_location("complete_workflow_4349", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    test = module.TestCompleteWorkflow.test_orcaflex_yaml_structure
    assert "network" not in {marker.name for marker in getattr(test, "pytestmark", [])}
    fpso = module.TestCompleteWorkflow.test_fpso_mooring_integration
    assert "network" in {marker.name for marker in getattr(fpso, "pytestmark", [])}


# #4448 P3: every live test in the streaming file is marked ``network``, so
# RUN_LIVE_METOCEAN=1 alone (no network opt-in) skips them all. The offline
# nearest-buoy lookup still runs, and the file no longer re-runs itself.
LIVE_STREAMING_TESTS = {
    "TestNOAAStreaming::test_noaa_real_time_data",
    "TestNOAAStreaming::test_noaa_historical_data_streaming",
    "TestOpenMeteoStreaming::test_marine_forecast_streaming",
    "TestOpenMeteoStreaming::test_real_time_vs_storage",
    "TestGEBCOBathymetry::test_water_depth_query",
    "TestGEBCOBathymetry::test_bathymetry_streaming",
    "TestStreamingPerformance::test_memory_efficient_streaming",
    *(f"TestMetoceanClientIntegration::{name}" for name in STREAMING_NETWORK_TESTS),
}


def test_whole_streaming_file_skips_every_live_test_without_opt_in(tmp_path):
    blocker = tmp_path / "block_network_4448.py"
    blocker.write_text(
        "import socket\n"
        "def _blocked(*args, **kwargs):\n"
        "    raise OSError('network blocked by test')\n"
        "socket.socket.connect = _blocked\n"
        "socket.create_connection = _blocked\n"
        "socket.getaddrinfo = _blocked\n",
        encoding="utf-8",
    )
    env = {k: v for k, v in os.environ.items() if k != "DIGITALMODEL_NETWORK_TESTS"}
    env["RUN_LIVE_METOCEAN"] = "1"
    env["PYTHONPATH"] = os.pathsep.join(filter(None, [str(tmp_path), env.get("PYTHONPATH")]))
    env["PYTEST_ADDOPTS"] = ""
    env["COLUMNS"] = "1000"  # -vv prints each skip reason; keep it untrimmed
    path = "tests/workflows/integration/test_metocean_streaming.py"
    result = subprocess.run(
        [sys.executable, "-B", "-m", "pytest", "-vv", "-p", "no:cacheprovider",
         "-p", "block_network_4448", "-o", "addopts=",
         "-c", "pytest.ini", "--rootdir", str(REPO_ROOT),
         "--basetemp", str(tmp_path / "inner"), path],
        cwd=REPO_ROOT, env=env, capture_output=True, text=True, timeout=300,
    )
    assert result.returncode == 0, result.stdout + result.stderr
    outcomes = dict(re.findall(rf"^{re.escape(path)}::(\S+) (PASSED|SKIPPED|FAILED|ERROR)", result.stdout, re.M))
    assert {k for k, v in outcomes.items() if v == "SKIPPED"} == LIVE_STREAMING_TESTS, result.stdout
    assert outcomes == {
        **dict.fromkeys(LIVE_STREAMING_TESTS, "SKIPPED"),
        "TestNOAAStreaming::test_nearest_buoy_selection": "PASSED",
    }, result.stdout
    # Each live test is skipped by the network gate, not for another reason.
    hint = "set DIGITALMODEL_NETWORK_TESTS=1 or pass -m network"
    assert result.stdout.count(hint) == len(LIVE_STREAMING_TESTS), result.stdout
