# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""#4349 leftovers: offline guards for the live metocean streaming module.

The live tests stay opt-in (RUN_LIVE_METOCEAN=1). Transport regressions drive
the streaming clients with local responses and exceptions.
"""
from __future__ import annotations

import importlib.util
import inspect
import runpy
import sys
from datetime import datetime, timedelta
from pathlib import Path
from types import ModuleType

import pytest
import requests

_MODULE_PATH = (
    Path(__file__).resolve().parents[1]
    / "workflows" / "integration" / "test_metocean_streaming.py"
)


@pytest.fixture(scope="module")
def streaming():
    spec = importlib.util.spec_from_file_location(
        "_metocean_streaming_under_check", _MODULE_PATH
    )
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


class _EmptyClient:
    def query_metocean(self, *args, **kwargs):
        return iter(())


def _collected_tests(module):
    for name, obj in vars(module).items():
        if name.startswith("test_") and inspect.isfunction(obj):
            yield name, obj
        elif name.startswith("Test") and inspect.isclass(obj):
            for meth_name, meth in vars(obj).items():
                if meth_name.startswith("test_") and inspect.isfunction(meth):
                    yield f"{name}.{meth_name}", meth


def test_bathymetry_outage_skips(streaming, monkeypatch):
    monkeypatch.setattr(requests.Session, "get", _raise_timeout)
    with pytest.raises(pytest.skip.Exception):
        streaming.TestMetoceanClientIntegration().test_bathymetry_integration(
            streaming.MetoceanClient({"apis": {"GEBCO": {"enabled": True}}})
        )


def _raise_timeout(*args, **kwargs):
    raise requests.exceptions.ReadTimeout("simulated outage")


@pytest.mark.parametrize("method", [
    "test_noaa_real_time_data",
    "test_noaa_historical_data_streaming",
])
def test_noaa_transport_timeout_skips(streaming, monkeypatch, method):
    monkeypatch.setattr(requests.Session, "get", _raise_timeout)
    with pytest.raises(pytest.skip.Exception, match="NOAA"):
        getattr(streaming.TestNOAAStreaming(), method)()


def test_empty_noaa_response_fails_record_count(streaming, monkeypatch):
    monkeypatch.setattr(requests.Session, "get",
                        lambda *a, **k: _marine_response(200, b"# header only\n"))
    try:
        with pytest.raises(AssertionError, match="Should receive real-time buoy data"):
            streaming.TestNOAAStreaming().test_noaa_real_time_data()
    except pytest.skip.Exception as skipped:
        pytest.fail(f"empty response was skipped: {skipped}")


def _selection_client(streaming, fallback=()):
    apis = {name: {"enabled": True} for name in ("Open-Meteo", *fallback)}
    return streaming.MetoceanClient({
        "apis": {**apis, "primary": "Open-Meteo", "fallback": list(fallback)},
    })


@pytest.mark.parametrize("fallback", [(), ("GEBCO",)], ids=["single", "with-fallback"])
def test_exhausted_provider_timeout_skips(streaming, monkeypatch, fallback):
    monkeypatch.setattr(requests.Session, "get", _raise_timeout)
    client = _selection_client(streaming, fallback)
    with pytest.raises(pytest.skip.Exception, match="unreachable"):
        streaming.TestMetoceanClientIntegration().test_automatic_provider_selection(client)


def test_successful_fallback_after_timeout(streaming, monkeypatch):
    client = _selection_client(streaming, ["NOAA"])
    monkeypatch.setattr(client.clients["Open-Meteo"].session, "get", _raise_timeout)
    stamp = datetime.now() - timedelta(hours=1)
    row = f"{stamp:%Y %m %d %H %M} 90 5 7 1.0 8 6 90 1013\n".encode("ascii")
    monkeypatch.setattr(client.clients["NOAA"].session, "get",
                        lambda *a, **k: _marine_response(200, row))
    try:
        streaming.TestMetoceanClientIntegration().test_automatic_provider_selection(client)
    except pytest.skip.Exception as skipped:
        pytest.fail(f"available fallback was skipped: {skipped}")


def test_defective_primary_followed_by_timeout_fails(streaming, monkeypatch):
    client = _selection_client(streaming, ["GEBCO"])
    monkeypatch.setattr(client.clients["Open-Meteo"].session, "get",
                        lambda *a, **k: _marine_response(400, b"bad parameter"))
    monkeypatch.setattr(client.clients["GEBCO"].session, "get", _raise_timeout)
    try:
        with pytest.raises(RuntimeError, match="All metocean providers failed") as raised:
            streaming.TestMetoceanClientIntegration().test_automatic_provider_selection(client)
    except pytest.skip.Exception as skipped:
        pytest.fail(f"request defect was skipped: {skipped}")
    assert [type(error) for error in raised.value.__cause__.exceptions] == [
        requests.exceptions.HTTPError, requests.exceptions.ReadTimeout,
    ]


def test_certificate_error_in_forecast_fails(streaming, monkeypatch):
    def invalid_certificate(*args, **kwargs):
        raise requests.exceptions.SSLError("certificate name mismatch")

    monkeypatch.setattr(requests.Session, "get", invalid_certificate)
    try:
        with pytest.raises(requests.exceptions.SSLError, match="certificate name mismatch"):
            streaming.TestOpenMeteoStreaming().test_marine_forecast_streaming()
    except pytest.skip.Exception as skipped:
        pytest.fail(f"certificate validation was skipped: {skipped}")


def test_standalone_import_with_unrelated_tests_package(monkeypatch):
    foreign = ModuleType("tests")
    foreign.__path__ = []
    monkeypatch.setitem(sys.modules, "tests", foreign)
    monkeypatch.delitem(sys.modules, "tests.metocean", raising=False)
    monkeypatch.delitem(sys.modules, "tests.metocean.netskip", raising=False)
    monkeypatch.setattr(sys, "path", sys.path.copy())
    module = runpy.run_path(str(_MODULE_PATH))
    assert callable(module["skip_on_network_error"])
    assert sys.modules["tests"] is foreign


def _marine_response(status: int, body: bytes) -> requests.models.Response:
    response = requests.models.Response()
    response.status_code = status
    response._content = body
    response._content_consumed = True
    response.encoding = "utf-8"
    response.url = "https://marine-api.open-meteo.com/v1/marine"
    return response


@pytest.mark.parametrize(
    "status, body, expected",
    [
        (400, b'{"error": true, "reason": "bad parameter"}',
         requests.exceptions.HTTPError),
        (200, b"<html>not json</html>", requests.exceptions.JSONDecodeError),
    ],
    ids=["http-400", "invalid-json"],
)
def test_bad_request_or_payload_fails_instead_of_skipping(
    streaming, monkeypatch, status, body, expected
):
    # #4537 review regression: the real Open-Meteo client is kept; only the
    # transport is replaced, so a request/response defect reaches the decorator.
    monkeypatch.setattr(
        requests.Session, "get",
        lambda self, *a, **k: _marine_response(status, body),
    )
    # A skip escaping the decorator would also skip this test, so it is turned
    # into a failure here.
    with pytest.raises(expected):
        try:
            streaming.TestOpenMeteoStreaming().test_marine_forecast_streaming()
        except pytest.skip.Exception as skipped:
            pytest.fail(f"decorator skipped a request/payload defect: {skipped}")


def test_no_collected_test_reinvokes_pytest(streaming):
    offenders = [
        name for name, fn in _collected_tests(streaming)
        if "pytest.main" in inspect.getsource(fn)
    ]
    assert offenders == []


def test_zero_storage_cleanup_does_not_touch_caller_cwd(
    streaming, tmp_path, monkeypatch
):
    caller_cwd = tmp_path / "caller"
    keep = caller_cwd / "data" / "keep.txt"
    keep.parent.mkdir(parents=True)
    keep.write_text("tracked data must survive", encoding="utf-8")
    monkeypatch.chdir(caller_cwd)

    method = streaming.TestMetoceanClientIntegration().test_zero_storage_architecture
    available = {
        "client": _EmptyClient(),
        "tmp_path": tmp_path / "run",
        "monkeypatch": monkeypatch,
    }
    (tmp_path / "run").mkdir()
    params = inspect.signature(method).parameters
    method(**{k: v for k, v in available.items() if k in params})

    assert keep.is_file()
