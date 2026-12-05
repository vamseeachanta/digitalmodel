"""#4349 leftovers: offline guards for the live metocean streaming module.

The live tests themselves stay opt-in (RUN_LIVE_METOCEAN=1); these checks call
their bodies with stand-in clients so no network access is needed.
"""
from __future__ import annotations

import importlib.util
import inspect
from pathlib import Path

import _pytest.outcomes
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


class _OfflineClient:
    """Stand-in client whose every fetch fails like an unreachable provider."""

    def __init__(self, *args, **kwargs):
        pass

    def _fail(self, *args, **kwargs):
        raise requests.exceptions.ConnectionError("simulated outage")

    query_by_date = query_metocean = get_depth = get_bathymetry = _fail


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


def test_live_fetch_outage_skips_instead_of_erroring(streaming, monkeypatch):
    monkeypatch.setattr(streaming, "NOAAClient", _OfflineClient)
    with pytest.raises(_pytest.outcomes.Skipped):
        streaming.TestNOAAStreaming().test_noaa_real_time_data()

    with pytest.raises(_pytest.outcomes.Skipped):
        streaming.TestMetoceanClientIntegration().test_bathymetry_integration(
            _OfflineClient()
        )


def _marine_response(status: int, body: bytes) -> requests.models.Response:
    response = requests.models.Response()
    response.status_code = status
    response._content = body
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
