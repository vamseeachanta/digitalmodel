"""#1282: the skip-on-network-error helper must SKIP (not error) on a live
5xx/connection failure, and must NOT swallow real bugs."""
from __future__ import annotations

import _pytest.outcomes
import pytest
import requests

from tests.metocean.netskip import skip_on_network_error


def test_skips_on_exhausted_5xx_retry_error():
    # base_client's Retry raises RetryError (a RequestException, not HTTPError)
    with pytest.raises(_pytest.outcomes.Skipped):
        with skip_on_network_error("test"):
            raise requests.exceptions.RetryError("simulated exhausted 5xx")


def test_skips_on_connection_error():
    with pytest.raises(_pytest.outcomes.Skipped):
        with skip_on_network_error("test"):
            raise requests.exceptions.ConnectionError("no route")


def _http_error(status: int) -> requests.exceptions.HTTPError:
    response = requests.models.Response()
    response.status_code = status
    return requests.exceptions.HTTPError(f"HTTP {status}", response=response)


@pytest.mark.parametrize(
    "exc",
    [
        requests.exceptions.ReadTimeout("simulated timeout"),
        _http_error(503),
    ],
    ids=["timeout", "http-503"],
)
def test_skips_on_transport_failure_and_server_error(exc):
    with pytest.raises(pytest.skip.Exception):
        with skip_on_network_error("test"):
            raise exc


@pytest.mark.parametrize(
    "exc",
    [
        _http_error(400),
        requests.exceptions.JSONDecodeError("Expecting value", "not json", 0),
        requests.exceptions.MissingSchema("bad url"),
    ],
    ids=["http-400", "invalid-json", "missing-schema"],
)
def test_does_not_swallow_client_or_payload_errors(exc):
    # #4537 review regression: these are request/response defects, not an
    # unreachable provider, so they must fail the test. A skip escaping the
    # guard would also skip this test, so it is turned into a failure here.
    with pytest.raises(type(exc)):
        try:
            with skip_on_network_error("test"):
                raise exc
        except pytest.skip.Exception as skipped:
            pytest.fail(f"guard skipped a non-network error: {skipped}")


def test_does_not_swallow_non_network_bugs():
    with pytest.raises(ValueError):
        with skip_on_network_error("test"):
            raise ValueError("a real bug must propagate, not skip")
