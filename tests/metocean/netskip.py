# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""skip-on-network-error helper for live metocean tests (#1282).

CI must never FLAKE on a live metocean fetch. The metocean provider clients
retry 5xx and then, on exhaustion, raise ``requests.exceptions.RetryError`` (a
``RequestException`` subclass — NOT an ``HTTPError``); connection loss raises
``ConnectionError``/``Timeout``. Only those, a dropped stream
(``ChunkedEncodingError``) and a 5xx ``HTTPError`` skip (mirroring the repo's
``importorskip`` "skip clean, never error" convention for licensed software).
Other ``RequestException`` subclasses are request or payload defects, not an
unreachable provider: a 4xx ``HTTPError``, invalid JSON (``JSONDecodeError``)
and a malformed URL propagate so the test fails. TLS validation errors also
propagate, even though Requests classifies them as connection errors.

The provider clients are GENERATORS — the HTTP call fires on iteration, not when
the generator is created — so the iterator MUST be consumed inside the guard:

    with skip_on_network_error("NOAA NDBC"):
        records = list(client.query_by_date(...))   # consume INSIDE
"""
from __future__ import annotations

import contextlib

import pytest
import requests


_UNREACHABLE = (
    requests.exceptions.ConnectionError,
    requests.exceptions.Timeout,
    requests.exceptions.RetryError,
    requests.exceptions.ChunkedEncodingError,
)


def is_unreachable(exc: Exception) -> bool:
    if isinstance(exc, requests.exceptions.SSLError):
        return False
    if isinstance(exc, _UNREACHABLE):
        return True
    if isinstance(exc, requests.exceptions.HTTPError):
        status = getattr(exc.response, "status_code", None)
        return status is not None and status >= 500
    return False


@contextlib.contextmanager
def skip_on_network_error(what: str = "live metocean API"):
    """Skip (never fail) the test if a live fetch cannot complete."""
    try:
        yield
    except requests.exceptions.RequestException as exc:
        if not is_unreachable(exc):
            raise
        pytest.skip(f"{what} unreachable ({type(exc).__name__}) — skipping live test")
