"""Regression tests for #4957: the browser data server limits folders to the
data directory, allows cross-origin access only from this machine, and returns
an error when no CSV file matches instead of showing the first one."""

from __future__ import annotations

import importlib
import sys
from types import SimpleNamespace

import pytest

pytest.importorskip("flask")
pytest.importorskip("pandas")

MODULE = "digitalmodel.solvers.orcaflex.browser.orcaflex_data_server"


@pytest.fixture
def server(monkeypatch, tmp_path):
    cors_calls = []
    monkeypatch.setitem(sys.modules, "flask_cors",
                        SimpleNamespace(CORS=lambda app, **kw: cors_calls.append(kw)))
    monkeypatch.setitem(sys.modules, "excel_reader", SimpleNamespace(
        ExcelCollationReader=lambda *a, **k: SimpleNamespace(),
        get_excel_config=lambda *a, **k: {},
        DEFAULT_CONFIG={},
    ))
    sys.modules.pop(MODULE, None)
    module = importlib.import_module(MODULE)
    data = tmp_path / "data"
    (data / "runs").mkdir(parents=True)
    (data / "runs" / "FST1_E_FST2_E_hwl_hdg000.csv").write_text("time,Tension\n0,1\n0.1,2\n", encoding="utf-8")
    (tmp_path / "secret").mkdir()
    (tmp_path / "secret" / "other.csv").write_text("time,x\n0,1\n", encoding="utf-8")
    monkeypatch.setattr(module, "BASE_DIR", str(data))
    module.app.config["TESTING"] = True
    yield SimpleNamespace(module=module, client=module.app.test_client(), cors=cors_calls)
    sys.modules.pop(MODULE, None)


def test_cors_is_limited_to_this_machine(server):
    assert len(server.cors) == 1
    origins = server.cors[0].get("origins")
    assert origins, "CORS must name the allowed origins"
    import re

    allowed = [o for o in origins]
    assert any(re.match(o, "http://127.0.0.1:5000") for o in allowed)
    assert any(re.match(o, "http://localhost:8080") for o in allowed)
    assert not any(re.match(o, "https://example.org") for o in allowed)


@pytest.mark.parametrize("url", [
    "/api/files/..%2Fsecret",
    "/api/load_csv?subfolder=../secret",
    "/api/data?subfolder=../secret",
    "/api/max_strut_force?subfolder=../secret",
])
def test_folder_outside_the_data_directory_is_refused(server, url):
    response = server.client.get(url)
    assert response.status_code in (400, 403, 404)
    assert b"other.csv" not in response.data


def test_load_csv_without_a_match_is_an_error(server):
    response = server.client.get("/api/load_csv?subfolder=runs&heading=hdg180")
    assert response.status_code == 404
    assert "No matching CSV" in response.get_json()["error"]


def test_load_csv_with_a_match_returns_it(server):
    response = server.client.get("/api/load_csv?subfolder=runs&heading=hdg000")
    assert response.status_code == 200


def test_data_without_a_match_is_an_error(server):
    response = server.client.get("/api/data?subfolder=runs&vesselType=LNGC&tide=lwl&heading=90&envType=non-colinear")
    assert response.status_code == 404
