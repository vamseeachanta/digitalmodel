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


@pytest.mark.parametrize("query, status", [
    ("fst1=15&fst2=15&tide=hwl&heading=0&envType=colinear", 200),
    ("tide=lwl", 404),
    ("heading=90", 404),
    ("fst1=95&fst2=15", 404),
    ("fst1=50", 404),
    ("envType=non-colinear", 404),
    ("vesselType=LNGC", 404),
])
def test_data_is_returned_only_for_the_requested_case(server, query, status):
    response = server.client.get(f"/api/data?subfolder=runs&{query}")
    assert response.status_code == status


def test_data_names_what_the_file_name_does_not_confirm(server):
    url = "/api/data?subfolder=runs&tide=hwl&mooring=intact&envType=colinear"
    metadata = server.client.get(url).get_json()["metadata"]
    assert metadata["requested_but_not_in_file_name"] == ["mooring", "envType"]


def test_one_row_file_has_no_time_step(server):
    from pathlib import Path

    folder = Path(server.module.BASE_DIR) / "runs"
    (folder / "lngc_lwl.csv").write_text("time,Tension\n0,1\n", encoding="utf-8")
    for url in ("/api/load_csv?subfolder=runs&base_name=lngc",
                "/api/data?subfolder=runs&vesselType=LNGC&tide=lwl"):
        assert server.client.get(url).get_json()["metadata"]["dt"] is None


def _peak(server, monkeypatch, **files):
    from concurrent.futures import ThreadPoolExecutor
    from pathlib import Path

    monkeypatch.setattr(server.module, "ProcessPoolExecutor", ThreadPoolExecutor)
    for filename, contents in files.items():
        (Path(server.module.BASE_DIR) / "runs" / filename).write_text(contents)
    return server.client.get("/api/max_strut_force?subfolder=runs")


def test_governing_compression(server, monkeypatch):
    peak = _peak(server, monkeypatch, **{"dm_strut_dyn.csv":
        "fe_filename,Force Min (N),Force Max (N)\nA.sim,-900,100\nB.sim,-20,200"}).get_json()
    assert (peak["max_force"], peak["sim_basename"]) == (900, "A")


def test_peak_in_newtons(server, monkeypatch):
    peak = _peak(server, monkeypatch, **{
        "A_strut.csv": "Fx (N)\n500000", "B_strut.csv": "Fx (kN)\n2000"}).get_json()
    assert (peak["filename"], peak["max_force"]) == ("B_strut.csv", 2_000_000)


def test_blank_simulation_name(server, monkeypatch):
    peak = _peak(server, monkeypatch, **{
        "dm_strut_dyn.csv": "fe_filename,Fx Max\nA.sim,100\n,800",
        "B_strut.csv": "Fx\n70"}).get_json()
    assert peak["max_force"] == 800 and "sim_basename" not in peak


@pytest.mark.parametrize("csv", ["Fx Max,Fy Max\n800,20\nbad,50", "Fx Max,Fy Max\n,800"])
def test_incomplete_scan(server, monkeypatch, csv):
    response = _peak(server, monkeypatch, **{"dm_strut_dyn.csv": csv, "b_strut.csv": "Fx\n70"})
    assert response.status_code == 422
    assert "incomplete" in response.get_json()["error"].lower()


def test_non_colinear_peak(server, monkeypatch):
    peak = _peak(server, monkeypatch, **{
        "dm_l015_hwl_non-colinear_045deg_strut_dyn.csv": "Fx Max\n400"}).get_json()
    assert peak["envType"] == "non-colinear"


@pytest.mark.parametrize("other", ["Strut Max Stress (Pa)", "Strut Force Max Time (s)"])
def test_force_only(server, monkeypatch, other):
    peak = _peak(server, monkeypatch, **{
        "dm_strut_dyn.csv": f"Strut Force Max (N),{other}\n900000,100000000"}).get_json()
    assert peak["max_force"] == 900000


def test_shared_loading():
    from digitalmodel.solvers.orcaflex.browser.excel_reader import ExcelCollationReader

    data = ExcelCollationReader().parse_filename_pattern(
        "demo_dm_fsts_lngc_fsts_l015_hwl_125km3_l100_pb.xlsx")
    assert (data["fst1_loading"], data["fst2_loading"], data["lngc_loading"]) == ("15%", "15%", "Laden")


@pytest.mark.parametrize("route", ["load_csv", "data"])
def test_elapsed_time(server, route):
    from pathlib import Path

    path = Path(server.module.BASE_DIR) / "runs" / "lngc_lwl.csv"
    path.write_text("time,Tension\n-10,1\n0,2\n10,3")
    url = f"/api/{route}?subfolder=runs&base_name=lngc&vesselType=LNGC&tide=lwl"
    assert server.client.get(url).get_json()["metadata"]["duration"] == 20


@pytest.mark.parametrize("header, row, peak", [
    ("FxMax (N),Fy Max (N)", "900,100", 900),
    ("FyMin (kN),FxMax (kN)", "-2,1", 2000),
    ("Fz_max,Fx Max", "700,10", 700),
])
def test_compact_component_labels(server, monkeypatch, header, row, peak):
    result = _peak(server, monkeypatch, **{"dm_strut_dyn.csv": f"{header}\n{row}"}).get_json()
    assert result["max_force"] == peak


def test_compact_label_keeps_time_and_stress_out(server, monkeypatch):
    result = _peak(server, monkeypatch, **{
        "dm_strut_dyn.csv": "FxMax (N),FxMaxTime (s),FxMaxStress (Pa)\n900,5000,90000000"}).get_json()
    assert result["max_force"] == 900


@pytest.mark.parametrize("header", [
    "MaxFx (N),Fy Max (N)",
    "Strut 1 Max (N),Fy Max (N)",
    "Min_Fz (N),Fy Max (N)",
])
def test_statistic_before_component(server, monkeypatch, header):
    result = _peak(server, monkeypatch, **{"dm_strut_dyn.csv": f"{header}\n900,100"}).get_json()
    assert (result["max_force"], result["force_column"]) == (900, header.split(",")[0])


@pytest.mark.parametrize("other", ["MaxFxTime (s)", "MaxFx Stress (Pa)", "Strut 1 Max Time (s)",
                                   "Strut 1 Max Stress (Pa)"])
def test_statistic_before_component_keeps_time_and_stress_out(server, monkeypatch, other):
    result = _peak(server, monkeypatch, **{
        "dm_strut_dyn.csv": f"MaxFx (N),{other}\n900,90000000"}).get_json()
    assert result["max_force"] == 900


@pytest.mark.parametrize("filename, first, second", [
    ("dm_strut_dyn.csv", "GlobalFx Max", "Fy Max"),
    ("A_strut.csv", "StrutFx", "Fy"),
])
def test_prefixed_force_components(server, monkeypatch, filename, first, second):
    csv = f"{first} (N),{second} (N),{first}Time (s),{first}Stress (Pa)\n900,100,5000,90000000"
    result = _peak(server, monkeypatch, **{filename: csv}).get_json()
    assert (result["max_force"], result["force_column"]) == (900, first + " (N)")


@pytest.mark.parametrize("cells", ["True,20\nFalse,10", ",20\n,10", "NaN,20", "bad,20"])
def test_invalid_prefixed_column_fails_scan(server, monkeypatch, cells):
    csv = f"GlobalFx Max (N),Fy Max (N)\n{cells}"
    assert _peak(server, monkeypatch, **{"dm_strut_dyn.csv": csv}).status_code == 422


def test_prefixed_column_numeric_domain(server, monkeypatch):
    import numpy as np
    import pandas as pd

    for invalid in (True, np.bool_(False), np.ma.masked, None, np.nan, np.inf, 1j,
                    np.timedelta64(5, "s"), np.datetime64("2020-01-01"), "bad"):
        table = pd.DataFrame({"GlobalFx Max": pd.Series([invalid], dtype=object), "Fy Max": [100]})
        monkeypatch.setattr(pd, "read_csv", lambda path: table)
        with pytest.raises(ValueError):
            server.module.process_single_strut_file("dm_strut_dyn.csv")
    table = pd.DataFrame({"GlobalFx Max": np.array([-900], dtype=np.int32), "Fy Max": [100]})
    result = server.module.process_single_strut_file("dm_strut_dyn.csv")
    assert result["max_force"] == 900


@pytest.mark.parametrize("component", ["FxGlobal", "FxLocal"])
def test_component_suffix_keeps_only_forces(server, monkeypatch, component):
    csv = (f"{component} Max (N),Fy Max (N),{component} Max Stress (Pa),"
           f"{component} Max Moment (Nm),{component} Max Time (s)\n900,100,3000,4000,5000")
    peak = _peak(server, monkeypatch, **{"dm_strut_dyn.csv": csv}).get_json()
    assert (peak["max_force"], peak["force_column"]) == (900, f"{component} Max (N)")


@pytest.mark.parametrize("header", ["Fx_KN", "Fx KN", "FxGlobal [KN]"])
def test_kilonewton_spelling(server, monkeypatch, header):
    csv = f"{header},Fy_kN\n900,100"
    peak = _peak(server, monkeypatch, **{"A_strut.csv": csv}).get_json()
    assert (peak["max_force"], peak["force_column"]) == (900 * 1000, header)


@pytest.mark.parametrize("header", ["Fx_kip", "Fx kips", "Fx_lbf", "Fx_mN", "Fx_bogus"])
def test_unsupported_force_unit_fails_scan(server, monkeypatch, header):
    csv = f"{header},Fy_kN\n900,100"
    assert _peak(server, monkeypatch, **{"A_strut.csv": csv}).status_code == 422


@pytest.mark.parametrize("filename, csv, peak, column", [
    ("A_strut.csv", "strut_force_N_max,strut_force_kN_max\n900,0.1", 900, "strut_force_N_max"),
    ("dm_strut_dyn.csv", "Strut1_Fx_N_Max,Strut2_Fx_N_Max\n900,100", 900, "Strut1_Fx_N_Max"),
    ("A_strut.csv", "tension_N_max,tension_N_min\n900,-100", 900, "tension_N_max"),
])
def test_newton_token_before_statistic(server, monkeypatch, filename, csv, peak, column):
    # 0.1 kN = 100 N, below 900 N.
    result = _peak(server, monkeypatch, **{filename: csv}).get_json()
    assert (result["max_force"], result["force_column"]) == (peak, column)


@pytest.mark.parametrize("header", ["Fx_n_max", "Fx_N_kip", "Fx_N_bogus_max"])
def test_newton_token_needs_statistic_tail(server, monkeypatch, header):
    csv = f"{header},Fy_kN\n900,100"
    assert _peak(server, monkeypatch, **{"A_strut.csv": csv}).status_code == 422
