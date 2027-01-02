# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7986)."""

from datetime import datetime, timedelta
import hashlib
import importlib.util
import json
import math
from pathlib import Path

import numpy as np
import pytest
from bs4 import BeautifulSoup
from scipy.integrate import quad

from digitalmodel.common import validate
from digitalmodel.current_loads import (
    PROFILE_RULES, PostCriticalReynoldsWarning, PowerLawProfile, SumProfile,
    drag_per_metre, load_register, member_load, reference_spread,
)

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_current_loads_module_report.py"
REPORT = ROOT / "docs/reports/modules/current_loads"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
K = 0.5 * 1025.0 * 0.65 * 1.0  # N s^2/m^3, D = 1 m, Cd = 0.65
SPEEDS = [0.25, 0.5, 1.0, 1.5, 2.0]
DEPTHS = [25, 50, 100, 200, 400]


def builder():
    spec = importlib.util.spec_from_file_location("current_loads_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-12):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-12)


def sum_speed(s):
    """Independent of the module: 1.0 m/s 1/7 power law plus 0.3 m/s wind current to 50 m."""
    return (1.0 - s / 100.0) ** (1 / 7) + 0.3 * max(1.0 - s / 50.0, 0.0)


def assert_oracle(data):
    """Check a complete reference case with positive real inputs and finite load columns."""
    i = data["inputs"]
    speeds = validate.non_negative_values("sweep_speed_m_s", i.get("sweep_speed_m_s")).tolist()
    depths = validate.non_negative_values("sweep_depth_m", i.get("sweep_depth_m")).tolist()
    assert speeds == SPEEDS
    assert depths == DEPTHS
    for key, expected in (("diameter_m", 1), ("surface_speed_m_s", 1), ("water_depth_m", 100),
                          ("sum_tidal_m_s", 1), ("sum_wind_m_s", 0.3), ("sum_cd", 0.65)):
        assert validate.positive(key, i.get(key)) == expected
    for sweep in (data["speed_sweep"], data["depth_sweep"]):
        for field in ("force_N", "moment_seabed_Nm", "centre_depth_m", "lever_above_seabed_m"):
            validate.non_negative_values(field, [row.get(field) for row in sweep])
    rows = {(r["code"], r["profile"], r["surface"]): r for r in data["spread"]}
    slab = rows[("API RP 2A-WSD", "slab", "smooth")]["load"]
    close(slab["force_N"], 33312.5)
    close(slab["moment_seabed_Nm"], 1665625.0)
    power = rows[("DNV-RP-C205", "power_1_7", "smooth")]["load"]
    close(power["force_N"], K * 700.0 / 9.0)
    close(power["moment_seabed_Nm"], K * 1e4 * 7.0 / 16.0)
    close(power["lever_above_seabed_m"], 56.25)
    wind = rows[("DNV-RP-C205", "dnv_wind_linear_d0", "smooth")]["load"]
    close(wind["force_N"], K * 50.0 / 3.0)
    close(wind["moment_seabed_Nm"], K * (100.0 * 50.0 / 3.0 - 2500.0 / 12.0))
    assert rows[("API RP 2SK", "slab", "not established")]["load"] is None
    close(data["summary"]["force_ratio"], (1.05 * 100.0) / (0.65 * 700.0 / 9.0))
    close(data["by_step"]["cd"]["force"], 1.05 / 0.65)
    close(data["by_step"]["profile"]["force"], 9.0 / 7.0)
    assert data["reynolds"]["below_range"] is True and data["reynolds_warnings"] == 1
    close(data["reynolds"]["reynolds"], 1.0 / 1.19e-6)
    # Closed form of I0: 700/9 + 0.09 x 50/3 + cross term 0.6 int_0^50 (1 - s/100)^(1/7) (1 - s/50) ds.
    cross = 100 ** (-1 / 7) / 50 * (7 / 15 * (100 ** (15 / 7) - 50 ** (15 / 7))
                                    - 50 * 7 / 8 * (100 ** (8 / 7) - 50 ** (8 / 7)))
    i0 = 700 / 9 + 0.09 * 50 / 3 + 0.6 * cross
    close(i0, quad(lambda s: sum_speed(s) ** 2, 0.0, 100.0, points=[50.0], epsabs=0, epsrel=1e-13)[0])
    i1 = quad(lambda s: s * sum_speed(s) ** 2, 0.0, 100.0, points=[50.0], epsabs=0, epsrel=1e-13)[0]
    # Finding F7: the module's Gauss-Legendre sum is about 3e-8 off near the seabed kink of h^(2/7).
    close(data["sum"]["I0"], i0, rel=1e-7)
    close(data["sum"]["I1"], i1, rel=1e-7)
    close(data["sum"]["load"]["force_N"], K * i0, rel=1e-7)
    for v, row in zip(speeds, data["speed_sweep"], strict=True):
        force = K * v * v * 100.0
        close(row["force_N"], force)
        close(row["moment_seabed_Nm"], force * 50)
        close(row["lever_above_seabed_m"], 50)
        close(row["centre_depth_m"], 50)
    for h, row in zip(depths, data["depth_sweep"], strict=True):
        close(row["force_N"], K * h * 7.0 / 9.0)
        close(row["moment_seabed_Nm"], K * h**2 * 7 / 16)
        close(row["lever_above_seabed_m"], 9 * h / 16)
        close(row["centre_depth_m"], 7 * h / 16)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["spread"][0]["load"]["force_N"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


@pytest.mark.parametrize("axes", [
    ("sweep_speed_m_s", "sweep_depth_m"), ("sweep_speed_m_s",), ("sweep_depth_m",),
])
def test_empty_paired_sweeps_fail_oracle(axes):
    module = builder()
    for axis in axes:
        module.INPUTS[axis] = []
    data = module.calculate()
    with pytest.raises(AssertionError):
        assert_oracle(data)
    with pytest.raises(ValueError, match="sweep"):
        module.render(data)


@pytest.mark.parametrize("axis", ["sweep_speed_m_s", "sweep_depth_m"])
def test_substituted_sweep_point_fails_even_with_matching_load(axis):
    module = builder()
    module.INPUTS[axis][0] *= 0.5
    data = module.calculate()
    with pytest.raises(AssertionError):
        assert_oracle(data)
    with pytest.raises(ValueError, match=axis):
        module.render(data)


@pytest.mark.parametrize("sweep", ["depth_sweep", "speed_sweep"])
def test_render_refuses_unpaired_rows(sweep):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    data[sweep].pop()
    with pytest.raises(ValueError, match=sweep):
        builder().render(data)


@pytest.mark.parametrize("path, bad", [
    (("spread", 0, "statuses"), ["to verify"]),
    (("spread", 0, "cd"), True),
    (("spread", 0, "load", "centre_depth_m"), None),
    (("spread", -1, "f_surface_N_m"), 0),
    (("reynolds", "reynolds"), math.nan),
    (("reynolds_warnings",), 0.5),
    (("register_cd", "dnv.cd.steady_rough"), -1),
    (("summary", "moment_ratio"), "bad"),
    (("by_step", "cd", "moment"), False),
    (("sum", "I1"), np.timedelta64(1, "s")),
    (("sum", "load", "force_N"), np.ma.masked),
])
def test_render_checks_the_embedded_record(path, bad):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    record = data
    for key in path[:-1]:
        record = record[key]
    record[path[-1]] = bad
    with pytest.raises((TypeError, ValueError), match=path[-1]):
        builder().render(data)


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, np.ma.array(1, mask=True), math.nan, math.inf,
    None, timedelta(days=1), datetime(2026, 1, 1), np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1 + 0j, "malformed", "1",
])
@pytest.mark.parametrize("path", [
    ("inputs", "sweep_speed_m_s", 2), ("inputs", "diameter_m"),
    ("depth_sweep", 0, "moment_seabed_Nm"),
])
def test_invalid_numeric_fields_are_refused(path, bad):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    record = data
    for key in path[:-1]:
        record = record[key]
    record[path[-1]] = bad
    field = path[-2] if isinstance(path[-1], int) else path[-1]
    for check in (assert_oracle, builder().render):
        with pytest.raises((TypeError, ValueError), match=field):
            check(data)


@pytest.mark.parametrize("absent", [False, True], ids=["all-nan", "absent"])
def test_missing_sweep_column_is_refused(absent):
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    for row in data["speed_sweep"]:
        if absent:
            del row["lever_above_seabed_m"]
        else:
            row["lever_above_seabed_m"] = math.nan
    for check in (assert_oracle, builder().render):
        with pytest.raises(ValueError, match="lever_above_seabed_m"):
            check(data)


def test_numpy_integer_inputs_render_like_python_numbers():
    module = builder()
    data = module.calculate()
    page = module.render(data)
    data["inputs"]["sweep_depth_m"] = np.array(DEPTHS, dtype=np.int32)
    data["inputs"]["sweep_speed_m_s"][2] = np.uint64(1)
    data["reynolds_warnings"] = np.int64(1)
    data["speed_sweep"][0]["centre_depth_m"] = np.uint32(50)
    assert_oracle(data)
    assert module.render(data) == page


@pytest.fixture(scope="module")
def page():
    return BeautifulSoup((REPORT / "index.html").read_text(encoding="utf-8"), "html.parser")


def test_published_sweeps_show_every_input(page):
    _, speed, depth = page.select("#s7 ~ table")
    for table, expected in ((speed, SPEEDS), (depth, DEPTHS)):
        assert [float(cell.text) for cell in table.select("tbody td:first-child")] == expected


def test_table_widths_and_missing_api_2sk_lever(page):
    for table in page.select("table"):
        width = len(table.select("thead th"))
        for row in table.select("tbody tr"):
            assert len(row.select("td")) == width
    spread = page.select_one("#s7 + table")
    assert len(spread.select("th")) == 9
    missing = next(row for row in spread.select("tbody tr") if row.td.text == "API RP 2SK")
    assert [td.text for td in missing.select("td")][3:] == ["not established"] * 5 + ["to verify"]


def test_profile_and_cd_status_excludes_shared_density(page):
    with pytest.warns(PostCriticalReynoldsWarning):
        rows = reference_spread()
    density = load_register()["fluid.seawater_density"]
    assert density.clause_status == "to verify"
    assert {r.load.rho for r in rows if r.load} == {density.value} == {1025}
    spread = page.select_one("#s7 + table")
    assert spread.select("th")[-1].text == "Profile and Cd clause status"
    for tr, row in zip(spread.select("tbody tr"), rows, strict=True):
        assert tr.select("td")[-1].text == ", ".join(row.basis.statuses())
    assert "1025 kg/m³ (to verify)" in spread.find_next_sibling("p").text
    f4 = page.select("#s8 + ul li")[3].text
    assert "profile and Cd clauses only" in f4
    assert "density" in f4 and "to verify" in f4


def test_both_results_links_state_sum_precision(page):
    total = SumProfile((PROFILE_RULES["power_1_7"](1, 100), PROFILE_RULES["dnv_wind_linear_d0"](0.3, 100)))
    raw = total.integrals(0, 100)
    saved = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))["sum"]
    assert [saved["I0"], saved["I1"]] == [float(f"{x:.12g}") for x in raw]
    links = page.select('a[href="results.json"]')
    assert len(links) == 2
    for link in links:
        assert "tidal-plus-wind sum to 12 significant figures" in link.parent.text
        assert "unrounded" not in link.parent.text


def test_f6_describes_both_power_law_overflows(page):
    load = member_load(PowerLawProfile(1e154, 100), 1, 0.65)
    assert load.force == math.inf
    assert math.isnan(load.moment_seabed) and math.isnan(load.moment_bottom)
    with pytest.raises(OverflowError):
        member_load(PowerLawProfile(1.4e154, 100), 1, 0.65)
    for speed in (1e154, 1.4e154):
        with pytest.raises(ValueError, match="overflow"):
            drag_per_metre(speed, 1, 0.65)
    f6 = page.select("#s8 + ul li")[5].text
    assert "1e154 m/s returns infinite force and NaN moments" in f6
    assert "1.4e154 m/s raises OverflowError" in f6
    assert "drag_per_metre raises ValueError at both speeds" in f6


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text
