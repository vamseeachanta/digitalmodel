# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks, delivery integrity and offline links of the HIPPS module report.

Expected values come from the closed forms H1 to H5 written out in section 5 of
the report, never from the builder. All inputs are the synthetic basis in the
builder's ``INPUTS``; the literals below repeat them so a changed input fails.
"""
import copy
import hashlib
import importlib.util
import json
import math
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urlsplit

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_hipps_module_report.py"
REPORT = ROOT / "docs/reports/modules/hipps"
ARTIFACTS = {"index.html", "results.json", "changes.json", "README.md", "manifest.json"}
EXACT = {"rel": 1e-12, "abs": 0}


def builder():
    spec = importlib.util.spec_from_file_location("hipps_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    """H1 to H5 of the report, section 5."""
    lam, ti, beta = 2e-6, 8760.0, 0.05
    sil = data["sil"]
    # H1: time average of lambda*t over [0, T] = lambda*T/2 = 0.00876 -> SIL 2.
    assert sil["1oo1"]["pfd_avg"] == pytest.approx(0.00876, **EXACT)
    assert sil["1oo1"]["rrf"] == pytest.approx(1 / 0.00876, **EXACT)
    assert sil["1oo1"]["sil"] == 2 and sil["1oo1"]["meets_target"] is False
    # H2: average of ((1-beta) lambda t)^2 is ((1-beta) lambda)^2 T^2/3; common cause beta*lambda*T/2.
    pfd2 = (0.95 * lam) ** 2 * ti**2 / 3 + beta * lam * ti / 2
    assert pfd2 == pytest.approx(9.2341e-5 + 4.38e-4, rel=1e-4)  # section 5 rounding
    assert sil["1oo2"]["pfd_avg"] == pytest.approx(pfd2, **EXACT)
    assert sil["1oo2"]["sil"] == 3 and sil["1oo2"]["meets_target"] is True
    for row in sil["sweep"]:
        t = row["proof_test_interval_h"]
        assert row["pfd_1oo1"] == pytest.approx(lam * t / 2, **EXACT)
        assert row["pfd_1oo2"] == pytest.approx((0.95 * lam) ** 2 * t**2 / 3 + beta * lam * t / 2, **EXACT)

    env = data["envelope"]
    # H3: stroke 0.3/0.1 = 3 s; response 4 s; 10 + 1*4 = 14 MPa against 15 MPa.
    assert env["stroke_time_s"] == pytest.approx(3.0, **EXACT)
    case = env["case"]
    assert case["t_response_s"] == pytest.approx(4.0, **EXACT)
    assert case["p_at_close_mpa"] == pytest.approx(14.0, **EXACT)
    assert case["margin_mpa"] == pytest.approx(1.0, **EXACT)
    assert case["utilisation"] == pytest.approx(14 / 15, **EXACT)
    assert case["passed"] is True
    for row in env["sweep"]:
        assert row["p_at_close_mpa"] == pytest.approx(10 + 1.0 + row["t_close_s"], **EXACT)
        # The longest passing stroke is (15 - 10)/1 - 1 = 4 s.
        assert row["passed"] is (row["t_close_s"] <= 4.0)

    s = data["surge"]
    # H4: combined compliance, Joukowsky, characteristic invariant.
    a = (850 * (1 / 1.5e9 + 0.3 / (207e9 * 0.0127))) ** -0.5
    v0 = 0.1 / (math.pi * 0.3**2 / 4)
    rise = 850 * a * v0
    assert s["acoustic_speed_m_s"] == pytest.approx(a, **EXACT)
    assert s["round_trip_s"] == pytest.approx(2 * 5000 / a, **EXACT)
    assert s["velocity_m_s"] == pytest.approx(v0, **EXACT)
    assert s["joukowsky_rise_pa"] == pytest.approx(rise, **EXACT)
    assert s["case"]["peak_pressure_pa"] == pytest.approx(10e6 + rise, rel=1e-9, abs=0)
    assert s["case"]["final_valve_flow_m3_s"] == 0
    assert s["case"]["time_step_s"] == pytest.approx(5000 / (20 * a), **EXACT)
    assert max(s["case"]["valve_pressure_pa"]) == pytest.approx(10e6 + rise, rel=1e-9, abs=0)
    assert min(s["case"]["valve_pressure_pa"]) >= (10e6 - rise) * (1 - 1e-9)
    fast = [r for r in s["sweep"] if r["closure_time_s"] <= 2 * 5000 / a]
    slow = [r for r in s["sweep"] if r["closure_time_s"] > 2 * 5000 / a]
    assert len(fast) == 6 and len(slow) == 4
    for row in fast:
        assert row["peak_rise_pa"] == pytest.approx(rise, rel=1e-9, abs=0)
    for row in slow:
        assert row["peak_rise_pa"] < rise * (1 - 1e-3)
    # Step closure, frictionless square wave: the largest sampled slope is the
    # jump from p0 - rise to p0 + rise in one grid step when the reflection returns.
    step = s["sweep"][0]
    assert step["closure_time_s"] == 0
    assert step["sampled_dpdt_pa_s"] == pytest.approx(2 * rise / step["time_step_s"], rel=1e-9, abs=0)

    v = data["valve"]
    # H5: liquid limit 0.25*100 = 25, q = 2*sqrt(25) = 10, inverse C = 2.
    assert v["liquid_effective_drop"] == pytest.approx(25.0, **EXACT)
    assert v["liquid_rate"] == pytest.approx(10.0, **EXACT)
    assert v["liquid_choked"] is True
    assert v["required_coefficient"] == pytest.approx(2.0, **EXACT)
    # Gas: x = 0.5, Y = 1 - 0.5/2.1, w = 2*Y*sqrt(50).
    assert v["gas_effective_drop"] == pytest.approx(50.0, **EXACT)
    assert v["gas_mass_rate"] == pytest.approx(2 * (1 - 0.5 / 2.1) * math.sqrt(50), **EXACT)
    assert v["gas_choked"] is False
    assert v["linear_fraction_half_stroke"] == pytest.approx(0.5, **EXACT)
    assert v["equal_percentage_fraction_half_stroke"] == pytest.approx(0.1, **EXACT)


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    """A consistent rebuild with a wrong value still fails the oracle."""
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["sil"]["1oo2"]["pfd_avg"] *= 1.5
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    manifest = json.loads((tmp_path / "out/manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((tmp_path / "out" / name).read_bytes()).hexdigest() == digest
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_nonfinite_result_is_refused():
    with pytest.raises(ValueError, match="finite"):
        builder().canonical_results({"inputs": {}, "sil": {"x": math.inf}, "envelope": {},
                                     "surge": {}, "valve": {}})


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_rebuild_is_byte_identical(tmp_path):
    """Committed bytes equal two clean rebuilds; rebuild after a source change."""
    module = builder()
    module.build(tmp_path / "s1", tmp_path / "a")
    module.build(tmp_path / "s2", tmp_path / "b")
    assert {p.name for p in REPORT.iterdir()} == ARTIFACTS
    for name in ARTIFACTS:
        first = (tmp_path / "a" / name).read_bytes()
        assert first == (tmp_path / "b" / name).read_bytes(), name
        assert first == (REPORT / name).read_bytes(), (
            f"{name} is stale; rebuild with scripts/reports/build_hipps_module_report.py")


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert set(manifest["artifacts"]) == ARTIFACTS - {"manifest.json"}
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path
    assert hashlib.sha256(SCRIPT.read_bytes()).hexdigest() == manifest["generator_sha256"]


def test_changes_match_revision_table():
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for row in changes:
        assert f"<td>{row['revision']}</td><td>{row['date']}</td>" in page


class _Links(HTMLParser):
    def __init__(self):
        super().__init__()
        self.hrefs, self.ids, self.svgs = [], set(), 0

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if "id" in attrs:
            self.ids.add(attrs["id"])
        if tag == "svg":
            self.svgs += 1
        if tag == "a" and "href" in attrs:
            self.hrefs.append(attrs["href"])
        if tag in {"script", "link", "img"} and (attrs.get("src") or attrs.get("href")):
            raise AssertionError(f"external asset in report: {attrs}")


def test_ten_sections_figures_and_local_links_resolve():
    parser = _Links()
    parser.feed((REPORT / "index.html").read_text(encoding="utf-8"))
    assert {f"s{i}" for i in range(1, 11)} <= parser.ids
    assert {f"fig{i}" for i in range(1, 5)} <= parser.ids and parser.svgs == 4
    for href in parser.hrefs:
        parts = urlsplit(href)
        if parts.scheme in {"http", "https"}:
            continue
        if not parts.path:
            assert parts.fragment in parser.ids, href
            continue
        assert (REPORT / unquote(parts.path)).resolve().exists(), href


def test_index_entry_points_to_report():
    assert (ROOT / "docs/reports/modules/hipps/index.html").is_file()


def test_closure_event_279():
    from digitalmodel.subsea.hipps.pressure_surge import simulate_surge

    # H4. First reflection at closure subtracts twice the early valve rise.
    speed = (850 * (1 / 1.5e9 + 0.3 / (207e9 * 0.0127))) ** -0.5
    for n in (20, 80):
        r = simulate_surge(length=5000, diameter=0.3, density=850, acoustic_speed=speed,
                           initial_flow=0.1, reservoir_pressure=10e6, downstream_pressure=9.5e6,
                           closure_time=8.25, duration=34, cells=n)
        assert r.peak_pressure_pa - 10e6 == pytest.approx(1_460_993, abs=1)


@pytest.mark.parametrize("fluid", ["liquid", "gas"])
def test_choking_at_equality_279(fluid):
    from digitalmodel.subsea.hipps.valve_sizing import gas_mass_capacity, liquid_capacity

    args = builder().INPUTS[fluid].copy()
    if fluid == "liquid":
        capacity = liquid_capacity
        args.update(p_upstream=1.4, p_downstream=1.05, critical_pressure_ratio=0.9)
    else:
        capacity = gas_mass_capacity
        args.update(p_upstream=6.7, p_downstream=2.68, choked_ratio=0.6)
    assert capacity(**args).choked
    args["p_downstream"] += 1e-9
    assert not capacity(**args).choked


def test_sil_plot_279():
    data = json.loads((REPORT / "results.json").read_text())
    curve = data["sil"]["curve"]
    times = [r["proof_test_interval_h"] for r in curve]
    assert max(b / a for a, b in zip(times, times[1:])) < 1.1
    assert any(r["proof_test_interval_h"] == 10000 and
               r["pfd_1oo1"] == pytest.approx(0.01) for r in curve)
    assert any(r["pfd_1oo2"] == pytest.approx(0.001) for r in curve)
    # The rendered curves include the calculated knots, including 10,000 h.
    svg = builder().figures(data)[0]
    assert f"{78 + 542 * 10000 / 43800:.2f},82.50" in svg
    assert svg.count(",") >= 2 * len(curve)


def test_surge_plot_279():
    data = json.loads((REPORT / "results.json").read_text())
    surge = data["surge"]
    curve = {r["closure_time_s"]: r["peak_rise_pa"] for r in surge["curve"]}
    assert curve[surge["round_trip_s"]] == pytest.approx(surge["joukowsky_rise_pa"])
    assert curve[20] == pytest.approx(430653, rel=0.003)
    svg = builder().figures(data)[3]
    assert f"{78 + 542 * 20 / 32:.2f},{270 - 125 * 0.430653:.2f}" in svg
    assert svg.count(",") >= len(curve) >= 129
