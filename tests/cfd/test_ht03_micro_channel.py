"""HT-03 generator: geometry, operating point and property fits against the paper (no solver needed)."""

import importlib.util
import json
import re
import sys
from pathlib import Path
from unittest.mock import patch

import numpy as np
import pytest

CASE = Path(__file__).resolve().parents[2] / "docs/domains/cfd/runs/ht-03-micro-channel"


def load():
    spec = importlib.util.spec_from_file_location("ht03_make_case", CASE / "make_case.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_operating_point(tmp_path):
    m = load()
    s = m.write(tmp_path, 226, "coarse")
    assert s["power_W"] == pytest.approx(448)
    assert s["heat_half_cell_W"] == pytest.approx(448 / 21 / 2)
    # the paper pairs 93.5 ml/min with Re 139 and 1136.4 ml/min with Re 1672
    assert s["flow_ml_min"] == pytest.approx(226 * 93.5 / 139, rel=0.05)
    for f in ("system/blockMeshDict", "0/water/U", "0/copper/T", "0/cover/T", "constant/regionProperties"):
        assert (tmp_path / f).is_file(), f


def test_water_properties():
    m = load()
    assert m.mu(293.15) == pytest.approx(1.0016e-3, rel=0.01)      # IAPWS
    assert m.k_w(298.15) == pytest.approx(0.6065, rel=0.001)
    assert m.poly(m.mu, 6)[1] < 0.002


def test_grids_refine_every_direction():
    m = load()
    n = [sum(m.lattice(s).counts().values()) for s in m.GRIDS.values()]
    assert n[2] / n[0] == pytest.approx(8, rel=0.01)
    assert n[1] / n[0] == pytest.approx(2**1.5, rel=0.05)


def test_fine_grid_thermocouple_rise_errors():
    """Table 3 uses the measured rise above inlet as the denominator at each probe."""
    runs = json.loads((CASE / "results/results.json").read_text())["runs"]
    fine = {r["Re"]: r for r in runs if r["grid"] == "fine"}
    assert set(fine) == {226, 890, 1454}
    errors = []
    for run in fine.values():
        measured = run["rise_measured_K"]
        assert len(measured) == 4
        relative = [100 * (a - b) / b for a, b in zip(run["rise_K"], measured, strict=True)]
        assert run["rise_error_pct"] == pytest.approx(relative)
        errors.extend(relative)
    assert (round(min(errors)), round(max(errors))) == (1, 14)


def test_one_change_switches(tmp_path):
    """Sensitivity switches change one input each; the paper's Re definition fixes the flow."""
    m = load()
    base = m.write(tmp_path / "base", 890, "coarse")
    cool = m.write(tmp_path / "t15", 890, "coarse", t_in_c=15.0)
    # Re uses viscosity at the inlet temperature (paper, Eq. 2), so a cooler inlet means more flow
    assert cool["flow_ml_min"] / base["flow_ml_min"] == pytest.approx(m.mu(288.15) / m.mu(289.55), rel=1e-9)
    const = m.write(tmp_path / "const", 890, "coarse", const_props=True)
    assert const["u_in"] == pytest.approx(base["u_in"])
    text = (tmp_path / "const/constant/water/thermophysicalProperties").read_text()
    coeffs = [float(x) for x in re.search(r"muCoeffs<8> \(([^)]*)\)", text).group(1).split()]
    assert coeffs[0] == pytest.approx(m.mu(16.4 + 273.15), rel=1e-12) and not any(coeffs[1:])
    pitch = m.PITCH
    m.set_channel_width(243e-6)
    try:
        wide = m.write(tmp_path / "w243", 890, "coarse")
        assert wide["channel_width_um"] == pytest.approx(243.0)
        assert 2 * (m.W_RIB + m.W_CH) == pytest.approx(pitch)
        # README Table 5a: half-rib (467 - 243) / 2 = 112 um
        assert m.W_RIB == pytest.approx(112e-6)
        assert "half-rib 112 instead of 118 µm" in (CASE / "README.md").read_text(encoding="utf-8")
        assert wide["d_h"] == pytest.approx(2 * 243e-6 * 713e-6 / (243e-6 + 713e-6))
    finally:
        m.set_channel_width(231e-6)
    assert m.W_RIB == pytest.approx(118e-6)


def load_sensitivity():
    spec = importlib.util.spec_from_file_location("ht03_sensitivity", CASE / "sensitivity.py")
    mod = importlib.util.module_from_spec(spec)
    # Run these sibling imports as in a fresh CLI process, even when HT-06 ran first.
    with patch.dict(sys.modules), patch.object(sys, "path", sys.path.copy()):
        for name in ("make_case", "reduce"):
            sys.modules.pop(name, None)
        spec.loader.exec_module(mod)
    return mod


def test_sensitivity_reducer(tmp_path, monkeypatch):
    """One-change rows against the baseline at the same Re; loss models; unfinished runs left out."""
    s = load_sensitivity()

    def case(name, finished=True, **setup):
        d = tmp_path / name
        s.mc.set_channel_width(setup.get("channel_width_um", 231) * 1e-6)
        try:
            s.mc.write(d, 890, "coarse", t_in_c=setup.get("T_in_C", 16.4))
        finally:
            s.mc.set_channel_width(231e-6)
        (d / "manifest.json").write_text(json.dumps({"finished": finished}))

    case("re890_coarse")
    case("sens_w243_re890", channel_width_um=243.0)
    case("sens_tin15_re890", finished=False, T_in_C=15.0)
    widths = []

    def fake_reduce(c):
        widths.append(s.mc.W_CH)
        wide = "w243" in c.name
        return {"rise_K": [22.0, 27.5, 33.0, 38.5] if wide else [20.0, 25.0, 30.0, 35.0],
                "rise_error_pct": [0.0] * 4, "dp_channel_Pa": 18000.0 if wide else 20000.0, "heat_balance_pct": 0.1,
                "iterations": np.int32(600), "drift_last_100_iterations": {"rise_K": 0.0, "dp_pct": 0.0}}

    monkeypatch.setattr(s.rd, "reduce_case", fake_reduce)
    res = s.main(tmp_path, tmp_path / "out")
    rows = {r["variant"]: r for r in res["runs"]}
    assert set(rows) == {"baseline", "w243"}  # the unfinished inlet-temperature run is not reported
    w = rows["w243"]
    assert w["change_dp_channel_pct"] == pytest.approx(-10.0)
    assert w["change_rise_pct"] == pytest.approx([10.0] * 4)
    # each case is reduced at its own channel width, and the default width is restored afterwards
    assert [round(x * 2e6, 6) for x in widths] == [231.0, 243.0]
    assert s.mc.W_CH == pytest.approx(231e-6 / 2)  # half model: half the channel
    meas = s.rd.MEASURED[890]["dp"] * 1e5
    speed = 890 * s.mc.mu(289.55) / (s.mc.RHO * s.mc.D_H)
    b = rows["baseline"]
    assert b["dp_error_pct_none"] == pytest.approx(100 * (20000.0 / meas - 1))
    assert b["dp_error_pct_paper_k1"] == pytest.approx(100 * ((20000.0 + s.mc.RHO * speed**2) / meas - 1))
    assert b["dp_error_pct_sharp_kc05"] == pytest.approx(100 * ((20000.0 + 0.75 * s.mc.RHO * speed**2) / meas - 1))
    lines = (tmp_path / "out/sensitivity.csv").read_text().splitlines()
    assert len(lines) == 3 and lines[1].startswith("890,baseline,581.7")
    assert json.loads((tmp_path / "out/sensitivity.json").read_text())["runs"] == res["runs"]


def test_sensitivity_import_is_local(monkeypatch):
    # Another run (e.g. HT-06) also calls its module make_case.
    other = object()
    monkeypatch.setitem(sys.modules, "make_case", other)
    s = load_sensitivity()
    assert s.mc is s.rd.mc and Path(s.mc.__file__).parent == CASE
    assert sys.modules["make_case"] is other


@pytest.mark.parametrize("problem", ["missing", "empty", "unfinished", "no T4", "NaN"])
def test_sensitivity_preserves_reports(tmp_path, problem):
    s = load_sensitivity()
    runs = tmp_path / "runs"
    out = tmp_path / "out"
    out.mkdir()
    reports = {out / f"sensitivity.{ext}": (CASE / f"results/sensitivity.{ext}").read_bytes()
               for ext in ("json", "csv")}
    for path, data in reports.items():
        path.write_bytes(data)
    if problem != "missing":
        runs.mkdir()
    if problem not in ("missing", "empty"):
        case = runs / "re890_coarse"
        s.mc.write(case, 890, "coarse")
        manifest = dict(finished=problem != "unfinished", cells_total=10, cells={"water": 4},
                        steps=600, wall_s={"solver": 1}, partition_md5="fixture")
        (case / "manifest.json").write_text(json.dumps(manifest))
        # Exercise the actual reducer with a full monitor window.
        readings = {"thermocouples/copper/0/T": "310 320 330 340", "water/pIn/0/surfaceFieldValue.dat": "20000",
                    "water/mIn/0/surfaceFieldValue.dat": "-0.001", "water/tOut/0/surfaceFieldValue.dat": "300",
                    "water/gIn/0/surfaceFieldValue.dat": "0"}
        if problem == "no T4":
            readings["thermocouples/copper/0/T"] = "310 320 330"
        if problem == "NaN":
            readings["thermocouples/copper/0/T"] = "310 320 330 NaN"
        for region in s.mc.REGIONS:
            patch = {"copper": "copper_to_water", "water": "water_to_copper", "cover": "coverTop"}[region]
            readings[f"{region}/q_{region}/0/wallHeatFlux.dat"] = f"{patch} 0 0 0"
        for name, values in readings.items():
            path = case / "postProcessing" / name
            path.parent.mkdir(parents=True)
            path.write_text("".join(f"{step} {values}\n" for step in range(500, 601, 10)))
    with pytest.raises((FileNotFoundError, ValueError)):
        s.main(runs, out)
    assert {path: path.read_bytes() for path in reports} == reports


def test_generator_numeric_domains(tmp_path):
    m = load()
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1j, "invalid"):
        with pytest.raises((TypeError, ValueError)):
            m.set_channel_width(bad)
        for key in ("re", "t_in_c", "np_", "end"):
            args = {"re": 890, "grid": "coarse", key: bad}
            with pytest.raises((TypeError, ValueError)):
                m.write(tmp_path, **args)
    for width in (0, -1, m.PITCH):
        with pytest.raises(ValueError):
            m.set_channel_width(width)
    assert m.W_CH == 231e-6 / 2
    point = m.write(tmp_path, np.int32(890), "coarse", end=np.int32(600), t_in_c=np.int32(15))
    assert point["flow_ml_min"] == pytest.approx(603.1, abs=0.05)


@pytest.mark.parametrize(("variant", "changes"), [
    ("baseline", {"Re": 226}), ("baseline", {"grid": "fine"}),
    ("baseline", {"channel_width_um": 243}), ("baseline", {"T_in_C": 15}),
    ("baseline", {"constant_properties": True}), ("w243", {"Re": 226}),
    ("w243", {"grid": "medium"}), ("w243", {"T_in_C": 15, "channel_width_um": 231}),
    ("w243", {"T_in_C": 15}), ("w243", {"constant_properties": True}),
    ("tin15", {"T_in_C": 16.4}), ("tin15", {"channel_width_um": 243}),
    ("const", {"constant_properties": False}), ("const", {"T_in_C": 15}),
    ("w243", {"flow_ml_min": 581.72}), ("const", {"u_in": 0.5}),
    ("w243", {"refinement": 2.0}), ("tin15", {"power_W": 0.0}),
])
def test_sensitivity_rejects_mislabelled_setup_before_reduction(tmp_path, monkeypatch, variant, changes):
    s = load_sensitivity()
    out = tmp_path / "out"
    out.mkdir()
    reports = [out / f"sensitivity.{ext}" for ext in ("json", "csv")]
    for path in reports:
        path.write_text("prior")
    for name in dict.fromkeys(["baseline", variant]):
        case = tmp_path / ("re890_coarse" if name == "baseline" else f"sens_{name}_re890")
        s.mc.set_channel_width(243e-6 if name == "w243" else 231e-6)
        setup = s.mc.write(case, 890, "coarse", t_in_c=15 if name == "tin15" else 16.4, const_props=name == "const")
        s.mc.set_channel_width(231e-6)
        if name == variant:
            (case / "case_setup.json").write_text(json.dumps(setup | changes))
        (case / "manifest.json").write_text('{"finished": true}')

    def reduce_baseline_only(path):
        assert path != case, "reduced a mislabelled case"
        return {"rise_K": [20.0] * 4, "rise_error_pct": [0.0] * 4, "dp_channel_Pa": 20000.0,
                "heat_balance_pct": 0.1, "iterations": 600, "drift_last_100_iterations": {"rise_K": 0, "dp_pct": 0}}

    monkeypatch.setattr(s.rd, "reduce_case", reduce_baseline_only)
    with pytest.raises(ValueError, match=case.name):
        s.main(tmp_path, out)
    assert all(path.read_text() == "prior" for path in reports)


def test_sensitivity_matches_all_recorded_setups(tmp_path, monkeypatch):
    """Legacy baseline setups plus generated variants must reproduce the recorded comparisons."""
    s = load_sensitivity()
    rows = json.loads((CASE / "results/sensitivity.json").read_text())["runs"]
    legacy = json.loads((CASE / "results/runs.json").read_text())
    records = {}
    for row in rows:
        re, variant = row["Re"], row["variant"]
        if variant == "baseline":
            case = tmp_path / f"re{re}_coarse"
            case.mkdir()
            (case / "case_setup.json").write_text(json.dumps(legacy[case.name]["setup"]))
        else:
            case = tmp_path / f"sens_{variant}_re{re}"
            s.mc.set_channel_width(row["width_um"] * 1e-6)
            s.mc.write(case, re, "coarse", t_in_c=row["T_in_C"], const_props=row["constant_properties"])
            s.mc.set_channel_width(231e-6)
        (case / "manifest.json").write_text('{"finished": true}')
        records[case] = dict(row, drift_last_100_iterations=row["drift"])

    monkeypatch.setattr(s.rd, "reduce_case", records.__getitem__)
    result = s.main(tmp_path, tmp_path / "out")
    assert (tmp_path / "out/sensitivity.csv").read_text() == (CASE / "results/sensitivity.csv").read_text()
    wide = next(r for r in result["runs"] if r["Re"] == 890 and r["variant"] == "w243")
    assert wide["change_dp_channel_pct"] == pytest.approx(-11.23, abs=0.005)
    for invalid in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(890, "s"),
                    np.datetime64("2026-01-01"), 1j, "890"):
        with pytest.raises((TypeError, ValueError)):
            s.case_result(tmp_path / "re890_coarse", invalid, "baseline")
    assert s.case_result(tmp_path / "re890_coarse", np.int32(890), "baseline")["Re"] == 890
