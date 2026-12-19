"""Closed-form regressions for audit items 15, 16 and 17 in issue 4274."""
import json
import math
from pathlib import Path

import pandas as pd
import pytest
import yaml

import demo_01_dnv_freespan_viv as demo
from sweep_config import load_sweep_config


def _mass_and_inertia(od=0.2, wt=0.01, coat=0.01):
    """Independent annulus areas and displaced-water mass, SI units."""
    bore = od - 2 * wt
    exposed = od + 2 * coat
    mass = math.pi / 4 * (
        7850 * (od**2 - bore**2) + 950 * (exposed**2 - od**2)
        + 800 * bore**2 + 1025 * exposed**2
    )
    inertia = math.pi / 64 * (od**4 - bore**4)
    return mass, inertia


def _case(**overrides):
    args = dict(pipe_type="pipeline", nominal_size="test", od_m=0.2, wt_m=0.01,
                span_m=20.0, v_current=0.3, e_over_d=1.0, coating_thickness_m=0.01)
    return demo.run_single_case(**(args | overrides))


def test_item15_pinned_sine_mode_frequency():
    # EI*y'''' = m*omega^2*y, y=sin(pi*x/L): omega=(pi/L)^2*sqrt(EI/m).
    mass, inertia = _mass_and_inertia(coat=0)
    span = (207e9 * inertia / mass)**0.25  # sqrt(EI/m)/L^2 = 1/s.
    assert demo.calc_natural_frequency(0.2, 0.01, span, coating_thickness_m=0) == pytest.approx(math.pi / 2)


@pytest.mark.parametrize("coat", [0, 0.01])
def test_item16_added_mass_and_mass_conservation(coat):
    masses = demo.calc_mass_per_meter(0.2, 0.01, coating_thickness_m=coat)
    # A unit length displaces a cylinder of water with the exposed diameter.
    expected_added = 1025 * math.pi * (0.2 + 2 * coat)**2 / 4
    assert masses["m_added"] == pytest.approx(expected_added)
    assert masses["m_eff"] == pytest.approx(_mass_and_inertia(coat=coat)[0])
    assert masses["m_eff"] == pytest.approx(sum(masses[k] for k in ("m_steel", "m_coating", "m_content", "m_added")))


def test_item16_exposed_diameter_in_case_and_onset():
    mass, inertia = _mass_and_inertia()
    frequency = math.pi / 2 * math.sqrt(207e9 * inertia / mass) / 20**2
    # V_R = U/(f*D_exposed); onset solves V_R=3 at e/D=1.
    onset = math.sqrt(3 * (math.pi / 2) * math.sqrt(207e9 * inertia / mass) * 0.22 / 0.3)
    case = _case()
    assert case["od_m"] == 0.2
    assert case["od_exposed_m"] == pytest.approx(0.22)
    assert case["f_n_hz"] == round(frequency, 4)
    assert case["v_r"] == round(0.3 / (frequency * 0.22), 3)
    assert demo.calc_max_allowable_span(0.2, 0.01, 0.3, coating_thickness_m=0.01) == pytest.approx(onset)


@pytest.mark.parametrize("supports", [("fixed",), ("pinned",), ("pinned", "fixed")])
def test_item17_resolved_support_survives_sweep_and_export(tmp_path, monkeypatch, supports):
    source = Path(demo.__file__).parent / "inputs/demo_01_freespan.yml"
    payload = yaml.safe_load(source.read_text(encoding="utf-8"))
    coefficients = tuple(math.pi**2 if label == "pinned" else demo.C_N_FIXED for label in supports)
    for sub in payload["sweeps"].values():
        sub.update(sizes=sub["sizes"][:1], span_lengths_m=[10],
                   current_velocities_ms=[0.2], gap_ratios=[1.0],
                   boundary_condition=list(supports))
    config_path = tmp_path / "supports.yml"
    config_path.write_text(yaml.safe_dump(payload), encoding="utf-8")
    config = load_sweep_config(config_path)
    for sub in (config.pipelines, config.jumpers):
        assert sub.boundary_condition_labels == list(supports)
        assert sub.c_n_values == list(coefficients)
    _, pipes = demo.load_pipe_catalog()
    _, jumper = demo.load_jumper_catalog()
    results, df = demo.run_parametric_sweep(pipes, jumper, config)
    monkeypatch.setattr(demo, "RESULTS_DIR", tmp_path)
    saved = demo.save_results_json(results, demo.build_summary_stats(df), len(results))
    payload = json.loads(saved.read_text(encoding="utf-8"))
    assert payload["metadata"]["boundary_condition"] == (supports[0] if len(supports) == 1 else "mixed")
    assert payload["metadata"]["c_n_values"] == sorted(coefficients)
    assert {r["boundary_condition"] for r in results} == set(supports)
    for row in results:
        assert row["c_n"] == coefficients[supports.index(row["boundary_condition"])]
    assert payload["cases"] == results
    cached, _ = demo.load_cached_results(saved)
    assert cached == results


BAD = [0, -1, float("nan"), float("inf"), float("-inf"), "", [], None]


@pytest.mark.parametrize("argument", ["od_m", "wt_m", "steel_density"])
@pytest.mark.parametrize("value", BAD)
def test_mass_positive_arguments(argument, value):
    args = dict(od_m=0.2, wt_m=0.01)
    args[argument] = value
    with pytest.raises(ValueError, match=argument):
        demo.calc_mass_per_meter(**args)


@pytest.mark.parametrize("argument", ["coating_thickness_m", "coating_density", "content_density"])
@pytest.mark.parametrize("value", BAD[1:])
def test_mass_nonnegative_arguments(argument, value):
    with pytest.raises(ValueError, match=argument):
        demo.calc_mass_per_meter(0.2, 0.01, **{argument: value})


@pytest.mark.parametrize("wt", [0.1, 0.11])
def test_mass_requires_open_bore(wt):
    with pytest.raises(ValueError, match="wt_m"):
        demo.calc_mass_per_meter(0.2, wt)


def test_mass_zero_nonnegative_inputs():
    masses = demo.calc_mass_per_meter(0.2, 0.01, coating_thickness_m=0,
                                    coating_density=0, content_density=0)
    assert masses["m_coating"] == masses["m_content"] == 0
    assert masses["m_added"] == pytest.approx(1025 * math.pi * 0.2**2 / 4)
    assert demo.calc_mass_per_meter(0.2, math.nextafter(0.1, 0))["m_eff"] > 0


@pytest.mark.parametrize("argument", ["span_m", "c_n"])
@pytest.mark.parametrize("value", BAD)
def test_frequency_rejects_invalid_inputs(argument, value):
    args = dict(od_m=0.2, wt_m=0.01, span_m=20)
    args[argument] = value
    with pytest.raises(ValueError, match=argument):
        demo.calc_natural_frequency(**args)


@pytest.mark.parametrize("argument,value", [
    (argument, value) for argument in ("v_current", "e_over_d", "l_hi") for value in BAD
    if not (value == 0 and argument in ("v_current", "e_over_d"))
    and not (value == float("inf") and argument == "e_over_d")
])
def test_onset_rejects_invalid_inputs(argument, value):
    args = dict(od_m=0.2, wt_m=0.01, v_current=0.3)
    args[argument] = value
    with pytest.raises(ValueError, match=argument):
        demo.calc_max_allowable_span_status(**args)


def test_onset_boundaries_and_no_current_still_validate_geometry():
    assert demo.calc_max_allowable_span_status(0.2, 0.01, 0)["status"] == demo.MAX_SPAN_STATUS_NO_CURRENT
    for gap in (0, float("inf")):
        assert demo.calc_max_allowable_span_status(0.2, 0.01, 0.3, e_over_d=gap)["status"] == "ok"
    assert demo.calc_max_allowable_span_status(0.2, 0.01, 0.3, l_hi=1)["status"] == demo.MAX_SPAN_STATUS_NO_ONSET
    assert demo.calc_max_allowable_span_status(0.2, 0.01, 1e6)["status"] == "cf_onset_below_range"
    with pytest.raises(ValueError, match="od_m"):
        demo.calc_max_allowable_span_status(0, 0.01, 0)


def _below_range_inputs():
    return dict(od_m=0.0213, wt_m=0.0028, coating_thickness_m=0,
                v_current=3.0, e_over_d=1.0)


def test_below_range_numeric_wrapper_and_case_disposition():
    args = _below_range_inputs()
    mass, inertia = _mass_and_inertia(0.0213, 0.0028, 0)
    # Sine mode at L=1 m: f=(pi/2)*sqrt(EI/m)/L^2; V_R=U/(f*D).
    frequency = math.pi / 2 * math.sqrt(207e9 * inertia / mass)
    reduced_velocity = 3 / (frequency * 0.0213)
    assert reduced_velocity == pytest.approx(3.13, abs=0.005)
    assert reduced_velocity > 3
    assert math.sqrt(3 / reduced_velocity) < 1  # Physical onset lies below the search.
    assert demo.calc_natural_frequency(0.0213, 0.0028, 1,
                                      coating_thickness_m=0) == pytest.approx(frequency)
    disposition = demo.calc_max_allowable_span_status(**args)
    assert disposition["status"] == "cf_onset_below_range"
    assert disposition["span_m"] == 0.0
    assert demo.calc_max_allowable_span(**args) == 0.0
    row = _case(span_m=1, **args)
    assert row["max_allowable_span_m"] == 0.0
    assert row["max_allowable_span_status"] == "cf_onset_below_range"
    assert row["v_r"] == round(reduced_velocity, 3)
    zero = _case(span_m=1, **(args | {"v_current": 0}))
    assert zero["max_allowable_span_m"] is None
    assert zero["max_allowable_span_status"] == "no_current"


@pytest.mark.parametrize("row_index", [0, 1], ids=["pipeline", "jumper"])
def test_chart3_marks_below_range_separately_from_no_current(monkeypatch, row_index):
    _, pipes = demo.load_pipe_catalog()
    _, jumper = demo.load_jumper_catalog()
    pipe = demo.get_pipe_by_size(pipes, "8in")
    pipe["od_m"] = jumper["od_m"] = 0.0213
    pipe["wall_thicknesses"] = [{"wt_m": 0.0028}]
    jumper["wt_m"] = 0.0028
    pipe["anti_corrosion_coating"]["thickness_m"] = 0
    jumper["anti_corrosion_coating"]["thickness_m"] = 0
    monkeypatch.setattr(demo, "PIPELINE_SIZES", ["8in"])
    monkeypatch.setattr(demo, "CURRENT_VELOCITIES_MS", [0, 3])
    trace = demo.build_chart_3_max_span_heatmap(pipes, jumper).data[0]
    assert math.isnan(trace.z[row_index][0])
    assert trace.text[row_index][0] == "n/a"
    assert trace.z[row_index][1] == 0.0
    assert trace.text[row_index][1] == "<1 m (CF onset below range)"


def test_lookup_marks_below_range_after_store_round_trip(tmp_path, capsys):
    import results_store as rs
    config = load_sweep_config(Path(demo.__file__).parent / "inputs/demo_01_freespan.yml")
    rows = [_case(span_m=1, **(_below_range_inputs() | {"v_current": current}))
            | {"case_id": f"EDGE-{index}", "schedule": "test"}
            for index, current in enumerate((0, 3))]
    frame = pd.DataFrame(rows)
    frame["content_density_kg_m3"] = 800.0
    frame["wt_selection"] = "thinnest"
    run_dir = rs.write_run("edge", config, frame, demo.build_summary_stats(frame), tmp_path)
    # The numeric marker survives CSV and the existing SQLite schema.
    stored = pd.read_csv(run_dir / "cases.csv")
    assert stored.loc[1, "max_allowable_span_m"] == 0.0
    assert demo.lookup_main(["--base-dir", str(tmp_path), "--run-id", "edge",
                             "--current", "3"]) == 0
    output = capsys.readouterr().out
    assert "EDGE-1" in output
    assert "<1 m (CF onset below range)" in output
    assert demo.lookup_main(["--base-dir", str(tmp_path), "--run-id", "edge",
                             "--current", "0"]) == 0
    assert "CF onset below range" not in capsys.readouterr().out


@pytest.mark.parametrize("argument", ["pipe_type", "nominal_size"])
@pytest.mark.parametrize("value", ["", [], 0, -1, float("nan"), float("inf"), None])
def test_case_rejects_empty_labels(argument, value):
    with pytest.raises(ValueError, match=argument):
        _case(**{argument: value})


@pytest.mark.parametrize("argument", ["v_current", "e_over_d"])
@pytest.mark.parametrize("value", [-1, float("nan"), float("-inf"), "", [], None])
def test_case_rejects_invalid_environment(argument, value):
    with pytest.raises(ValueError, match=argument):
        _case(**{argument: value})


def test_case_rejects_infinite_current():
    with pytest.raises(ValueError, match="v_current"):
        _case(v_current=float("inf"))


def test_case_zero_current_midwater_and_custom_coefficient(tmp_path, monkeypatch):
    row = _case(v_current=0, e_over_d=float("inf"), c_n=1)
    assert row["v_r"] == row["a_over_d"] == 0
    assert row["status"] == "PASS"
    assert row["max_allowable_span_m"] is None
    assert row["boundary_condition"] == "custom" and row["c_n"] == 1
    monkeypatch.setattr(demo, "RESULTS_DIR", tmp_path)
    data = json.loads(demo.save_results_json([row], pd.DataFrame(), 1).read_text())
    assert data["metadata"]["boundary_condition"] == "custom"


def test_export_rejects_empty_mismatched_or_unresolved_cases(tmp_path, monkeypatch):
    monkeypatch.setattr(demo, "RESULTS_DIR", tmp_path)
    with pytest.raises(ValueError, match="results"):
        demo.save_results_json([], pd.DataFrame(), 0)
    row = _case()
    for count in (0, -1, 2, float("nan"), float("inf"), "", [], None):
        with pytest.raises(ValueError, match="total_cases"):
            demo.save_results_json([row], pd.DataFrame(), count)
    for broken in ({}, row | {"boundary_condition": "fixed"}, row | {"c_n": float("nan")}):
        with pytest.raises(ValueError, match="results"):
            demo.save_results_json([broken], pd.DataFrame(), 1)


def test_legacy_and_empty_caches_require_recompute(tmp_path):
    path = tmp_path / "old.json"
    for cases in ([], [{}]):
        path.write_text(json.dumps({"cases": cases}))
        with pytest.raises(ValueError, match="results_path.*recompute"):
            demo.load_cached_results(path)


def test_cache_without_max_span_disposition_requires_recompute(tmp_path):
    # Earlier caches have resolved support but lose the below-range disposition.
    row = _case(**_below_range_inputs())
    row.pop("max_allowable_span_status", None)
    path = tmp_path / "missing_disposition.json"
    path.write_text(json.dumps({"cases": [row]}))
    with pytest.raises(ValueError, match="results_path.*recompute"):
        demo.load_cached_results(path)


@pytest.mark.parametrize("value", [0, -1, float("nan"), float("inf"), "", [], None])
@pytest.mark.parametrize("chart", [demo.build_chart_2_viv_onset_map, demo.build_chart_5_jumper_vs_pipeline])
def test_charts_reject_invalid_catalog(chart, value):
    _, jumper = demo.load_jumper_catalog()
    args = (value,) if chart is demo.build_chart_2_viv_onset_map else (value, jumper)
    with pytest.raises(ValueError, match="pipe_catalog"):
        chart(*args)


@pytest.mark.parametrize("value", [0, -1, float("nan"), float("inf"), "", {}, [], None])
def test_chart5_rejects_invalid_jumper(value):
    _, pipes = demo.load_pipe_catalog()
    with pytest.raises(ValueError, match="jumper_props"):
        demo.build_chart_5_jumper_vs_pipeline(pipes, value)


def test_chart2_and_chart5_use_exposed_diameter():
    _, pipes = demo.load_pipe_catalog()
    _, jumper = demo.load_jumper_catalog()
    chart2 = demo.build_chart_2_viv_onset_map(pipes)
    # An independent reconstruction checks every categorical cell and tooltip V_R.
    for trace, size in zip(chart2.data, demo.PIPELINE_SIZES):
        pipe = next(p for p in pipes if p["nominal_size"] == size)
        od = pipe["od_m"]
        wt = min(p["wt_m"] for p in pipe["wall_thicknesses"])
        coat = pipe["anti_corrosion_coating"]["thickness_m"]
        mass, inertia = _mass_and_inertia(od, wt, coat)
        for j, span in enumerate(trace.x):
            freq = math.pi / 2 * math.sqrt(207e9 * inertia / mass) / span**2
            for i, current in enumerate(trace.y):
                vr = current / (freq * (od + 2 * coat))
                code = 0 if vr < 1 else 1 if vr < 3 else 3 if 4 <= vr <= 8 else 2
                assert trace.z[i][j] == code
                assert f"V_R={vr:.1f}" in trace.text[i][j]
    chart5 = demo.build_chart_5_jumper_vs_pipeline(pipes, jumper)
    pipe = next(p for p in pipes if p["nominal_size"] == "8in")
    bodies = [(pipe["od_m"], min(p["wt_m"] for p in pipe["wall_thicknesses"]),
               pipe["anti_corrosion_coating"]["thickness_m"]),
              (jumper["od_m"], jumper["wt_m"], jumper["anti_corrosion_coating"]["thickness_m"])]
    for trace, (od, wt, coat) in zip(chart5.data, bodies):
        mass, inertia = _mass_and_inertia(od, wt, coat)
        for span, actual in zip(trace.x, trace.y):
            # Solve U=V_R,onset*f*D_exposed; the chart is capped at 3 m/s.
            expected = min(3, 3 * math.pi / 2 * math.sqrt(207e9 * inertia / mass)
                           * (od + 2 * coat) / span**2)
            assert actual == pytest.approx(expected, abs=1e-12)


@pytest.mark.parametrize("argument,value", [("span_m", 1e-300), ("span_m", 1e300), ("c_n", 1e308)])
def test_frequency_rejects_unrepresentable_results(argument, value):
    args = dict(od_m=0.2, wt_m=0.01, span_m=20)
    args[argument] = value
    with pytest.raises(ValueError, match=argument):
        demo.calc_natural_frequency(**args)


@pytest.mark.parametrize("payload", [{}, {"cases": None}, [], {"cases": [{}]}, {"cases": []}])
def test_cache_invalid_payloads_name_results_path(tmp_path, payload):
    path = tmp_path / "bad.json"
    path.write_text(json.dumps(payload))
    with pytest.raises(ValueError, match="results_path.*recompute"):
        demo.load_cached_results(path)


def test_mass_rejects_unrepresentable_geometry():
    with pytest.raises(ValueError, match="od_m"):
        demo.calc_mass_per_meter(1e300, 1e299)


def test_pass_fail_matrix_names_the_support_it_shows():
    """A mixed sweep must not let the last support overwrite the first."""

    def case(support, status):
        return {"pipe_type": "pipeline", "nominal_size": "8in", "e_over_d": 1.0, "span_m": 20,
                "v_current_ms": 0.4, "v_r": 1.0, "boundary_condition": support, "status": status}

    figure = demo.build_chart_4_pass_fail_matrix(
        pd.DataFrame([case("pinned", "INLINE_ONLY"), case("fixed", "PASS")]))
    assert figure.data[0].z[0][0] == demo.STATUS_NUMERIC["INLINE_ONLY"]
    assert "pinned support only" in figure.layout.title.text
    single = demo.build_chart_4_pass_fail_matrix(pd.DataFrame([case("pinned", "PASS")]))
    assert "support only" not in single.layout.title.text
