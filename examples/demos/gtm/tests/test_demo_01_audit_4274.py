"""Closed-form regressions for audit items 15, 16 and 17 in issue 4274."""
import json
import math
from dataclasses import replace
from pathlib import Path

import pandas as pd
import pytest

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
    config = load_sweep_config(Path(demo.__file__).parent / "inputs/demo_01_freespan.yml")
    coefficients = tuple(math.pi**2 if label == "pinned" else demo.C_N_FIXED for label in supports)
    def small(sub):
        return replace(sub, sizes=sub.sizes[:1], span_lengths_m=[10],
                       current_velocities_ms=[0.2], gap_ratios=[1.0],
                       boundary_condition_labels=list(supports), c_n_values=list(coefficients))
    config = replace(config, pipelines=small(config.pipelines), jumpers=small(config.jumpers))
    _, pipes = demo.load_pipe_catalog()
    _, jumper = demo.load_jumper_catalog()
    results, df = demo.run_parametric_sweep(pipes, jumper, config)
    monkeypatch.setattr(demo, "RESULTS_DIR", tmp_path)
    saved = demo.save_results_json(results, demo.build_summary_stats(df), len(results))
    payload = json.loads(saved.read_text())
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


def _write_yaml_supports(tmp_path, pipelines='["fixed"]', jumpers='["fixed"]'):
    """Write a complete, single-geometry Sweep Config without resolved dataclasses."""
    path = tmp_path / "sweep.yml"
    path.write_text(f'''meta:
  demo_id: demo_01
  code_ref: "DNV-RP-F105 (2017)"
catalogs:
  pipelines: data/pipelines.json
  jumpers: data/rigid_jumpers.json
sweeps:
  pipelines:
    sizes: ["8in"]
    span_lengths_m: [10]
    current_velocities_ms: [0.2]
    gap_ratios: [1.0]
    content_density_kg_m3: [800.0]
    boundary_condition: {pipelines}
    wt_selection: ["thinnest"]
  jumpers:
    sizes: ["8in"]
    span_lengths_m: [10]
    current_velocities_ms: [0.2]
    gap_ratios: [1.0]
    content_density_kg_m3: [800.0]
    boundary_condition: {jumpers}
    wt_selection: ["thinnest"]
''', encoding="utf-8")
    return path


def test_yaml_fixed_support_resolution(tmp_path):
    config = load_sweep_config(_write_yaml_supports(tmp_path))
    for sub in (config.pipelines, config.jumpers):
        assert sub.boundary_condition_labels == ["fixed"]
        assert sub.c_n_values == [22.373]


@pytest.mark.parametrize("labels,coefficients", [
    ('["pinned", "fixed"]', [math.pi**2, 22.373]),
    ('["fixed", "pinned"]', [22.373, math.pi**2]),
], ids=["pinned-first", "fixed-first"])
def test_yaml_mixed_support_resolution_preserves_order(tmp_path, labels, coefficients):
    config = load_sweep_config(_write_yaml_supports(tmp_path, labels, labels))
    for sub in (config.pipelines, config.jumpers):
        assert sub.boundary_condition_labels == json.loads(labels)
        assert sub.c_n_values == coefficients


def test_yaml_fixed_coefficient_matches_clamped_beam_root(tmp_path):
    config = load_sweep_config(_write_yaml_supports(tmp_path))
    # f = (beta L)^2 / (2 pi) * sqrt(EI / (m L^4)), clamped-clamped first mode.
    # x = beta L satisfies cos(x)*cosh(x) = 1. On (4, 3*pi/2), cos(x) < 0,
    # so no root exists there; the product increases from 0 to >1 before x=5.
    lo, hi = 4.0, 5.0
    assert math.cos(lo) * math.cosh(lo) - 1 < 0
    assert math.cos(hi) * math.cosh(hi) - 1 > 0
    for _ in range(60):
        mid = (lo + hi) / 2
        if math.cos(mid) * math.cosh(mid) - 1 < 0:
            lo = mid
        else:
            hi = mid
    x = (lo + hi) / 2
    assert x**2 == pytest.approx(22.373, rel=0, abs=5e-4)
    for sub in (config.pipelines, config.jumpers):
        assert sub.c_n_values == [pytest.approx(x**2, rel=0, abs=5e-4)]


def test_yaml_mixed_support_sweep_export_and_cache(tmp_path, monkeypatch):
    config = load_sweep_config(_write_yaml_supports(tmp_path, '["pinned", "fixed"]'))
    _, pipes = demo.load_pipe_catalog()
    _, jumper = demo.load_jumper_catalog()
    rows, frame = demo.run_parametric_sweep(pipes, jumper, config)
    assert len(rows) == len(frame) == 3
    assert [(row["pipe_type"], row["boundary_condition"]) for row in rows] == [
        ("pipeline", "pinned"), ("pipeline", "fixed"), ("jumper", "fixed"),
    ]
    for row in rows:
        assert row["c_n"] == {"pinned": math.pi**2, "fixed": 22.373}[row["boundary_condition"]]
        expected_v_r = row["v_current_ms"] / (row["f_n_hz"] * row["od_exposed_m"])
        # V_R rounds to 3 decimals; exported f_n rounds to 4 decimals.
        # The second term bounds the reciprocal-frequency rounding contribution.
        rounding_bound = 0.0005 + expected_v_r * 0.00005 / (row["f_n_hz"] - 0.00005)
        assert row["v_r"] == pytest.approx(expected_v_r, rel=0, abs=rounding_bound)
    pinned, fixed = rows[:2]
    for key in ("nominal_size", "od_m", "od_exposed_m", "wt_m", "span_m",
                "v_current_ms", "e_over_d", "m_eff_kg_per_m"):
        assert pinned[key] == fixed[key]
    # At this geometry f_pinned > 3.7 Hz and f_fixed > 8.4 Hz. Half a 4th-decimal
    # unit per frequency gives a ratio relative error < 5e-5/3.7 + 5e-5/8.4 < 2e-5.
    assert pinned["f_n_hz"] > 3.7
    assert fixed["f_n_hz"] > 8.4
    assert fixed["f_n_hz"] / pinned["f_n_hz"] == pytest.approx(22.373 / math.pi**2, rel=2e-5)
    monkeypatch.setattr(demo, "RESULTS_DIR", tmp_path)
    saved = demo.save_results_json(rows, demo.build_summary_stats(frame), len(rows))
    payload = json.loads(saved.read_text(encoding="utf-8"))
    assert payload["metadata"]["boundary_condition"] == "mixed"
    assert payload["metadata"]["c_n_values"] == [math.pi**2, 22.373]
    assert payload["cases"] == rows
    cached, _ = demo.load_cached_results(saved)
    assert cached == rows


def test_yaml_fixed_support_export_metadata(tmp_path, monkeypatch):
    config = load_sweep_config(_write_yaml_supports(tmp_path))
    _, pipes = demo.load_pipe_catalog()
    _, jumper = demo.load_jumper_catalog()
    rows, frame = demo.run_parametric_sweep(pipes, jumper, config)
    assert len(rows) == 2
    assert all(row["boundary_condition"] == "fixed" and row["c_n"] == 22.373 for row in rows)
    monkeypatch.setattr(demo, "RESULTS_DIR", tmp_path)
    saved = demo.save_results_json(rows, demo.build_summary_stats(frame), len(rows))
    metadata = json.loads(saved.read_text(encoding="utf-8"))["metadata"]
    assert metadata["boundary_condition"] == "fixed"
    assert metadata["c_n_values"] == [22.373]


@pytest.mark.parametrize("sub_sweep", ["pipelines", "jumpers"])
@pytest.mark.parametrize("invalid", ['["clamped"]', '[]', '[42]'],
                         ids=["unknown-label", "empty-list", "non-string"])
def test_yaml_invalid_support_names_boundary_condition(tmp_path, sub_sweep, invalid):
    import sweep_config

    path = _write_yaml_supports(tmp_path, **{sub_sweep: invalid})
    with pytest.raises(sweep_config.SweepConfigError) as caught:
        load_sweep_config(path)
    # Remove the config path so a directory/file name cannot satisfy the diagnostic.
    diagnostic = str(caught.value).replace(str(path), "<config>")
    assert "boundary_condition" in diagnostic
