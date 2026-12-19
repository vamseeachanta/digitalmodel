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


def test_item16_exposed_diameter_in_case():
    mass, inertia = _mass_and_inertia()
    frequency = math.pi / 2 * math.sqrt(207e9 * inertia / mass) / 20**2
    case = _case()
    assert case["od_m"] == 0.2
    assert case["od_exposed_m"] == pytest.approx(0.22)
    assert case["f_n_hz"] == round(frequency, 4)
    assert case["v_r"] == round(0.3 / (frequency * 0.22), 3)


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
    (argument, value) for argument in ("v_current", "e_over_d") for value in BAD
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
    with pytest.raises(ValueError, match="no allowable span"):
        demo.calc_max_allowable_span_status(0.2, 0.01, 1e6)
    with pytest.raises(ValueError, match="od_m"):
        demo.calc_max_allowable_span_status(0, 0.01, 0)


@pytest.mark.parametrize("row_index", [0, 1], ids=["pipeline", "jumper"])
def test_chart3_marks_no_current_apart_from_a_limit(monkeypatch, row_index):
    _, pipes = demo.load_pipe_catalog()
    _, jumper = demo.load_jumper_catalog()
    monkeypatch.setattr(demo, "PIPELINE_SIZES", ["8in"])
    monkeypatch.setattr(demo, "CURRENT_VELOCITIES_MS", [0, 1])
    trace = demo.build_chart_3_max_span_heatmap(pipes, jumper).data[0]
    assert math.isnan(trace.z[row_index][0])
    assert trace.text[row_index][0] == "n/a"
    assert trace.text[row_index][1] == ["7.96 m", "8.73 m"][row_index]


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
    assert row["v_r"] == 0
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


@pytest.mark.parametrize("change", [{"max_allowable_span_criterion": None}, {"status": "INLINE_ONLY"}])
def test_cache_from_before_the_f105_screens_requires_recompute(tmp_path, change):
    row = _case()
    for key, value in change.items():
        if value is None:
            row.pop(key)
        else:
            row[key] = value
    path = tmp_path / "before.json"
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


def test_chart2_and_chart5_show_the_screens():
    _, pipes = demo.load_pipe_catalog()
    _, jumper = demo.load_jumper_catalog()
    chart2 = demo.build_chart_2_viv_onset_map(pipes)

    def margins(od, wt, coat, span, current):
        """Sec. 2.3.3 and 2.3.4 margins; positive fulfils the screen (e/D = 1)."""
        mass, inertia = _mass_and_inertia(od, wt, coat)
        diameter = od + 2 * coat
        freq = math.pi / 2 * math.sqrt(207e9 * inertia / mass) / span**2
        in_line = freq / 1.4 - current * 1.1 / diameter * (1 - span / diameter / 250)
        return freq, in_line, freq / 1.4 - current * 1.2 / (3 * diameter)

    for trace, size in zip(chart2.data, demo.PIPELINE_SIZES):
        pipe = next(p for p in pipes if p["nominal_size"] == size)
        wt = min(p["wt_m"] for p in pipe["wall_thicknesses"])
        coat = pipe["anti_corrosion_coating"]["thickness_m"]
        for j, span in enumerate(trace.x):
            for i, current in enumerate(trace.y):
                freq, in_line, cross_flow = margins(pipe["od_m"], wt, coat, span, current)
                status = "FAIL_CF" if cross_flow < 0 else "FAIL_IL" if in_line < 0 else "PASS"
                assert trace.z[i][j] == demo.STATUS_NUMERIC[status]
                assert f"V_R={current / (freq * (pipe['od_m'] + 2 * coat)):.1f}" in trace.text[i][j]
    chart5 = demo.build_chart_5_jumper_vs_pipeline(pipes, jumper)
    pipe = next(p for p in pipes if p["nominal_size"] == "8in")
    bodies = [(pipe["od_m"], min(p["wt_m"] for p in pipe["wall_thicknesses"]),
               pipe["anti_corrosion_coating"]["thickness_m"]),
              (jumper["od_m"], jumper["wt_m"], jumper["anti_corrosion_coating"]["thickness_m"])]
    for trace, body in zip(chart5.data, bodies):
        for span, current in zip(trace.x, trace.y):
            _, in_line, cross_flow = margins(*body, span, current)
            assert min(in_line, cross_flow) == pytest.approx(0, abs=1e-9)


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
        pd.DataFrame([case("pinned", "FAIL_IL"), case("fixed", "PASS")]))
    assert figure.data[0].z[0][0] == demo.STATUS_NUMERIC["FAIL_IL"]
    assert "pinned support only" in figure.layout.title.text
    single = demo.build_chart_4_pass_fail_matrix(pd.DataFrame([case("pinned", "PASS")]))
    assert "support only" not in single.layout.title.text
