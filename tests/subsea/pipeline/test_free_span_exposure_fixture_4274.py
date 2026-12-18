"""Issue 4274 wave routing, annual exposure, and fixture equation consistency."""
from copy import deepcopy
from dataclasses import asdict, replace
import math
from pathlib import Path
from types import SimpleNamespace

import pytest
import yaml

import digitalmodel.subsea.pipeline.free_span as free_span
from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue, PipeSpanInput
from digitalmodel.subsea.pipeline.integrity_workflows import run_free_span


def pipe(**kwargs):
    return replace(PipeSpanInput(0.2731, 0.0127, 34.0), **kwargs)


def workflow(inp, **overrides):
    fields = asdict(inp)
    fields.update(bc=inp.bc.value, environment=inp.environment.value)
    return {"free_span": {"pipe_span": fields, **overrides}}


@pytest.mark.parametrize("overrides", [{}, {"alpha": None, "KC": None}, {"alpha": 0.0},
                                      {"KC": 0.0}, {"alpha": 1.0, "KC": 30.0}])
def test_item6_workflow_wave_ratios(overrides, monkeypatch):
    inp = pipe(od_m=0.5, wt_m=0.02, span_length_m=45, current_velocity_ms=0.1,
               Hs_m=2, Tp_s=8, water_depth_m=12)
    monkeypatch.setattr(free_span, "compute_wave_velocity",
                        lambda **kwargs: SimpleNamespace(Uw_ms=0.6, Tu_s=5))
    seen = []
    original = free_span.SpanVIVAmplitude.cf_amplitude_over_D

    def capture(self, alpha, KC):
        seen.append((alpha, KC))
        return original(self, alpha=alpha, KC=KC)

    monkeypatch.setattr(free_span.SpanVIVAmplitude, "cf_amplitude_over_D", capture)
    cfg = workflow(inp, **overrides)
    before = deepcopy(cfg)
    result = run_free_span(cfg)["free_span"]["result"]
    # Independent dimensional definitions, using declared synthetic wave data.
    alpha = 0.1 / (0.1 + 0.6) if overrides.get("alpha") is None else overrides["alpha"]
    kc = 0.6 * 5 / 0.5 if overrides.get("KC") is None else overrides["KC"]
    assert seen == [pytest.approx((alpha, kc))]
    assert result["Ur_CF"] * result["fn_CF_hz"] * 0.5 == pytest.approx(0.7)
    assert cfg["free_span"]["pipe_span"] == before["free_span"]["pipe_span"]


def test_item6_real_sea_state_workflow_matches_manual_definitions():
    from digitalmodel.subsea.pipeline.free_span.wave_velocity import compute_wave_velocity

    inp = pipe(od_m=0.5, wt_m=0.02, span_length_m=45, current_velocity_ms=0.1,
               Hs_m=2, Tp_s=8, water_depth_m=12)
    wave = compute_wave_velocity(Hs=2, Tp=8, water_depth_m=12,
                                 pipe_elevation_m=inp.seabed_gap_m, pipe_od_m=0.5)
    expected = FreespanVIVFatigue(replace(inp, wave_velocity_ms=wave.Uw_ms),
                                alpha=0.1 / (0.1 + wave.Uw_ms),
                                KC=wave.Uw_ms * wave.Tu_s / 0.5).assess()
    actual = run_free_span(workflow(inp))["free_span"]["result"]
    assert actual == asdict(expected)


@pytest.mark.parametrize("name, values", [("alpha", [-0.1, 1.1, math.nan, math.inf, ""]),
                                         ("KC", [-1, math.nan, math.inf, ""])])
def test_item6_invalid_overrides_rejected(name, values):
    for value in values:
        with pytest.raises(ValueError, match=name):
            run_free_span(workflow(pipe(), **{name: value}))


@pytest.mark.parametrize("overrides", [{}, {"alpha": 0.0, "KC": 0.0}, {"alpha": 1.0}])
def test_item6_zero_flow_and_legacy_defaults(overrides):
    inp = pipe(current_velocity_ms=0)
    actual = run_free_span(workflow(inp, **overrides))["free_span"]["result"]
    assert actual == asdict(FreespanVIVFatigue(inp, **overrides).assess())
    assert actual["damage_per_year"] == actual["Ur_IL"] == actual["Ur_CF"] == 0


@pytest.mark.parametrize("bins", [[], [(0.8, -1)], [(0.8, math.nan)], [(0.8, math.inf)],
                                  [(0.8, 0)], [(0.8, 0.5)], [(0.8, 1.1)],
                                  [(0.8, 0.8), (1.0, 0.8)], [(0.8, "")],
                                  [(0.8, None)], [(0.8, 1), (0.9, -0.1)],
                                  [(0.8, 1), (0.9,)], [None]])
def test_item32_invalid_exposure_rejected_before_evaluation(bins, monkeypatch):
    calls = []
    monkeypatch.setattr(FreespanVIVFatigue, "assess", lambda self: calls.append(self))
    with pytest.raises(ValueError, match="current_bins"):
        FreespanVIVFatigue(pipe()).assess_multi_current(bins)
    assert calls == []


@pytest.mark.parametrize("speed", [-1, math.nan, math.inf, -math.inf, "", None])
def test_item32_invalid_speeds_rejected_before_evaluation(speed, monkeypatch):
    calls = []
    monkeypatch.setattr(FreespanVIVFatigue, "assess", lambda self: calls.append(self))
    with pytest.raises(ValueError, match="current_bins.*speed"):
        FreespanVIVFatigue(pipe()).assess_multi_current([(speed, 0), (0.8, 1)])
    assert calls == []


def test_item32_full_year_miner_conservation():
    inp = pipe()
    bins = [(0.0, 0.25), (0.8, 0.75)]
    stationary = FreespanVIVFatigue(replace(inp, current_velocity_ms=0)).assess()
    flowing = FreespanVIVFatigue(inp).assess()
    actual = FreespanVIVFatigue(inp).assess_multi_current(bins)
    # Linear exposure conservation with independently evaluated annual cases.
    assert stationary.damage_per_year == 0
    assert actual.damage_per_year == pytest.approx(3 / 4 * flowing.damage_per_year)
    assert actual.fatigue_life_years == pytest.approx(4 / 3 * flowing.fatigue_life_years)
    assert FreespanVIVFatigue(inp).assess_multi_current([(0.8, 1)]) == flowing
    assert actual.fn_CF_hz == flowing.fn_CF_hz


def test_item32_zero_exposure_not_selected_as_worst_case():
    inp = pipe()
    # An excluded high-current bin must not become the reported governing case.
    expected = FreespanVIVFatigue(replace(inp, current_velocity_ms=0)).assess()
    result = FreespanVIVFatigue(inp).assess_multi_current([(0, 1), (0.8, 0)])
    assert result == expected
    assert result.damage_per_year == 0 and math.isinf(result.fatigue_life_years)


def test_item32_decimal_probabilities_within_roundoff():
    inp = pipe()
    result = FreespanVIVFatigue(inp).assess_multi_current([(0.8, 0.1)] * 10)
    assert result.damage_per_year == pytest.approx(FreespanVIVFatigue(inp).assess().damage_per_year)


@pytest.fixture
def vector():
    path = Path(__file__).resolve().parents[2] / "fixtures/test_vectors/viv_pipeline_subsea/free_span_f105.yaml"
    return yaml.safe_load(path.read_text())


def test_item53_fixture_f_class_equation_matches_table_and_worked_example(vector):
    from digitalmodel.fatigue.c203_sn_tables import BILINEAR

    equation = vector["equations"][1]
    # Pin the human-readable equation to the table's first branch, not a
    # duplicate production curve calculator. Stress is a range in MPa.
    assert equation["latex"] == r"N = 10^{11.855} \cdot S^{-3}"
    table = BILINEAR["F"]
    assert table.log_a1_air == 11.855 and table.m1 == 3
    example = next(x for x in vector["worked_examples"] if "N_allowable" in x["outputs"])
    expected = 10 ** table.log_a1_air / example["inputs"]["stress_range_MPa"] ** table.m1
    assert float(example["inputs"]["A"]) == pytest.approx(10 ** table.log_a1_air)
    assert example["outputs"]["N_allowable"] == pytest.approx(expected)
    assert expected == pytest.approx(716143.410, abs=0.001)
    assert "first" in equation["description"] and "MPa" in equation["description"]


@pytest.mark.parametrize("gap", [0, 0.4, 0.8, 1.0])
def test_item54_fixture_gap_interpolation_endpoints_and_examples(vector, gap):
    from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import _added_mass_coefficient

    equation = vector["equations"][0]
    assert equation["latex"] == r"C_a(e/D) = 1.5 - 0.5 \cdot \min((e/D)/0.8, 1.0) \quad \text{for } e/D \geq 0"
    assert "approximation" in equation["description"]
    assert "1.5" in equation["description"] and "0.8" in equation["description"]
    expected = 1.5 + (1 - 1.5) * min(gap / 0.8, 1)
    assert _added_mass_coefficient(gap) == pytest.approx(expected)
    for example in vector["worked_examples"]:
        if example["inputs"].get("e_over_D") == gap:
            assert example["outputs"]["Ca"] == pytest.approx(expected)


@pytest.mark.parametrize("bins", [None, "", 0, -1, math.nan, math.inf])
def test_item32_invalid_bin_container_rejected(bins):
    with pytest.raises(ValueError, match="current_bins"):
        FreespanVIVFatigue(pipe()).assess_multi_current(bins)


@pytest.mark.parametrize("name", ["Hs_m", "Tp_s", "water_depth_m"])
def test_item6_empty_sea_state_scalar_rejected(name):
    inp = pipe(Hs_m=2, Tp_s=8, water_depth_m=12)
    inp = replace(inp, **{name: ""})
    with pytest.raises(ValueError, match=name):
        run_free_span(workflow(inp))
