"""Follow-up to #7401: clause cite and empty-pipe content density (after-merge read)."""
import datetime
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.free_span.span_cases import evaluate_case, expand_cases

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "data/free_span"
P1 = {"name": "p1", "od_m": 0.3239, "wt_m": 0.0159}


def _cases(**overrides):
    kwargs = dict(pipes=[P1], span_lengths_m=[20.0], gaps_m=[0.5],
                  current_velocities_ms=[0.3], catalogue=DIRECTORY)
    kwargs.update(overrides)
    return expand_cases(**kwargs)


def test_method_cites_sec_6_7_2_for_the_fundamental_frequency():
    # The assignments of 6.7.2 and 6.8 are assumed pending edition verification.
    method = _cases()[0]["method"]
    assert method == ("DNV-RP-F105 (2006) Sec. 2.3 screening, "
                      "Sec. 6.7.2 natural frequency (fundamental mode, clause assumed)")
    assert "6.8" not in method


def test_empty_pipe_is_a_valid_case_and_evaluates():
    # By hand, p1, L 20 m, e 0.5 m (Ca 1), content 0:
    # me = 7850*0.0153850 + 1025*0.0823968 = 120.772 + 84.457 = 205.229 kg/m
    # fn = 9.87/(2 pi) * sqrt(EI/(me L^4)), EI 3.78647e7 N m2 -> 1.68685 Hz
    # in-line screen fn/1.4 = U*1.1/D*(1 - L/(250 D)) at U 0.3 m/s -> L 26.5228 m
    # cross-flow (V_R onset 2.5) -> 36.068 m, so in-line governs
    # Ws = 9.80665*(120.772 - 84.457) = 356.132 N/m
    case = _cases(content_density_kgm3=0.0)[0]
    assert case["load_case"]["content_density_kgm3"] == 0.0
    result = evaluate_case(case)
    assert result["fn_IL_hz"] == pytest.approx(1.68685, abs=1e-5)
    assert result["allowable_span_m"] == pytest.approx(26.5228, abs=1e-3)
    assert result["submerged_weight_n_per_m"] == pytest.approx(356.132, abs=1e-3)
    assert result["span_within_screen"] is True


def test_full_pipe_numbers_are_unchanged():
    result = evaluate_case(_cases()[0])
    assert result["fn_IL_hz"] == pytest.approx(1.48296, abs=1e-5)
    assert result["allowable_span_m"] == pytest.approx(24.3966, abs=1e-3)


BAD_SCALARS = [
    float("nan"), float("inf"), None, True, np.bool_(True), np.timedelta64(1, "s"),
    datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1), 1 + 0j,
    np.ma.masked, "900", "abc",
]


@pytest.mark.parametrize("field", ["steel_density_kgm3", "content_density_kgm3",
                                   "water_density_kgm3", "water_depth_m",
                                   "effective_axial_force_n"])
@pytest.mark.parametrize("value", BAD_SCALARS, ids=repr)
def test_scalar_inputs_refuse_non_real_values(field, value):
    if field == "water_depth_m" and value is None:
        # None is the documented "not given" value of the optional water depth.
        assert _cases(water_depth_m=None)[0]["environment"]["water_depth_m"] is None
        return
    with pytest.raises((TypeError, ValueError)):
        _cases(**{field: value})


@pytest.mark.parametrize("field,value", [
    ("steel_density_kgm3", 0.0), ("water_density_kgm3", 0.0), ("content_density_kgm3", -1.0),
    ("water_depth_m", 0.0),
])
def test_densities_outside_their_domain_are_refused(field, value):
    with pytest.raises(ValueError):
        _cases(**{field: value})


@pytest.mark.parametrize("field", ["span_lengths_m", "gaps_m", "current_velocities_ms"])
@pytest.mark.parametrize("value", [
    [float("nan")], [None], [None, None], np.full(3, np.nan), [True], [np.bool_(False)],
    [np.timedelta64(1, "s")], np.array([1, 2], dtype="m8[s]"), [1 + 0j],
    np.ma.array([1.0, 2.0], mask=[False, True]), ["20"], "20", None, 20.0, [[1.0]], [],
], ids=repr)
def test_ranges_refuse_non_real_and_missing_values(field, value):
    with pytest.raises(ValueError):
        _cases(**{field: value})


def test_numpy_integer_and_float32_inputs_are_accepted():
    cases = _cases(span_lengths_m=np.arange(10, 50, 10), gaps_m=np.array([0], dtype=np.int64),
                   current_velocities_ms=np.array([0.3], dtype=np.float32),
                   content_density_kgm3=np.int64(0), water_depth_m=np.int64(100),
                   effective_axial_force_n=np.int64(0))
    assert [c["geometry"]["span_length_m"] for c in cases] == [10.0, 20.0, 30.0, 40.0]
    assert all(type(c["geometry"]["span_length_m"]) is float for c in cases)
    assert cases[0]["load_case"]["content_density_kgm3"] == 0.0


@pytest.mark.parametrize("pipe", [
    {"name": "x", "od_m": float("nan"), "wt_m": 0.01},
    {"name": "x", "od_m": 0.3, "wt_m": None},
    {"name": "x", "od_m": True, "wt_m": 0.01},
    {"name": "x", "od_m": np.timedelta64(1), "wt_m": 0.01},
    {"name": "x", "od_m": 0.3, "wt_m": 0.01,
     "coatings": [{"name": "c", "thickness_m": 0.05, "density_kgm3": 1 + 0j}]},
], ids=repr)
def test_pipe_inputs_refuse_non_real_values(pipe):
    with pytest.raises(ValueError):
        _cases(pipes=[pipe])


@pytest.mark.parametrize("probability", [float("nan"), True, np.bool_(True), None, "0.5",
                                         np.timedelta64(1), 1.5], ids=repr)
def test_sea_state_probability_refuses_non_real_values(probability):
    with pytest.raises(ValueError, match="probability"):
        _cases(water_depth_m=100.0,
               sea_states=[{"hs_m": 2.0, "tp_s": 8.0, "probability": probability}])
