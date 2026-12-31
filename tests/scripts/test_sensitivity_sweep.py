"""Hand checks for the sweep adapters and the public data files."""

import csv
import math
from collections import defaultdict
from copy import deepcopy

import pytest

from scripts.sensitivity import sweep as study


@pytest.fixture(scope="module")
def inputs():
    return study.load_cases()


def test_selection_and_published_grid(inputs):
    steps = [-10, -4, -3, -2, -1, 1, 2, 3, 4, 10]
    assert len(inputs) == 12
    for name, cases in inputs.items():
        expected = {}
        for case, p in cases.items():
            for path, value in study.drivers(p):
                key = "".join(f"[{k}]" if isinstance(k, int) else f".{k}" for k in path).lstrip(".")
                expected[case, key] = value

        seen = defaultdict(list)
        with (study.OUT / f"{name}.csv").open() as file:
            for row in csv.DictReader(file):
                key = row["case"], row["input"]
                step = int(row["input_change_pct"])
                seen[key].append(step)
                assert float(row["input_base"]) == expected[key]
                assert float(row["input_value"]) == pytest.approx(expected[key] * (1 + step / 100))
                for base, result, delta in [
                    ("baseline", "result", "result_change_pct"),
                    ("secondary_base", "secondary_result", "secondary_change_pct"),
                ]:
                    if base in row:
                        ratio = float(row[result]) / float(row[base])
                        assert float(row[delta]) == pytest.approx(100 * (ratio - 1), abs=2e-8)
        assert seen == {key: steps for key in expected}
        assert (study.OUT / f"{name}.png").read_bytes().startswith(b"\x89PNG\r\n\x1a\n")


def test_classification_and_independent_perturbations():
    x = study.STEPS
    assert study.classify([0] * len(x)) == "linear"
    assert study.classify([-2 * z for z in x]) == "linear"
    assert study.classify([100 / (1 + z / 100) - 100 for z in x]) == "hyperbolic"
    assert study.classify([2 * z + z**2 / 100 for z in x]) == "nonlinear"
    assert study.classify([0 if z < 0 else 10 for z in x]) == "nonlinear"
    with pytest.raises(ValueError):
        study.change(0, 1)
    flows = {"cash_flows": [-100, 110]}
    cases = list(study.perturbations(flows, ("cash_flows", 0), -100))
    assert cases[0]["cash_flows"] == [-90, 110]
    assert cases[-1]["cash_flows"] == [-110, 110]
    assert flows["cash_flows"] == [-100, 110]


def test_pipeline_and_anodes(inputs):
    # Lateral demand = 1.2(500 + 0.5 x 300) - 80 = 700 N/m before dividing by friction.
    p = inputs["stability_weight"]["lateral"]
    assert study.stability_weight(p).value == pytest.approx(1600 / 1400)
    # Long duty makes mass govern. 12000 m² x 90 mA/m² x 0.12 = 129.6 A.
    p = dict(inputs["cathodic_protection_anode_design"]["stand-off"], design_life_years=50)
    count = math.ceil(129.6 * 50 * 8760 / (0.82 * 1900 * 160))
    assert study.cathodic_protection_anode_design(p).value == count


def test_fatigue_knee(inputs):
    # At the synthetic knee both branches allow 1e6 cycles. One block uses 1/4.
    p = dict(
        inputs["sn_fatigue_life"]["synthetic curve"],
        thickness_mm=25.000,
        stress_histogram=[{"stress_range_mpa": 100, "cycles": 250000}],
    )
    assert study.sn_fatigue_life(p).value == pytest.approx(0.8 / (20 * 0.25))


def test_rectangular_heave_at_resonance():
    # Single 10 m square in deep water, head seas. Choose mass for Tn = 10 s.
    # The spring and inertia cancel. Only damping resists the averaged pressure.
    omega = 2 * math.pi / 10
    k = omega**2 / 9.80665
    stiffness = 1.025 * 9.80665 * 100
    p = dict(
        mass_t=stiffness / omega**2,
        added_mass_t=0,
        damping_kn_s_m=10,
        members=[dict(name="box", x_m=0, y_m=0, z_bottom_m=-10, z_top_m=5, length_m=10, width_m=10)],
    )
    pressure = math.exp(-10 * k) * math.sin(5 * k) / (5 * k)
    assert study.semisub_heave(p).value == pytest.approx(stiffness * pressure / (10 * omega))


def test_upright_stability(inputs):
    # Centre G, no tanks. Evaluate intact KB + I/V - KG by summing boxes.
    pontoons = 2 * 46 * 13 * 7
    columns = 4 * 10 * 8 * 7
    volume = pontoons + columns
    kb = (3.5 * pontoons + 10.5 * columns) / volume
    inertia = 4 * (10 * 8**3 / 12 + 80 * 15**2)
    p = dict(inputs["semisub_stability"]["flooded"], lcg_m=0, weight_t=volume * 1.025, tanks=[])
    assert study.semisub_stability(p).secondary == pytest.approx(kb + inertia / volume - 9)


def test_mudmat_and_pull(inputs):
    # Eccentricity = 1000/2500 = 0.4 m. Sliding resistance = strength x effective area.
    p = inputs["mudmat_bearing_capacity"]["undrained"]
    assert study.mudmat_bearing_capacity(p).secondary == pytest.approx(35 * (5 - 0.8) * 8)
    # A weightless line has only capstan amplification over the 73 degree bend.
    p = deepcopy(inputs["jtube_pull_in"]["installation"])
    for section in p["line"]:
        section["submerged_weight_kn_m"] = 0
    assert study.jtube_pull_in(p).value == pytest.approx(40 * math.exp(0.22 * math.radians(73)))


def test_workability_and_well(inputs):
    # Interpolated height limits of 1.78 and 2.32 m include three occupied cells.
    p = inputs["scatter_workability"]["interpolated"]
    assert study.scatter_workability(p).value == pytest.approx(100 * (400 + 200 + 500) / 1700)
    # Two 3-sample runs meet 9 h. Neither meets 9.09 h.
    p = inputs["weather_window"]["persistence"]
    assert study.weather_window(p).value == 60
    assert study.weather_window(dict(p, required_duration_hours=9.09)).value == 0
    # Available height = (5000 x 2.5 - 10000 x 0.6) / (12.5 - 2.5) = 650 ft.
    p = inputs["casing_kick_tolerance"]["vertical"]
    assert study.casing_kick_tolerance(p).value == pytest.approx(650 * (12**2 - 5**2) / 1029.4)


def test_vertical_kick_sweep_reports_unmet_shoe_margin(inputs):
    # casing_kick_tolerance.csv, -10% fracture EMW. 13.5 < 13.6 ppg required.
    # KI_0 = 5000 × (13.5 - 12.5) / 10000 = 0.5 ppg, below the 0.6 ppg kick.
    curves = study.sweep(study.casing_kick_tolerance, inputs["casing_kick_tolerance"])
    fracture = next(
        c for c in curves if c.case == "vertical" and c.driver == "fracture_emw_at_shoe_ppg"
    )
    result = fracture.results[study.STEPS.index(-10)]
    assert result.value == 0
    assert result.state == "no tolerance, shoe margin met=False"


def test_production_and_signed_cash(inputs):
    # July and August each span 31 days, the half-life of these rates.
    p = dict(
        inputs["decline_and_eur"]["exponential"],
        first_month="2023-07",
        monthly_oil_rate_bopd=[400, 200, 100],
        max_forecast_months=1,
    )
    history = 400 * 31 + 200 * 31 + 100 * 30
    month = 365.25 / 12
    assert study.decline_and_eur(p).value == pytest.approx(
        history + 400 * 0.5 ** (3 * month / 31) * month
    )
    # Each of the three inflows discounts to 40 index units. Outflow at t=0 is 100.
    p = inputs["cash_flow_value"]["annual"]
    assert study.cash_flow_value(p).value == pytest.approx(3 * 40 - 100)


def test_dominance_keeps_ties_and_negative_responses(inputs):
    # Both three-sample runs disappear if the interval shortens or the duration
    # increases. At a 10% lower limit, neither contains three qualifying heights.
    curves = study.sweep(study.weather_window, inputs["weather_window"])
    winners = study.leaders(curves)
    assert {c.driver for c in winners} == {"time_step_hours", "required_duration_hours", "hs_limit_m"}
    assert all(c.peak == 100 and c.shape == "nonlinear" for c in winners)
    # At t=0 the signed outflow moves by 10 units either way, half the base NPV.
    cash = study.sweep(study.cash_flow_value, inputs["cash_flow_value"])
    (winner,) = study.leaders(cash)
    assert winner.driver == "cash_flows[0]"
    assert winner.shape == "linear"
    assert winner.changes == pytest.approx([-5 * step for step in study.STEPS])
