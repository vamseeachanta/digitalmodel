"""Tests for the shared wind energy physics layers (digitalmodel.wind_energy)."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.wind_energy import atmosphere, resource, waves
from digitalmodel.wind_energy.costing import (
    capital_cost,
    lcoe_discounted,
    lcoe_fcr,
    string_cable_length_km,
)
from digitalmodel.wind_energy.installation import Operation, fill_short_gaps, simulate_operation
from digitalmodel.wind_energy.monopile import (
    STEEL_RHO,
    SupportInputs,
    WindLoadInputs,
    arany_wind_cases,
    api_min_wall_mm,
    first_frequency_hz,
    size_monopile,
)
from digitalmodel.wind_energy.power_curve import PowerCurve
from digitalmodel.wind_energy.wake import (
    Layout,
    circle_overlap_fraction,
    direction_averaged_speeds,
    farm_table,
    gaussian_deficit,
    grid_layout,
    jensen_deficit,
    turbine_speeds,
)

# --- atmosphere -------------------------------------------------------------


def test_standard_density():
    assert atmosphere.air_density(15.0, 1013.25) == pytest.approx(1.225, abs=1e-3)


def test_profiles_identity_and_growth():
    assert atmosphere.power_law(8.0, 10.0, 10.0, 0.1) == pytest.approx(8.0)
    assert atmosphere.power_law(8.0, 10.0, 100.0, 0.1) == pytest.approx(8.0 * 10**0.1)
    assert atmosphere.log_law(8.0, 10.0, 10.0, 0.0002) == pytest.approx(8.0)
    assert atmosphere.log_law(8.0, 10.0, 100.0, 0.0002) > 8.0
    with pytest.raises(ValueError):
        atmosphere.extrapolate(8.0, 10.0, 100.0, method="cubic")


# --- resource ---------------------------------------------------------------


@pytest.mark.parametrize("count", [8, 10])
def test_constant_speeds_have_no_finite_moments_shape(count):
    # A finite Weibull with positive scale has strictly positive variance.
    with pytest.raises(ValueError, match="identical"):
        resource.fit_weibull_moments([10.1] * count)


def test_concentrated_wind_distribution_at_cut_out():
    speeds = [15.0] * 59 + [14.9]
    # Include the independent moments solution for this record and the live MLE.
    for fit in (resource.Weibull(1501.866661, 15.004093313891476),
                resource.fit_weibull_mle(speeds)):
        with np.errstate(over="raise", invalid="raise"):
            # At scale A the Weibull power is one, at 25 m/s it exceeds exp(760).
            assert fit.pdf([0, fit.A, 25]) == pytest.approx([0, fit.k / (fit.A * math.e), 0])
            assert fit.cdf([0, fit.A, 25]) == pytest.approx([0, 1 - 1 / math.e, 1])
            assert fit.cdf(25.0) == 1.0


def test_weibull_fits_recover_parameters():
    rng = np.random.default_rng(7)
    u = 9.0 * rng.weibull(2.1, 50_000)
    for fit in (resource.fit_weibull_mle(u), resource.fit_weibull_moments(u)):
        assert fit.k == pytest.approx(2.1, rel=0.03)
        assert fit.A == pytest.approx(9.0, rel=0.02)
    assert resource.fit_weibull_moments(u).mean == pytest.approx(u.mean(), rel=1e-6)


def test_sectors_and_joint_table():
    d = np.array([0.0, 14.9, 15.1, 359.0, 180.0])
    assert list(resource.sector_index(d, 12)) == [0, 0, 1, 0, 6]
    assert resource.sector_frequencies(d, 12).sum() == pytest.approx(1.0)
    t = resource.joint_frequency([5, 6, 7, 30], [0, 90, 180, 270], np.arange(0, 31, 1.0), 12)
    assert t.sum() == pytest.approx(1.0) and t.shape == (12, 30)


# --- power curve ------------------------------------------------------------


@pytest.fixture(scope="module")
def iea():
    return PowerCurve.iea_15mw()


def test_iea15_table(iea):
    assert iea.rated_kw == 15000.0
    assert iea.cut_in == pytest.approx(3.0) and iea.cut_out == pytest.approx(25.0)
    assert iea.power(26.0) == 0.0 and iea.power(2.0) == 0.0
    u = np.linspace(3, 25, 2000)
    # peak steady thrust: 2.457 MN in the repository table (Ct 0.772 at 10.659 m/s)
    assert iea.thrust_kn(u).max() == pytest.approx(2450.0, rel=0.03)
    assert np.all(np.diff(iea.power(np.linspace(3, 10, 50))) >= 0)


def test_density_correction_lowers_power_below_rated(iea):
    low = iea.at_density(1.15)
    assert low.power(8.0) < iea.power(8.0)
    assert low.power(8.0) / iea.power(8.0) == pytest.approx(1.15 / 1.225, rel=0.05)
    assert low.power(20.0) == pytest.approx(15000.0)


def test_energy_series_matches_weibull(iea):
    wb = resource.Weibull(k=2.1, A=10.0)
    rng = np.random.default_rng(3)
    series = wb.A * rng.weibull(wb.k, 400_000)
    assert iea.aep_mwh_from_series(series) == pytest.approx(iea.aep_mwh_from_weibull(wb), rel=0.01)


def test_generic_curve():
    c = PowerCurve.generic(15000, 240, 150)
    assert c.power(25.0) == pytest.approx(15000.0)
    assert c.thrust_coefficient(6.0) == pytest.approx(0.8)
    assert c.thrust_coefficient(20.0) < 0.3


# --- wake -------------------------------------------------------------------


def test_circle_overlap():
    assert circle_overlap_fraction(100.0, 50.0, 0.0) == 1.0
    assert circle_overlap_fraction(100.0, 50.0, 151.0) == 0.0
    # equal circles touching at half distance: lens area formula
    r = 1.0
    lens = 2 * r**2 * math.acos(0.5) - 0.5 * math.sqrt(4 * r**2 - 1.0)
    assert circle_overlap_fraction(r, r, 1.0) == pytest.approx(lens / math.pi, rel=1e-6)


def test_jensen_closed_form_and_upstream_zero():
    D, k, ct, x = 240.0, 0.04, 0.8, 7 * 240.0
    expect = (1 - math.sqrt(1 - ct)) / (1 + 2 * k * x / D) ** 2
    assert jensen_deficit(ct, x, 0.0, D, k) == pytest.approx(expect)
    assert jensen_deficit(ct, -x, 0.0, D, k) == 0.0
    assert gaussian_deficit(0.0, x, 0.0, D, 0.03) == pytest.approx(0.0)
    assert gaussian_deficit(0.8, x, 0.0, D, 0.03) > gaussian_deficit(0.8, x, 2 * D, D, 0.03)


def test_front_turbine_sees_free_stream(iea):
    lay = grid_layout(1, 3, 7 * 240, 7 * 240)
    u = turbine_speeds(lay, iea, 270.0, [9.0], "jensen")[0]
    assert u[0] == pytest.approx(9.0)  # west end, wind from the west
    assert u[1] < 9.0 and u[2] <= u[1] + 1e-9
    u_n = turbine_speeds(lay, iea, 0.0, [9.0], "jensen")[0]  # across the row
    assert np.allclose(u_n, 9.0)


# Horns Rev 1: UpWind WP8 final report, Riso-R-1765 (2011), Table 11. 270 deg
# +/- 2.5 deg, 8 m/s, mean of rows 2 to 7. V80 Ct 0.806 at 8 m/s (PyWake
# example data, MIT licence). 10 turbines per row at 7 D (560 m).
HORNS_REV_ROW = np.array([1.008, 0.673, 0.667, 0.630, 0.615, 0.602, 0.590, 0.575, 0.563, 0.550])


def _v80_like():
    return PowerCurve(np.array([3.0, 4.0, 15.0, 25.0]), np.array([0.0, 1.0, 2000.0, 2000.0]),
                      np.full(4, 0.806), 80.0, 70.0)


@pytest.mark.parametrize("model,k,rms_max", [("gaussian", 0.027, 0.045), ("jensen", 0.04, 0.065)])
def test_horns_rev_row_efficiency(model, k, rms_max):
    lay = grid_layout(1, 10, 560.0, 560.0)
    u = direction_averaged_speeds(lay, _v80_like(), 270.0, [8.0], model, k,
                                  sigma_deg=5.0, half_width_deg=2.5)[0]
    p = (u / 8.0) ** 3
    assert p[0] == pytest.approx(1.0)
    assert np.sqrt(np.mean((p - HORNS_REV_ROW) ** 2)) < rms_max


def test_horns_rev_without_direction_uncertainty_is_too_deep():
    lay = grid_layout(1, 10, 560.0, 560.0)
    u = direction_averaged_speeds(lay, _v80_like(), 270.0, [8.0], "gaussian", 0.027,
                                  sigma_deg=0.0, half_width_deg=2.5)[0]
    assert (u[1] / 8.0) ** 3 < HORNS_REV_ROW[1] - 0.1


def test_farm_table_single_turbine_has_no_loss(iea):
    t = farm_table(Layout([0.0], [0.0]), iea, "gaussian", direction_step_deg=30.0)
    assert np.allclose(t.farm_power_kw[0], t.free_power_kw)


def test_wider_spacing_reduces_wake_loss(iea):
    def loss(spacing):
        t = farm_table(grid_layout(2, 3, spacing * 240, spacing * 240), iea, "gaussian",
                       direction_step_deg=10.0)
        return 1 - t.farm_power_kw[:, 16].mean() / (6 * t.free_power_kw[16])
    assert loss(10.0) < loss(5.0)


def test_kept_farm_table_cannot_be_altered_through_a_returned_table(iea):
    # Issue #2313: the kept table must survive write-flag restoration, in-place
    # shape changes, deepcopy and pickle of a returned table.
    import copy
    import pickle

    layout = Layout([0.0, 1000.0], [0.0, 0.0])
    first = farm_table(layout, iea, "gaussian", direction_step_deg=45.0)
    power = first.turbine_power_kw.copy()
    speeds = first.speeds.copy()

    with pytest.raises(ValueError):
        first.turbine_power_kw.flags.writeable = True
    with pytest.raises(ValueError):
        first.turbine_power_kw[...] = 0.0
    first.speeds.shape = (1, -1)
    for clone in (copy.deepcopy(first), pickle.loads(pickle.dumps(first))):
        try:
            clone.turbine_power_kw.flags.writeable = True
            clone.turbine_power_kw[...] = 0.0
        except ValueError:
            pass  # a read-only clone is also acceptable
        clone.speeds.shape = (1, -1)

    again = farm_table(layout, iea, "gaussian", direction_step_deg=45.0)
    assert again.speeds.shape == speeds.shape
    np.testing.assert_array_equal(again.speeds, speeds)
    np.testing.assert_array_equal(again.turbine_power_kw, power)
    assert again.turbine_power_kw is not first.turbine_power_kw


# --- waves ------------------------------------------------------------------


def test_deep_water_wave_number():
    T = 8.0
    assert waves.wave_number(T, 1000.0) == pytest.approx((2 * math.pi / T) ** 2 / waves.G, rel=1e-6)


def test_inertia_only_morison_matches_closed_form():
    r = waves.morison_pile_load(10.0, 12.0, 30.0, 8.0, cd=0.0, cm=2.0, n_z=400, n_phase=720, stretching="none")
    assert r["base_shear_kn"] == pytest.approx(r["inertia_amplitude_kn"], rel=0.005)


def test_design_wave_cap():
    assert waves.design_wave(5.0, 50.0) == (pytest.approx(9.3), False)
    h, capped = waves.design_wave(12.0, 20.0)
    assert capped and h == pytest.approx(0.78 * 20.0)


def test_morison_base_shear_is_the_peak_over_the_cycle():
    """Issue #6374: shear and moment peak at different phases.

    The independent ``wave_loads.loads.morison_member_load`` (Airy + Wheeler)
    gives a peak shear of 15.1922 kN for this wave (issue #6374).
    """
    both = waves.morison_pile_load(2.0, 8.0, 30.0, 1.0)
    inertia = waves.morison_pile_load(2.0, 8.0, 30.0, 1.0, 0.0, 2.0)
    drag = waves.morison_pile_load(2.0, 8.0, 30.0, 1.0, 1.0, 0.0)
    assert both["base_shear_kn"] >= max(inertia["base_shear_kn"], drag["base_shear_kn"])
    assert both["base_shear_kn"] == pytest.approx(15.1922, rel=1e-3)
    assert both["shear_phase_deg"] == pytest.approx(272.5) and both["phase_deg"] == pytest.approx(277.5)
    # moment unchanged: still the peak moment at its own phase
    assert both["mudline_moment_knm"] >= max(inertia["mudline_moment_knm"], drag["mudline_moment_knm"])


@pytest.mark.parametrize("name, value", [
    ("height_m", float("nan")), ("height_m", None), ("height_m", True), ("height_m", "2"),
    ("height_m", 0.0), ("period_s", -8.0), ("depth_m", float("inf")), ("diameter_m", 0.0),
    ("cd", -1.0), ("cm", float("nan")), ("rho", 0.0), ("n_z", 1), ("n_z", 80.0), ("n_phase", True),
    ("stretching", "Wheeler"), ("stretching", None), ("height_m", 60.0),  # trough at the seabed
    ("stretching", np.array(["none"])), ("stretching", np.array("wheeler")),
    ("n_z", np.timedelta64(4, "ns")), ("n_phase", np.timedelta64(4, "s")),
    ("n_z", 10**100), ("n_phase", 10**100),
    ("period_s", 1e100), ("period_s", 1e308), ("period_s", 1e-300), ("depth_m", 1e308),
    ("diameter_m", 1e308), ("cd", 1e308), ("cm", 1e308), ("rho", 1e308),
])
def test_morison_pile_load_refuses_bad_input(name, value):
    kw = dict(height_m=2.0, period_s=8.0, depth_m=30.0, diameter_m=1.0)
    kw[name] = value
    with pytest.raises(ValueError, match=name):  # refused at the boundary, by name
        waves.morison_pile_load(**kw)


def test_morison_pile_load_accepts_numpy_scalars():
    ref = waves.morison_pile_load(2.0, 8.0, 30.0, 1.0, n_z=80, n_phase=144)
    r = waves.morison_pile_load(np.float32(2.0), np.int32(8), np.int64(30), np.float64(1.0),
                                n_z=np.int32(80), n_phase=np.int64(144))
    assert r["base_shear_kn"] == pytest.approx(ref["base_shear_kn"], rel=1e-12)
    assert type(r["wave_height_m"]) is float and type(r["period_s"]) is float


# --- monopile ---------------------------------------------------------------


def _uniform_inputs(D=6.0, t=0.06, L_pile=40.0, L_tower=60.0, tip_t=300.0):
    tower_mass = STEEL_RHO * math.pi * D * t * L_tower / 1000.0
    return SupportInputs(water_depth_m=0.0 + 1e-9, hub_height_m=L_tower + 15.0, rotor_rpm_min=5.0,
                         rotor_rpm_max=7.5, rna_mass_t=tip_t, tower_mass_t=tower_mass,
                         tower_base_diameter_m=D, tower_top_diameter_m=D,
                         tower_top_elevation_m=15.0 + L_tower, interface_elevation_m=15.0,
                         fixity_depth_over_d=(L_pile - 15.0) / D)


def test_rayleigh_frequency_uniform_cantilever_with_tip_mass():
    D, t = 6.0, 0.06
    inp = _uniform_inputs(D, t)
    L = 100.0
    EI = inp.steel_e_pa * math.pi / 8 * D**3 * t
    m = STEEL_RHO * math.pi * D * t
    f_ref = math.sqrt(3 * EI / ((300e3 + 0.2357 * m * L) * L**3)) / (2 * math.pi)
    assert first_frequency_hz(inp, D, t) == pytest.approx(f_ref, rel=0.02)


def test_api_wall():
    assert api_min_wall_mm(8.0) == pytest.approx(86.35)


def test_arany_worked_example_gust_thrust():
    """Arany et al. (2017) section 3.3.1: U50 35.7, u_EOG 8.1 m/s, thrust 1.63 MN.

    Inputs from its Tables 5 and 6 (D 120 m, U_R 12 m/s, Weibull K 8, s 1.8,
    Lk 340.2 m); its thrust uses Ct = 7 / U_R (Eq. 12 at rated).
    """
    w = WindLoadInputs(rho_air=1.225, rotor_diameter_m=120.0, rated_speed_ms=12.0, ct_rated=7.0 / 12.0,
                       hub_weibull_k=1.8, hub_weibull_A=8.0, hub_mean_speed_ms=7.1, length_scale_m=340.2)
    r = arany_wind_cases(w)
    assert r["u50_ms"] == pytest.approx(35.7, abs=0.1)
    assert r["u_eog_ms"] == pytest.approx(8.1, abs=0.1)
    assert r["eog_kn"] == pytest.approx(1630.0, rel=0.02)
    assert r["mean_kn"] < r["etm_kn"] < r["eog_kn"]


def _iea_inputs(depth=34.0, cases=None):
    return SupportInputs(water_depth_m=depth, hub_height_m=150, rotor_rpm_min=5.0, rotor_rpm_max=7.56,
                         rna_mass_t=1017, tower_mass_t=860, tower_base_diameter_m=10, tower_top_diameter_m=6.5,
                         tower_top_elevation_m=144.582, tp_mass_t=100.0,
                         load_cases=cases or {"steady + 50-year wave": (2450.0, 11.307, 18.505)})


def test_iea15_reference_frequency_screening_gap():
    """IEA 15 MW monopile (10 m, uniform 50 mm wall here; the design tapers 41 to 55 mm).

    Published f1 0.17 Hz. With fixity at 3.5 D, added and internal water mass
    and the transition piece, the Rayleigh screen reads lower; it errs towards
    a stiffer, heavier pile.
    """
    f = first_frequency_hz(_iea_inputs(30.0), 10.0, 0.050)
    assert 0.17 * 0.75 < f < 0.17


def test_size_monopile_reports_governing_check():
    r = size_monopile(_iea_inputs(cases={"gust": (7600.0, 9.686, 16.654), "turbulence": (3450.0, 11.307, 18.505)}))
    lo, hi = r["band_hz"]
    assert lo <= r["f1_hz"] <= hi
    assert r["wall_mm"] >= api_min_wall_mm(r["diameter_m"]) - 1e-9
    assert r["wall_mm"] >= r["strength_wall_mm"] - 1e-9
    assert r["load"]["governing_case"] == "gust"
    assert r["governs"] in {"strength", "frequency", "API minimum wall"}


def test_wheeler_stretching_adds_crest_load():
    a = waves.morison_pile_load(18.0, 16.0, 34.0, 9.0, stretching="none")
    b = waves.morison_pile_load(18.0, 16.0, 34.0, 9.0, stretching="wheeler")
    assert b["mudline_moment_knm"] > a["mudline_moment_knm"]
    assert b["ursell_number"] > 26  # outside the usual linear theory range


# --- installation -----------------------------------------------------------


def test_calm_sea_has_no_waiting():
    op = Operation("x", units=3, steps_hours=[4, 6], hs_limit_m=2.0, vessel="v",
                   port_transit_hours_per_unit=5)
    r = simulate_operation(np.full(1000, 1.0), op)
    assert r["waiting_hours"] == 0
    assert r["elapsed_days"] == pytest.approx(3 * 15 / 24)


def test_storm_adds_waiting_and_wind_limit_applies():
    hs = np.full(1000, 1.0)
    hs[2:20] = 4.0
    op = Operation("x", units=1, steps_hours=[10], hs_limit_m=2.0, vessel="v")
    assert simulate_operation(hs, op)["waiting_hours"] == 20
    wind = np.full(1000, 5.0)
    wind[20:40] = 20.0
    op_w = Operation("x", units=1, steps_hours=[10], hs_limit_m=2.0, vessel="v", wind_limit_ms=15.0)
    assert simulate_operation(hs, op_w, wind=wind)["waiting_hours"] == 40


def test_fill_short_gaps():
    x = np.array([1.0, np.nan, 3.0] + [np.nan] * 10 + [2.0])
    y = fill_short_gaps(x, 6)
    assert y[1] == pytest.approx(2.0) and np.isnan(y[5])


# --- costing ----------------------------------------------------------------


def test_string_cable_length_straight_row():
    lay = Layout(np.array([1000.0, 2000.0, 3000.0, 4000.0]), np.zeros(4))
    r = string_cable_length_km(lay, (0.0, 0.0), 4, routing_factor=1.0)
    assert r["strings"] == 1 and r["length_km"] == pytest.approx(4.0)


def test_nrel_lcoe_reproduced_by_fcr_method():
    # NREL 2024 review fixed-bottom: 5,411 USD/kW, 135 USD/kW-yr, 4,295 MWh/MW-yr, FCR 6.76% real
    assert lcoe_fcr(5411, 135, 4295, 0.0676) == pytest.approx(116.6, abs=0.1)


def test_dcf_crosscheck_uses_floating_engine():
    # with CRF(4.01%, 25 y) = 0.0641 the discounted cost sits below the FCR result
    v = lcoe_discounted(5411, 135, 0.49, 12.0, 50, 0.0401, 25)
    assert 100 < v < lcoe_fcr(5411, 135, 4295, 0.0676)


def test_capital_cost_labels_and_totals():
    q = {"capacity_kw": 1000.0, "n_turbines": 1, "monopile_mass_t": 1.0, "tp_mass_t": 0.0,
         "array_km": 1.0, "export_km": 1.0, "export_circuits": 1, "vessel_days": {"v": 1.0}}
    r = {"turbine_usd_per_kw": 1.0, "monopile_usd_per_t": 1000.0, "tp_usd_per_t": 0.0,
         "array_usd_per_km": 1000.0, "export_usd_per_km": 1000.0, "day_rate_usd": {"v": 1000.0},
         "scour_usd_per_kw": 0.0, "substation_usd_per_kw": 0.0, "development_usd_per_kw": 0.0,
         "lease_usd_per_kw": 0.0, "contingency_fraction": 0.1, "financing_fraction": 0.0,
         "insurance_fraction": 0.0, "commissioning_fraction": 0.0, "decommissioning_fraction": 0.0}
    c = capital_cost(q, r)
    assert c["total_usd"] == pytest.approx(1.1 * 5000.0)
    assert {x["basis"] for x in c["lines"]} == {"allowance", "bottom-up", "fraction of hard cost"}


def test_farm_table_is_kept_by_value_and_read_only(iea, monkeypatch):
    from digitalmodel.wind_energy import wake

    monkeypatch.setattr(wake, "_KEPT_TABLES", {})
    calls, tabulate = [], wake._tabulate
    monkeypatch.setattr(wake, "_tabulate", lambda *a: calls.append(1) or tabulate(*a))
    lay = grid_layout(1, 3, 7 * 240.0, 0.0)
    first = farm_table(lay, iea, "jensen", direction_step_deg=90.0)
    again = farm_table(grid_layout(1, 3, 7 * 240.0, 0.0), iea, "jensen", direction_step_deg=90.0)
    assert len(calls) == 1
    np.testing.assert_array_equal(again.turbine_power_kw, first.turbine_power_kw)
    with pytest.raises(ValueError, match="read-only"):
        first.turbine_power_kw[0] = 0.0
    lay.x[2] += 240.0  # changed in place: a different farm
    moved = farm_table(lay, iea, "jensen", direction_step_deg=90.0)
    farm_table(lay, iea.at_density(1.1), "jensen", direction_step_deg=90.0)
    farm_table(lay, iea, "jensen", k=0.05, direction_step_deg=90.0)
    assert len(calls) == 4
    assert moved.farm_power_kw[1].sum() > first.farm_power_kw[1].sum()  # wider spacing, wind along the row


def test_speeds_without_thrust_pass_the_farm_unchanged(iea):
    speeds = np.array([1.0, 10.0, 30.0])  # below cut-in, operating, above cut-out
    u = turbine_speeds(grid_layout(1, 3, 5 * 240.0, 0.0), iea, 270.0, speeds, "gaussian")
    assert (u[0] == 1.0).all() and (u[2] == 30.0).all()
    assert u[1, 0] == 10.0 and u[1, 2] < 10.0


def test_monopile_annular_bending_limit():
    inp = _iea_inputs(cases={"gust": (7600.0, 9.686, 16.654)})
    result = size_monopile(inp, diameters=[9.2])
    # Elastic section modulus I/(D/2) for a hollow circular section.
    moment = result["load"]["moment_design_knm"] * 1e3
    assert moment == pytest.approx(2_129_763_770, rel=1e-8)
    limit = inp.fy_mpa * 1e6 / inp.gamma_m
    assert result["wall_mm"] == 103
    for wall, passes in [(0.102, False), (0.103, True)]:
        z = math.pi * (9.2**4 - (9.2 - 2 * wall)**4) / (32 * 9.2)
        assert (moment / z <= limit) == passes


def test_monopile_rejects_missing_gust_after_valid_case():
    inp = _iea_inputs(cases={"turbulence": (3450, 11.307, 18.505),
                             "gust": (math.nan, 9.686, 16.654)})
    with pytest.raises(ValueError, match="thrust"):
        size_monopile(inp, diameters=[9.2])


@pytest.mark.parametrize("field,value", [
    ("gamma_f", 0), ("fy_mpa", -355), ("gamma_m", 0), ("embedment_over_d", 0),
])
def test_monopile_rejects_invalid_design_inputs(field, value):
    inp = _iea_inputs()
    setattr(inp, field, value)
    with pytest.raises(ValueError, match=field):
        size_monopile(inp, diameters=[9.2])


def test_crane_waits_for_valid_wind():
    op = Operation("lift", 1, [2], 2, "crane", wind_limit_ms=10)
    result = simulate_operation([1] * 24, op, wind=[-9999] * 2 + [8] * 22)
    assert result["waiting_hours"] == 2
    assert result["workability_pct"] == pytest.approx(100 * 22 / 24)


@pytest.mark.parametrize("wind", [None, [8], [8] * 23])
def test_crane_requires_aligned_wind(wind):
    op = Operation("lift", 1, [2], 2, "crane", wind_limit_ms=10)
    with pytest.raises(ValueError, match="wind"):
        simulate_operation([1] * 24, op, wind=wind)


@pytest.mark.parametrize("k, scale", [(2, -8), (0, 8), (-1, 8), (2, 0), (np.inf, 8), (2, np.nan)])
def test_weibull_domain(k, scale):
    # NIST Engineering Statistics Handbook 1.3.6.6.8, two-parameter Weibull.
    with pytest.raises(ValueError):
        resource.Weibull(k, scale)


@pytest.mark.parametrize("outside", [1, 18])
def test_joint_frequency_requires_covered_speeds(outside):
    # Four equally weighted observations, final edge included.
    edges = [2, 5, 10, 15]
    table = resource.joint_frequency([2, 5, 15, 7], [0, 90, 90, 180], edges, 4)
    assert table[1].tolist() == [0, 0.25, 0.25]
    with pytest.raises(ValueError, match="speed"):
        resource.joint_frequency([3, 7, outside, 7], [0, 90, 90, 180], edges, 4)


def test_weibull_energy_with_singular_density_at_zero():
    # Integrate the report's four linear power segments against the NIST
    # Weibull density (k=0.8, A=8 m/s). Independent quadrature gives 577.664126 kW.
    curve = PowerCurve([3, 5, 10, 15, 25], [0, 200, 1500, 2000, 2000], [0.8] * 5, 80, 80)
    with np.errstate(divide="raise", invalid="raise"):
        energy = curve.aep_mwh_from_weibull(resource.Weibull(0.8, 8))
    assert energy == pytest.approx(577.664126 * 8.76, rel=1e-5)


def test_concentrated_weibull_density_and_energy():
    # Moment solution for 15.02 and 15.04 m/s. At scale A, f(A) = k/(A e).
    fit = resource.Weibull(1926.942027, 15.034500)
    curve = PowerCurve.generic(3000, 100, 90)
    with np.errstate(over="raise", invalid="raise"):
        assert fit.pdf([fit.A, 24.0]) == pytest.approx([fit.k / (fit.A * math.e), 0.0])
        # Essentially all probability lies on the rated plateau.
        assert curve.aep_mwh_from_weibull(fit) == pytest.approx(26280.0)


def test_narrow_weibull_on_linear_ramp():
    # 100 kW per m/s through the full mass of the distribution.
    fit = resource.Weibull(961.751053, 8.0)
    curve = PowerCurve([0, 25], [0, 2500], [0.8, 0.8], 100, 90)
    expected = 100 * 8 * math.gamma(1 + 1 / fit.k) * 8.76
    assert curve.aep_mwh_from_weibull(fit) == pytest.approx(expected)
    assert curve.aep_mwh_from_weibull(fit, du=0.001) == pytest.approx(expected)


@pytest.mark.parametrize(
    ("k", "scale", "du", "expected"),
    [
        # Reference values: scipy.integrate.quad of power(u) f(u) on each
        # 0.25 m/s table segment, epsrel 1e-12, times 8.76 MWh per kW-year.
        (800.0, 2.994, 0.005, 3.589682),  # mass just below the 3 m/s cut-in
        (350.0, 2.99, 0.01, 20.555042),
    ],
)
def test_narrow_weibull_across_cut_in(k, scale, du, expected):
    curve = PowerCurve.generic(3000, 100, 90)
    with np.errstate(over="raise", invalid="raise", divide="raise"):
        energy = curve.aep_mwh_from_weibull(resource.Weibull(k, scale), du=du)
    assert energy == pytest.approx(expected, rel=1e-6)


@pytest.mark.parametrize(
    "du", [0.0, -0.05, math.nan, math.inf, None, True, np.bool_(True),
           np.timedelta64(1, "s"), 1 + 0j, "0.05"],
)
def test_weibull_energy_refuses_bad_step(du):
    curve = PowerCurve.generic(3000, 100, 90)
    with pytest.raises((TypeError, ValueError)):
        curve.aep_mwh_from_weibull(resource.Weibull(2.0, 8.0), du=du)


def test_weibull_energy_accepts_numpy_integer_step():
    curve = PowerCurve.generic(3000, 100, 90)
    fit = resource.Weibull(2.0, 8.0)
    assert curve.aep_mwh_from_weibull(fit, du=np.int32(1)) == curve.aep_mwh_from_weibull(fit)


@pytest.mark.parametrize(
    "table",
    [([], [], []), ([math.nan], [math.nan], [math.nan]), ([5.0], [100.0], [0.8]),
     ([3.0, math.nan], [0.0, 100.0], [0.8, 0.8]), ([3.0, 25.0], [0.0, math.nan], [0.8, 0.8])],
)
def test_weibull_energy_refuses_a_missing_power_curve(table):
    # An empty sum over no segments is not an annual energy of zero.
    curve = PowerCurve(*table, 100, 90, rated_kw=3000)
    with pytest.raises(ValueError):
        curve.aep_mwh_from_weibull(resource.Weibull(2, 8))


@pytest.mark.parametrize("body", ["", "nan,nan,nan\n"])
def test_weibull_energy_refuses_an_empty_or_nan_csv(tmp_path, body):
    path = tmp_path / "curve.csv"
    path.write_text("wind_speed_ms,power_kw,ct\n" + body, encoding="utf-8")
    curve = PowerCurve.from_csv(path, 100, 90, rated_kw=3000)
    with pytest.raises(ValueError):
        curve.aep_mwh_from_weibull(resource.Weibull(2, 8))


def test_weibull_energy_accepts_a_two_point_int32_table():
    # Linear ramp 3 to 25 m/s, 0 to 3000 kW: same energy as the float table.
    as_int = PowerCurve(np.array([3, 25], dtype=np.int32), np.array([0, 3000], dtype=np.int32),
                        [0.8, 0.8], 100, 90, rated_kw=3000)
    as_float = PowerCurve([3.0, 25.0], [0.0, 3000.0], [0.8, 0.8], 100, 90, rated_kw=3000)
    fit = resource.Weibull(np.int32(2), np.int32(8))
    assert as_int.aep_mwh_from_weibull(fit) == as_float.aep_mwh_from_weibull(fit) > 0.0
