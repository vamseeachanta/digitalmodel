"""Synthetic wind farm checks against hand balances and the packaged reference year."""

import json
from math import expm1, gamma

import numpy as np
import pytest

from digitalmodel.wind_energy import monopile_checks as mc, wake, waves, workflow
from digitalmodel.wind_energy.monopile import SupportInputs
from digitalmodel.wind_energy.power_curve import PowerCurve
from digitalmodel.wind_energy.resource import Weibull, fit_weibull_mle, fit_weibull_moments
from digitalmodel.wind_energy.wake_validation import binned_turbine_power


def test_rotation_envelope():
    cfg = workflow.load_config()
    inp = SupportInputs(34, 150, load_cases={"A": (5000, 2, 8), "B": (4300, 9, 14)},
                        **cfg["foundation"]["structure"])
    chk = mc.check_inputs(cfg["cost_bases"]["foundation"]["foundation"]["checks"], 25)
    chk.layers = [mc.SoilLayer(0, 60, "sand", 10, friction_angle_deg=35,
                               subgrade_modulus_kn_m3=8000, relative_density="medium dense")]
    chk.rotation_limit_deg = 0.5
    chk.fatigue_sets_wall = False
    levels = np.arange(-34, 16)
    loads = {k: mc.UnitWaveLoads(hs, tp, 34, levels, inp.cd, inp.cm)
             for k, (_, hs, tp) in inp.load_cases.items()}
    result = mc._size_one(inp, chk, 9, loads, levels, None)
    # B at 34 m gives atan((0.167644 - 0.159966) / 0.85) = 0.518 degrees.
    assert result["embedment_m"] == 35
    assert result["rotation"]["head_rotation_deg"] == pytest.approx(0.475, abs=0.003)
    assert result["rotation"]["load_case"] == "B"


def test_reverse_bending():
    # Thin circular tube, Z = pi D² t/4 and A = pi D t.
    assert mc.strength_wall_m(8, -1e6, 20000, 300) == pytest.approx(0.068967, abs=1e-6)


@pytest.mark.parametrize("bad", [(100, -1e6), (100, np.inf), (np.nan, 1), (-1, 1)])
def test_invalid_miner_bins(bad):
    table = mc.RayleighDamage(mc.get_library_curve("DNV-RP-C203:D:seawater_cp"))
    with pytest.raises(ValueError):
        mc.weld_damage([0], [0], [1], 1, table, [(100, 1.5e6), bad])


def test_operating_boundaries():
    curve = PowerCurve.generic(3000, 100, 90)
    for speeds in (None, np.arange(31)):
        table = wake.farm_table(wake.grid_layout(1, 1, 0, 0), curve, speeds=speeds,
                                direction_step_deg=90)
        u = [2.9, 25, 25.5]
        np.testing.assert_allclose(table.farm_power(u, 0), [0, 3000, 0])
        np.testing.assert_allclose(table.turbine_power(u, 0)[:, 0], [0, 3000, 0])


def test_required_direction():
    curve = PowerCurve.generic(3000, 100, 90)
    layout = wake.grid_layout(1, 2, 700, 0)
    table = wake.farm_table(layout, curve, "jensen", 0.04, 90, 0)
    # Jensen downstream speed 8 * (1 - (1 - sqrt(0.2)) / 1.56²).
    assert table.farm_power(8, 270) == pytest.approx(1620.488, abs=0.001)
    with pytest.raises(ValueError):
        table.farm_power(8, np.nan)
    with pytest.raises(ValueError):
        binned_turbine_power(layout, curve, np.nan, 8, "jensen", 0.04)


def test_coincident_rows():
    with pytest.raises(ValueError, match="spacing_y_m"):
        wake.grid_layout(2, 1, 0, 0)


def test_exact_cut_out():
    curve = PowerCurve.generic(3000, 100, 90, cut_in=3.1)
    assert curve.cut_out == 25
    assert curve.power(24.95) == 3000


def test_narrow_weibull():
    # Gamma moment ratio minus one = (0.2 / 10)².
    fit = fit_weibull_moments([9.8, 10.2])
    assert (fit.k, fit.A) == pytest.approx((63.40858, 10.08940))


@pytest.mark.parametrize("n", [30, 60])
def test_concentrated_moments_energy_at_rated_power(n):
    curve = PowerCurve.generic(3000, 100, 90)
    fit = fit_weibull_moments([15.0] * (n - 1) + [14.9])
    # The fitted probability outside the 11.25 to 25 m/s plateau is negligible.
    assert fit.k > 1000
    energy = curve.aep_mwh_from_weibull(fit)
    rated_mwh = 3 * 8760
    assert energy <= rated_mwh
    assert energy == pytest.approx(rated_mwh, rel=1e-12)


def test_concentrated_energy_on_linear_ramp():
    curve = PowerCurve([0, 25], [0, 3000], [0.8, 0.8], 100, 90)
    # E[U] = A Gamma(1 + 1/k). The tail beyond 25 m/s is below float precision.
    fit = Weibull(np.int32(1500), np.int32(10))
    expected = 3 * 8760 * 10 * gamma(1 + 1 / 1500) / 25
    with np.errstate(over="raise", invalid="raise"):
        energy = curve.aep_mwh_from_weibull(fit, du=np.int32(1))
    assert energy == pytest.approx(expected, rel=1e-10)


def test_concentrated_energy_at_cut_out():
    curve = PowerCurve.generic(3000, 100, 90)
    # At the scale speed F(A) = 1 - exp(-1). Winds above it produce no power.
    fit = Weibull(1500, curve.cut_out)
    assert curve.aep_mwh_from_weibull(fit) == pytest.approx(3 * 8760 * -expm1(-1), rel=1e-12)


def test_broad_weibull_energy_on_ramp_from_zero():
    curve = PowerCurve([0, 25], [0, 3000], [0.8, 0.8], 100, 90)
    # With x = u / 25, integrate 3 * 8760 * k * x**k * exp(-x**k) over [0, 1].
    energy = curve.aep_mwh_from_weibull(Weibull(0.0001, 25))
    assert energy == pytest.approx(0.966787161732, rel=1e-10)


def test_weibull_energy_input_domain():
    curve = PowerCurve.generic(3000, 100, 90)
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, None, 1 + 0j,
                np.timedelta64(1, "h"), np.datetime64("2026-01-01"), "bad", np.full((2, 1), np.nan)):
        with pytest.raises((TypeError, ValueError), match="weibull"):
            curve.aep_mwh_from_weibull(bad)
        with pytest.raises((TypeError, ValueError), match="du"):
            curve.aep_mwh_from_weibull(Weibull(2, 8), du=bad)


def test_weibull_mle_with_gust():
    speeds = [9.9, 10.0, 10.1] * 19 + [9.9, 10.0, 12.0]
    fit = fit_weibull_mle(speeds)
    # Positive likelihood root by bisection, A = mean(u**k)**(1/k).
    assert (fit.k, fit.A) == pytest.approx((18.127958475, 10.204983659), rel=1e-9)
    # Integrating survival against the linear segment slopes gives 18701.17855 MWh.
    curve = PowerCurve.generic(3000, 100, 90)
    assert curve.aep_mwh_from_weibull(fit) == pytest.approx(18701.17855, abs=0.001)


def test_weibull_mle_wide_record():
    # Zero is dropped. Log speeds of the four remaining values are symmetric.
    fit = fit_weibull_mle([0, 0.01, 1, 10, 1000])
    assert (fit.k, fit.A) == pytest.approx((0.2658888764, 25.0060186361))


def test_weibull_mle_extreme_scale():
    # Synthetic range stress test. With w = 10**(-600*k), solve the
    # two-value likelihood and evaluate log(A) = log(peak) + log((1+100w)/101)/k.
    fit = fit_weibull_mle([1e-300] * 100 + [1e300])
    assert fit.k == pytest.approx(0.002657751852072)
    assert fit.A == pytest.approx(3.666396487e-248, rel=1e-8, abs=0)


def test_narrow_weibull_mle():
    # Unscaled u**k overflowed to NaN on this narrow record.
    fit = fit_weibull_mle([9.9, 10.0, 10.1] * 8)
    assert (fit.k, fit.A) == pytest.approx((139.696795, 10.040284))
    fit = fit_weibull_mle(np.array([9.8, 10.2] * 50, dtype=np.float32).astype(float))
    assert fit.k == pytest.approx(59.975933)
    assert fit_weibull_mle(np.array([3, 5, 7, 9, 11], dtype=np.int32)).k == pytest.approx(
        fit_weibull_mle([3.0, 5.0, 7.0, 9.0, 11.0]).k)


@pytest.mark.parametrize("bad", [
    [9.0, np.nan, 11.0], [9.0, np.inf], [9.0, -1.0], [9.0, True], [9 + 0j, 10],
    ["9", "10"], np.array([9, 10], dtype="timedelta64[s]"),
    np.ma.array([9.0, 10.0, 11.0], mask=[0, 1, 0]), [9.0],
])
def test_weibull_fit_domain(bad):
    for fit in (fit_weibull_mle, fit_weibull_moments):
        with pytest.raises((TypeError, ValueError), match="speeds"):
            fit(bad)


def test_empty_speed_grid():
    table = wake.farm_table(wake.grid_layout(1, 1, 0, 0), PowerCurve.generic(3000, 100, 90),
                            speeds=[], direction_step_deg=90)
    assert table.farm_power_kw.shape == (4, 0)


def test_unsorted_speed_grid():
    # The grid is sorted; cut-in 3 and cut-out 25 lie inside the span 0 to 30.
    curve = PowerCurve.generic(3000, 100, 90)
    table = wake.farm_table(wake.grid_layout(1, 1, 0, 0), curve, speeds=[10, 0, 30, 20],
                            direction_step_deg=90)
    assert {3.0, 25.0} <= set(table.speeds) and np.all(np.diff(table.speeds) > 0)
    np.testing.assert_allclose(table.farm_power([25, 25.5], 0), [3000, 0])


@pytest.mark.parametrize("bad", [
    {"speeds": [np.nan]}, {"speeds": [True, 2.0]}, {"speeds": [[1.0, 2.0]]},
    {"speeds": np.array([1], dtype="timedelta64[s]")}, {"direction_step_deg": True},
    {"direction_step_deg": 0}, {"direction_sigma_deg": np.nan}, {"k": np.nan},
])
def test_farm_table_domain(bad):
    with pytest.raises((TypeError, ValueError)):
        wake.farm_table(wake.grid_layout(1, 1, 0, 0), PowerCurve.generic(3000, 100, 90),
                        **{"direction_step_deg": 90, **bad})


@pytest.mark.parametrize("phases", [2, 10])
def test_quadrature_peak(phases):
    # Integrated Airy inertia, rho Cm A g H/2 tanh(kd) at quadrature.
    load = waves.morison_pile_load(4, 10, 30, 6, cd=0, n_phase=phases, stretching="none")
    assert load["base_shear_kn"] == pytest.approx(999.772)
    assert load["mudline_moment_knm"] == pytest.approx(16980.13)


def test_weather_gap(monkeypatch):
    cfg = workflow.load_config()
    met = workflow.load_metocean(cfg["site"]["metocean_file"])
    april = np.searchsorted(met["time"], "2023-04-01T00:00:00Z")
    met["wspd"][april:april + 48] = 5
    met["hs"][april:april + 48] = 1
    # Only two hours remain before the gap, too few for the first five-hour lift.
    gapped = {k: np.delete(v, np.s_[april + 2:april + 26]) for k, v in met.items()}
    monkeypatch.setattr(workflow, "load_metocean", lambda path: gapped)
    with pytest.raises(ValueError, match="hour"):
        workflow.run(cfg)


def test_zero_lay_rate():
    cfg = workflow.load_config()
    cfg["installation"]["operations"][3]["lay_km_per_h"] = 0
    with pytest.raises(ValueError, match="lay_km_per_h"):
        workflow.run(cfg)


def test_negative_loss():
    cfg = workflow.load_config()
    cfg["losses"]["availability"] = -0.1
    with pytest.raises(ValueError, match="availability"):
        workflow.run(cfg)


def test_calm_hours(monkeypatch):
    met = workflow.load_metocean(workflow.load_config()["site"]["metocean_file"])
    met["wspd"][19::20] = 0
    met["wdir"][19::20] = np.nan
    monkeypatch.setattr(workflow, "load_metocean", lambda path: met)
    result = workflow.run()
    # 438 calm hours, 2,826,567 * 8305 / 8743 MWh.
    assert result["resource"]["records_used"] == 8743
    assert result["energy"]["gross_mwh"] == pytest.approx(2684964, abs=1)


def test_cli_bases(tmp_path, monkeypatch):
    path = tmp_path / "sens.json"
    monkeypatch.setattr(workflow, "SENSITIVITIES", {"repeat": {}})
    workflow.main(["--cost-basis", "quantities", "--sensitivities", str(path)])
    for row in json.loads(path.read_text()):
        # FCR calculation (0.0676 * 4859.7335 + 135) * 600000 / 2436668
        assert row["lcoe_usd_per_mwh"] == pytest.approx(114.13, abs=0.05)


@pytest.mark.parametrize("height,z,phase", [(True, 0, 0), (-2, 0, 0), (2, -35, 0),
                                         (2, np.nan, 0), (2, 0, np.inf)])
def test_airy_domain(height, z, phase):
    with pytest.raises(ValueError):
        waves.kinematics(height, 10, 30, z, phase)


def test_resource_sensitivity_basis():
    rows = workflow.run_sensitivities(cases={"repeat": {}}, resource_basis="isd_44008_1984_2008")
    # Mean hub speed of the 18-year record, as checked in test_resource_basis.
    assert [row["hub_mean_ms"] for row in rows] == [9.507, 9.507]


def test_resource_sensitivity_site_keys():
    basis = "isd_44008_1984_2008"
    rows = workflow.run_sensitivities(
        cases={"Anemometer height 5.0 m (NDBC metadata)": {"site.anemometer_height_m": 5.0}},
        resource_basis=basis)
    # The examples/wind_energy/fixed_bottom_multiyear_checks.json row, set on the basis.
    assert (rows[1]["hub_mean_ms"], rows[1]["net_cf"]) == (9.25, 0.4625)
    assert rows[1]["lcoe_usd_per_mwh"] == pytest.approx(107.5, abs=0.05)
    assert rows[0]["hub_mean_ms"] == 9.507
    with pytest.raises((TypeError, ValueError)):
        workflow.run_sensitivities(cases={"x": {"site.long_term_factor": True}},
                                   resource_basis=basis)


def test_resource_sensitivity_default_cases(monkeypatch):
    seen = []

    def fake_run(cfg, resource_basis=None):
        seen.append((cfg["site"]["long_term_factor"],
                     cfg["resource_bases"]["isd_44008_1984_2008"]["anemometer_height_m"]))
        return {"resource": {"mean_speed_hub_ms": 0.0}, "cost": {"total_usd_per_kw": 0.0},
                "lcoe": {"fcr_usd_per_mwh": 0.0},
                "energy": {"main_wake_model": "m", "net_cf": 0.0, "wakes": {"m": {"wake_loss_pct": 0}}}}

    monkeypatch.setattr(workflow, "run", fake_run)
    rows = workflow.run_sensitivities(resource_basis="isd_44008_1984_2008")
    # The "2023 only" case would repeat the base case under a false label.
    assert [r["case"] for r in rows] == ["Base case"] + [
        k for k in workflow.SENSITIVITIES if k != "No long-term factor (2023 only)"]
    assert (1.07, 5.0) in seen and all(f == 1.07 for f, _ in seen)
    seen.clear()
    rows = workflow.run_sensitivities()
    assert len(rows) == 1 + len(workflow.SENSITIVITIES)
    assert (1.0, 3.8) in seen and (1.07, 3.8) in seen
