"""Generator sizing screen (issue #8065): values worked by hand."""

import math

import numpy as np
import pytest

from digitalmodel.power.generator_sizing import generator_sizing_screen

MAKER = dict(
    unit_rating_kw=1000.0,
    unit_rating_kva=1250.0,
    altitude_derate_pct_per_100m=1.0,
    derate_above_altitude_m=1000.0,
    temp_derate_pct_per_c=0.5,
    derate_above_temp_c=25.0,
    xd_subtransient_pu=0.15,
)


def _run(**kw):
    args = dict(
        load_profile_kw=[900.0, 1800.0, 1200.0],
        step_load_kw=400.0,
        motor_starting_kva=600.0,
        power_factor=0.8,
        altitude_m=1500.0,
        ambient_temp_c=40.0,
        redundancy="n+1",
        **MAKER,
    )
    args.update(kw)
    return generator_sizing_screen(**args)


def test_hand_worked_case():
    r = _run()
    # altitude 1 - 0.01 * 500 / 100 = 0.95; temperature 1 - 0.005 * 15 = 0.925
    assert r["derating_factors"]["altitude"] == pytest.approx(0.95, rel=1e-12)
    assert r["derating_factors"]["temperature"] == pytest.approx(0.925, rel=1e-12)
    assert r["derating_factors"]["combined"] == pytest.approx(0.87875, rel=1e-12)
    assert r["required_site_kva"] == pytest.approx(2250.0)
    # 1800 / 0.87875 = 2048.364 kW -> 3 running units of 1000 kW, 4 with n+1
    assert r["required_rated_kw"] == pytest.approx(2048.364153, rel=1e-9)
    assert r["required_rated_kva"] == pytest.approx(2560.455192, rel=1e-9)
    assert (r["units_running"], r["units_total"]) == (3, 4)
    # step 600 + 400 / 0.8 = 1100 kVA on 3 x 1250 kVA: S = 0.293333;
    # dip = 0.15 S / (1 + 0.15 S) = 0.044 / 1.044 = 4.2146 %
    assert r["step_kva"] == pytest.approx(1100.0)
    assert r["voltage_dip_pct"] == pytest.approx(100 * 0.044 / 1.044, rel=1e-9)
    assert r["review"] == [] and r["edition_basis"]


@pytest.mark.parametrize("scheme,total", [("n", 3), ("N+2", 5), ("2n", 6)])
def test_redundancy(scheme, total):
    assert _run(redundancy=scheme)["units_total"] == total


def test_edges_count_as_on_them():
    # site exactly at both thresholds: no derating
    r = _run(altitude_m=1000.0, ambient_temp_c=25.0, load_profile_kw=[3000.0])
    assert r["derating_factors"]["combined"] == 1.0
    assert r["units_running"] == 3
    # a peak built from decimal steps, 0.1 * 3 * 10000 = 3000.0000000000005 kW,
    # is on 3 units of 1000 kW, not 4
    r = _run(altitude_m=0.0, ambient_temp_c=20.0, load_profile_kw=[0.1 * 3 * 10000])
    assert r["units_running"] == 3
    # just above the edge needs one more unit
    r = _run(altitude_m=0.0, ambient_temp_c=20.0, load_profile_kw=[3000.001])
    assert r["units_running"] == 4
    assert _run(power_factor=1.0)["required_site_kva"] == pytest.approx(1800.0)


def test_array_first_last_and_numpy_types():
    for profile in ([1800.0, 1.0], [1.0, 1800.0], np.array([1800], dtype=np.int32)):
        assert _run(load_profile_kw=profile)["peak_load_kw"] == 1800.0
    r = _run(step_load_kw=np.int32(400), altitude_m=np.float32(1500.0))
    assert r["voltage_dip_pct"] == pytest.approx(100 * 0.044 / 1.044, rel=1e-6)


def test_missing_maker_data_is_not_established():
    r = generator_sizing_screen([1800.0], 400.0, 600.0, 0.8, 1500.0, 40.0)
    assert r["required_rated_kw"] is None and r["units_total"] is None
    assert r["voltage_dip_pct"] is None
    assert sum("not established" in w for w in r["warnings"]) == 4
    assert any("unit_rating_kva" in w for w in r["warnings"])
    assert r["required_site_kw"] == 1800.0


def test_zero_step_has_zero_dip():
    assert _run(step_load_kw=0.0, motor_starting_kva=0.0)["voltage_dip_pct"] == 0.0


@pytest.mark.parametrize(
    "field,bad",
    [
        ("load_profile_kw", [1.0, math.nan]),
        ("load_profile_kw", []),
        ("load_profile_kw", [0.0, 0.0]),
        ("load_profile_kw", [1.0, True]),
        ("load_profile_kw", np.ma.masked_array([1.0, 2.0], mask=[0, 1])),
        ("load_profile_kw", [1.0 + 1j]),
        ("load_profile_kw", "1800"),
        ("step_load_kw", math.nan),
        ("step_load_kw", -1.0),
        ("step_load_kw", None),
        ("step_load_kw", True),
        ("motor_starting_kva", np.bool_(True)),
        ("motor_starting_kva", 1j),
        ("power_factor", 0.0),
        ("power_factor", 1.0 + 1e-9),
        ("altitude_m", math.inf),
        ("altitude_m", 11001.0),
        ("ambient_temp_c", "40"),
        ("ambient_temp_c", 61.0),
        ("redundancy", "n+3"),
        ("redundancy", None),
        ("unit_rating_kw", 0.0),
        ("xd_subtransient_pu", -0.1),
        ("temp_derate_pct_per_c", -0.5),
        ("derate_above_temp_c", None),
        ("altitude_derate_pct_per_100m", 200.0),
    ],
)
def test_refuses_bad_input(field, bad):
    with pytest.raises((TypeError, ValueError)):
        _run(**{field: bad})


def test_refuses_time_values():
    import datetime

    for bad in (datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.timedelta64(1, "s")):
        with pytest.raises((TypeError, ValueError)):
            _run(ambient_temp_c=bad)
    with pytest.raises((TypeError, ValueError)):
        _run(load_profile_kw=np.array([1, 2], dtype="timedelta64[s]"))


def test_voltage_dip_is_the_initial_inductive_dip_even_at_unity_pf():
    r = _run(
        load_profile_kw=[500], step_load_kw=500, motor_starting_kva=0, power_factor=1,
        unit_rating_kva=1000.0,
    )
    assert r["units_running"] == 1
    # Voltage divider with a resistive step versus a purely inductive step.
    x = 0.15 * 500 / 1000
    assert 100 * (1 - 1 / math.hypot(1, x)) == pytest.approx(0.2801, abs=0.0001)
    assert r["voltage_dip_pct"] == pytest.approx(100 * x / (1 + x))
    assert any("purely inductive" in w and "initial" in w for w in r["warnings"])
    # Engine speed effects can deepen the dip: it is not called an upper bound.
    assert not any("upper bound" in w for w in r["warnings"])
    assert any("maximum transient dip is not verified" in w for w in r["warnings"])


# Issue #9755: units counted on kVA too, dip on the nameplate kVA.
# Both derating thresholds at the site (combined factor 1); 800 kW / 1000 kVA
# units; load power factor 0.7; 600 kVA motor start; no kW step; Xd'' 0.15 pu.
NAMEPLATE_9755 = dict(
    step_load_kw=0.0,
    motor_starting_kva=600.0,
    power_factor=0.7,
    altitude_m=1000.0,
    ambient_temp_c=25.0,
    redundancy="n+1",
    unit_rating_kw=800.0,
    unit_rating_kva=1000.0,
)


def test_units_counted_on_kva_when_it_governs():
    r = _run(load_profile_kw=[760.0], **NAMEPLATE_9755)
    assert r["derating_factors"]["combined"] == 1.0
    # 760 kW on 800 kW units is 1, but 760 / 0.7 = 1085.714 kVA on 1000 kVA units is 2
    assert r["required_rated_kva"] == pytest.approx(1085.714286, rel=1e-9)
    assert (r["units_running"], r["units_total"]) == (2, 3)


def test_dip_on_nameplate_kva():
    r = _run(load_profile_kw=[650.0], **NAMEPLATE_9755)
    # 650 / 0.7 = 928.571 kVA: 1 running; S = 600 / 1000 = 0.6;
    # dip = 100 x 0.09 / 1.09 = 8.2569 % (not 7.3001 % on 800 / 0.7 kVA)
    assert r["units_running"] == 1
    assert r["voltage_dip_pct"] == pytest.approx(100 * 0.09 / 1.09, rel=1e-12)
    assert r["voltage_dip_pct"] == pytest.approx(8.2569, abs=1e-4)


def test_kva_ratio_on_a_whole_number_counts_as_on_it():
    # 700 kW / 0.35 = 2000 kVA on 1000 kVA units: 2, not 3 (700 kW alone needs 1)
    args = {**NAMEPLATE_9755, "power_factor": 0.35}
    r = _run(load_profile_kw=[700.0], **args)
    assert r["units_running"] == 2


def test_kw_still_governs_when_it_needs_more_units():
    # pf 1.0 with 800 kW / 1000 kVA: 1700 kW needs 3 units on kW, 2 on kVA
    args = {**NAMEPLATE_9755, "power_factor": 1.0}
    r = _run(load_profile_kw=[1700.0], **args)
    assert r["units_running"] == 3


def test_without_nameplate_kva_no_count_and_no_dip():
    r = _run(unit_rating_kva=None)
    assert r["units_running"] is None and r["units_total"] is None
    assert r["voltage_dip_pct"] is None
    assert r["required_rated_kw"] == pytest.approx(2048.364153, rel=1e-9)
    # the required kVA on the load power factor is still reported: 2048.364 / 0.8
    assert r["required_rated_kva"] == pytest.approx(2560.455192, rel=1e-9)
    assert any("not established" in w and "unit_rating_kva" in w for w in r["warnings"])


@pytest.mark.parametrize("bad", [0.0, -1.0, 999.999, math.nan, True, "1250"])
def test_refuses_bad_nameplate_kva(bad):
    # positive and at least unit_rating_kw (1000 kW)
    with pytest.raises((TypeError, ValueError)):
        _run(unit_rating_kva=bad)


def test_derating_basis_is_the_manufacturer_data():
    r = _run()
    assert r["derating_factors"]["combined"] == pytest.approx(0.95 * 0.925)
    assert "manufacturer" in r["edition_basis"]
    assert all("ISO" not in ref for ref in r["references"])


# After-merge read of #8122: a decimal derating loss of exactly 100 % leaves a
# roundoff residual (1 - 0.04 * 24.999999999999996 = 1.1e-16) that passed the
# old ``f <= 0`` guard and gave 9.007e18 rated kW. Loss is compared with 100 %.
TEMP_100 = dict(load_profile_kw=[1000], altitude_m=1000, derate_above_temp_c=25.3,
                temp_derate_pct_per_c=4)
ALT_100 = dict(load_profile_kw=[1000], ambient_temp_c=25, derate_above_altitude_m=971.4,
               altitude_derate_pct_per_100m=3.2)


@pytest.mark.parametrize(
    "kw",
    [
        # 4 x (50.3 - 25.3) = 100 %; 4 x (50.4 - 25.3) = 100.4 %
        {**TEMP_100, "ambient_temp_c": 50.3},
        {**TEMP_100, "ambient_temp_c": 50.4},
        # 3.2 x (4096.4 - 971.4) / 100 = 100 %; 3.2 x (4096.5 - 971.4) / 100 = 100.0032 %
        {**ALT_100, "altitude_m": 4096.4},
        {**ALT_100, "altitude_m": 4096.5},
        # NumPy integer and float rates at the same 100 % boundary
        {**TEMP_100, "ambient_temp_c": 50.3, "temp_derate_pct_per_c": np.int64(4)},
        {**ALT_100, "altitude_m": np.float64(4096.4), "derate_above_altitude_m": np.float64(971.4)},
    ],
)
def test_full_decimal_derating_leaves_no_capacity(kw):
    with pytest.raises(ValueError, match="no capacity"):
        _run(**kw)


def test_derating_just_below_full_loss_keeps_its_factor():
    # 4 x (50.2 - 25.3) = 99.6 %: factor 0.004, 1000 / 0.004 = 250,000 kW, 250 units
    r = _run(**{**TEMP_100, "ambient_temp_c": 50.2})
    assert r["derating_factors"]["temperature"] == pytest.approx(0.004, rel=1e-9)
    assert r["required_rated_kw"] == pytest.approx(250_000.0, rel=1e-9)
    assert r["units_running"] == 250
    # 3.2 x (4096.3 - 971.4) / 100 = 99.9968 %: factor 3.2e-5, 1000 / 3.2e-5 = 31,250,000 kW
    r = _run(**{**ALT_100, "altitude_m": 4096.3})
    assert r["derating_factors"]["altitude"] == pytest.approx(3.2e-5, rel=1e-9)
    assert r["required_rated_kw"] == pytest.approx(31_250_000.0, rel=1e-9)
    assert r["units_running"] == 31_250


@pytest.mark.parametrize(
    "field,bad",
    [
        ("temp_derate_pct_per_c", math.nan),
        ("temp_derate_pct_per_c", True),
        ("temp_derate_pct_per_c", np.bool_(True)),
        ("temp_derate_pct_per_c", np.timedelta64(4, "s")),
        ("temp_derate_pct_per_c", 4 + 0j),
        ("temp_derate_pct_per_c", "4"),
        ("derate_above_altitude_m", math.nan),
        ("derate_above_altitude_m", np.timedelta64(971, "s")),
        ("derate_above_altitude_m", np.ma.masked),
    ],
)
def test_refuses_bad_derating_input(field, bad):
    with pytest.raises((TypeError, ValueError)):
        _run(**{field: bad})
