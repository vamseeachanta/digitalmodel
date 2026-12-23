"""NPSHa and suction margin against hand calculations (#5826, first slice)."""

import math

import pytest

from digitalmodel.process_piping.npsh import check_suction, npsh_available

# Water at 20 degC: rho 998.2 kg/m3, vapour pressure 2339 Pa abs (public
# steam-table value). Open sump at 101325 Pa abs.
WATER = dict(
    surface_pressure_pa_abs=101325.0,
    vapour_pressure_pa_abs=2339.0,
    density_kg_m3=998.2,
)


def test_suction_lift_hand_calc():
    # rho g = 998.2 * 9.80665 = 9788.998 N/m3
    # (101325 - 2339) / 9788.998 = 10.11197 m; - 3.0 lift - 1.2 loss = 5.91197 m
    npsha = npsh_available(**WATER, surface_height_m=-3.0, suction_loss_m=1.2)
    assert npsha == pytest.approx(5.91197, abs=1e-5)


def test_flooded_suction_terms_reported_apart():
    r = check_suction(
        **WATER,
        surface_height_m=2.0,
        suction_loss_m=0.5,
        npshr_m=4.0,
        required_ratio=1.3,
        required_ratio_basis="test: user-supplied ratio",
    )
    # 10.35091 pressure - 0.23894 vapour + 2.0 static - 0.5 loss = 11.61197 m
    assert r.pressure_head_m == pytest.approx(10.35091, abs=1e-5)
    assert r.vapour_head_m == pytest.approx(0.23894, abs=1e-5)
    assert r.npsha_m == pytest.approx(
        r.pressure_head_m - r.vapour_head_m + r.static_head_m - r.loss_head_m
    )
    assert r.npsha_m == pytest.approx(11.61197, abs=1e-5)
    assert r.margin_m == pytest.approx(7.61197, abs=1e-5)
    assert r.margin_ratio == pytest.approx(11.61197 / 4.0, rel=1e-6)
    assert r.acceptable


def test_ratio_just_below_requirement_fails():
    # NPSHa 5.91197 m; NPSHr 4.548 m -> ratio 1.29991 < 1.3
    r = check_suction(
        **WATER,
        surface_height_m=-3.0,
        suction_loss_m=1.2,
        npshr_m=4.548,
        required_ratio=1.3,
        required_ratio_basis="test",
    )
    assert r.margin_ratio < 1.3
    assert r.margin_m > 0
    assert not r.acceptable


def test_negative_npsha_is_reported_not_clipped():
    r = check_suction(
        **WATER,
        surface_height_m=-9.0,
        suction_loss_m=2.0,
        npshr_m=3.0,
        required_ratio=1.1,
        required_ratio_basis="test",
    )
    assert r.npsha_m == pytest.approx(10.11197 - 11.0, abs=1e-5)
    assert not r.acceptable
    assert any("not positive" in n for n in r.notes)


def test_boiling_liquid_has_zero_pressure_term():
    # Saturated liquid in a closed vessel: NPSHa is static head minus loss.
    npsha = npsh_available(
        surface_pressure_pa_abs=2339.0,
        vapour_pressure_pa_abs=2339.0,
        density_kg_m3=998.2,
        surface_height_m=4.0,
        suction_loss_m=0.7,
    )
    assert npsha == pytest.approx(3.3)


@pytest.mark.parametrize(
    "change, match",
    [
        (dict(required_ratio=0.9), "at least 1"),
        (dict(required_ratio_basis=" "), "basis"),
        (dict(npshr_m=0.0), "npshr_m"),
        (dict(vapour_pressure_pa_abs=2.0e5), "boils"),
        (dict(suction_loss_m=-0.1), "suction_loss_m"),
        (dict(surface_height_m=math.nan), "surface_height_m"),
        (dict(density_kg_m3=True), "density_kg_m3"),
    ],
)
def test_invalid_inputs_refused(change, match):
    args = dict(
        **WATER,
        surface_height_m=0.0,
        suction_loss_m=0.0,
        npshr_m=3.0,
        required_ratio=1.2,
        required_ratio_basis="test",
    )
    args.update(change)
    with pytest.raises(ValueError, match=match):
        check_suction(**args)
