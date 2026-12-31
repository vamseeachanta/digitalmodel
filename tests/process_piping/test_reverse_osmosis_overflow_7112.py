"""reverse_osmosis refuses overflow instead of returning inf or a false zero margin (#7112, F3, F4)."""

import pytest

from digitalmodel.process_piping.reverse_osmosis import osmotic_pressure_pa, ro_stage

BASE = dict(feed_flow_m3_h=100.0, permeate_flow_m3_h=40.0, feed_concentration_mol_m3=600.0,
            salt_passage=0.005, van_t_hoff_factor=2.0, temperature_c=25.0,
            feed_pressure_bar=60.0, feed_channel_drop_bar=1.0, permeate_pressure_bar=0.5,
            membrane_area_m2=2000.0)


@pytest.mark.parametrize("key", sorted(BASE))
def test_integer_too_large_for_a_float_is_a_value_error(key):
    # F3: OverflowError: int too large to convert to float.
    with pytest.raises(ValueError, match=key):
        ro_stage(**{**BASE, key: 10**400})


def test_osmotic_pressure_integer_too_large_is_a_value_error():
    with pytest.raises(ValueError, match="concentration_mol_m3"):
        osmotic_pressure_pa(10**400, 2.0, 25.0)


@pytest.mark.parametrize("change", [
    {"feed_concentration_mol_m3": 1e306},  # pi = inf; the margins were reported as 0.0
    {"van_t_hoff_factor": 1e306},
    {"temperature_c": 1e306},
])
def test_osmotic_overflow_is_refused(change):
    # F4: inf osmotic pressures gave net and exit driving pressures of exactly 0.0.
    with pytest.raises(ValueError, match="overflow"):
        ro_stage(**{**BASE, **change})


def test_flux_overflow_is_refused():
    # F4: a 1e-320 m2 membrane gave an infinite flux and feasible=True.
    with pytest.raises(ValueError, match="overflow"):
        ro_stage(**{**BASE, "membrane_area_m2": 1e-320})


def test_osmotic_pressure_overflow_is_refused():
    with pytest.raises(ValueError, match="overflow"):
        osmotic_pressure_pa(1e306, 2.0, 25.0)


def test_ordinary_stage_is_unchanged():
    # Hand values: r = 40/100; Cp = 0.005 x 600 = 3; Cc = 3 + 600 x 0.995 x 100/60 = 998 mol/m3;
    # flux = 40 x 1000 / 2000 = 20 L/(m2 h).
    stage = ro_stage(**BASE)
    assert stage.recovery == pytest.approx(0.4, rel=1e-12)
    assert stage.concentrate_concentration_mol_m3 == pytest.approx(998.0, rel=1e-12)
    assert stage.flux_lmh == pytest.approx(20.0, rel=1e-12)
    assert stage.feasible is True
