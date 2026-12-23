"""RO stage screen: recovery, concentrate balance, osmotic pressure, NDP (#5826).

Every expected value is worked by hand in the comment beside it.
R T at 25 degC = 8.314462618 * 298.15 = 2478.957 J/mol.
"""

import math

import numpy as np
import pytest

from digitalmodel.process_piping.reverse_osmosis import osmotic_pressure_pa, ro_stage

# Brackish NaCl feed, 50 mol/m3 (about 2.9 g/L), ideal van 't Hoff factor 2.
BASE = dict(
    feed_flow_m3_h=100.0,
    permeate_flow_m3_h=75.0,
    feed_concentration_mol_m3=50.0,
    salt_passage=0.01,
    van_t_hoff_factor=2.0,
    temperature_c=25.0,
    feed_pressure_bar=15.0,
    feed_channel_drop_bar=1.0,
    permeate_pressure_bar=0.5,
    membrane_area_m2=3000.0,
)


def test_osmotic_pressure_hand_calculation():
    # pi = i C R T = 2 * 600 * 2478.957 = 2,974,748 Pa (about 29.7 bar, ideal 0.6 M NaCl)
    assert osmotic_pressure_pa(600.0, 2.0, 25.0) == pytest.approx(2_974_748.4, rel=1e-6)


def test_ro_stage_hand_calculation():
    r = ro_stage(**BASE)
    # recovery 75 / 100; concentrate 100 - 75 = 25 m3/h
    assert r.recovery == pytest.approx(0.75)
    assert r.concentrate_flow_m3_h == pytest.approx(25.0)
    # Cp = 0.01 * 50 = 0.5; Cc = 50 (1 - 0.75 * 0.01) / 0.25 = 198.5 mol/m3
    assert r.permeate_concentration_mol_m3 == pytest.approx(0.5)
    assert r.concentrate_concentration_mol_m3 == pytest.approx(198.5)
    assert r.concentration_factor == pytest.approx(3.97)
    # salt balance: 50*100 = 0.5*75 + 198.5*25 = 37.5 + 4962.5
    assert 0.5 * 75 + r.concentrate_concentration_mol_m3 * 25 == pytest.approx(5000.0)
    # pi_f = 2*50*RT = 2.478957 bar; pi_c = 2*198.5*RT = 9.841459 bar; pi_p = 0.024790 bar
    assert r.feed_osmotic_bar == pytest.approx(2.478957, rel=1e-6)
    assert r.concentrate_osmotic_bar == pytest.approx(9.841459, rel=1e-6)
    assert r.permeate_osmotic_bar == pytest.approx(0.0247896, rel=1e-5)
    # NDP = 15 - 1/2 - 0.5 - ((2.478957 + 9.841459)/2 - 0.024790) = 7.864581 bar
    assert r.net_driving_pressure_bar == pytest.approx(7.864581, rel=1e-6)
    # exit: (15 - 1) - 0.5 - (9.841459 - 0.024790) = 3.683330 bar
    assert r.exit_driving_pressure_bar == pytest.approx(3.683330, rel=1e-6)
    # flux 75000 L/h / 3000 m2 = 25 LMH; specific flux 25 / 7.864581 = 3.178809 LMH/bar
    assert r.flux_lmh == pytest.approx(25.0)
    assert r.specific_flux_lmh_bar == pytest.approx(3.178809, rel=1e-6)
    assert r.feasible is True


def test_recovery_beyond_osmotic_limit_is_flagged_not_hidden():
    # 90 % recovery: Cc = 50 (1 - 0.009)/0.1 = 495.5; pi_c = 2*495.5*RT = 24.567 bar > 14 - 0.5
    r = ro_stage(**{**BASE, "permeate_flow_m3_h": 90.0})
    assert r.concentrate_concentration_mol_m3 == pytest.approx(495.5)
    assert r.exit_driving_pressure_bar < 0
    assert r.feasible is False


def test_accepts_numpy_integers():
    args = {**BASE, "feed_flow_m3_h": np.int32(100), "permeate_flow_m3_h": np.int64(75),
            "feed_concentration_mol_m3": np.int32(50), "feed_pressure_bar": np.int32(15)}
    r = ro_stage(**args)
    assert r.net_driving_pressure_bar == pytest.approx(7.864581, rel=1e-6)
    assert isinstance(r.net_driving_pressure_bar, float)


@pytest.mark.parametrize(
    "key, value",
    [
        ("feed_flow_m3_h", math.nan),
        ("feed_concentration_mol_m3", None),
        ("permeate_flow_m3_h", 100.0),  # recovery 1: no concentrate
        ("permeate_flow_m3_h", 0.0),
        ("salt_passage", 1.5),
        ("salt_passage", -0.1),
        ("van_t_hoff_factor", 0.0),
        ("temperature_c", -300.0),  # below absolute zero
        ("feed_channel_drop_bar", -1.0),
        ("membrane_area_m2", math.inf),
        ("feed_pressure_bar", True),
        ("feed_pressure_bar", "15"),
    ],
)
def test_bad_inputs_are_refused(key, value):
    with pytest.raises(ValueError):
        ro_stage(**{**BASE, key: value})


def test_every_input_is_required():
    args = dict(BASE)
    del args["salt_passage"]
    with pytest.raises(TypeError):
        ro_stage(**args)
