"""RO stage screen: recovery, concentrate balance, osmotic pressure, NDP (#5826).

Every expected value is worked by hand in the comment beside it.
R T at 25 degC = 8.314462618 * 298.15 = 2478.957 J/mol.
"""

import math

import numpy as np
import pytest

from digitalmodel.process_piping import reverse_osmosis as ro_mod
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
    # 90 % recovery: Cc = 50 (1 - 0.009)/0.1 = 495.5; pi_c = 2*495.5*RT = 24.566 bar > 14 - 0.5
    r = ro_stage(**{**BASE, "permeate_flow_m3_h": 90.0})
    assert r.concentrate_concentration_mol_m3 == pytest.approx(495.5)
    # 991 * 2478.9570295567 = 2,456,646.416 Pa = 24.566464 bar
    assert r.concentrate_osmotic_bar == pytest.approx(24.566464, rel=1e-6)
    # exit: 13.5 - 2*(495.5 - 0.5)*RT = 13.5 - 24.541675 = -11.041675 bar
    assert r.exit_driving_pressure_bar == pytest.approx(-11.041675, rel=1e-6)
    assert r.exit_driving_pressure_bar < 0
    assert r.feasible is False


def test_accepts_numpy_integers():
    args = {**BASE, "feed_flow_m3_h": np.int32(100), "permeate_flow_m3_h": np.int64(75),
            "feed_concentration_mol_m3": np.int32(50), "feed_pressure_bar": np.int32(15)}
    r = ro_stage(**args)
    assert r.net_driving_pressure_bar == pytest.approx(7.864581, rel=1e-6)
    assert isinstance(r.net_driving_pressure_bar, float)


# Full salt passage: Cp = Cc = (5000 - 18*50)/82 = 50 mol/m3, so no osmotic term.
# Flux 18000 L/h / 3000 m2 = 6 LMH.
FULL_PASSAGE = {**BASE, "permeate_flow_m3_h": 18.0, "salt_passage": 1.0,
                "feed_pressure_bar": 0.5, "feed_channel_drop_bar": 0.0}


def test_zero_driving_pressure_is_not_feasible():
    # Hydraulic 0.5 - 0 - 0.5 = 0 and osmotic 0: both margins are exactly zero.
    r = ro_stage(**FULL_PASSAGE)
    assert r.concentrate_concentration_mol_m3 == 50.0
    assert r.exit_driving_pressure_bar == 0.0
    assert r.net_driving_pressure_bar == 0.0
    assert r.feasible is False
    assert r.specific_flux_lmh_bar is None


def test_zero_driving_pressure_with_numpy_integers():
    r = ro_stage(**{**FULL_PASSAGE, "feed_flow_m3_h": np.int64(100), "permeate_flow_m3_h": np.int32(18),
                    "salt_passage": np.int64(1), "feed_concentration_mol_m3": np.int16(50),
                    "feed_channel_drop_bar": np.int8(0)})
    assert r.exit_driving_pressure_bar == 0.0
    assert r.feasible is False
    assert r.specific_flux_lmh_bar is None


def test_hydraulic_roundoff_at_zero_exit_is_not_feasible():
    # Exit (0.4 - 0.1) - 0.3 = 0 on paper; in binary it leaves +5.6e-17.
    # Mid-stage 0.4 - 0.05 - 0.3 = 0.05 bar, so specific flux 6 / 0.05 = 120 LMH/bar.
    r = ro_stage(**{**FULL_PASSAGE, "feed_pressure_bar": 0.4, "feed_channel_drop_bar": 0.1,
                    "permeate_pressure_bar": 0.3})
    assert r.exit_driving_pressure_bar == 0.0
    assert r.feasible is False
    assert r.net_driving_pressure_bar == pytest.approx(0.05, rel=1e-12)
    assert r.specific_flux_lmh_bar == pytest.approx(120.0, rel=1e-12)


@pytest.mark.parametrize(
    "feed_pressure, margin, feasible",
    [
        (0.6, 0.1, True),  # 0.6 - 0.5 = 0.1 bar; specific flux 6 / 0.1 = 60 LMH/bar
        (0.5 + 1e-9, 1e-9, True),  # small but real margin, far above roundoff
        (0.5 - 1e-9, -1e-9, False),
    ],
)
def test_margin_just_either_side_of_zero(feed_pressure, margin, feasible):
    r = ro_stage(**{**FULL_PASSAGE, "feed_pressure_bar": feed_pressure})
    assert r.exit_driving_pressure_bar == pytest.approx(margin, rel=1e-6)
    assert r.net_driving_pressure_bar == pytest.approx(margin, rel=1e-6)
    assert r.feasible is feasible
    if feasible:
        assert r.specific_flux_lmh_bar == pytest.approx(6.0 / margin, rel=1e-6)
    else:
        assert r.specific_flux_lmh_bar is None


def test_ideal_margin_is_not_a_bound_for_strong_brine():
    # 120 g/kg seawater at 20 degC, density 1090.3 kg/m3 (MIT tables, table 21),
    # sea-salt molar mass 31.4038218 g/mol (TEOS-10), i = 1:
    # C = 120 * 1090.3 / 31.4038218 = 4166.2445 mol/m3; feed is a quarter of it at 75 % recovery.
    r = ro_stage(**{**BASE, "temperature_c": 20.0, "salt_passage": 0.0,
                    "feed_concentration_mol_m3": 120 * 1090.3 / 31.4038218 / 4,
                    "van_t_hoff_factor": 1.0, "feed_pressure_bar": 103.5})
    # RT = 8.314462618 * 293.15 = 2437.3847 J/mol; pi_c = 4166.2445 * RT = 101.547407 bar
    assert r.concentrate_osmotic_bar == pytest.approx(101.547407, rel=1e-6)
    # ideal exit margin 103.5 - 1 - 0.5 - 101.547407 = 0.452593 bar, flagged feasible...
    assert r.exit_driving_pressure_bar == pytest.approx(0.452593, rel=1e-6)
    assert r.feasible is True
    # ...but the tabulated 10.557 MPa (table 5) gives 102 - 105.57 = -3.57 bar.
    assert 102.0 - 105.57 < 0
    # So the docs must not promise a bound, and must call feasible an ideal margin.
    doc = ro_mod.__doc__
    assert "upper bound" not in doc
    assert "lower bound" not in doc
    assert "NOT a bound" in doc
    assert "ideal bulk exit margin" in doc


@pytest.mark.parametrize("key", list(BASE))
def test_nan_in_any_input_is_refused(key):
    with pytest.raises(ValueError):
        ro_stage(**{**BASE, key: np.float64("nan")})


@pytest.mark.parametrize("key", list(BASE))
def test_any_missing_input_is_refused(key):
    args = {k: v for k, v in BASE.items() if k != key}
    with pytest.raises(TypeError):
        ro_stage(**args)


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


@pytest.mark.parametrize("feed, permeate", [(9, -2), (0, -0.5)])
def test_negative_absolute_pressure(feed, permeate):
    with pytest.raises(ValueError, match="absolute"):
        ro_stage(**dict(BASE, feed_pressure_bar=feed, permeate_pressure_bar=permeate,
                        feed_channel_drop_bar=1 if feed else 2))
