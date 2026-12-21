"""Scalar SCR checks with synthetic stress units."""

from digitalmodel.subsea.catenary_riser import scr_fatigue as scr


def test_scr_screens():
    assert scr.keulegan_carpenter_number(1, 3, 0.5) == 6
    assert scr.soil_interaction_fatigue_factor(5) == 1.125
    # Range 4 gives 640/4³ = 10 cycles. Two cycles at KC 10 use 1/5.
    assert scr.scr_sn_fatigue_life(2, 640, 3) == 10
    assert scr.fatigue_damage_tdz([4], [2], [10], 640, 3) == 0.2
    assert scr.allen_viv_amplitude_ratio(6) == 0.4
    assert scr.brooks_viv_screening(4) == (False, 0)
    assert scr.brooks_viv_screening(6) == (True, 0.9)
