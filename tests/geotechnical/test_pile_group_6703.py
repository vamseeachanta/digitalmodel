"""#6703: axial resistance of a pile group, FHWA-NHI-16-009 (2016) Sec. 7.2.2.

Expected values are worked by hand from Eqs. 7-35 to 7-37 and Sec. 7.2.2.2
items 1-3; the inputs are synthetic.
"""
import datetime
import math

import numpy as np
import pytest

from digitalmodel.geotechnical import geotechbench as gtb
from digitalmodel.geotechnical import pile_group as pg

CLAY_3X3 = dict(n_rows=3, n_columns=3, spacing_m=1.0, pile_diameter_m=0.4,
                single_pile_kn=500.0, soil="clay", embedded_length_m=15.0,
                su_shaft_kpa=40.0, su_base_kpa=60.0, cap_in_contact=False)


def test_clay_3x3_efficiency_governs_and_nc_is_capped_at_9():
    r = pg.pile_group_capacity(**CLAY_3X3)
    # s/D = 2.5 -> eta = 0.65; 0.65 * 9 * 500 = 2925 kN.
    assert r.efficiency == pytest.approx(0.65, rel=1e-12)
    assert r.efficiency_kn == pytest.approx(2925.0, rel=1e-12)
    # B = Z = 2 * 1.0 + 0.4 = 2.4 m; Nc = 5 * 2.25 * 1.2 = 13.5 -> 9;
    # 2 * 15 * 4.8 * 40 + 2.4 * 2.4 * 60 * 9 = 5760 + 3110.4 = 8870.4 kN.
    assert r.block_kn == pytest.approx(8870.4, rel=1e-12)
    assert (r.total_kn, r.governing, r.n_piles) == (pytest.approx(2925.0), "efficiency", 9)


def test_clay_10x10_block_governs_with_uncapped_nc():
    r = pg.pile_group_capacity(10, 10, 0.75, 0.3, 200.0, "clay", embedded_length_m=10.0,
                               su_shaft_kpa=20.0, su_base_kpa=20.0, cap_in_contact=True)
    # Cap in contact -> eta = 1, 100 * 200 = 20000 kN. B = Z = 9 * 0.75 + 0.3 = 7.05 m;
    # Nc = 5 (1 + 10 / 35.25)(1 + 0.2) = 7.70213; block = 5640 + 49.7025 * 20 * Nc.
    nc = 5.0 * (1.0 + 10.0 / 35.25) * 1.2
    assert nc == pytest.approx(7.70213, rel=1e-5)
    assert r.efficiency_kn == pytest.approx(20000.0, rel=1e-12)
    assert r.block_kn == pytest.approx(5640.0 + 994.05 * nc, rel=1e-12)
    assert r.total_kn == pytest.approx(13296.3, rel=1e-5) and r.governing == "block"


@pytest.mark.parametrize("s_over_d, su, cap, eta", [
    (2.5, 40.0, False, 0.65), (4.25, 40.0, False, 0.825), (6.0, 40.0, False, 1.0),
    (8.0, 40.0, False, 1.0), (3.0, 40.0, True, 1.0), (3.0, 95.77, False, 1.0),
])
def test_clay_efficiency_rule(s_over_d, su, cap, eta):
    assert pg.clay_group_efficiency(s_over_d * 0.4, 0.4, su, cap) == pytest.approx(eta, rel=1e-12)


def test_sand_group_is_sum_of_single_piles():
    r = pg.pile_group_capacity(2, 3, 1.2, 0.4, 1000.0, "sand")
    assert (r.total_kn, r.efficiency, r.block_kn, r.governing) == (6000.0, 1.0, None, "sum")


def test_numpy_scalars_are_accepted():
    args = dict(CLAY_3X3, n_rows=np.int32(3), n_columns=np.int64(3), spacing_m=np.float32(1.0),
                single_pile_kn=np.int32(500), cap_in_contact=np.bool_(False))
    assert pg.pile_group_capacity(**args).total_kn == pytest.approx(2925.0, rel=1e-6)


BAD = [float("nan"), math.inf, None, True, np.bool_(True), np.ma.masked, 1 + 2j, "3",
       datetime.timedelta(1), datetime.datetime(2026, 1, 1), 0.0, -1.0]


@pytest.mark.parametrize("name", ["n_rows", "n_columns", "spacing_m", "pile_diameter_m",
                                  "single_pile_kn", "embedded_length_m", "su_shaft_kpa",
                                  "su_base_kpa"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_bad_inputs_are_refused(name, bad):
    with pytest.raises((TypeError, ValueError), match=name):
        pg.pile_group_capacity(**dict(CLAY_3X3, **{name: bad}))


@pytest.mark.parametrize("name, value", [("n_rows", 2.5), ("n_columns", np.float64(0.5)),
                                         ("spacing_m", 0.39), ("spacing_m", 0.99)])
def test_fractional_counts_and_spacing_outside_the_rule_are_refused(name, value):
    with pytest.raises(ValueError, match=name):
        pg.pile_group_capacity(**dict(CLAY_3X3, **{name: value}))


@pytest.mark.parametrize("bad", [None, 0, "no", np.ma.masked, float("nan")], ids=repr)
def test_cap_contact_must_be_boolean(bad):
    with pytest.raises((TypeError, ValueError), match="cap_in_contact"):
        pg.pile_group_capacity(**dict(CLAY_3X3, cap_in_contact=bad))


@pytest.mark.parametrize("bad", ["silt", "", None, True, 1], ids=repr)
def test_unknown_soil_is_refused(bad):
    with pytest.raises((TypeError, ValueError), match="soil"):
        pg.pile_group_capacity(**dict(CLAY_3X3, soil=bad))


def test_clay_inputs_given_for_sand_are_refused():
    with pytest.raises(ValueError, match="su_shaft_kpa"):
        pg.pile_group_capacity(2, 3, 1.2, 0.4, 1000.0, "sand", su_shaft_kpa=40.0)


def test_benchmark_coverage_names_the_tool():
    assert gtb.COVERAGE["pile_group"].startswith("pile_group.block_failure_kn")


# Round 2 review points.
def test_block_does_not_depend_on_which_side_is_rows():
    # 2 x 10 at s = 1.0, d = 0.4, D = 4, su1 = su2 = 20, cap in contact (eta = 1).
    # B = 1.4 (short side), Z = 9.4; Nc = 5 (1 + 4/7)(1 + 1.4/47) = 8.091185;
    # block = 2 * 4 * 10.8 * 20 + 1.4 * 9.4 * 20 * Nc = 1728 + 2129.60 = 3857.60 kN.
    args = dict(spacing_m=1.0, pile_diameter_m=0.4, single_pile_kn=250.0, soil="clay",
                embedded_length_m=4.0, su_shaft_kpa=20.0, su_base_kpa=20.0, cap_in_contact=True)
    a = pg.pile_group_capacity(2, 10, **args)
    b = pg.pile_group_capacity(10, 2, **args)
    nc = 5.0 * (1.0 + 4.0 / 7.0) * (1.0 + 1.4 / 47.0)
    assert a.block_kn == pytest.approx(1728.0 + 13.16 * 20.0 * nc, rel=1e-12)
    assert a.total_kn == pytest.approx(3857.60, abs=0.01) and a.governing == "block"
    assert a.block_kn == pytest.approx(b.block_kn, rel=1e-15)
    assert pg.block_failure_kn(4.0, 9.4, 1.4, 20.0, 20.0) == pg.block_failure_kn(4.0, 1.4, 9.4, 20.0, 20.0)


@pytest.mark.parametrize("d, s", [(0.23, 0.575), (0.276, 0.69), (0.235, 2.5 * 0.235)])
def test_spacing_exactly_on_the_lower_end_is_accepted(d, s):
    assert pg.clay_group_efficiency(s, d, 40.0, False) == 0.65


def test_spacing_clearly_below_the_lower_end_is_refused():
    with pytest.raises(ValueError, match="2.5 pile diameters"):
        pg.clay_group_efficiency(0.4 * 2.4999, 0.4, 40.0, False)


@pytest.mark.parametrize("soil, extra", [("clay", dict(embedded_length_m=15.0, su_shaft_kpa=40.0,
                                                       su_base_kpa=60.0, cap_in_contact=False)),
                                         ("sand", {})])
def test_one_pile_is_not_a_group(soil, extra):
    with pytest.raises(ValueError, match="at least 2"):
        pg.pile_group_capacity(1, 1, 1.0, 0.4, 100.0, soil, **extra)
    assert pg.pile_group_capacity(1, 2, 1.0, 0.4, 100.0, soil, **extra).n_piles == 2
