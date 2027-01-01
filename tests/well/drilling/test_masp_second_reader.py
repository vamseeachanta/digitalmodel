"""Second reader of the static MASP screen (aceengineer-website#835).

The reference below is written from the ``digitalmodel.well.drilling.masp``
module docstring only. It takes a different route from the engine: it builds
each case as a stack of fluid segments and walks up from the pore pressure at
TD, subtracting one hydrostatic head per segment. Volumes are worked in cubic
inches and converted with 1 bbl = 42 US gal x 231 in^3 = 9702 in^3, not the
engine's 5.615 ft^3. Tolerances were set before the first run.
"""

import math
import random

import pytest

from digitalmodel.well.drilling.masp import masp_screen

G = 0.052  # psi/ft/ppg, as the module docstring states
IN3_PER_BBL = 42 * 231  # US barrel, exact
# The engine's 5.615 ft^3/bbl is 9702.72 in^3, 7.4e-5 above the exact barrel.
VOLUME_REL = 1e-4
PRESSURE_ABS = 1e-6  # psi


def _walk_up(p_bottom, segments):
    """Pressure at the top of a stack of (length_ft, density_ppg) segments, listed bottom first."""
    p = p_bottom
    for length, rho in segments:
        p -= G * rho * length
    return p


def _annulus_bbl(d_h, d_p, length_ft):
    area_in2 = math.pi * (d_h**2 - d_p**2) / 4.0
    return area_in2 * length_ft * 12.0 / IN3_PER_BBL


def reference(a):
    td, wd = a["TD"], a["WD"]
    z_ml = wd + a.get("air_gap_ft", 0.0)
    mw, rho_i, h = a["MW"], a.get("rho_i", 3.0), a["h_i"]
    ob, f = a.get("dMW_ob", 0.0), a.get("f_hc", 0.33)
    p_app = a.get("P_app", 0.0)
    p_bh = G * (mw - ob) * td
    balance = _walk_up(p_bh, [(h, rho_i), (td - h, mw)])
    shut_in = balance + p_app
    inside_ml = _walk_up(p_bh, [(h, rho_i), (td - h - z_ml, mw)]) + p_app
    mudline = inside_ml - G * a.get("rho_sw", 8.5) * wd
    partial = _walk_up(p_bh, [((1 - f) * td, mw), (f * td, rho_i)])
    full = _walk_up(p_bh, [(td, rho_i)])
    fracture = G * (a["FG"] + a.get("dFG", 0.0)) * a["D_shoe"]
    shoe = fracture - G * mw * a["D_shoe"]
    cases = {
        "influx_shut_in": shut_in,
        "partial_evacuation": partial,
        "full_evacuation": full,
    }
    governing = max(cases, key=cases.get)
    return dict(
        bottom_hole_psi=p_bh,
        shut_in_surface_psi=shut_in,
        mud_column_holds_well=balance < 0,
        mudline_differential_psi=mudline,
        masp_partial_psi=partial,
        masp_full_psi=full,
        masp_shoe_psi=shoe,
        shoe_broken_down=mw > a["FG"],
        influx_volume_bbl=_annulus_bbl(a["D_h"], a["D_p"], h),
        annulus_below_mudline_bbl=_annulus_bbl(a["D_h"], a["D_p"], td - z_ml),
        masp_psi=cases[governing],
        governing_case=governing,
    )


def _compare(args):
    got = masp_screen(**args)
    ref = reference(args)
    for key, want in ref.items():
        value = getattr(got, key)
        if isinstance(want, (bool, str)):
            assert value == want, key
        elif key.endswith("_bbl"):
            assert value == pytest.approx(want, rel=VOLUME_REL), key
        else:
            assert value == pytest.approx(want, abs=PRESSURE_ABS), key


# The Deckhand tool example (aceengineer-website#835, website parity case 1; made up).
TOOL_EXAMPLE = dict(
    WD=5000,
    air_gap_ft=0,
    TD=20000,
    D_shoe=15000,
    MW=14,
    FG=15,
    h_i=1000,
    rho_i=3,
    rho_sw=8.5,
    dMW_ob=0.5,
    dFG=0,
    f_hc=0.33,
    P_app=0,
    D_h=12.25,
    D_p=5,
)


def test_tool_example_by_hand():
    got = masp_screen(**TOOL_EXAMPLE)
    # P_bh = 0.052 x 13.5 x 20000; shut in = 0.052 x ((14 - 3) x 1000 - 0.5 x 20000)
    assert got.bottom_hole_psi == pytest.approx(14040.0, abs=PRESSURE_ABS)
    assert got.shut_in_surface_psi == pytest.approx(52.0, abs=PRESSURE_ABS)
    # inside at the mudline 14040 - 156 - 0.052 x 14 x 14000 = 3692; outside 0.052 x 8.5 x 5000 = 2210
    assert got.mudline_differential_psi == pytest.approx(1482.0, abs=PRESSURE_ABS)
    # 14040 - 0.052 x 20000 x (0.33 x 3 + 0.67 x 14)
    assert got.masp_partial_psi == pytest.approx(3255.2, abs=PRESSURE_ABS)
    assert got.masp_full_psi == pytest.approx(10920.0, abs=PRESSURE_ABS)
    assert got.masp_shoe_psi == pytest.approx(
        780.0, abs=PRESSURE_ABS
    )  # 0.052 x 15000 x 1
    assert got.governing_case == "full_evacuation"
    assert got.mud_column_holds_well is False
    # (12.25^2 - 5^2) pi / 4 = 98.2239 in^2; x 1000 ft x 12 / 9702 in^3 = 121.489 bbl (exact barrel)
    assert got.influx_volume_bbl == pytest.approx(121.489, rel=VOLUME_REL)
    _compare(TOOL_EXAMPLE)


def _random_case(rng):
    wd = rng.uniform(100, 8000)
    gap = rng.choice([0.0, rng.uniform(30, 120)])
    td = wd + gap + rng.uniform(2000, 25000)
    mw = rng.uniform(8.6, 18.0)
    d_h = rng.uniform(6.0, 17.5)
    return dict(
        WD=wd,
        air_gap_ft=gap,
        TD=td,
        D_shoe=rng.uniform(wd + gap + 1, td),
        MW=mw,
        FG=mw + rng.uniform(-1.0, 3.0),
        h_i=rng.uniform(0, td - wd - gap),
        rho_i=rng.uniform(1.0, 8.0),
        rho_sw=rng.uniform(8.4, 8.7),
        dMW_ob=rng.uniform(0, 1.0),
        dFG=rng.uniform(-1.0, 1.0),
        f_hc=rng.uniform(0, 1),
        P_app=rng.choice([0.0, rng.uniform(-500, 3000)]),
        D_h=d_h,
        D_p=rng.uniform(0, d_h * 0.8),
    )


@pytest.mark.parametrize("seed", range(5))
def test_seeded_wells_agree_with_the_segment_walk(seed):
    rng = random.Random(seed)
    for _ in range(60):
        _compare(_random_case(rng))


def test_applied_pressure_can_make_the_shut_in_case_govern():
    args = dict(TOOL_EXAMPLE, P_app=11000)
    assert reference(args)["governing_case"] == "influx_shut_in"
    _compare(args)


def test_air_gap_moves_only_the_mudline_terms():
    base, gapped = reference(TOOL_EXAMPLE), reference(dict(TOOL_EXAMPLE, air_gap_ft=80))
    assert gapped["mudline_differential_psi"] - base[
        "mudline_differential_psi"
    ] == pytest.approx(G * 14 * 80)
    assert gapped["masp_psi"] == base["masp_psi"]
    _compare(dict(TOOL_EXAMPLE, air_gap_ft=80))


def test_exact_balance_does_not_count_as_holding():
    # (13 - 3) x 1000 - 0.5 x 20000 = 0: the influx just balances, so the mud column does not hold it.
    args = dict(TOOL_EXAMPLE, MW=13)
    assert reference(args)["shut_in_surface_psi"] == pytest.approx(
        0.0, abs=PRESSURE_ABS
    )
    assert masp_screen(**args).mud_column_holds_well is False
