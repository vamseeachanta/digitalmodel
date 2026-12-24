"""Semisubmersible heave period, cancellation period and RAO estimate (#5465, PRO-136).

The four-column case uses invented proportions (the example of semisub_stability, #5464). The diffraction
reference is the OrcaWave L02 OC4 semi-sub result in tests/fixtures/solver; OC4 geometry,
mass and hydrostatic stiffness come from the L02 OrcaFlex model in docs/domains/orcaflex.
"""

import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.naval_architecture.semisub_heave import (
    HeaveInput, Member, heave_force_per_amplitude, heave_screen, members_from_semi)

RHO, G = 1.025, 9.80665
ROOT = Path(__file__).resolve().parents[2]


class _Semi:
    """Ring pontoon 72 x 72 m, 12 m wide, 8 m high; four 12 x 12 m columns at 60 m spacing to
    36 m; draft 20 m. Same box layout as semisub_stability.SemiInput.boxes()."""

    draft_m = 20.0

    @staticmethod
    def boxes():
        out = [((-36.0, 36.0), (y - 6.0, y + 6.0), (0.0, 8.0)) for y in (-30.0, 30.0)]
        out += [((x - 6.0, x + 6.0), (-24.0, 24.0), (0.0, 8.0)) for x in (-30.0, 30.0)]
        out += [((x - 6.0, x + 6.0), (y - 6.0, y + 6.0), (8.0, 36.0))
                for x in (-30.0, 30.0) for y in (-30.0, 30.0)]
        return out


def _four_column(**kw):
    base = dict(members=members_from_semi(_Semi()), mass_t=30_700.8, added_mass_t=12_000.0)
    base.update(kw)
    return HeaveInput(**base)


def test_natural_period_and_long_wave_force_by_hand():
    inp = _four_column(damping_kn_s_m=500.0)
    r = heave_screen(inp)
    aw = 4 * 144.0
    assert r.waterplane_area_m2 == pytest.approx(aw, rel=1e-12)
    assert r.stiffness_kn_m == pytest.approx(RHO * G * aw, rel=1e-12)  # 5,789.9 kN/m
    tn = 2 * math.pi * math.sqrt((30_700.8 + 12_000.0) / (RHO * G * aw))
    assert r.natural_period_s == pytest.approx(tn, rel=1e-12)  # 17.05 s
    # Very long waves: the excitation is the hydrostatic rho g A_w.
    f = heave_force_per_amplitude(inp, 2 * math.pi / 2000.0)
    assert abs(f) == pytest.approx(RHO * G * aw, rel=1e-4)
    assert len(r.rao_m_m) == len(r.periods_s) == 51 and r.periods_s[0] == 5.0
    assert r.periods_s[-1] == 30.0
    assert "no class" not in r.method and "not a diffraction analysis" in r.limits[0]


def test_cancellation_period_closed_form():
    """One 12 m column on a 24 m plate (OC4 proportions), no added mass, deep water:
    the forces cancel where 452.4 e^{-20k} = (452.4 - 113.1) e^{-14k},
    k = ln(4/3) / 6 = 0.047947 1/m, T = 2 pi / sqrt(g k) = 9.163 s."""
    inp = HeaveInput(members=(Member("column", 0, 0, -14.0, 10.0, diameter_m=12.0),
                              Member("plate", 0, 0, -20.0, -14.0, diameter_m=24.0)),
                     mass_t=5000.0, added_mass_t=0.0, damping_kn_s_m=100.0)
    k = math.log(4.0 / 3.0) / 6.0
    t = 2 * math.pi / math.sqrt(G * k)
    assert t == pytest.approx(9.163, abs=1e-3)
    assert heave_screen(inp).cancellation_period_s == pytest.approx(t, rel=1e-6)


def test_no_damping_gives_no_value_near_resonance():
    r = heave_screen(_four_column())
    for t, v in zip(r.periods_s, r.rao_m_m):
        if abs(t - r.natural_period_s) <= 0.15 * r.natural_period_s:
            assert v is None
        else:
            assert v is not None and v >= 0.0
    assert "no damping given" in r.notes[0]


def test_coefficient_path_by_hand_and_source_required():
    inp = _four_column(added_mass_t=None, pontoon_added_mass_coefficient=1.0,
                       coefficient_source="invented for this test")
    r = heave_screen(inp)
    # a33 = C_a rho (pi/4) b^2 L: two 12 x 72 m and two 12 x 48 m pontoon boxes.
    a33 = RHO * math.pi / 4 * 12.0**2 * (2 * 72.0 + 2 * 48.0)
    assert r.added_mass_t == pytest.approx(a33, rel=1e-12)
    assert "invented for this test" in r.notes[-1]
    with pytest.raises(ValueError, match="missing input: coefficient_source"):
        _four_column(added_mass_t=None, pontoon_added_mass_coefficient=1.0)


@pytest.mark.parametrize("data, name", [
    ({"mass_t": 1.0}, "members"),
    ({"members": [{"name": "c", "x_m": 0, "y_m": 0, "z_bottom_m": -10, "z_top_m": 5,
                   "diameter_m": 10}]}, "mass_t"),
])
def test_missing_input_is_refused_by_name(data, name):
    with pytest.raises(ValueError, match=f"missing input: {name}"):
        HeaveInput.from_dict(data)


def _oc4():
    openpyxl = pytest.importorskip("openpyxl")
    wb = openpyxl.load_workbook(ROOT / "tests/fixtures/solver/L02_OC4_semi_sub.xlsx",
                                read_only=True, data_only=True)
    rao = list(wb["RAOs"].iter_rows(values_only=True))
    am = list(wb["AddedMass"].iter_rows(values_only=True))
    dp = list(wb["Damping"].iter_rows(values_only=True))
    heave = rao[0].index("Heave_Mag_H0.0")
    reference = {"periods_s": [r[1] for r in rao[1:]], "rao_m_m": [r[heave] for r in rao[1:]]}
    a33 = {r[1]: r[am[0].index("Heave_Heave")] for r in am[1:]}
    b33 = {r[1]: r[dp[0].index("Heave_Heave")] for r in dp[1:]}
    # L02 OrcaFlex model: upper columns D 12 m from -14 m, base columns D 24 m from -20 to
    # -14 m at (14.43, +/-25) and (-28.87, 0); main column D 6.5 m from -20 m; 14,072.718 t.
    members = []
    for i, (x, y) in enumerate(((14.43, -25.0), (-28.87, 0.0), (14.43, 25.0))):
        members += [Member(f"upper {i}", x, y, -14.0, 12.0, diameter_m=12.0),
                    Member(f"base {i}", x, y, -20.0, -14.0, diameter_m=24.0)]
    members.append(Member("main", 0.0, 0.0, -20.0, 10.0, diameter_m=6.5))
    return members, reference, a33, b33


def test_oc4_against_the_orcawave_diffraction_result():
    members, reference, a33, b33 = _oc4()
    periods = np.array(sorted(b33))
    base = dict(members=tuple(members), mass_t=14_072.718, water_depth_m=200.0,
                added_mass_t=a33[30])  # diffraction A33 at 30 s, 14,772 t
    r0 = heave_screen(HeaveInput(**base), reference=reference)
    # Stiffness rho g A_w = 3,744 kN/m against 3,717 kN/m in the L02 model (braces left out).
    assert r0.stiffness_kn_m == pytest.approx(3717.08, rel=0.01)
    assert r0.natural_period_s == pytest.approx(17.44, abs=0.01)
    # The diffraction heave damping is least (0.42 kN s/m) at 15 s; the in-phase force
    # cancels at 15.27 s. Independent disk quadrature and pressure gradient
    # calculation in docs/audits/platform-engines-independent-check-2026-12.md.
    assert min(b33, key=b33.get) == 15
    assert r0.cancellation_period_s == pytest.approx(15.27080246, abs=1e-7)

    damping = float(np.interp(r0.natural_period_s, periods, [b33[t] for t in periods]))
    r = heave_screen(HeaveInput(**base, damping_kn_s_m=damping), reference=reference)
    c = r.comparison
    assert c.band_periods_s == pytest.approx(
        (13, 13.5, 14, 14.5, 15, 15.27080246, 15.5, 16, 16.5, 17), abs=1e-7)
    assert c.band_estimate == pytest.approx(
        (0.26468226, 0.24254592, 0.20490109, 0.14509510, 0.05083522,
         0.02260655, 0.10310123, 0.37709266, 0.96048145, 2.90363587), abs=1e-7)
    assert c.band_max_difference == pytest.approx(1.99810865, abs=1e-7)
    assert c.cancellation_reference == pytest.approx(0.34804142, abs=1e-7)
    assert c.resonance_reference == pytest.approx(1.1617, abs=1e-4)
    assert c.resonance_estimate == pytest.approx(203.00294450, abs=1e-6)
    # More than 20 % between 13 and 17 s: the RAO is refused, the periods stand.
    assert r.rao_m_m is None and "refused" in r.refused
    assert r.natural_period_s == r0.natural_period_s


def test_review_notes_duplicate_names_sparse_reference_and_deep_water():
    """Codex review of #5475."""
    with pytest.raises(ValueError, match="member names must be unique"):
        HeaveInput(members=(Member("p", 0, 0, -20, 5, diameter_m=10),
                            Member("p", 10, 0, -20, -10, diameter_m=10)),
                   mass_t=100.0, added_mass_t=10.0)
    inp = _four_column(damping_kn_s_m=500.0)
    # A reference with no sample inside 13-17 s is compared on a 1 s grid, not skipped.
    r = heave_screen(inp, reference={"periods_s": [12.0, 18.0], "rao_m_m": [100.0, 100.0]})
    assert r.comparison.band_periods_s == tuple(sorted([*np.arange(13, 17.5, 0.5),
                                                       r.cancellation_period_s]))
    assert r.rao_m_m is None and "differs" in r.refused
    # A reference that does not reach the band refuses the RAO.
    r = heave_screen(inp, reference={"periods_s": [5.0, 10.0], "rao_m_m": [0.1, 0.2]})
    assert r.rao_m_m is None and "does not cover" in r.refused
    # 5,000 m depth at 5 s: no overflow, and equal to deep water.
    deep = heave_screen(_four_column(damping_kn_s_m=500.0, water_depth_m=math.inf))
    finite = heave_screen(_four_column(damping_kn_s_m=500.0, water_depth_m=5000.0))
    assert finite.rao_m_m[0] == pytest.approx(deep.rao_m_m[0], rel=1e-9)


def test_added_mass_with_no_submerged_member_is_refused_by_name():
    """PRO-163 (#5484): the added mass is shared among the fully submerged members. With
    none it was dropped without a message and the natural period read short."""
    spar = (Member("column", 0.0, 0.0, -120.0, 10.0, diameter_m=20.0),)
    with pytest.raises(ValueError, match="added_mass_t: no member is fully submerged"):
        HeaveInput(members=spar, mass_t=40_000.0, added_mass_t=5_000.0)
    with pytest.raises(ValueError, match="added_mass_t: no member is fully submerged"):
        HeaveInput.from_dict({"mass_t": 40_000.0, "added_mass_t": 5_000.0, "members": [
            {"name": "column", "x_m": 0.0, "y_m": 0.0, "z_bottom_m": -120.0, "z_top_m": 10.0,
             "diameter_m": 20.0}]})
    # Zero added mass says the same as no submerged member and is kept.
    r = heave_screen(HeaveInput(members=spar, mass_t=40_000.0, added_mass_t=0.0))
    assert r.added_mass_t == 0.0
    assert r.natural_period_s == pytest.approx(
        2 * math.pi * math.sqrt(40_000.0 / (RHO * G * math.pi * 100.0)), rel=1e-12)


def _twin_pontoon(extra=(), column_bottom_m=-12.0):
    """Issue #6438 hull: four 12 m columns on two 80 x 12 m pontoons, draught 20 m."""
    members = [Member(f"pontoon {y:+.0f}", 0.0, y, -20.0, -12.0, length_m=80.0, width_m=12.0)
               for y in (-30.0, 30.0)]
    members += [Member(f"column {x:+.0f} {y:+.0f}", x, y, column_bottom_m, 10.0, diameter_m=12.0)
                for x in (-30.0, 30.0) for y in (-30.0, 30.0)]
    return HeaveInput(members=(*members, *extra), mass_t=20_000.0,
                      pontoon_added_mass_coefficient=1.5, coefficient_source="test value")


def test_overlapping_members_are_refused_by_name():
    """#6438: overlapping volumes counted the shared waterplane, faces and added mass twice."""
    r = heave_screen(_twin_pontoon())  # columns stand on the pontoons: a shared face only
    assert r.waterplane_area_m2 == pytest.approx(4 * math.pi * 36.0, rel=1e-12)  # 452.39 m2
    a33 = 2 * 1.5 * RHO * math.pi / 4 * 12.0 ** 2 * 80.0  # 27,821 t
    tn = 2 * math.pi * math.sqrt((20_000.0 + a33) / (RHO * G * 4 * math.pi * 36.0))
    assert r.natural_period_s == pytest.approx(tn, rel=1e-12)  # 20.38 s
    # A fifth column copied onto the first (452.39 -> 565.49 m2 and 20.38 -> 18.22 s before).
    copy = Member("column copy", -30.0, -30.0, -12.0, 10.0, diameter_m=12.0)
    with pytest.raises(ValueError, match=r"'column -30 -30' and 'column copy' overlap"):
        _twin_pontoon(extra=(copy,))
    # A column modelled from -18 m through the pontoon (-20 to -12 m).
    with pytest.raises(ValueError, match=r"'pontoon -30' and 'column -30 -30' overlap"):
        _twin_pontoon(column_bottom_m=-18.0)


@pytest.mark.parametrize("a, b, overlap", [
    # rectangle and rectangle: side by side (shared face), then 1 m into each other
    (dict(x_m=0, length_m=10, width_m=4), dict(x_m=10, length_m=10, width_m=4), False),
    (dict(x_m=0, length_m=10, width_m=4), dict(x_m=9, length_m=10, width_m=4), True),
    # circle and circle: tangent, then overlapping
    (dict(x_m=0, diameter_m=10), dict(x_m=10, diameter_m=10), False),
    (dict(x_m=0, diameter_m=10), dict(x_m=9.5, diameter_m=10), True),
    # circle and rectangle: near the corner, outside (7.07 m > 7 m) and inside (5.66 m < 7 m)
    (dict(x_m=0, diameter_m=14), dict(x_m=10, y_m=10, length_m=10, width_m=10), False),
    (dict(x_m=0, diameter_m=14), dict(x_m=9, y_m=9, length_m=10, width_m=10), True),
    # one inside the other in plan
    (dict(x_m=0, length_m=40, width_m=40), dict(x_m=np.int32(3), diameter_m=2), True),
])
def test_plan_overlap_by_shape(a, b, overlap):
    a, b = {"y_m": 0, **a}, {"y_m": 0, **b}
    one = Member("a", z_bottom_m=-20, z_top_m=5, **a)
    two = Member("b", z_bottom_m=-20, z_top_m=5, **b)
    if overlap:
        with pytest.raises(ValueError, match="'a' and 'b' overlap"):
            HeaveInput(members=(one, two), mass_t=100.0, added_mass_t=0.0)
    else:
        HeaveInput(members=(one, two), mass_t=100.0, added_mass_t=0.0)
    # Stacked (b above a, one shared face) is accepted whatever the plan.
    low = Member("a", z_bottom_m=-20, z_top_m=-10, **a)
    high = Member("b", z_bottom_m=-10, z_top_m=5, **b)
    HeaveInput(members=(low, high), mass_t=100.0, added_mass_t=0.0)


@pytest.mark.parametrize("value", [True, np.bool_(False), "12", math.nan, None])
def test_member_numbers_refuse_bool_text_nan_and_none(value):
    with pytest.raises(ValueError, match="x_m"):
        Member("a", value, 0.0, -20.0, 5.0, diameter_m=10.0)
