"""Free-surface inertia that varies with fill level in ``ballast_list_trim`` (#7720).

Comparator, written here independently of the module: a V-section (wedge) tank
with its apex at the bottom, length l = 20 m, breadth at the top b_t = 10 m and
depth 5 m (assumed inputs, no published case). At volume fill fraction f the
free surface has breadth b = b_t sqrt(f) and length l, so

* transverse second moment i_T(f) = l b^3 / 12 = l b_t^3 f^1.5 / 12;
* longitudinal second moment i_L(f) = b l^3 / 12 = b_t sqrt(f) l^3 / 12.

The table gives these at f = 0, 0.25, 0.5, 0.75 and 1. At a table row the
correction rho i / D1 must use the row value; between rows the module
interpolates linearly, and the closed form gives the spread of that estimate.
Box-barge hydrostatics as in test_floater_list_trim_7720.py.
"""

import json
import math

import pytest

from digitalmodel.process_piping.floater_screen import ballast_list_trim

RHO = 1.025
L, B, T = 100.0, 20.0, 5.0
DISP = L * B * T * RHO
KG = 6.0
KM_T = T / 2 + B**2 / (12 * T)
MCT = DISP * (T / 2 + L**2 / (12 * T) - KG) / L
HYDRO = dict(displacement_t=DISP, kg_m=KG, tcg_m=0.0, km_t_m=KM_T, lcf_m=50.0,
             mct_t_m_per_m=MCT, tonnes_per_m_immersion=RHO * L * B, lbp_m=L)

LT, BT = 20.0, 10.0
CAPACITY = LT * BT * 5.0 / 2  # 500 m3


def i_t(f):
    return LT * BT**3 * f**1.5 / 12


def i_l(f):
    return BT * math.sqrt(f) * LT**3 / 12


ROWS = [0.0, 0.25, 0.5, 0.75, 1.0]
TABLE = [dict(fill_fraction=f, free_surface_inertia_m4=i_t(f),
              free_surface_inertia_long_m4=i_l(f)) for f in ROWS]
WEDGE = dict(name="wedge", capacity_m3=CAPACITY, density_t_m3=RHO,
             x_m=50.0, y_m=0.0, z_m=4.0, free_surface_table=TABLE)


def run(fractions, tank=WEDGE):
    return ballast_list_trim(hydrostatics=HYDRO, tanks=[tank], fill_fractions=fractions)


def test_correction_uses_the_table_row_at_each_fill_step():
    r = run([0.25, 0.75])
    for step, f in zip(r["steps"], (0.25, 0.75)):
        disp1 = DISP + f * CAPACITY * RHO
        assert step["free_surface_correction_m"] == pytest.approx(
            RHO * i_t(f) / disp1, rel=1e-12)
        assert step["mct_effective_t_m_per_m"] == pytest.approx(
            MCT - RHO * i_l(f) / L, rel=1e-12)
        assert step["free_surface_inertias"] == [
            {"name": "wedge", "free_surface_inertia_m4": pytest.approx(i_t(f), rel=1e-12),
             "free_surface_inertia_long_m4": pytest.approx(i_l(f), rel=1e-12)}]
    # 1/4 full: i_T = 20 x 1000 x 0.125 / 12 = 208.333 m4; 3/4 full: 1082.532 m4.
    assert r["steps"][0]["free_surface_inertias"][0]["free_surface_inertia_m4"] == \
        pytest.approx(208.333, abs=1e-3)
    assert r["steps"][1]["free_surface_inertias"][0]["free_surface_inertia_m4"] == \
        pytest.approx(1082.532, abs=1e-3)
    assert not any("free-surface inertia not given" in w for w in r["warnings"])
    json.dumps(r, allow_nan=False)


def test_between_rows_is_linear_and_close_to_the_closed_form():
    f = 0.6
    u = (f - 0.5) / 0.25
    linear = i_t(0.5) + u * (i_t(0.75) - i_t(0.5))
    step = run([f])["steps"][0]
    got = step["free_surface_inertias"][0]["free_surface_inertia_m4"]
    assert got == pytest.approx(linear, rel=1e-12)
    # f^1.5 is convex, so the chord overstates the wedge closed form: 786.566 m4
    # against 774.597 m4 at f = 0.6, +1.545 % (both computed here).
    assert got == pytest.approx(786.566, abs=1e-3)
    assert (got - i_t(f)) / i_t(f) == pytest.approx(0.01545, abs=5e-5)


def test_zero_full_row_warns_only_when_used_for_partial_fill():
    rows = TABLE[:-1] + [dict(TABLE[-1], free_surface_inertia_m4=0.0,
                              free_surface_inertia_long_m4=0.0)]
    tank = dict(WEDGE, free_surface_table=rows)
    result = run([0.9], tank)
    correction = result["steps"][0]["free_surface_correction_m"]
    geometric = RHO * i_t(0.9) / (DISP + 0.9 * CAPACITY * RHO)
    assert correction / geometric == pytest.approx(0.30429, abs=1e-5)
    assert any("full" in w and "understate" in w for w in result["warnings"])
    exact = run([0.75, 1.0], tank)
    assert exact["steps"][-1]["free_surface_correction_m"] == 0
    assert not exact["warnings"]
    assert not run([0.9])["warnings"]


def test_empty_and_full_steps_have_no_free_surface():
    r = run([0.0, 1.0])
    for step in r["steps"]:
        assert step["free_surface_correction_m"] == 0.0
        assert step["mct_effective_t_m_per_m"] == pytest.approx(MCT, rel=1e-12)


def test_table_with_only_the_transverse_column_warns_for_the_long_one():
    rows = [dict(fill_fraction=f, free_surface_inertia_m4=i_t(f)) for f in ROWS]
    r = run([0.5], {**WEDGE, "free_surface_table": rows})
    step = r["steps"][0]
    assert step["free_surface_correction_m"] == pytest.approx(
        RHO * i_t(0.5) / (DISP + 0.5 * CAPACITY * RHO), rel=1e-12)
    assert step["mct_effective_t_m_per_m"] == pytest.approx(MCT, rel=1e-12)
    assert any("longitudinal free-surface inertia not given" in w for w in r["warnings"])
    assert not any(w.startswith("free-surface inertia not given") for w in r["warnings"])


@pytest.mark.parametrize("bad, message", [
    ([dict(fill_fraction=0.0, free_surface_inertia_m4=0.0)], "at least two rows"),
    ([dict(fill_fraction=0.1, free_surface_inertia_m4=0.0),
      dict(fill_fraction=1.0, free_surface_inertia_m4=1.0)], "from fill_fraction 0 to 1"),
    ([dict(fill_fraction=0.0, free_surface_inertia_m4=0.0),
      dict(fill_fraction=0.0, free_surface_inertia_m4=1.0),
      dict(fill_fraction=1.0, free_surface_inertia_m4=1.0)], "increase strictly"),
    ([dict(fill_fraction=0.0), dict(fill_fraction=1.0)], "free_surface_inertia"),
    ([dict(fill_fraction=0.0, free_surface_inertia_m4=0.0),
      dict(fill_fraction=1.0, free_surface_inertia_long_m4=1.0)], "every row"),
    ([dict(fill_fraction=0.0, free_surface_inertia_m4=-1.0),
      dict(fill_fraction=1.0, free_surface_inertia_m4=1.0)], "free_surface_inertia_m4"),
    ([dict(fill_fraction=0.0, free_surface_inertia_m4=float("nan")),
      dict(fill_fraction=1.0, free_surface_inertia_m4=1.0)], "free_surface_inertia_m4"),
])
def test_bad_tables_are_refused(bad, message):
    with pytest.raises(ValueError, match=message):
        run([0.5], {**WEDGE, "free_surface_table": bad})


@pytest.mark.parametrize("key", ["free_surface_inertia_m4", "free_surface_inertia_long_m4"])
def test_table_and_a_fixed_inertia_are_not_both_given(key):
    with pytest.raises(ValueError, match="give one"):
        run([0.5], {**WEDGE, key: 100.0})
