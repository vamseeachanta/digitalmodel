"""Hand-worked checks of the ABS pedestal allowables (#6733, W2 step 5).

Source: ABS Guide for Certification of Lifting Appliances, May 2025 edition,
2-2/5.3 Table 1 (Sc), 2-2/5.5 (F = Fy Sc, Fy above 355 MPa capped at 0.8 Fu)
and 2-2/5.15 (PF = 1.56 - LL / C, C = 4000 kN, 1.5 >= PF >= 1.2 offshore,
>= 1.0 heavy lift).

Worked cases:
  S355, Fy 355 MPa, Fu 470 MPa: Fy not above 355 MPa, so Fy,d = 355 MPa;
    von Mises F = 0.75 x 355 = 266.25 MPa; shear F = 0.40 x 355 = 142 MPa.
  S460, Fy 460 MPa, Fu 540 MPa: 0.8 x 540 = 432 MPa < 460, so Fy,d = 432 MPa;
    von Mises F = 0.75 x 432 = 324 MPa.
  Fy 420 MPa, Fu 600 MPa: 0.8 x 600 = 480 MPa > 420, so Fy,d = 420 MPa.
  LL 1000 kN: PF = 1.56 - 0.25 = 1.31.
  LL 100 kN: 1.56 - 0.025 = 1.535, capped at 1.5.
  LL 2000 kN: 1.56 - 0.5 = 1.06; offshore floor 1.2, heavy lift 1.06.
  LL 3000 kN: 1.56 - 0.75 = 0.81; offshore 1.2, heavy lift floor 1.0.
"""
import datetime

import numpy as np
import pytest

from digitalmodel.structural import crane_pedestal_abs as CA

MPA = 1.0e6
KN = 1.0e3


def test_table_1_coefficients():
    assert CA.STRESS_COEFFICIENTS == {
        "tension": 0.60, "tension_pin": 0.45, "shear": 0.40,
        "bending_round_bar": 0.75, "bending_compact": 0.66,
        "bending_non_compact": 0.60, "bearing": 0.90,
        "von_mises": 0.75, "von_mises_fem_fine": 0.85,
    }


@pytest.mark.parametrize("fy, fu, expected", [
    (355 * MPA, 470 * MPA, 355 * MPA),
    (460 * MPA, 540 * MPA, 432 * MPA),
    (420 * MPA, 600 * MPA, 420 * MPA),
    # Exactly 355 MPa is not "exceeding 355": no cap even though 0.8 x 400 = 320 MPa.
    (355 * MPA, 400 * MPA, 355 * MPA),
    # Just above 355 MPa the cap applies: 0.8 x 400 = 320 MPa.
    (np.nextafter(355 * MPA, np.inf), 400 * MPA, 320 * MPA),
])
def test_design_yield(fy, fu, expected):
    assert CA.design_yield(fy, fu) == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("kind, fy, fu, expected", [
    ("von_mises", 355 * MPA, 470 * MPA, 266.25 * MPA),
    ("shear", 355 * MPA, 470 * MPA, 142.0 * MPA),
    ("von_mises", 460 * MPA, 540 * MPA, 324.0 * MPA),
    ("von_mises", np.int32(355_000_000), np.int64(470_000_000), 266.25 * MPA),
])
def test_allowable_stress(kind, fy, fu, expected):
    assert CA.allowable_stress(kind, fy, fu) == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("ll_kn, crane, expected", [
    (1000, "offshore", 1.31), (100, "offshore", 1.5), (100, "heavy_lift", 1.5),
    (2000, "offshore", 1.2), (2000, "heavy_lift", 1.06),
    (3000, "offshore", 1.2), (3000, "heavy_lift", 1.0), (0, "offshore", 1.5),
])
def test_pedestal_factor(ll_kn, crane, expected):
    assert CA.pedestal_factor(ll_kn * KN, crane) == pytest.approx(expected, rel=1e-12)


def test_pedestal_factor_numpy_int():
    assert CA.pedestal_factor(np.int32(1_000_000), "offshore") == pytest.approx(1.31, rel=1e-12)


@pytest.mark.parametrize("bad", [
    float("nan"), float("inf"), None, True, np.bool_(False), "1.0", 1 + 0j,
    datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked,
    np.float32("nan"), np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
    datetime.date(2026, 1, 1), np.array([]), np.array([1.0e8, 2.0e8]),
    b"1.0", "",
])
@pytest.mark.parametrize("slot", ["fy", "fu", "ll"])
def test_refuses_bad_numbers(bad, slot):
    with pytest.raises((TypeError, ValueError)):
        if slot == "ll":
            CA.pedestal_factor(bad, "offshore")
        elif slot == "fy":
            CA.allowable_stress("shear", bad, 470 * MPA)
        else:
            CA.allowable_stress("shear", 355 * MPA, bad)


@pytest.mark.parametrize("call", [
    lambda: CA.allowable_stress("Shear ", 355 * MPA, 470 * MPA),
    lambda: CA.allowable_stress(None, 355 * MPA, 470 * MPA),
    lambda: CA.allowable_stress("shear", 0.0, 470 * MPA),
    lambda: CA.allowable_stress("shear", 355 * MPA, 300 * MPA),
    lambda: CA.pedestal_factor(-1.0, "offshore"),
    lambda: CA.pedestal_factor(1.0e6, "shipboard"),
    lambda: CA.pedestal_factor(1.0e6, True),
])
def test_refuses_bad_domain(call):
    with pytest.raises((TypeError, ValueError)):
        call()


def test_boom_uses_specified_yield_without_cap():
    # 2-2/5.5: for steel booms Fy is the specified minimum yield (no 0.8 Fu cap).
    assert CA.design_yield(460 * MPA, 540 * MPA, boom=True) == pytest.approx(460 * MPA)
    with pytest.raises(TypeError):
        CA.design_yield(460 * MPA, 540 * MPA, boom=np.bool_(True))


@pytest.mark.parametrize("table, key", [
    (CA.STRESS_COEFFICIENTS, "shear"), (CA.PF_MIN, "offshore"),
])
def test_rule_tables_are_read_only(table, key):
    # A caller must not be able to change every later result by editing a table.
    with pytest.raises(TypeError):
        table[key] = 1.0
    assert CA.allowable_stress("shear", 355 * MPA, 470 * MPA) == pytest.approx(142 * MPA)


def test_spec_bolt_check_uses_3_75_not_pf():
    # 2-2/5.13.3: hold-down bolt M and V come from the 2-2/5.1 loads with 3.75 times
    # the vertical design load; PF (2-2/5.15) covers the pedestal and supporting
    # structure (steps 1 and 3), not the step 2 bolts. Offshore LL 1000 kN gives
    # PF 1.31, and 3.75 / 1.31 = 2.863, so the PF route understates the live-load
    # share of the bolt load 2.86 times.
    from pathlib import Path

    spec = (Path(__file__).resolve().parents[2]
            / "docs/domains/structural/w2-crane-pedestal-spec.md").read_text()
    text = " ".join(spec.split())
    assert "multiplies the live-load reactions before steps 1 to 3" not in text
    assert "steps 1 and 3 only" in text
    assert "3.75 times the vertical design load" in text
    assert "tensile stress area" in text


def test_spec_marks_bolt_area_as_assumed():
    # ABS Lifting Appliances 2-2/5.13.3: "The maximum calculated bolt tensile stress
    # is not to exceed the minimum specified ultimate tensile strength of the bolt
    # material." The clause names no area, so the spec and the changelog must not
    # state Fu times the tensile stress area as the clause's limit; the area is this
    # spec's assumption. On the nominal area Ab the limit is about 1.3 times Fu As.
    from pathlib import Path

    root = Path(__file__).resolve().parents[2]
    spec = " ".join((root / "docs/domains/structural/w2-crane-pedestal-spec.md")
                    .read_text().split())
    log = " ".join((root / "changelog.d/6733-crane-pedestal-abs-followup.md")
                   .read_text().split())
    assert "times its tensile stress area" not in spec
    assert "`Pb` / area <= Fu" in spec
    assert "assumed, because 2-2/5.13.3 does not name the area" in spec
    assert "the bolt limit is Fu times tensile stress area" not in log
    assert "assumed" in log
