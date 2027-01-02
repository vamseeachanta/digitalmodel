"""sacinp reader: LOAD CONC concentrated member loads (#6154).

Columns are Bentley's one-based inclusive columns, as SACS2OrcaFlex 1.0.0
``_parse_load`` reads them: direction 6, joints 8-11 and 12-15, distance
from the first joint 17-23 (m), force 24-30 (kN), axes 61-64, type 66-69.

Hand case: tripod member 202-203 runs from (-3.25, 5.63, 12) to
(-3.25, -5.63, 12), length 11.26 m along -Y. A load 2.26 m from 202 acts
at (-3.25, 3.37, 12).
"""

import pytest

from digitalmodel.orcaflex.sacs_input import SacsInputError, parse_sacinp
from tests.orcaflex.test_sacs_input import TEXT, add_case, put

POINT = (-3.25, 3.37, 12.0)


def conc(d: str, p: str, a="202", b="203", direction="Z", extra: tuple[int, int, str] | None = None) -> str:
    card = put("LOAD " + direction, 8, 11, a)
    card = put(card, 12, 15, b)
    if d:
        card = put(card, 17, 23, d)
    if p:
        card = put(card, 24, 30, p)
    if extra:
        card = put(card, *extra)
    card = put(card, 61, 64, "GLOB")
    return put(card, 66, 69, "CONC")


def resultant(*cards: str, text: str = TEXT):
    return parse_sacinp(add_case(list(cards), text)).load_resultant("9")


def test_vertical_conc_force_and_moment_by_hand():
    # F = (0, 0, -10) at (-3.25, 3.37, 12): r x F = (3.37 * -10, 3.25 * -10, 0)
    force, moment = resultant(conc("2.26", "-10.0"))
    assert force == pytest.approx((0.0, 0.0, -10.0), abs=1e-12)
    assert moment == pytest.approx((-33.7, -32.5, 0.0), abs=1e-9)


def test_horizontal_conc_moment_by_hand():
    # F = (5, 0, 0): r x F = (0, 12 * 5, -3.37 * 5) = (0, 60, -16.85)
    force, moment = resultant(conc("2.26", "5.0", direction="X"))
    assert force == pytest.approx((5.0, 0.0, 0.0), abs=1e-12)
    assert moment == pytest.approx((0.0, 60.0, -16.85), abs=1e-9)


def test_card_from_end_b_measures_from_its_first_joint():
    # 203 -> 202: 9.00 m from 203 is 11.26 - 9.00 = 2.26 m from 202
    force, moment = resultant(conc("9.00", "-10.0", a="203", b="202"))
    assert force == pytest.approx((0.0, 0.0, -10.0), abs=1e-12)
    assert moment == pytest.approx((-33.7, -32.5, 0.0), abs=1e-9)


@pytest.mark.parametrize("d, y", [("0.0", 5.63), ("11.26", -5.63)])
def test_load_exactly_at_either_member_end(d, y):
    model = parse_sacinp(add_case([conc(d, "-10.0")]))
    ((_, point),) = model.load_parts(model.loads[-1])
    assert point == pytest.approx((-3.25, y, 12.0), abs=1e-9)


@pytest.mark.parametrize("d, message", [
    ("11.27", "outside the member length"),
    ("-0.01", "nonnegative"),
    ("", "blank field"),
    ("nan", "not a finite number"),
    ("inf", "not a finite number"),
    ("1.0j", "not a number"),
    ("abc", "not a number"),
    ("True", "not a number"),
])
def test_bad_distance_is_refused(d, message):
    with pytest.raises(SacsInputError, match=message):
        parse_sacinp(add_case([conc(d, "-10.0")]))


@pytest.mark.parametrize("p", ["nan", "-inf", "abc", "1e400"])
def test_bad_force_is_refused(p):
    with pytest.raises(SacsInputError, match="not a"):
        parse_sacinp(add_case([conc("2.26", p)]))


@pytest.mark.parametrize("extra", [(31, 37, "1.0"), (38, 44, "-5.0"), (45, 45, "1")])
def test_second_conc_fields_are_refused(extra):
    with pytest.raises(SacsInputError, match="LOAD CONC"):
        parse_sacinp(add_case([conc("2.26", "-10.0", extra=extra)]))


def test_conc_on_no_member_is_refused():
    with pytest.raises(SacsInputError, match="not found"):
        parse_sacinp(add_case([conc("1.0", "-10.0", a="101", b="202")]))


def test_bad_direction_is_refused():
    with pytest.raises(SacsInputError, match="direction"):
        parse_sacinp(add_case([conc("1.0", "-10.0", direction="Q")]))


def test_loadcn_factor_scales_conc_force():
    # LDOPT present (Seastate): LOADCN 12-18 overall factor 2.0 doubles the card
    deck = TEXT.replace("END\n", "") + put("LOADCN   9", 12, 18, "2.0") + "\n" + conc("2.26", "-10.0") + "\nEND\n"
    force, moment = parse_sacinp(deck).load_resultant("9")
    assert force == pytest.approx((0.0, 0.0, -20.0), abs=1e-12)
    assert moment == pytest.approx((-67.4, -65.0, 0.0), abs=1e-9)


def test_blank_force_gives_no_load():
    force, moment = resultant(conc("2.26", ""))
    assert force == (0.0, 0.0, 0.0) and moment == (0.0, 0.0, 0.0)


def test_horizontal_conc_is_reported_not_carried():
    from digitalmodel.orcaflex.sacs_matched_case import check_model, load_orcaflex_yml
    from tests.orcaflex.test_sacs_matched_case import YML

    model = parse_sacinp(add_case([conc("2.26", "-4.0", direction="Y")]))
    (gap,) = [c for c in check_model(model, load_orcaflex_yml(YML)) if c.name.startswith("horizontal")]
    assert gap.expected == 124.0 and gap.status == "unsupported"


def test_frame_reaction_balances_conc():
    pytest.importorskip("Pynite", reason="optional PyNiteFEA is not installed")
    from digitalmodel.orcaflex.sacs_frame_analysis import run_analysis

    model = parse_sacinp(add_case([conc("2.26", "-10.0"), conc("2.26", "5.0", direction="X")]))
    case = run_analysis(model)["9"]
    # reactions oppose the applied resultant (5, 0, -10) and its moment about the origin
    assert case["base_reaction_kn"] == pytest.approx([-5.0, 0.0, 10.0], abs=1e-3)
    assert case["base_moment_about_origin_knm"] == pytest.approx([33.7, -27.5, 16.85], abs=1e-2)
