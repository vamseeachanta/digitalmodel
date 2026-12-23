"""sacinp reader: Bentley fixed columns, units, UNIF spans, fixities, moments.

Column numbers in comments are Bentley's one-based inclusive columns
(SACS v26 input reference: OPTIONS, LDOPT, GRUP, MEMBER, PGRUP, PLATE,
LOAD UNIF). Hand values are worked in each test.
"""

import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.orcaflex.sacs_input import SacsInputError, parse_sacinp

CASE = Path(__file__).resolve().parents[2] / "src/digitalmodel/orcaflex/data/sacs_examples/tripod_test"
SACINP = CASE / "sacinp.tripod_test"
TEXT = SACINP.read_text()
G = 9.80665


def put(line: str, first: int, last: int, text: str) -> str:
    """Right-align ``text`` in one-based inclusive columns first..last."""
    width = last - first + 1
    assert len(text) <= width
    line = line.ljust(80)
    return (line[:first - 1] + text.rjust(width) + line[last:]).rstrip()


def replace_line(old_start: str, new: str, text: str = TEXT) -> str:
    lines = text.splitlines()
    hits = [i for i, ln in enumerate(lines) if ln.startswith(old_start)]
    assert len(hits) == 1, (old_start, hits)
    lines[hits[0]] = new
    return "\n".join(lines) + "\n"


def line_of(start: str) -> str:
    return next(ln for ln in TEXT.splitlines() if ln.startswith(start))


def add_case(cards: list[str], text: str = TEXT) -> str:
    """Append load case 9 with the given LOAD cards before END."""
    body = text.replace("END\n", "")
    return body + "LOADCN   9\n" + "\n".join(cards) + "\nEND\n"


def joint_load(joint: str, fx=0.0, fy=0.0, fz=0.0, mx=None) -> str:
    card = put("LOAD", 8, 11, joint)
    for first, value in zip((17, 24, 31), (fx, fy, fz)):
        card = put(card, first, first + 6, f"{value:.3f}")
    if mx is not None:
        card = put(card, 38, 44, f"{mx:.3f}")
    card = put(card, 61, 64, "GLOB")
    return put(card, 66, 69, "JOIN")


def unif(d1: str, w1: str, length: str, w2: str, a="101", b="102", direction="Z") -> str:
    card = put("LOAD " + direction, 8, 11, a)
    card = put(card, 12, 15, b)
    for first, value in zip((17, 24, 31, 38), (d1, w1, length, w2)):
        if value:
            card = put(card, first, first + 6, value)
    card = put(card, 61, 64, "GLOB")
    return put(card, 66, 69, "UNIF")


# ---- fixture columns (review point 2) ------------------------------------------
def test_fixture_cards_sit_in_bentley_columns():
    options, ldopt = line_of("OPTIONS").ljust(80), line_of("LDOPT").ljust(80)
    assert options[13:15] == "MN"  # OPTIONS 14-15 units
    assert ldopt[14:16] == "+Z" and ldopt[52:54] == "MN"  # LDOPT 15-16 axis, 53-54 units
    assert float(ldopt[32:40]) == -45.0 and float(ldopt[40:48]) == 45.0  # 33-40 mudline, 41-48 depth
    assert ldopt[48:52] == "GLOB"
    pgrup = [ln for ln in TEXT.splitlines() if ln.startswith("PGRUP P")][0].ljust(80)
    assert float(pgrup[23:29]) == 0.3 and float(pgrup[29:35]) == 35.5  # 24-29 Poisson, 30-35 yield
    for header in ("GRUP", "PGRUP", "JOINT", "MEMBER", "PLATE", "LOAD"):
        assert header in TEXT.splitlines(), header


def test_reader_reads_units_and_water_depth():
    model = parse_sacinp(SACINP)
    assert model.units == "MN"
    assert model.mudline_z_m == -45.0 and model.water_depth_m == 45.0


def test_header_lines_are_skipped_not_parsed():
    # a second GRUP header in front of the groups used to raise "blank field"
    text = TEXT.replace("GRUP LEG", "GRUP\nGRUP LEG", 1)
    assert len(parse_sacinp(text).groups) == 2


@pytest.mark.parametrize("options", ["OPTIONS".ljust(13) + "EN", "OPTIONS".ljust(13) + "ME", "OPTIONS"])
def test_non_kn_metric_units_are_refused(options):
    # blank OPTIONS 14-15 means English units in SACS
    with pytest.raises(SacsInputError, match="units"):
        parse_sacinp(replace_line("OPTIONS", options))


def test_old_fixture_layout_is_refused():
    # 'MN' in columns 9-10 leaves 'D ' style text in 14-15 -> not metric kN
    with pytest.raises(SacsInputError, match="units"):
        parse_sacinp(replace_line("OPTIONS", "OPTIONS MN  CD     DY           YES"))


def test_missing_options_line_is_refused():
    with pytest.raises(SacsInputError, match="OPTIONS"):
        parse_sacinp(TEXT.replace(line_of("OPTIONS") + "\n", ""))


def test_ldopt_units_other_than_mn_are_refused():
    ldopt = line_of("LDOPT")
    with pytest.raises(SacsInputError, match="units"):
        parse_sacinp(replace_line("LDOPT", put(ldopt, 53, 54, "EN")))


# ---- UNIF loaded length and intensities (review point 3) --------------------------------
def test_unif_columns_31_37_are_loaded_length():
    # Bentley worked example in metric: start 1.0 m, w1 -2.5 kN/m, length 5.0 m, w2 -7.5 kN/m.
    # Load spans 1..6 m. Total = (-2.5 - 7.5) / 2 x 5 = -25 kN.
    # Centroid from the start: 5 x (2.5 + 2 x 7.5) / (3 x (2.5 + 7.5)) = 2.916667 m -> 3.916667 m from 101.
    model = parse_sacinp(add_case([unif("1.0", "-2.5", "5.0", "-7.5")]))
    (load,) = [ld for ld in model.loads if ld.case == "9"]
    span = model.unif_span(load)
    assert span.start_m == pytest.approx(1.0) and span.end_m == pytest.approx(6.0)
    (force, point), = model.load_parts(load)
    assert force == pytest.approx((0.0, 0.0, -25.0))
    a, b = model.joints["101"], model.joints["102"]
    length = math.dist(a, b)
    expected = tuple(a[i] + 3.9166666667 / length * (b[i] - a[i]) for i in range(3))
    assert point == pytest.approx(expected, abs=1e-6)


def test_blank_final_intensity_is_a_ramp_to_zero():
    # Bentley: a blank beginning or final value gives a triangular (ramp) load.
    # -0.5 kN/m falling to 0 over 24.24653377 m: -0.5 x 24.24653377 / 2 = -6.06163344 kN
    card = unif("0.000", "-0.500", "", "")
    model = parse_sacinp(replace_line("LOAD Z  101 102", card))
    force, _ = model.load_resultant("2")
    assert force[2] == pytest.approx(-6.06163344, abs=1e-8)


def test_fixture_anode_load_is_unchanged():
    # both intensities -0.5 kN/m, blank length = to member end: -0.5 x 24.24653377 = -12.12326689 kN
    force, _ = parse_sacinp(SACINP).load_resultant("2")
    assert force[2] == pytest.approx(-12.12326689, abs=1e-8)


@pytest.mark.parametrize("d1, length", [("20.0", "5.0"), ("-1.0", ""), ("0.0", "-2.0"), ("30.0", "")])
def test_unif_outside_the_member_is_refused(d1, length):
    with pytest.raises(SacsInputError, match="UNIF"):
        parse_sacinp(add_case([unif(d1, "-1.0", length, "-1.0")]))


# ---- PGRUP density field (review point 4) ---------------------------------------------
def test_pgrup_density_reads_all_eight_columns():
    # 7.8490 right-aligned in 73-80 must read 7.849, not 7.84.
    # plate 54.8925 m2 x 0.025 m x 7.849 t/m3 = 10.77128081 t
    pgrup = [ln for ln in TEXT.splitlines() if ln.startswith("PGRUP P")][0]
    moved = put(pgrup.ljust(80)[:72], 73, 80, "7.8490")
    model = parse_sacinp(replace_line("PGRUP P", moved))
    assert model.plate_groups["PL1"].density_t_m3 == 7.849
    assert model.self_weight()["plate_mass_t"] == pytest.approx(10.77128081, abs=1e-8)


# ---- fixities, releases and unread fields (review point 5) ----------------------------
@pytest.mark.parametrize("code, normal", [("FIXED", "111111"), ("PINNED", "111000"), ("111111", "111111"),
                                          ("000000", ""), ("", "")])
def test_supports_are_normalised(code, normal):
    joint = line_of("JOINT  101")
    model = parse_sacinp(replace_line("JOINT  101", joint.ljust(80)[:54] + code.ljust(6)))
    assert model.fixity["101"] == normal


@pytest.mark.parametrize("code", ["PILEHD", "222222", "11", "1X1111"])
def test_unimplemented_supports_are_refused(code):
    joint = line_of("JOINT  101")
    with pytest.raises(SacsInputError, match="fixity"):
        parse_sacinp(replace_line("JOINT  101", joint.ljust(80)[:54] + code.ljust(6)))


@pytest.mark.parametrize("first", [23, 29])
def test_member_releases_are_refused(first):
    member = line_of("MEMBER  101 201")
    with pytest.raises(SacsInputError, match="release"):
        parse_sacinp(replace_line("MEMBER  101 201", put(member, first, first + 5, "000111")))


def test_zero_release_code_means_fixed_and_is_accepted():
    member = line_of("MEMBER  101 201")
    model = parse_sacinp(replace_line("MEMBER  101 201", put(member, 23, 28, "000000")))
    assert len(model.members) == 9


@pytest.mark.parametrize("card", ["PILEHD", "MEMB2   101 201", "PLATE  OFFSETS", "SPRING", "AMOD"])
def test_unknown_model_cards_are_refused(card):
    with pytest.raises(SacsInputError):
        parse_sacinp(TEXT.replace("PLATE\n", card + "\nPLATE\n", 1))


# ---- moments and resultants (review point 7) ------------------------------------------
def test_resultant_returns_force_and_moment_about_origin():
    # +1 kN X at 201 (6.5, 0, 12) and -1 kN Z at 202 (-3.25, 5.63, 12):
    # r x F = (0, 12, 0) + (-5.63, -3.25, 0) = (-5.63, 8.75, 0) kN m
    model = parse_sacinp(add_case([joint_load("201", fx=1.0), joint_load("202", fz=-1.0)]))
    force, moment = model.load_resultant("9")
    assert force == pytest.approx((1.0, 0.0, -1.0))
    assert moment == pytest.approx((-5.63, 8.75, 0.0), abs=1e-9)


def test_joint_moment_components_are_carried():
    model = parse_sacinp(add_case([joint_load("201", mx=2.5)]))
    force, moment = model.load_resultant("9")
    assert force == pytest.approx((0.0, 0.0, 0.0)) and moment == pytest.approx((2.5, 0.0, 0.0))


def test_plate_corner_weights_act_at_the_area_centroid():
    # trapezoid (0,0), (4,0), (2,2), (0,2): area 6 m2, centroid (14/9, 8/9).
    # weight 6 x 0.025 x 7.849 x 9.80665 = 11.54585948 kN
    text = TEXT
    for jid, (x, y) in zip(("201", "202", "203"), ((0.0, 0.0), (4.0, 0.0), (2.0, 2.0))):
        old = line_of(f"JOINT  {jid}")
        text = replace_line(f"JOINT  {jid}", put(put(old, 12, 18, f"{x:.2f}"), 19, 25, f"{y:.2f}"), text)
    text = text.replace("JOINT  203", "JOINT  204    0.00   2.00  12.00\nJOINT  203", 1)
    text = text.replace("PLATE P001  201 202 203    PL1", "PLATE P001  201 202 203 204PL1")
    model = parse_sacinp(text)
    plate = model.plates[0]
    assert model.plate_area_m2(plate) == pytest.approx(6.0)
    shares = model.plate_corner_weights_kn(plate)
    total = sum(shares.values())
    assert total == pytest.approx(6 * 0.025 * 7.849 * G)
    cx = sum(w * model.joints[j][0] for j, w in shares.items()) / total
    cy = sum(w * model.joints[j][1] for j, w in shares.items()) / total
    assert (cx, cy) == pytest.approx((14 / 9, 8 / 9))
    # equal quarters would put it at (1.5, 1.0): moment error 11.54586 x (1/18, 1/9) = 0.641437, 1.282873 kN m
    assert total * abs(cx - 1.5) == pytest.approx(0.641437, abs=1e-6)
    assert total * abs(cy - 1.0) == pytest.approx(1.282873, abs=1e-6)


# ---- unusual inputs ---------------------------------------------------------------
@pytest.mark.parametrize("value", ["nan", "NaN", "inf", "-inf"])
def test_non_finite_fields_are_refused(value):
    joint = line_of("JOINT  201")
    with pytest.raises(SacsInputError, match="finite"):
        parse_sacinp(replace_line("JOINT  201", put(joint, 12, 18, value)))


def test_fully_missing_coordinate_column_is_refused():
    joint = line_of("JOINT  201")
    with pytest.raises(SacsInputError, match="blank"):
        parse_sacinp(replace_line("JOINT  201", joint.ljust(80)[:25]))


def test_load_before_any_load_case_is_refused():
    text = TEXT.replace("LOADCN   1\n", "", 1)
    with pytest.raises(SacsInputError, match="LOADCN"):
        parse_sacinp(text)


def test_numpy_scalars_in_resultant_arithmetic():
    model = parse_sacinp(SACINP)
    force, moment = model.load_resultant("1")
    assert np.allclose(np.asarray(force, dtype=np.float64), [0.0, 0.0, -1500.0])
    assert model.joints[str(np.int32(101))] == (14.0, 0.0, -45.0)
