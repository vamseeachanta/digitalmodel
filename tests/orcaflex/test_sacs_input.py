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
    # weight 6 x 0.025 x 7.849 x 9.80665 = 11.54585938 kN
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


# ---- round 3 -------------------------------------------------------------------
def _wind_line_201() -> str:
    return line_of("LOAD    201       40.00")


@pytest.mark.parametrize("first, last, value, expected", [
    (38, 44, "12.5", (12.5, 0.0, 0.0)),  # MX 38-44
    (46, 52, "12.5", (0.0, 12.5, 0.0)),  # MY 46-52
    (53, 59, "12.5", (0.0, 0.0, 12.5)),  # MZ 53-59
    (59, 59, "5", (0.0, 0.0, 5.0)),  # last digit of MZ
])
def test_join_moment_columns_follow_bentley(first, last, value, expected):
    # Bentley SACS v26 LOAD JOIN: MX 38-44, MY 46-52, MZ 53-59; column 45 unassigned
    model = parse_sacinp(replace_line("LOAD    201       40.00", put(_wind_line_201(), first, last, value)))
    assert model.loads[-3].moment_knm == pytest.approx(expected)


@pytest.mark.parametrize("column", [45, 60, 65, 71])
def test_join_unassigned_columns_are_refused(column):
    with pytest.raises(SacsInputError, match="unassigned"):
        parse_sacinp(replace_line("LOAD    201       40.00", put(_wind_line_201(), column, column, "5")))


def test_sign_changing_unif_keeps_its_couple():
    # w1 = -0.5, w2 = +0.5 kN/m over L = 24.24653377 m: net force 0,
    # first moment L^2 (w1 + 2 w2) / 6 = L^2 / 12 = 48.99120 kN m about end 101.
    # direction u = (-21, 12.12, 0) / L; u x e_z = (12.12, 21, 0) / L;
    # couple = (12.12, 21, 0) L / 12 = (24.48900, 42.43143, 0) kN m
    old = line_of("LOAD Z  101 102")
    model = parse_sacinp(replace_line("LOAD Z  101 102", put(old, 38, 44, "0.500")))
    length = math.hypot(21.0, 12.12)
    assert length == pytest.approx(24.24653377, abs=1e-8)
    force, moment = model.load_resultant("2")
    assert force == pytest.approx((0.0, 0.0, 0.0), abs=1e-12)
    assert moment == pytest.approx((12.12 * length / 12, 21 * length / 12, 0.0), abs=1e-9)
    assert moment[:2] == pytest.approx((24.4890, 42.4314), abs=1e-4)


def test_unif_couple_is_zero_when_net_force_is_carried():
    # the fixture's -0.5 kN/m: the force at its centroid already gives the moment
    model = parse_sacinp(SACINP)
    ld = next(ld for ld in model.loads if ld.kind == "UNIF")
    assert model.load_couple(ld) == (0.0, 0.0, 0.0)
    # (3.5, 6.06, -45) x (0, 0, -12.12326689) = (-73.467, 42.431, 0)
    assert model.load_resultant("2")[1] == pytest.approx((-6.06 * 12.12326689, 3.5 * 12.12326689, 0.0))


@pytest.mark.parametrize("first, last, value", [(36, 41, "10.00"), (10, 10, "Z")])
def test_plate_group_offsets_are_refused(first, last, value):
    # PGRUP 36-41: z offset of every plate in the group (cm); 10: offset generation
    old = line_of("PGRUP PL1")
    with pytest.raises(SacsInputError, match="offset"):
        parse_sacinp(replace_line("PGRUP PL1", put(old, first, last, value)))


@pytest.mark.parametrize("fields, factor", [
    ({(12, 18): "2.0"}, 2.0),  # overall factor
    ({(33, 39): "2.0"}, 2.0),  # user LOAD factor
    ({(12, 18): "2.0", (33, 39): "1.5"}, 3.0),  # product
    ({(19, 25): "3.0", (26, 32): "4.0", (40, 46): "5.0"}, 1.0),  # dead, environment, buoyancy: generated loads only
    ({}, 1.0),
])
def test_seastate_loadcn_factors_scale_the_case(fields, factor):
    old = line_of("LOADCN   1")
    new = old
    for (first, last), value in fields.items():
        new = put(new, first, last, value)
    model = parse_sacinp(replace_line("LOADCN   1", new))
    # three 500 kN joint loads
    assert model.load_resultant("1")[0] == pytest.approx((0.0, 0.0, -1500.0 * factor))
    assert model.load_resultant("2")[0][2] == pytest.approx(-0.5 * 24.24653377, abs=1e-7)


def test_loadcn_factor_scales_unif_and_moments():
    new = put(line_of("LOADCN   2"), 12, 18, "2.0")
    model = parse_sacinp(replace_line("LOADCN   2", new))
    assert model.load_resultant("2")[0][2] == pytest.approx(-24.24653377, abs=1e-7)
    new = put(line_of("LOADCN   3"), 33, 39, "-1.0")
    text = replace_line("LOAD    201       40.00", put(_wind_line_201(), 46, 52, "12.5"))
    model = parse_sacinp(replace_line("LOADCN   3", new, text))
    assert model.loads[-3].force_kn == pytest.approx((-40.0, 0.0, 0.0))
    assert model.loads[-3].moment_knm == pytest.approx((0.0, -12.5, 0.0))


@pytest.mark.parametrize("first, last, value, message", [
    (12, 18, "nan", "finite"), (33, 39, "inf", "finite"), (12, 18, "x", "not a number"),
    (11, 11, "1", "LOADCN column"), (47, 52, "2.0", "LOADCN field"),
])
def test_bad_loadcn_fields_are_refused(first, last, value, message):
    with pytest.raises(SacsInputError, match=message):
        parse_sacinp(replace_line("LOADCN   1", put(line_of("LOADCN   1"), first, last, value)))


def test_sacs_iv_loadcn_without_ldopt_keeps_11_80_blank():
    text = replace_line("LDOPT", "")
    assert parse_sacinp(text).load_resultant("1")[0][2] == pytest.approx(-1500.0)
    with pytest.raises(SacsInputError, match="SACS IV LOADCN"):
        parse_sacinp(replace_line("LOADCN   1", put(line_of("LOADCN   1"), 12, 18, "2.0"), text))


def test_loadcn_factor_from_numpy_types_in_arithmetic():
    model = parse_sacinp(replace_line("LOADCN   1", put(line_of("LOADCN   1"), 12, 18, "2.0")))
    force = np.asarray(model.load_resultant("1")[0], dtype=np.float32)
    assert force[2] == np.float32(-3000.0)
    assert model.load_resultant(str(np.int32(1)))[0][2] == pytest.approx(-3000.0)


def test_lcfac_case_factor_is_refused():
    # Bentley LCFAC: function 7-8 (ST), factor 11-16, case ids 17-75. Ignoring it would
    # read case 1 as -1500 kN where the factored deck gives -3000 kN.
    with pytest.raises(SacsInputError, match="LCFAC"):
        parse_sacinp(TEXT.replace("END\n", "LCFAC ST   2.000   1\nEND\n"))

@pytest.mark.parametrize("prefix,first,last,value", [
    ("GRUP LEG", 18, 23, "0"), ("GRUP LEG", 24, 29, "60"),
    ("GRUP LEG", 31, 35, "-1"), ("GRUP LEG", 36, 40, "0"),
    ("GRUP LEG", 71, 76, "0"), ("PGRUP PL1", 73, 80, "-1"),
    ("PGRUP PL1", 11, 16, "0"), ("LDOPT", 25, 32, "0"),
    ("LDOPT", 41, 48, "-1"), ("LDOPT", 17, 24, "NaN"),
    ("LOADCN   1", 12, 18, "1e308"), ("GRUP LEG", 31, 35, "1e308"),
    ("LOAD Z  101", 24, 30, "1e308"), ("JOINT  201", 12, 18, "1_000"),
    ("JOINT  201", 12, 18, "6.5\t"), ("JOINT  201", 7, 10, ""),
    ("MEMBER  101 201", 12, 15, "101"), ("PLATE P001", 20, 23, "202"),
])
def test_unusable_frame_fields_are_refused(prefix, first, last, value):
    with pytest.raises(SacsInputError):
        parse_sacinp(replace_line(prefix, put(line_of(prefix), first, last, value)))


def test_missing_offsets_do_not_silently_lengthen_brace():
    # The offset brace is 10.058774 m. Without its continuation it becomes 11.258748 m.
    with pytest.raises(SacsInputError, match="OFFSETS"):
        parse_sacinp(replace_line("MEMBER OFFSETS", ""))


@pytest.mark.parametrize("prefix", ["PGRUP PL1", "MEMBER  101 201", "PLATE P001"])
def test_duplicate_definition_is_refused(prefix):
    with pytest.raises(SacsInputError):
        parse_sacinp(replace_line(prefix, (line_of(prefix) + "\n") * 2))


def test_unknown_load_case_is_not_zero_force():
    with pytest.raises(SacsInputError, match="case"):
        parse_sacinp(TEXT).load_resultant("missing")


def test_unif_cannot_start_at_end_even_inside_roundoff_allowance():
    # 102-103 is exactly 24.24 m. Clipping the upper bound leaves zero loaded length.
    with pytest.raises(SacsInputError, match="UNIF"):
        parse_sacinp(add_case([unif("24.24", "-1", "1e-7", "-1", "102", "103")]))


def test_offset_extents_use_actual_member_ends():
    text = TEXT.replace("MEMBER  101 201 LEG", "MEMBER1 101 201 LEG\n" + put("MEMBER OFFSETS", 36, 41, "100"))
    # 14 m at 101 plus a 100 cm global x offset
    assert parse_sacinp(text).bounding_box()[1][0] == pytest.approx(15.0)


def test_bow_tie_plate_does_not_double_count_overlapping_triangles():
    # Crossed edges on a 4 m by 2 m rectangle do not enclose a simple plate.
    text = TEXT
    for jid, (x, y) in zip(("201", "202", "203"), ((0, 0), (4, 2), (4, 0))):
        old = line_of(f"JOINT  {jid}")
        text = replace_line(f"JOINT  {jid}", put(put(old, 12, 18, str(x)), 19, 25, str(y)), text)
    text = text.replace("JOINT  203", "JOINT  204    0.00   2.00  12.00\nJOINT  203")
    text = text.replace("PLATE P001  201 202 203    PL1", "PLATE P001  201 202 203 204PL1")
    with pytest.raises(SacsInputError, match="plate"):
        parse_sacinp(text)


@pytest.mark.parametrize("source", [None, False, 0, "", "  "])
def test_missing_deck_is_an_input_error(source):
    with pytest.raises(SacsInputError, match="source"):
        parse_sacinp(source)


def test_unif_final_intensity_cannot_spill_into_column_45():
    # A shifted exponent changes -100 to -1 kN/m if the last digit is lost.
    card = unif("0", "-0.5", "4", "-1.0E02")
    assert parse_sacinp(add_case([card])).load_resultant("9")[0][2] == pytest.approx(-201)
    with pytest.raises(SacsInputError, match="45"):
        parse_sacinp(add_case([put(card, 38, 45, "-1.00E02")]))


def test_zero_resultant_has_no_centroid():
    model = parse_sacinp(add_case([unif("0", "-10", "4", "10")]))
    span = model.unif_span(model.loads[-1])
    assert span.first_moment_kn == pytest.approx(4**2 * 10 / 6)
    with pytest.raises(SacsInputError, match="centroid"):
        _ = span.centroid_m
