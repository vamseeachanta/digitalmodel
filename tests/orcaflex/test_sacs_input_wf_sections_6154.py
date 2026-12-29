"""SECT WF cards and named-section GRUP cards in the sacinp reader (#6154).

Hand values: src/digitalmodel/orcaflex/data/sacs_examples/wf_local/README.md
(DIM by three rectangles; PRP from explicit SECT properties, which take
precedence over its dimensions).
"""

from pathlib import Path

import pytest

from digitalmodel.orcaflex.sacs_input import SacsInputError, parse_sacinp

DECK = (Path(__file__).resolve().parents[2]
        / "src/digitalmodel/orcaflex/data/sacs_examples/wf_local/sacinp.wf_local")


def _plain_member_deck() -> str:
    """The wf_local deck with its MEMBER2 local-offset member written as a plain MEMBER."""
    lines = DECK.read_text(encoding="ascii").splitlines()
    out = []
    for line in lines:
        if line.startswith("MEMBER OFFSETS"):
            continue
        out.append("MEMBER  101 102 DIM" if line.startswith("MEMBER2") else line)
    return "\n".join(out) + "\n"


@pytest.fixture(scope="module")
def model():
    return parse_sacinp(_plain_member_deck())


def test_built_up_wf_section_from_dimensions(model):
    s = model.groups["DIM"].section
    assert s["A"] == pytest.approx(57e-4, rel=1e-12)  # 2 x 12 x 1.5 + 21 cm2
    assert s["Iy"] == pytest.approx(5334.75e-8, rel=1e-12)
    assert s["Iz"] == pytest.approx(433.75e-8, rel=1e-12)
    assert s["J"] == pytest.approx(34e-8, rel=1e-12)  # thin-strip approximation
    assert model.groups["DIM"].mass_per_m_t == pytest.approx(0.044745, rel=1e-12)


def test_explicit_wf_properties_take_precedence(model):
    s = model.groups["PRP"].section
    assert (s["A"], s["J"], s["Iy"], s["Iz"]) == pytest.approx((28.5e-4, 6.98e-8, 1943e-8, 142e-8), rel=1e-12)
    assert model.groups["PRP"].mass_per_m_t == pytest.approx(0.0223725, rel=1e-12)
    assert model.groups["PRP"].young_kpa == pytest.approx(2e8)


def _user_wf_deck(radius: str, *, explicit: bool = False) -> str:
    """Bentley SACS v26 SECT type 16–18, properties 19–48 and root radius 72–76."""
    deck = _plain_member_deck()
    card = next(line for line in deck.splitlines() if line.startswith("SECT USER"))
    properties = card[18:48] if explicit else " " * 30
    return deck.replace(card, f"{card[:14]} WF {properties}{card[48:71]}{radius:>5}")


@pytest.mark.parametrize("radius", ["1.20", "-1.20", "NaN"])
def test_derived_wf_refuses_unsupported_fillet(radius):
    # Four 1.20 cm fillets add (4 - pi) * 1.20**2 cm² to the three rectangles.
    with pytest.raises(SacsInputError, match="fillet"):
        parse_sacinp(_user_wf_deck(radius))


def test_zero_fillet_and_complete_overrides():
    sharp = parse_sacinp(_user_wf_deck("0.00"))
    # Two flanges and the clear web, in cm², at 7.85 t/m³.
    area = 2 * 10 * 0.85 + (20 - 2 * 0.85) * 0.56
    assert sharp.groups["PRP"].mass_per_m_t == pytest.approx(area * 1e-4 * 7.85)
    explicit = parse_sacinp(_user_wf_deck("1.20", explicit=True))
    assert explicit.groups["PRP"].mass_per_m_t == pytest.approx(0.0223725)


@pytest.mark.parametrize("kind", ["WFC", "WFX"])
def test_sect_type_includes_column_18(kind):
    deck = _plain_member_deck().replace("SECT BUILT    WF  ", f"SECT BUILT     {kind}")
    with pytest.raises(SacsInputError, match=kind):
        parse_sacinp(deck)


def test_steel_mass_of_plain_member_deck(model):
    # 0.044745 t/m x 5 m (101-102 without offsets) + 0.0223725 t/m x 4 m
    total = sum(model.member_mass_t(m) for m in model.members)
    assert total == pytest.approx(0.044745 * 5 + 0.0223725 * 4, rel=1e-12)


def test_wf_section_has_no_single_tube_inertia(model):
    assert "I" not in model.groups["DIM"].section


def test_unknown_section_name_is_refused():
    text = _plain_member_deck().replace("GRUP PRP USER ", "GRUP PRP NONE ")
    with pytest.raises(SacsInputError, match="NONE"):
        parse_sacinp(text)


def test_non_wf_section_type_is_refused():
    text = _plain_member_deck().replace("SECT USER     WF", "SECT USER     TUB")
    with pytest.raises(SacsInputError, match="TUB"):
        parse_sacinp(text)


def test_member2_local_offsets_match_the_readme_hand_case():
    """README "Local offsets by hand": x = (0.6, 0.8, 0), y = (-0.8, 0.6, 0), z = (0, 0, 1)."""
    model = parse_sacinp(DECK)
    member = model.find_member("101", "102")
    assert member.offset_a_m == pytest.approx((0.04, 0.22, 0.05), abs=1e-12)  # 20x + 10y + 5z cm
    assert member.offset_b_m == pytest.approx((-0.10, -0.30, -0.05), abs=1e-12)  # -30x - 10y - 5z cm
    end_a, end_b = model.member_ends(member)
    assert end_a == pytest.approx((0.04, 0.22, 0.05), abs=1e-12)
    assert end_b == pytest.approx((2.90, 3.70, -0.05), abs=1e-12)
    length = (4.5**2 + 0.2**2 + 0.1**2) ** 0.5
    assert model.member_length(member) == pytest.approx(length, rel=1e-12)  # 4.50555213 m
    total = sum(model.member_mass_t(m) for m in model.members)
    assert total == pytest.approx(7.85e-4 * (57 * length + 28.5 * 4), rel=1e-12)  # 0.2910909301 t


def _deck_with(member_card: str, offsets_card: str | None = None) -> str:
    lines = DECK.read_text(encoding="ascii").splitlines()
    out = []
    for line in lines:
        if line.startswith("MEMBER2"):
            line = member_card
        elif line.startswith("MEMBER OFFSETS") and offsets_card is not None:
            line = offsets_card
        out.append(line)
    return "\n".join(out) + "\n"


def test_member2_on_a_vertical_member_is_refused():
    # 102-103 is vertical; the local y axis of a vertical member is not established.
    text = _deck_with("MEMBER2 102 103 DIM").replace("MEMBER  102 103 PRP", "MEMBER  101 102 PRP")
    with pytest.raises(SacsInputError, match="vertical member 102-103"):
        parse_sacinp(text)


def test_member2_with_a_roll_angle_is_refused():
    card = "MEMBER2 101 102 DIM".ljust(35) + "  30.0"  # roll in columns 36-41
    with pytest.raises(SacsInputError, match="roll"):
        parse_sacinp(_deck_with(card))


def test_member2_with_local_z_reference_joint_is_refused():
    # SACS v26 MEMBER 42-45: joint 103 makes 50 cm along local Z
    # (-0.4, 0.3, 0) m at each end instead of (0, 0, 0.5) m.
    card = "MEMBER2 101 102 DIM".ljust(41) + " 103"
    offsets = "MEMBER OFFSETS".ljust(35) + "".join(f"{v:6}" for v in (0, 0, 50, 0, 0, 50))
    deck = _deck_with(card, offsets).replace("JOINT  103    3.00   4.00   4.00", "JOINT  103   -1.00   7.00   0.00")
    with pytest.raises(SacsInputError, match="reference joint.*42-45"):
        parse_sacinp(deck)


def test_member2_with_global_offsets_card_differs_from_flag_1():
    # The same six numbers read in global axes (flag 1) give other end points.
    flag1 = parse_sacinp(_deck_with("MEMBER1 101 102 DIM"))
    assert flag1.find_member("101", "102").offset_a_m == pytest.approx((0.20, 0.10, 0.05), abs=1e-12)
