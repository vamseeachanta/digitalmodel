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


def test_full_deck_is_still_refused_at_member2_local_offsets():
    with pytest.raises(SacsInputError, match="local axes"):
        parse_sacinp(DECK)
