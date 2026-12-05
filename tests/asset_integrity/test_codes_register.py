# ABOUTME: Keeps docs/domains/codes-register.md in sync with codes.REGISTER —
# ABOUTME: every registered CodeReference standard must be documented.
from pathlib import Path

from digitalmodel import codes

_REGISTER_DOC = (
    Path(__file__).resolve().parents[2] / "docs" / "domains" / "codes-register.md"
)


def test_register_doc_exists():
    assert _REGISTER_DOC.is_file(), f"missing {_REGISTER_DOC}"


def test_every_registered_code_is_documented():
    text = _REGISTER_DOC.read_text(encoding="utf-8")
    missing = [
        ref.standard
        for ref in codes.REGISTER.values()
        if ref.standard not in text
    ]
    assert not missing, f"codes missing from codes-register.md: {missing}"


def test_register_is_nonempty_and_well_formed():
    assert codes.REGISTER
    assert all(isinstance(r, codes.CodeReference) for r in codes.REGISTER.values())
    assert all(r.standard for r in codes.REGISTER.values())


def _register_row(standard):
    """Cells of the one register table row whose first cell is ``standard``."""
    rows = [line.split("|")[1:-1] for line in _REGISTER_DOC.read_text(
        encoding="utf-8").splitlines() if line.startswith(f"| {standard} |")]
    assert len(rows) == 1, f"{standard}: expected one register row, got {len(rows)}"
    return [cell.strip() for cell in rows[0]]


def test_plated_buckling_rows_match_the_constants():
    # #4639: the C201 row lists every module stamping the constant, and the
    # CN 30.1 edition is an explicit open item, never a guessed year.
    c201 = _register_row("DNV-RP-C201")
    assert c201[1] == codes.DNV_RP_C201.edition
    for module in ("grillage_buckling.py", "girder_web_frame.py"):
        assert module in c201[2]
    cn = _register_row("DNV CN 30.1")
    assert codes.DNV_CN_30_1.edition == "edition to confirm"
    assert cn[1] == codes.DNV_CN_30_1.edition


def test_session_codes_present():
    # The tubular-product and ship-structural codes added with the register.
    for name in ("API_5CT", "API_5C3", "API_11B", "IACS_S11", "IACS_S11A",
                 "DNV_RU_SHIP", "IACS_CSR"):
        assert name in codes.REGISTER, f"{name} not registered"
