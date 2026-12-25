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


def test_session_codes_present():
    # The tubular-product and ship-structural codes added with the register.
    for name in ("API_5CT", "API_5C3", "API_11B", "IACS_S11", "IACS_S11A",
                 "DNV_RU_SHIP", "IACS_CSR"):
        assert name in codes.REGISTER, f"{name} not registered"


def test_ffs_citation_register_and_rows():
    assert codes.DNV_RP_F101.edition == "January 2015"
    assert codes.API_579.edition == "2021"
    assert codes.ASME_B31_8.edition == "2020"
    screening = codes.REGISTER["ASME_B31_8_SCREENING"]
    assert screening.label == "ASME B31.8 (2022)"

    rows = [
        [cell.strip() for cell in line.strip("|").split("|")]
        for line in _REGISTER_DOC.read_text(encoding="utf-8").splitlines()
        if line.startswith("| ")
    ]
    assert [screening.standard, screening.edition,
            "`asset_integrity/assessment/level1_screener.py` (`ASME_B31_8_SCREENING`)",
            "`test_pipeline_ffs_assessment`"] in rows
    assert any(row[:2] == ["ASME B31.8", "2020"] and "asme_b31_8.py" in row[2]
               for row in rows)
    assert any(row[:2] == ["DNV-RP-F101", "January 2015"] for row in rows)


def test_api_rp_2rd_label_is_the_1998_recommended_practice():
    # #6319 item 8: the Recommended Practice exists only as the 1st edition,
    # June 1998, reaffirmed May 2006 (30 CFR 250.198 incorporation list).
    # 2013 is the edition of API STD 2RD, a separate document.
    rp = codes.API_RP_2RD
    assert rp.edition == "1998"
    assert rp.label == "API RP 2RD (1998)"
    assert "Tension-Leg Platforms" in rp.title
    assert codes.API_STD_2RD.label == "API STD 2RD (2013)"
    rows = [
        [cell.strip() for cell in line.strip("|").split("|")]
        for line in _REGISTER_DOC.read_text(encoding="utf-8").splitlines()
        if line.startswith("| ")
    ]
    assert any(row[:2] == ["API RP 2RD", "1998"] for row in rows)
    assert not any(row[:2] == ["API RP 2RD", "2013"] for row in rows)


def test_rp_2rd_edition_prose_matches_the_1998_label():
    # #6713 review 2, item 1: with the RP field set to the 30 CFR 250.198
    # edition, published prose may no longer call it main's unverified value.
    audit = _REGISTER_DOC.parents[1] / "standards" / "riser-citation-audit.md"
    register = " ".join(_REGISTER_DOC.read_text(encoding="utf-8").split())
    audit_text = " ".join(audit.read_text(encoding="utf-8").split())
    assert "The RP edition field retains main's value" not in register
    assert "outside caller-visible labels" not in register
    assert ("The RP edition field is the 30 CFR 250.198 value; the "
            "implementation is not yet compared with that document.") in register
    assert "the register's RP year remains unverified" not in audit_text
    assert ("the implementation is not yet compared with the register's "
            "1998 document") in audit_text


def test_sensitivity_map_riser_scope_names_the_1998_label():
    # #6713 review s3, item 1: the sensitivity map's riser row quoted the
    # register's old 2013 RP label; the register now says 1998.
    docs = _REGISTER_DOC.parents[1] / "domains"
    expected = ("The register labels RP 2RD as 1998. Equivalence of this "
                "implementation to that RP (US2) is not established.")
    for name in ("sensitivity-map.md", "sensitivity-map.yaml"):
        text = " ".join((docs / name).read_text(encoding="utf-8").split())
        assert "RP 2RD as 2013" not in text, name
        assert expected in text, name
