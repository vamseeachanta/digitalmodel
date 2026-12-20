# ABOUTME: DNV-RP-C203 edition -> S-N table-ID map, the single source for table
# ABOUTME: citations in the fatigue package (#2161). Labels only; no curve values.
"""DNV-RP-C203 edition and table identifiers.

The S-N curve tables moved between editions:

========  =========  ================  =============  ==============
Edition   In air     Seawater with CP  Tubular joints Free corrosion
========  =========  ================  =============  ==============
2011      Table 2-1  Table 2-2         (not mapped)   Table 2-3
2019      Table 2-1  Table 2-2         Table 2-3      Table 2-4
2021      Table 2-1  Table 2-2         Table 2-3      Table 2-4
========  =========  ================  =============  ==============

2021 is the amendment of the 2019 edition and keeps its table layout.
Weld detail classification sits in Appendix A (Tables A-1 to A-10) in both
layouts.

:data:`DNV_RP_C203_IMPLEMENTED_EDITION` names the table-numbering layout
recorded under #2161 (2019/2021). The values were not checked against that
edition; the name is kept for existing callers.

:data:`DNV_RP_C203_VERIFIED_EDITION` is the edition the stored values in
:mod:`digitalmodel.fatigue.c203_sn_tables` are verified against (Tables 2-1
to 2-3, #2165).

:data:`DNV_RP_C203_RESULT_EDITION` is the edition that results name (#1588):
the verified edition. Whether the 2019, 2021 or 2024 editions tabulate the
same values is not established; they were not checked.
"""

from __future__ import annotations

from typing import Final, Mapping

#: Table-numbering layout recorded under #2161; values not checked against it.
DNV_RP_C203_IMPLEMENTED_EDITION: Final[str] = "2021"

#: Edition the stored S-N values are verified against (#2165).
DNV_RP_C203_VERIFIED_EDITION: Final[str] = "2011"

#: Edition that results name: only the verified edition (#1588).
DNV_RP_C203_RESULT_EDITION: Final[str] = DNV_RP_C203_VERIFIED_EDITION

_LAYOUT_2019: Final[Mapping[str, str]] = {
    "air": "Table 2-1",
    "seawater_cp": "Table 2-2",
    "tubular_joint": "Table 2-3",
    "free_corrosion": "Table 2-4",
}

#: S-N table ID by edition and environment. Unmapped entries are not
#: established here and raise ``KeyError`` rather than guess.
DNV_RP_C203_SN_TABLES: Final[Mapping[str, Mapping[str, str]]] = {
    "2011": {
        "air": "Table 2-1",
        "seawater_cp": "Table 2-2",
        "free_corrosion": "Table 2-3",
    },
    "2019": _LAYOUT_2019,
    "2021": _LAYOUT_2019,
}

#: Location of the weld detail classification tables (2011 and 2019/2021).
DNV_RP_C203_DETAIL_CLASSIFICATION: Final[str] = "Appendix A (Tables A-1 to A-10)"


def c203_sn_table(
    environment: str, edition: str = DNV_RP_C203_IMPLEMENTED_EDITION
) -> str:
    """Return the DNV-RP-C203 table ID holding ``environment`` curves in ``edition``.

    Raises ``KeyError`` for an edition or environment that is not mapped.
    """
    try:
        return DNV_RP_C203_SN_TABLES[edition][environment]
    except KeyError:
        raise KeyError(
            f"DNV-RP-C203 table for environment={environment!r}, "
            f"edition={edition!r} is not mapped"
        ) from None


def c203_label(edition: str = DNV_RP_C203_IMPLEMENTED_EDITION) -> str:
    """``"DNV-RP-C203 (<edition>)"`` label for ``edition``.

    Raises ``KeyError`` for an edition that is not mapped.
    """
    if edition not in DNV_RP_C203_SN_TABLES:
        raise KeyError(f"DNV-RP-C203 edition {edition!r} is not mapped")
    return f"DNV-RP-C203 ({edition})"
