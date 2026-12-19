"""The one list of OrcaFlex text data file section names used by this package.

``yaml_validator``, ``format_converter.section_mapping`` and
``format_converter.format_detector`` used to hold three lists that disagreed
(#4955): the detector did not know ``ClumpTypes`` or ``CodeChecks``, and the
validator called ``FlexJoints`` unknown while the converter gave it a file.

``CONFIRMED_SECTIONS`` occur as a top-level key in at least one file in this
repository whose header says it was written by OrcaFlex
(``tests/solvers/orcaflex/test_validators_one_rule_4955.py`` names the files).
``UNCONFIRMED_SECTIONS`` are used by this package but occur in no such file.
They are recognised, so a file that has them is still read, and the validator
warns that OrcaFlex may not accept the name.
"""

from __future__ import annotations

CONFIRMED_SECTIONS: frozenset[str] = frozenset({
    "General", "VariableData", "ExpansionTables", "RayleighDampingCoefficients",
    "Environment", "VesselTypes", "LineTypes", "ClumpTypes", "WingTypes",
    "FlexJointTypes", "StiffenerTypes", "SupportTypes", "MorisonElementTypes",
    "P-yModels", "Vessels", "Lines", "6DBuoys", "3DBuoys", "Shapes",
    "Constraints", "Links", "Winches", "Turbines", "MultibodyGroups",
    "FrictionCoefficients", "LineContactData", "CodeChecks", "Groups",
})

UNCONFIRMED_SECTIONS: frozenset[str] = frozenset({
    "AttachedBuoys", "BrowserGroups", "Buoys", "BuoyTypes", "DragChains",
    "DragChainTypes", "FlexJoints", "LineContents", "Shear7Data",
    "SolidFrictionCoefficients", "SolidTypes", "Supports", "TurbineTypes",
    "VIVAData", "WakeModels",
})

SECTION_NAMES: frozenset[str] = CONFIRMED_SECTIONS | UNCONFIRMED_SECTIONS
