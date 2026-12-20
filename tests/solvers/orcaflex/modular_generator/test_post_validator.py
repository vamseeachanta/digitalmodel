"""Tests for post-generation cross-builder validation.

Validates that PostGenerationValidator correctly detects:
- Missing line type references
- Missing vessel references in line connections
- Duplicate object names
- Invalid winch vessel references
- Valid built-in connection targets (Anchored, Fixed, etc.)
"""

from __future__ import annotations

import pytest

from digitalmodel.solvers.orcaflex.modular_generator.post_validator import (
    PostGenerationValidator,
    ValidationWarning,
)


@pytest.fixture
def validator() -> PostGenerationValidator:
    return PostGenerationValidator()


def _make_valid_model() -> dict[str, dict]:
    """Build a minimal valid model with consistent cross-references."""
    return {
        "04_line_types.yml": {
            "LineTypes": [
                {"Name": "Chain_LT"},
                {"Name": "Wire_LT"},
            ],
        },
        "05_vessel_types.yml": {
            "VesselTypes": [
                {"Name": "Barge Type"},
            ],
        },
        "06_vessels.yml": {
            "Vessels": [
                {"Name": "Barge1", "VesselType": "Barge Type"},
            ],
        },
        "07_lines.yml": {
            "Lines": [
                {
                    "Name": "Mooring1",
                    "LineType, Length, TargetSegmentLength": [
                        ["Chain_LT", 100, 5],
                        ["Wire_LT", 200, 5],
                    ],
                    "Connection, ConnectionX, ConnectionY, ConnectionZ, "
                    "ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, "
                    "ConnectionReleaseStage, ConnectionzRelativeTo": [
                        ["Barge1", 0, 0, 0, 0, 90, 0, None],
                        ["Anchored", 100, 0, 0, 0, 90, 0, None],
                    ],
                },
            ],
        },
        "11_winches.yml": {
            "Winches": [
                {
                    "Name": "Tensioner1",
                    "Connection": ["Barge1", "Mooring1"],
                },
            ],
        },
    }


class TestValidModel:
    """Tests with a valid model (expect zero warnings)."""

    def test_valid_model_no_warnings(self, validator: PostGenerationValidator):
        files = _make_valid_model()
        warnings = validator.validate_data(files)
        assert warnings == []

    def test_anchored_connection_no_warning(self, validator: PostGenerationValidator):
        """'Anchored' is a built-in OrcaFlex keyword, not a user object."""
        files = {
            "04_line_types.yml": {
                "LineTypes": [{"Name": "Chain_LT"}],
            },
            "07_lines.yml": {
                "Lines": [
                    {
                        "Name": "Line1",
                        "LineType, Length, TargetSegmentLength": [
                            ["Chain_LT", 100, 5],
                        ],
                        "Connection, ConnectionX, ConnectionY, ConnectionZ, "
                        "ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, "
                        "ConnectionReleaseStage, ConnectionzRelativeTo": [
                            ["Fixed", 0, 0, 0, 0, 90, 0, None],
                            ["Anchored", 100, 0, 0, 0, 90, 0, None],
                        ],
                    },
                ],
            },
        }
        warnings = validator.validate_data(files)
        assert warnings == []

    def test_fixed_connection_no_warning(self, validator: PostGenerationValidator):
        """'Fixed' is a built-in OrcaFlex keyword."""
        files = {
            "04_line_types.yml": {
                "LineTypes": [{"Name": "Chain_LT"}],
            },
            "07_lines.yml": {
                "Lines": [
                    {
                        "Name": "Line1",
                        "LineType, Length, TargetSegmentLength": [
                            ["Chain_LT", 100, 5],
                        ],
                        "Connection, ConnectionX, ConnectionY, ConnectionZ, "
                        "ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, "
                        "ConnectionReleaseStage, ConnectionzRelativeTo": [
                            ["Fixed", 0, 0, 0, 0, 90, 0, None],
                            ["Fixed", 100, 0, 0, 0, 90, 0, None],
                        ],
                    },
                ],
            },
        }
        warnings = validator.validate_data(files)
        assert warnings == []


class TestLineTypeReferences:
    """Tests for missing line type references."""

    def test_missing_line_type_error(self, validator: PostGenerationValidator):
        files = {
            "04_line_types.yml": {
                "LineTypes": [{"Name": "Chain_LT"}],
            },
            "07_lines.yml": {
                "Lines": [
                    {
                        "Name": "Line1",
                        "LineType, Length, TargetSegmentLength": [
                            ["Chain_LT", 100, 5],
                            ["NONEXISTENT_LT", 200, 5],
                        ],
                        "Connection, ConnectionX, ConnectionY, ConnectionZ, "
                        "ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, "
                        "ConnectionReleaseStage, ConnectionzRelativeTo": [
                            ["Fixed", 0, 0, 0, 0, 90, 0, None],
                            ["Anchored", 100, 0, 0, 0, 90, 0, None],
                        ],
                    },
                ],
            },
        }
        warnings = validator.validate_data(files)
        errors = [w for w in warnings if w.level == "error" and w.category == "reference"]
        assert len(errors) == 1
        assert "NONEXISTENT_LT" in errors[0].message
        assert "Line1" in errors[0].message

    def test_no_line_types_section_skips_check(self, validator: PostGenerationValidator):
        """If no LineTypes section exists at all, skip the check."""
        files = {
            "07_lines.yml": {
                "Lines": [
                    {
                        "Name": "Line1",
                        "LineType, Length, TargetSegmentLength": [
                            ["AnyType", 100, 5],
                        ],
                        "Connection, ConnectionX, ConnectionY, ConnectionZ, "
                        "ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, "
                        "ConnectionReleaseStage, ConnectionzRelativeTo": [
                            ["Fixed", 0, 0, 0, 0, 90, 0, None],
                            ["Anchored", 100, 0, 0, 0, 90, 0, None],
                        ],
                    },
                ],
            },
        }
        warnings = validator.validate_data(files)
        lt_errors = [
            w for w in warnings
            if w.category == "reference" and "LineType" in w.message
        ]
        assert lt_errors == []


class TestVesselReferences:
    """Tests for vessel reference validation in line connections."""

    def test_missing_vessel_connection_error(self, validator: PostGenerationValidator):
        files = {
            "04_line_types.yml": {
                "LineTypes": [{"Name": "Chain_LT"}],
            },
            "07_lines.yml": {
                "Lines": [
                    {
                        "Name": "Mooring1",
                        "LineType, Length, TargetSegmentLength": [
                            ["Chain_LT", 100, 5],
                        ],
                        "Connection, ConnectionX, ConnectionY, ConnectionZ, "
                        "ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, "
                        "ConnectionReleaseStage, ConnectionzRelativeTo": [
                            ["GhostVessel", 0, 0, 0, 0, 90, 0, None],
                            ["Anchored", 100, 0, 0, 0, 90, 0, None],
                        ],
                    },
                ],
            },
        }
        warnings = validator.validate_data(files)
        errors = [
            w for w in warnings
            if w.level == "error" and "GhostVessel" in w.message
        ]
        assert len(errors) >= 1
        assert "End A" in errors[0].message

    def test_connection_to_6d_buoy_valid(self, validator: PostGenerationValidator):
        """Lines can connect to 6D buoys, not just vessels."""
        files = {
            "04_line_types.yml": {
                "LineTypes": [{"Name": "Chain_LT"}],
            },
            "08_buoys.yml": {
                "6DBuoys": [{"Name": "6D buoy1"}],
            },
            "07_lines.yml": {
                "Lines": [
                    {
                        "Name": "Line1",
                        "LineType, Length, TargetSegmentLength": [
                            ["Chain_LT", 100, 5],
                        ],
                        "Connection, ConnectionX, ConnectionY, ConnectionZ, "
                        "ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, "
                        "ConnectionReleaseStage, ConnectionzRelativeTo": [
                            ["Fixed", 0, 0, 0, 0, 90, 0, None],
                            ["6D buoy1", 0, 0, 0, 0, 90, 0, None],
                        ],
                    },
                ],
            },
        }
        warnings = validator.validate_data(files)
        vessel_errors = [
            w for w in warnings
            if w.category == "reference" and "Vessel" in w.message
        ]
        assert vessel_errors == []


class TestWinchReferences:
    """Tests for winch vessel/line reference validation."""

    def test_winch_missing_vessel_error(self, validator: PostGenerationValidator):
        files = {
            "07_lines.yml": {
                "Lines": [{"Name": "Pipeline1"}],
            },
            "11_winches.yml": {
                "Winches": [
                    {
                        "Name": "Tensioner1",
                        "Connection": ["NonExistentVessel", "Pipeline1"],
                    },
                ],
            },
        }
        warnings = validator.validate_data(files)
        errors = [
            w for w in warnings
            if w.level == "error" and "NonExistentVessel" in w.message
        ]
        assert len(errors) == 1
        assert "vessel" in errors[0].message.lower()

    def test_winch_missing_line_error(self, validator: PostGenerationValidator):
        files = {
            "06_vessels.yml": {
                "Vessels": [{"Name": "Barge1"}],
            },
            "11_winches.yml": {
                "Winches": [
                    {
                        "Name": "Tensioner1",
                        "Connection": ["Barge1", "MissingLine"],
                    },
                ],
            },
        }
        warnings = validator.validate_data(files)
        errors = [
            w for w in warnings
            if w.level == "error" and "MissingLine" in w.message
        ]
        assert len(errors) == 1
        assert "line" in errors[0].message.lower()

    def test_winch_valid_references(self, validator: PostGenerationValidator):
        files = {
            "06_vessels.yml": {
                "Vessels": [{"Name": "Barge1"}],
            },
            "07_lines.yml": {
                "Lines": [{"Name": "Pipeline1"}],
            },
            "11_winches.yml": {
                "Winches": [
                    {
                        "Name": "Tensioner1",
                        "Connection": ["Barge1", "Pipeline1"],
                    },
                ],
            },
        }
        warnings = validator.validate_data(files)
        winch_errors = [
            w for w in warnings
            if w.category == "reference" and "Winch" in w.message
        ]
        assert winch_errors == []

    def test_native_winch_cannot_connect_to_itself(
        self, validator: PostGenerationValidator
    ):
        # A winch is not a connection object; the legacy host check rejected it.
        files = {
            "06_vessels.yml": {"Vessels": [{"Name": "Barge1"}]},
            "07_lines.yml": {"Lines": [{"Name": "Leg1"}]},
            "11_winches.yml": {
                "Winches": [
                    {
                        "Name": "Winch1",
                        "Connection, ConnectionX, ConnectionY, ConnectionZ, "
                        "ConnectionzRelativeTo": [
                            ["Winch1", 20, 0, 0],
                            ["Leg1", 0, 0, 0, "End B"],
                        ],
                    },
                ],
            },
        }
        warnings = validator.validate_data(files)
        errors = [
            w for w in warnings
            if w.level == "error" and "connection target 'Winch1'" in w.message
        ]
        assert len(errors) == 1


class TestDuplicateNames:
    """Tests for duplicate object name detection."""

    def test_duplicate_vessel_name_error(self, validator: PostGenerationValidator):
        files = {
            "06_vessels.yml": {
                "Vessels": [
                    {"Name": "Barge1"},
                    {"Name": "Barge1"},
                ],
            },
        }
        warnings = validator.validate_data(files)
        dups = [w for w in warnings if w.category == "duplicate"]
        assert len(dups) == 1
        assert "Barge1" in dups[0].message
        assert dups[0].level == "error"

    def test_duplicate_across_files_error(self, validator: PostGenerationValidator):
        """Same vessel name in two different files must produce an error."""
        files = {
            "06_vessels.yml": {
                "Vessels": [{"Name": "Barge1"}],
            },
            "20_generic_objects.yml": {
                "Vessels": [{"Name": "Barge1"}],
            },
        }
        warnings = validator.validate_data(files)
        dups = [w for w in warnings if w.category == "duplicate"]
        assert len(dups) == 1
        assert "Barge1" in dups[0].message

    def test_duplicate_different_sections_error(self, validator: PostGenerationValidator):
        """Object names share one namespace across section types."""
        files = {
            "06_vessels.yml": {
                "Vessels": [{"Name": "Barge1"}],
            },
            "07_lines.yml": {
                "Lines": [{"Name": "Barge1"}],
            },
        }
        warnings = validator.validate_data(files)
        dups = [w for w in warnings if w.category == "duplicate"]
        assert len(dups) == 1
        assert dups[0].level == "error"


class TestConnectionTargets:
    """Tests for broad connection target validation."""

    @pytest.mark.parametrize(("key", "end"), [("EndAConnection", "End A"), ("EndBConnection", "End B")])
    def test_scalar_line_connection_reports_missing_target(self, validator, key, end):
        files = {"objects.yml": {"Lines": [{"Name": "Leg1", key: "MissingHost"}]}}
        assert validator.validate_data(files) == [ValidationWarning(
            level="error",
            category="reference",
            message=(
                f"Line 'Leg1' {end} references 'MissingHost' which "
                "is not a defined Vessel, 6D Buoy, 3D Buoy, Constraint, "
                "Turbine, other Line, or built-in connection"
            ),
            file="objects.yml",
            object_name="Leg1",
        )]

    @pytest.mark.parametrize("key", ["EndAConnection", "EndBConnection"])
    @pytest.mark.parametrize("section", [
        "Vessels", "6DBuoys", "3DBuoys", "Lines", "Constraints", "Turbines",
    ])
    def test_scalar_line_connection_resolves_named_target(self, validator, key, section):
        files = {"objects.yml": {
            section: [{"Name": "Host"}],
        }}
        files["objects.yml"].setdefault("Lines", []).append({"Name": "Leg1", key: "host"})
        assert validator.validate_data(files) == []

    @pytest.mark.parametrize("end_index", [0, 1])
    @pytest.mark.parametrize("section", [
        "Vessels", "6DBuoys", "3DBuoys", "Lines", "Constraints", "Turbines",
    ])
    def test_tabular_line_connection_resolves_named_target(self, validator, end_index, section):
        rows = [["Fixed", 0, 0, 0], ["Anchored", 0, 0, 0]]
        rows[end_index][0] = "host"
        files = {"objects.yml": {section: [{"Name": "Host"}]}}
        files["objects.yml"].setdefault("Lines", []).append({
            "Name": "Leg1", "Connection, ConnectionX, ConnectionY, ConnectionZ": rows,
        })
        assert validator.validate_data(files) == []

    @pytest.mark.parametrize(("key", "end"), [
        ("EndAConnection", "End A"), ("EndBConnection", "End B"),
    ])
    @pytest.mark.parametrize("section", [
        "LineTypes", "VesselTypes", "WingTypes", "Shapes", "Links", "Winches",
    ])
    @pytest.mark.parametrize("tabular", [False, True])
    def test_line_connection_rejects_non_parent_target(self, validator, key, end, section, tabular):
        connection = {key: "host"}
        if tabular:
            rows = [["Fixed", 0, 0, 0], ["Anchored", 0, 0, 0]]
            rows[0 if key == "EndAConnection" else 1][0] = "host"
            connection = {"Connection, ConnectionX, ConnectionY, ConnectionZ": rows}
        files = {"objects.yml": {
            section: [{"Name": "Host"}],
            "Lines": [{"Name": "Leg1", **connection}],
        }}
        assert validator.validate_data(files) == [ValidationWarning(
            level="error",
            category="reference",
            message=(
                f"Line 'Leg1' {end} references 'host' which "
                "is not a defined Vessel, 6D Buoy, 3D Buoy, Constraint, "
                "Turbine, other Line, or built-in connection"
            ),
            file="objects.yml",
            object_name="Leg1",
        )]

    @pytest.mark.parametrize(("key", "end"), [
        ("EndAConnection", "End A"), ("EndBConnection", "End B"),
    ])
    @pytest.mark.parametrize("target", [["Host"], {"Name": "Host"}, [], {}])
    def test_scalar_line_connection_reports_container(self, validator, key, end, target):
        files = {"objects.yml": {
            "Vessels": [{"Name": "Host"}, {"Name": str(target)}],
            "Lines": [{"Name": "Leg1", key: target}],
        }}
        assert validator.validate_data(files) == [ValidationWarning(
            level="error",
            category="reference",
            message=(
                f"Line 'Leg1' {end} connection is a {type(target).__name__}, "
                "not the name of a defined Vessel, 6D Buoy, 3D Buoy, "
                "Constraint, Turbine, other Line, or built-in connection"
            ),
            file="objects.yml",
            object_name="Leg1",
        )]

    def test_container_diagnostic_does_not_render_the_value(self, validator):
        target = {"Name": "Host", "Rows": [list(range(50))] * 50}
        files = {"objects.yml": {"Lines": [{"Name": "Leg1", "EndAConnection": target}]}}
        [warning] = validator.validate_data(files)
        assert warning.message == (
            "Line 'Leg1' End A connection is a dict, not the name of a "
            "defined Vessel, 6D Buoy, 3D Buoy, Constraint, Turbine, other "
            "Line, or built-in connection"
        )

    @pytest.mark.parametrize("end_index", [0, 1])
    def test_tabular_container_cell_reports_type(self, validator, end_index):
        rows = [["Fixed", 0, 0, 0], ["Anchored", 0, 0, 0]]
        rows[end_index][0] = ["Host"]
        files = {"objects.yml": {"Lines": [{
            "Name": "Leg1", "Connection, ConnectionX, ConnectionY, ConnectionZ": rows,
        }]}}
        end = "End A" if end_index == 0 else "End B"
        assert [w.message for w in validator.validate_data(files)] == [
            f"Line 'Leg1' {end} connection is a list, not the name of a "
            "defined Vessel, 6D Buoy, 3D Buoy, Constraint, Turbine, other "
            "Line, or built-in connection"
        ]

    # Headers that place the Connection column elsewhere or omit X; the
    # target is read from the named column (Orcina text data file format).
    _REORDERED_HEADERS = [
        ("ConnectionX, Connection, ConnectionY, ConnectionZ", 1),
        ("ConnectionX, ConnectionY, ConnectionZ, Connection", 3),
        ("Connection, ConnectionY, ConnectionZ", 0),
        ("Connection", 0),
        ("ConnectionX ,  Connection , ConnectionZ", 1),
    ]

    @pytest.mark.parametrize(("header", "column"), _REORDERED_HEADERS)
    @pytest.mark.parametrize("end_index", [0, 1])
    def test_named_connection_column_detects_self(self, validator, header, column, end_index):
        width = len(header.split(","))
        rows = [[0] * width, [0] * width]
        rows[0][column], rows[1][column] = "Fixed", "Anchored"
        rows[end_index][column] = "7"
        files = {"objects.yml": {"Lines": [{"Name": "7", header: rows}]}}
        end = "End A" if end_index == 0 else "End B"
        assert [w.message for w in validator.validate_data(files)] == [
            f"Line '7' {end} cannot connect to itself via '7'"
        ]

    @pytest.mark.parametrize(("header", "column"), _REORDERED_HEADERS)
    @pytest.mark.parametrize("end_index", [0, 1])
    def test_named_connection_column_reports_missing_target(
        self, validator, header, column, end_index
    ):
        width = len(header.split(","))
        rows = [[0] * width, [0] * width]
        rows[0][column], rows[1][column] = "Fixed", "Anchored"
        rows[end_index][column] = "MissingHost"
        files = {"objects.yml": {"Lines": [{"Name": "Leg1", header: rows}]}}
        end = "End A" if end_index == 0 else "End B"
        assert [w.message for w in validator.validate_data(files)] == [
            f"Line 'Leg1' {end} references 'MissingHost' which is not a "
            "defined Vessel, 6D Buoy, 3D Buoy, Constraint, Turbine, other "
            "Line, or built-in connection"
        ]

    def test_coordinate_cell_equal_to_line_name_is_not_a_self_connection(self, validator):
        # Before #4255 the first cell was taken as the target, so a reordered
        # header accepted [7, Fixed] as a self-connection or missed [0, "7"].
        rows = [[7, "Fixed", 0, 0], [7, "Anchored", 0, 0]]
        files = {"objects.yml": {"Lines": [{
            "Name": "7", "ConnectionX, Connection, ConnectionY, ConnectionZ": rows,
        }]}}
        assert validator.validate_data(files) == []

    def test_coordinates_only_table_is_ignored(self, validator):
        rows = [[7, 0, 0], [7, 0, 0]]
        files = {"objects.yml": {"Lines": [{
            "Name": "7", "ConnectionX, ConnectionY, ConnectionZ": rows,
        }]}}
        assert validator.validate_data(files) == []

    def test_mid_line_connection_table_is_not_read_as_end_connections(self, validator):
        # The mid-line header has no exact ``Connection`` column; its rows
        # start with an arc length that may equal a numeric line name.
        files = {"objects.yml": {"Lines": [{
            "Name": "10",
            "Connection, ConnectionX, ConnectionY, ConnectionZ": [
                ["Fixed", 0, 0, 0], ["Anchored", 0, 0, 0],
            ],
            "MidLineConnectionArclength, MidLineConnection, MidLineConnectionX": [
                [10, "Fixed", 0],
            ],
        }]}}
        assert validator.validate_data(files) == []

    @pytest.mark.parametrize(("key", "end"), [
        ("EndAConnection", "End A"), ("EndBConnection", "End B"),
    ])
    @pytest.mark.parametrize(("line_name", "target"), [
        ("Leg1", "Leg1"), ("Leg1", "lEG1"),
        ("7", "7"), ("7", 7), (7, "7"), (7, 7),
        ("0", "0"), ("0", 0), (0, "0"), (0, 0),
        ("1.5", "1.5"), ("1.5", 1.5),
    ])
    @pytest.mark.parametrize("tabular", [False, True])
    def test_line_connection_rejects_self(self, validator, key, end, line_name, target, tabular):
        connection = {key: target}
        if tabular:
            rows = [["Fixed", 0, 0, 0], ["Anchored", 0, 0, 0]]
            rows[0 if key == "EndAConnection" else 1][0] = target
            connection = {"Connection, ConnectionX, ConnectionY, ConnectionZ": rows}
        files = {"objects.yml": {"Lines": [{"Name": line_name, **connection}]}}
        assert validator.validate_data(files) == [ValidationWarning(
            level="error",
            category="reference",
            message=f"Line '{line_name}' {end} cannot connect to itself via '{target}'",
            file="objects.yml",
            object_name=line_name,
        )]

    @pytest.mark.parametrize("key", ["EndAConnection", "EndBConnection"])
    @pytest.mark.parametrize("target", ["Fixed", "Free", "Anchored", "(none)", "None", 0, 1, 1.5, None, ""])
    @pytest.mark.parametrize("tabular", [False, True])
    def test_line_connection_preserves_special_targets(self, validator, key, target, tabular):
        connection = {key: target}
        if tabular:
            rows = [["Fixed", 0, 0, 0], ["Anchored", 0, 0, 0]]
            rows[0 if key == "EndAConnection" else 1][0] = target
            connection = {"Connection, ConnectionX, ConnectionY, ConnectionZ": rows}
        files = {"objects.yml": {"Lines": [{"Name": "Leg1", **connection}]}}
        assert validator.validate_data(files) == []

    @pytest.mark.parametrize(
        "validation_order",
        [
            ("declared.yml", "independent.yml"),
            ("independent.yml", "declared.yml"),
        ],
    )
    def test_connection_registry_is_isolated_between_validations(
        self, validator: PostGenerationValidator, validation_order: tuple[str, str]
    ):
        """Issue #717: constraint targets resolve only in the current document."""
        documents = {
            "declared.yml": {
                "Constraints": [
                    {"Name": "ConstraintTarget", "InFrameConnection": "Fixed"},
                ],
                "Links": [
                    {"Name": "Connector", "Connection": ["ConstraintTarget"]},
                ],
            },
            "independent.yml": {
                "Links": [
                    {"Name": "Connector", "Connection": ["ConstraintTarget"]},
                ],
            },
        }
        # Independent oracle: literal names declared in the synthetic documents.
        declared_names = {
            "declared.yml": {"ConstraintTarget", "Connector"},
            "independent.yml": {"Connector"},
        }
        builtin_control = {
            "builtins.yml": {
                "Links": [
                    {
                        "Name": f"BuiltinConnector_{target}",
                        "Connection": [target, "Fixed"],
                    }
                    for target in ("Fixed", "Anchored", "Free", "(none)", "None")
                ],
            },
        }

        for file_name in validation_order:
            expected = [
                ValidationWarning(
                    level="error",
                    category="reference",
                    message=f"Link 'Connector' references '{target}' which is not defined",
                    file=file_name,
                    object_name="Connector",
                )
                for target in sorted({"ConstraintTarget"} - declared_names[file_name])
            ]
            assert validator.validate_data({file_name: documents[file_name]}) == expected
        assert validator.validate_data(builtin_control) == []

    @pytest.mark.parametrize(
        "connection_key", ["InFrameConnection", "OutFrameConnection", "Connection"]
    )
    def test_unknown_target_is_not_admitted_by_previous_document(
        self, validator: PostGenerationValidator, connection_key: str
    ):
        """Issue #717: prior declarations cannot suppress reference errors."""
        declared_document = {
            "declared.yml": {
                "Constraints": [{"Name": "ConstraintTarget"}],
            },
        }
        independent_document = {
            "independent.yml": {
                "Constraints": [
                    {"Name": "DependentConstraint", connection_key: "ConstraintTarget"},
                ],
            },
        }
        # Only DependentConstraint is declared in the independent document.
        declared_names = {"DependentConstraint"}
        expected = [
            ValidationWarning(
                level="error",
                category="reference",
                message=(
                    f"Constraint 'DependentConstraint' {connection_key} "
                    f"references '{target}' which is not defined"
                ),
                file="independent.yml",
                object_name="DependentConstraint",
            )
            for target in sorted({"ConstraintTarget"} - declared_names)
        ]

        assert validator.validate_data(independent_document) == expected
        assert validator.validate_data(declared_document) == []
        assert validator.validate_data(independent_document) == expected

    def test_link_invalid_connection(self, validator: PostGenerationValidator):
        files = {
            "10_links.yml": {
                "Links": [
                    {
                        "Name": "Link1",
                        "Connection": ["NonExistentA", "NonExistentB"],
                    },
                ],
            },
        }
        warnings = validator.validate_data(files)
        errors = [
            w for w in warnings
            if w.level == "error" and "Link1" in w.message
        ]
        assert len(errors) == 2

    def test_constraint_invalid_connection(self, validator: PostGenerationValidator):
        files = {
            "12_constraints.yml": {
                "Constraints": [
                    {
                        "Name": "Constraint1",
                        "InFrameConnection": "GhostObject",
                    },
                ],
            },
        }
        warnings = validator.validate_data(files)
        errors = [
            w for w in warnings
            if w.level == "error" and "Constraint1" in w.message
        ]
        assert len(errors) == 1
        assert "GhostObject" in errors[0].message


class TestEdgeCases:
    """Tests for edge cases and empty inputs."""

    def test_empty_files_no_crash(self, validator: PostGenerationValidator):
        warnings = validator.validate_data({})
        assert warnings == []

    def test_files_without_objects_no_crash(self, validator: PostGenerationValidator):
        files = {
            "01_general.yml": {"General": {"SomeKey": "SomeValue"}},
        }
        warnings = validator.validate_data(files)
        assert warnings == []

    def test_lines_without_segment_table_no_crash(self, validator: PostGenerationValidator):
        """Lines with no segment table key should not crash."""
        files = {
            "04_line_types.yml": {
                "LineTypes": [{"Name": "Chain_LT"}],
            },
            "07_lines.yml": {
                "Lines": [{"Name": "Line1"}],
            },
        }
        warnings = validator.validate_data(files)
        # No crash, and no spurious line type errors
        lt_errors = [
            w for w in warnings
            if "LineType" in w.message
        ]
        assert lt_errors == []
