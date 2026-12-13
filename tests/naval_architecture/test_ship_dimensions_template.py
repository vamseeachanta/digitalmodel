# ABOUTME: Tests for ship dimensions template loading and validation
# ABOUTME: Ensures templates can be parsed and merged into ship_data registry
"""Tests for ship dimension templates — loading and validation."""

import os
import re
import tempfile

import pytest
import yaml


SAMPLE_TEMPLATE = {
    "vessels": [
        {
            "hull_id": "DD-963",
            "name": "Spruance-class destroyer",
            "loa_ft": 563.0,
            "lwl_ft": 529.0,
            "beam_ft": 55.0,
            "draft_ft": 29.0,
            "displacement_lt": 7800.0,
            "source": "Jane's Fighting Ships",
        },
        {
            "hull_id": "CG-47",
            "name": "Ticonderoga-class cruiser",
            "loa_ft": 567.0,
            "lwl_ft": 529.0,
            "beam_ft": 55.0,
            "draft_ft": 31.0,
            "displacement_lt": 9600.0,
            "source": "Jane's Fighting Ships",
        },
    ]
}


class TestTemplateLoading:
    """Load and validate ship dimension templates."""

    def test_default_template_documents_manual_curation_contract(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            default_dimension_template_path,
        )

        template = default_dimension_template_path().read_text(encoding="utf-8")
        header, separator, _ = template.partition("\nvessels:")
        assert separator, "The canonical template must contain vessel entries"
        assert "canonical" in header.lower()
        assert "WRK-1339 Child E" in header
        assert "461" in header
        assert "manual" in header.lower()
        assert "load_dimension_template" in header
        assert "validate_vessel_entry" in header

        fields = {
            "hull_id", "name", "loa_ft", "lwl_ft", "beam_ft", "draft_ft", "depth_ft",
            "displacement_lt", "speed_kt", "source", "entry_status",
            "verification_source",
        }
        for field in fields:
            assert re.search(rf"\b{field}\b", header), f"Undocumented field: {field}"
        assert '"draft"' in header and '"verified"' in header
        assert "long tons" in header

    def test_manual_completeness_matches_downstream_curation_plan(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            default_dimension_template_path,
        )

        header = default_dimension_template_path().read_text(encoding="utf-8").split(
            "\nvessels:", 1
        )[0]
        complete = re.search(
            r"^# Complete manual entry \(not enforced by the validator\):\n"
            r"#   ([a-z_, ]+)$",
            header,
            re.MULTILINE,
        )
        assert complete, "Document one explicit manual-completeness field set"
        fields = complete.group(1).split(", ")
        assert len(fields) == 6
        assert set(fields) == {
            "loa_ft", "beam_ft", "draft_ft", "depth_ft", "displacement_lt", "speed_kt",
        }

    def test_documented_validator_requirements_match_runtime(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            _REQUIRED_FIELDS,
            default_dimension_template_path,
        )

        header = default_dimension_template_path().read_text(encoding="utf-8").split(
            "\nvessels:", 1
        )[0]
        required = re.findall(
            r"^#   ([a-z_, ]+) \([^\n)]*\brequired by the validator\)",
            header,
            re.MULTILINE,
        )
        fields = [field for group in required for field in group.split(", ")]
        assert len(fields) == len(_REQUIRED_FIELDS)
        assert set(fields) == set(_REQUIRED_FIELDS)

    def test_default_entries_pass_runtime_validation(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            load_dimension_template,
            validate_vessel_entry,
        )

        vessels = load_dimension_template()
        assert vessels, "The canonical template must contain vessel entries"
        for vessel in vessels:
            errors = validate_vessel_entry(vessel)
            assert not errors, f"{vessel.get('hull_id')}: {errors}"

    def test_header_identifies_superseded_generator_and_key_mappings(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            default_dimension_template_path,
        )

        header = default_dimension_template_path().read_text(encoding="utf-8").split(
            "\nvessels:", 1
        )[0]
        assert "Superseded for Phase 1 curation (not canonical): workspace-hub" in header
        assert "scripts/data/doc-intelligence/generate-ship-dimension-template.py" in header
        assert "scripts/data/doc_intelligence/generate_ship_dimension_template.py" in header
        assert "data/doc-intelligence/ship-dimensions.yaml" in header
        for old, new in (
            ("length_overall_ft", "loa_ft"),
            ("beam_ft", "beam_ft"),
            ("draft_ft", "draft_ft"),
            ("depth_ft", "depth_ft"),
            ("displacement_lt", "displacement_lt"),
            ("speed_kts", "speed_kt"),
        ):
            assert f"entries[].dimensions.{old} -> vessels[].{new}" in header
        assert "entry_status: pending" in header

    def test_header_documents_hull_number_alias(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            default_dimension_template_path,
        )

        header = default_dimension_template_path().read_text(encoding="utf-8").split(
            "\nvessels:", 1
        )[0]
        assert re.search(r"hull_id[^\n]*hull_number[^\n]*alias", header)

    def test_load_default_template(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            load_dimension_template,
        )

        vessels = load_dimension_template()
        assert len(vessels) >= 1
        assert any(v["hull_id"] == "BB-42" for v in vessels)

    def test_load_template(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            load_dimension_template,
        )

        with tempfile.NamedTemporaryFile(
            mode="w", suffix=".yaml", delete=False
        ) as f:
            yaml.dump(SAMPLE_TEMPLATE, f)
            path = f.name

        try:
            vessels = load_dimension_template(path)
            assert len(vessels) == 2
            assert vessels[0]["hull_id"] == "DD-963"
        finally:
            os.unlink(path)

    def test_validate_required_fields(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            validate_vessel_entry,
        )

        valid = {
            "hull_id": "TEST-1",
            "name": "Test Ship",
            "loa_ft": 100.0,
            "beam_ft": 20.0,
            "draft_ft": 8.0,
        }
        errors = validate_vessel_entry(valid)
        assert len(errors) == 0

    def test_validate_missing_fields(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            validate_vessel_entry,
        )

        invalid = {"hull_id": "TEST-2"}
        errors = validate_vessel_entry(invalid)
        assert len(errors) >= 3  # missing name, loa, beam, draft

    def test_validate_negative_dimensions(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            validate_vessel_entry,
        )

        bad = {
            "hull_id": "TEST-3",
            "name": "Bad Ship",
            "loa_ft": -100.0,
            "beam_ft": 20.0,
            "draft_ft": 8.0,
        }
        errors = validate_vessel_entry(bad)
        assert any("loa_ft" in e for e in errors)

    def test_validate_hull_number_alias(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            validate_vessel_entry,
        )

        valid = {
            "hull_number": "TEST-4",
            "name": "Alias Ship",
            "loa_ft": 120.0,
            "beam_ft": 20.0,
            "draft_ft": 8.0,
        }
        errors = validate_vessel_entry(valid)
        assert len(errors) == 0


class TestMergeIntoRegistry:
    """Merge template data into ship_data registry."""

    def test_merge_adds_new_ships(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            merge_template_into_registry,
        )

        vessels = SAMPLE_TEMPLATE["vessels"]
        added, skipped = merge_template_into_registry(vessels)
        assert added >= 1  # at least DD-963 or CG-47 should be new

    def test_merge_skips_existing(self):
        from digitalmodel.naval_architecture.ship_dimensions import (
            merge_template_into_registry,
        )

        # DDG-51 already exists in registry
        vessels = [{"hull_id": "DDG-51", "name": "Existing"}]
        added, skipped = merge_template_into_registry(vessels)
        assert skipped == 1
        assert added == 0

    def test_merge_normalizes_registry_shape(self):
        from digitalmodel.naval_architecture.ship_data import get_ship
        from digitalmodel.naval_architecture.ship_dimensions import (
            merge_template_into_registry,
        )

        vessels = [
            {
                "hull_id": "LSD-41",
                "name": "Whidbey Island-class dock landing ship",
                "loa_ft": 610.0,
                "beam_ft": 84.0,
                "draft_ft": 20.0,
                "source": "NavSource Naval History",
            }
        ]
        added, skipped = merge_template_into_registry(vessels)
        assert added == 1
        assert skipped == 0

        ship = get_ship("LSD-41")
        assert ship is not None
        assert ship["hull_number"] == "LSD-41"
        assert "source" not in ship
