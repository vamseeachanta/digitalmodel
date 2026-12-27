"""Tests for the manifest.yaml Pydantic schema.

Validates that ModuleManifest correctly enforces the per-module manifest
structure defined in the project standards (D-05/D-06).
"""

import json
from pathlib import Path

import pytest
import yaml

from digitalmodel.specs.manifest_schema import (
    FunctionEntry,
    ModuleManifest,
    StandardRef,
    validate_manifest_file,
)


VALID_MANIFEST_DATA = {
    "module": "subsea/on_bottom_stability",
    "description": "Pipeline on-bottom stability design per DNV-RP-F109",
    "primary_standard": {
        "id": "DNV-RP-F109",
        "edition": 2021,
        "title": "On-Bottom Stability Design of Submarine Pipelines",
    },
    "functions": [
        {
            "name": "hydrodynamic_force_per_meter",
            "clause": "S3.2.1",
            "equation": "Eq 3.1",
            "description": "Inline hydrodynamic force per unit length",
            "inputs": ["rho_w_kg_m3", "D_outer_m", "U_m_s", "a_m_s2", "C_D", "C_M"],
            "outputs": ["force_N_per_m"],
        }
    ],
}


class TestModuleManifestValid:
    """Test 1: Valid manifest data loads without error."""

    def test_valid_manifest_loads(self):
        manifest = ModuleManifest(**VALID_MANIFEST_DATA)
        assert manifest.module == "subsea/on_bottom_stability"
        assert manifest.primary_standard.id == "DNV-RP-F109"
        assert len(manifest.functions) == 1
        assert manifest.functions[0].name == "hydrodynamic_force_per_meter"

    def test_edition_accepts_string(self):
        data = VALID_MANIFEST_DATA.copy()
        data["primary_standard"] = {
            "id": "DNV-RP-F109",
            "edition": "2021-09",
            "title": "On-Bottom Stability Design of Submarine Pipelines",
        }
        manifest = ModuleManifest(**data)
        assert manifest.primary_standard.edition == "2021-09"


class TestModuleManifestMissingFields:
    """Tests 2-5: Missing required fields raise ValidationError."""

    def test_missing_module_raises_validation_error(self):
        data = VALID_MANIFEST_DATA.copy()
        del data["module"]
        with pytest.raises(Exception):
            ModuleManifest(**data)

    def test_missing_primary_standard_id_raises_validation_error(self):
        data = VALID_MANIFEST_DATA.copy()
        data["primary_standard"] = {
            "edition": 2021,
            "title": "On-Bottom Stability Design",
        }
        with pytest.raises(Exception):
            ModuleManifest(**data)

    def test_empty_functions_raises_validation_error(self):
        data = VALID_MANIFEST_DATA.copy()
        data["functions"] = []
        with pytest.raises(Exception):
            ModuleManifest(**data)

    def test_function_missing_clause_raises_validation_error(self):
        data = VALID_MANIFEST_DATA.copy()
        data["functions"] = [
            {
                "name": "some_func",
                "description": "A function",
                # clause is missing
            }
        ]
        with pytest.raises(Exception):
            ModuleManifest(**data)


class TestValidateManifestFile:
    """Tests 6-7: validate_manifest_file reads YAML and returns ModuleManifest."""

    def test_valid_yaml_file_returns_manifest(self, tmp_path):
        manifest_path = tmp_path / "manifest.yaml"
        manifest_path.write_text(yaml.dump(VALID_MANIFEST_DATA))

        result = validate_manifest_file(manifest_path)
        assert isinstance(result, ModuleManifest)
        assert result.module == "subsea/on_bottom_stability"

    def test_invalid_yaml_file_raises_with_path(self, tmp_path):
        manifest_path = tmp_path / "manifest.yaml"
        invalid_data = {"module": "test", "description": "test"}
        manifest_path.write_text(yaml.dump(invalid_data))

        with pytest.raises(ValueError, match=str(manifest_path)):
            validate_manifest_file(manifest_path)


class TestJsonSchemaExport:
    """Test 8: model_json_schema() produces valid JSON Schema."""

    def test_json_schema_is_valid(self):
        schema = ModuleManifest.model_json_schema()
        assert isinstance(schema, dict)
        # Verify it serializes to valid JSON
        json_str = json.dumps(schema)
        assert len(json_str) > 0
        # Check key schema properties exist
        assert "properties" in schema
        assert "module" in schema["properties"]
        assert "functions" in schema["properties"]


def test_function_overrides_survive_manifest_loading():
    root = Path(__file__).resolve().parents[2] / "src/digitalmodel"
    wall = validate_manifest_file(root / "structural/analysis/wall_thickness_codes/manifest.yaml")
    overrides = [f for f in wall.functions if f.name.startswith("Dnv")]
    assert len(overrides) == 2
    for entry in overrides:
        assert "DNV-ST-F201" in entry.standard
        assert "gamma_m=1.15" in entry.assumed_factors
    stability = validate_manifest_file(root / "subsea/on_bottom_stability/manifest.yaml")
    assert any(f.submodule == "simplified" for f in stability.functions)


@pytest.mark.parametrize("key", ["module", "id", "name", "clause"])
def test_traceability_requires_nonblank_fields(key):
    data = json.loads(json.dumps(VALID_MANIFEST_DATA))
    target = {"module": data, "id": data["primary_standard"]}.get(key, data["functions"][0])
    target[key] = "  "
    with pytest.raises(ValueError, match=key):
        ModuleManifest(**data)


@pytest.mark.parametrize("edition", [True, False, 0, -1, "", "  "])
def test_edition_requires_positive_integer_or_nonblank_text(edition):
    with pytest.raises(ValueError, match="edition"):
        StandardRef(id="test", edition=edition, title="Synthetic")


def test_duplicate_standard_id_rejected_before_overwrite(tmp_path):
    path = tmp_path / "manifest.yaml"
    text = yaml.safe_dump(VALID_MANIFEST_DATA)
    path.write_text(text.replace("  id:", "  id: another\n  id:"), encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate.*id"):
        validate_manifest_file(path)


def test_malformed_manifest_reports_path(tmp_path):
    path = tmp_path / "manifest.yaml"
    path.write_text("functions: [", encoding="utf-8")
    with pytest.raises(ValueError, match="manifest.yaml"):
        validate_manifest_file(path)


_MERGE_FUNCTIONS = """\
functions:
  - name: f
    clause: S1
    description: d
"""


@pytest.mark.parametrize("standard", [
    "  <<: {id: A, id: B}\n  edition: 2021\n  title: Example\n",
    "  <<: [{edition: 2021}, {id: A, id: B}]\n  title: Example\n",
    "  <<: {<<: {title: T}, id: A, id: B}\n  edition: 2021\n",
])
def test_duplicate_key_inside_merge_source_rejected(tmp_path, standard):
    """Second-reader round 2, point 6. SafeLoader flattens an inline merge source
    without constructing it, so its repeated id used to return standard B."""
    path = tmp_path / "manifest.yaml"
    path.write_text(f"module: m\ndescription: d\nprimary_standard:\n{standard}{_MERGE_FUNCTIONS}",
                    encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate.*id"):
        validate_manifest_file(path)


def test_explicit_key_overrides_merged_default(tmp_path):
    """A merge supplies defaults; an explicit key, including one in an anchored
    mapping that is itself reused as a merge source, overrides them."""
    path = tmp_path / "manifest.yaml"
    path.write_text(
        "module: m\ndescription: d\n"
        "defaults: &base {<<: {id: OLD, edition: 2011}, id: DNV-RP-C203, title: Fatigue}\n"
        "primary_standard:\n  <<: *base\n  edition: 2021\n" + _MERGE_FUNCTIONS,
        encoding="utf-8",
    )
    standard = validate_manifest_file(path).primary_standard
    assert (standard.id, standard.edition, standard.title) == ("DNV-RP-C203", 2021, "Fatigue")


@pytest.mark.parametrize("standard", [
    "  <<: {id: A}\n  <<: {id: B}\n  edition: 2021\n  title: Example\n",
    "  <<: [{id: A}]\n  <<: {id: B}\n  edition: 2021\n  title: Example\n",
    "  <<: {<<: {id: A}, <<: {id: B}}\n  edition: 2021\n  title: Example\n",
])
def test_repeated_merge_key_rejected(tmp_path, standard):
    """Second-reader round 3, point 5. YAML 1.1 requires unique mapping keys;
    a second merge key used to replace the first and return standard B."""
    path = tmp_path / "manifest.yaml"
    path.write_text(f"module: m\ndescription: d\nprimary_standard:\n{standard}{_MERGE_FUNCTIONS}",
                    encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate.*<<"):
        validate_manifest_file(path)


def test_sequence_merge_keeps_earlier_source(tmp_path):
    path = tmp_path / "manifest.yaml"
    path.write_text("module: m\ndescription: d\nprimary_standard:\n"
                    "  <<: [{id: A}, {id: B}]\n  edition: 2021\n  title: Example\n"
                    + _MERGE_FUNCTIONS, encoding="utf-8")
    assert validate_manifest_file(path).primary_standard.id == "A"
