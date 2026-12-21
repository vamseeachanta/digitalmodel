"""Synthetic conformance cases for the opt-in v2 citation contract (#5272)."""

import hashlib
import json
from dataclasses import asdict
from pathlib import Path

import pytest
from jsonschema import Draft202012Validator

from digitalmodel.citations import Citation, CitedValue

ROOT = Path(__file__).resolve().parents[2]
SCHEMA = ROOT / "config/schemas/calc-citation-v2.schema.json"
DIGEST = hashlib.sha256(b"synthetic source bytes").hexdigest()
V1_FIELDS = {
    "code_id": "EXAMPLE-1",
    "publisher": "Example",
    "revision": "Edition 2",
    "section": "Example locator",
    "wiki_path": "wikis/example/standard.md",
}
V2 = {
    **V1_FIELDS,
    "schema_version": 2,
    "source_sibling": "generic",
    "amendment": {"state": "known", "label": "A1"},
}


@pytest.fixture(scope="module")
def validator():
    schema = json.loads(SCHEMA.read_text(encoding="utf-8"))
    Draft202012Validator.check_schema(schema)
    return Draft202012Validator(schema)


def test_versioned_schema_and_published_example(validator):
    assert validator.schema["$schema"] == "https://json-schema.org/draft/2020-12/schema"
    assert validator.schema["$id"] == "urn:digitalmodel:calc-citation:v2"
    contract = (ROOT / "docs/standards/calc-output-citation.md").read_text("utf-8")
    example = contract.split("```json\n", 1)[1].split("```", 1)[0]
    validator.validate(json.loads(example))


def test_v2_requires_explicit_opt_in(validator):
    value = CitedValue(value=1.25, citation=Citation(**V1_FIELDS), units="m")
    legacy = {
        **V1_FIELDS,
        "note": "",
        "source_sibling": "generic",
        "source_project": None,
    }
    assert asdict(value) == {"value": 1.25, "units": "m", "citation": legacy}
    assert not validator.is_valid(legacy)
    validator.validate(V2)


@pytest.mark.parametrize("field", V2)
def test_required_fields_cannot_be_omitted(validator, field):
    payload = V2.copy()
    del payload[field]
    assert not validator.is_valid(payload)


@pytest.mark.parametrize("version", [1, 3, "2", None])
def test_only_version_two_selects_this_schema(validator, version):
    assert not validator.is_valid({**V2, "schema_version": version})


@pytest.mark.parametrize("field", [*V1_FIELDS, "source_sibling", "source_project"])
@pytest.mark.parametrize("invalid", ["", " \t", 42])
def test_identifiers_require_nonblank_text(validator, field, invalid):
    assert not validator.is_valid({**V2, field: invalid})


@pytest.mark.parametrize("project", [None, "example-project"])
def test_optional_routing_and_note(validator, project):
    validator.validate({**V2, "source_project": project, "note": ""})


@pytest.mark.parametrize(
    "path", ["/wikis/a", "wikis/../a", "wikis//a", "wikis/a\\b", "wikis/"]
)
def test_wiki_paths_remain_relative_to_the_wiki_tree(validator, path):
    assert not validator.is_valid({**V2, "wiki_path": path})


@pytest.mark.parametrize("state", ["none", "unknown"])
def test_no_amendment_and_unknown_are_distinct_structural_states(validator, state):
    validator.validate({**V2, "amendment": {"state": state}})


@pytest.mark.parametrize(
    "amendment",
    [
        None,
        "",
        "A1",
        {},
        {"label": "A1"},
        {"state": "known"},
        {"state": "known", "label": ""},
        {"state": "known", "label": " \n"},
        {"state": "known", "label": 1},
        {"state": "none", "label": "A1"},
        {"state": "unknown", "label": None},
        {"state": "unspecified"},
        {"state": "known", "label": "A1", "active": True},
    ],
)
def test_amendment_label_belongs_only_to_a_known_amendment(validator, amendment):
    assert not validator.is_valid({**V2, "amendment": amendment})


def test_optional_binding_uses_sha256_of_synthetic_bytes(validator):
    validator.validate({**V2, "doc_key": "sha256:" + DIGEST})


@pytest.mark.parametrize(
    "key",
    [
        None,
        "",
        "EXAMPLE-1:Edition 2:A1",
        "md5:" + "a" * 32,
        DIGEST,
        "SHA256:" + DIGEST,
        "sha256:" + DIGEST.upper(),
        "sha256:" + DIGEST[1:],
        "sha256:" + DIGEST + "a",
        "sha256:" + DIGEST + "\n",
        "sha256:" + "z" * 64,
    ],
)
def test_doc_key_requires_canonical_content_identity(validator, key):
    assert not validator.is_valid({**V2, "doc_key": key})


@pytest.mark.parametrize("field", ["typo", "resolver_active", "qualified_basis_ref"])
def test_caller_cannot_add_fields_or_assert_resolver_evidence(validator, field):
    assert not validator.is_valid({**V2, field: "claimed"})
