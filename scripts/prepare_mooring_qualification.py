"""Prepare the reviewed mooring bundle offline; never invoke a native solver."""
from __future__ import annotations

import argparse
import contextlib
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import uuid

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.smoke.model_manifest import (
    OUTPUTS, _relative, digest, load_contract, read_yaml, verify_manifest,
)

SOURCE = ROOT / "docs/domains/orcaflex/library/templates/mooring_buoy/spec.yml"
REFERENCE = ROOT / "docs/domains/orcaflex/examples/yml/C07/C07 Metocean buoy in deep water.yml"
# Preimage of the digest recorded for a member that is absent (not present-and-null).
ABSENT_VALUE_BYTES = b"\x00digitalmodel.absent.v1"


def _merge(target, incoming):
    for key, value in incoming.items():
        if isinstance(value, dict) and isinstance(target.get(key), dict):
            _merge(target[key], value)
        else:
            target[key] = value


def _generated_sections(bundle):
    """Merge the generated includes in master order. Strict YAML (duplicate keys and
    aliases refused) so that no assignment is hidden from the comparison."""
    master = read_yaml(bundle / "master.yml")
    if not isinstance(master, list):
        raise ValueError("generated master requires ordered includes")
    result = {}
    for item in master:
        if not isinstance(item, dict) or set(item) != {"includefile"}:
            raise ValueError("generated master requires explicit include records")
        incoming = read_yaml(_relative(bundle.resolve(), item["includefile"]))
        if not isinstance(incoming, dict) or "includefile" in incoming:
            raise ValueError("generated section must be a direct section mapping")
        _merge(result, incoming)
    return result


def _value_hash(value, *, present=True):
    if not present:
        return hashlib.sha256(ABSENT_VALUE_BYTES).hexdigest()
    encoded = json.dumps(
        value, sort_keys=True, default=str, ensure_ascii=True, allow_nan=True,
        skipkeys=False, check_circular=True, indent=None, separators=(", ", ": "),
    ).encode("utf-8")
    return hashlib.sha256(encoded).hexdigest()


def _missing_member_hash_rule():
    return {
        "id": "digitalmodel.missing-member.sha256.v1",
        "algorithm": "sha256",
        "absent_preimage_hex": ABSENT_VALUE_BYTES.hex(),
        "absent_sha256": hashlib.sha256(ABSENT_VALUE_BYTES).hexdigest(),
        "present_encoder": {
            "function": "json.dumps", "sort_keys": True, "default": "str",
            "ensure_ascii": True, "allow_nan": True, "skipkeys": False,
            "check_circular": True, "indent": None, "separators": [", ", ": "],
            "text_encoding": "utf-8",
        },
        "present_value_digest_uniqueness": False,
        "container_limit": {
            "id": "recursive-leaf-only-v2",
            "mapping_key_missing_nonempty_mapping_action": "recurse_with_empty_mapping",
            "mapping_key_missing_nonempty_mapping_container_row_emitted": False,
            "mapping_key_missing_nonempty_mapping_distinguishes_absent_from_empty": False,
            "mapping_key_missing_other_value_action": "hash_whole_value",
            "list_missing_member_action": "hash_whole_member",
            "list_missing_member_row_emitted": True,
        },
    }


#: Representation classes for value_or_type rows (#2104). A class names a
#: spelling correspondence only; it is not a waiver. ``reference_compatible``
#: stays strict, and semantic equivalence in the installed product is not
#: established by any class.
REPRESENTATION_CLASSES = (
    "equal_numeric_value",
    "boolean_yes_no_spelling",
    "null_empty_string",
    "unclassified",
)
_YES_NO = {True: "Yes", False: "No"}


def _is_number(value):
    return isinstance(value, (int, float)) and not isinstance(value, bool)


def _representation(reference, candidate):
    """Classify one strict value_or_type row; never treats a value change as equal."""
    if _is_number(reference) and _is_number(candidate):
        # Python compares int and float exactly (no rounding to float), and NaN
        # never equals itself, so only an identical numeric value passes.
        if reference == candidate:
            return "equal_numeric_value"
        return "unclassified"
    for flag, text in ((reference, candidate), (candidate, reference)):
        if isinstance(flag, bool) and isinstance(text, str) and _YES_NO[flag] == text:
            return "boolean_yes_no_spelling"
    if {type(reference), type(candidate)} == {type(None), str} and (
            reference == "" or candidate == ""):
        return "null_empty_string"
    return "unclassified"


def _representation_rule():
    return {
        "id": "digitalmodel.reference-representation.v1",
        "applies_to_kind": "value_or_type",
        "classes": {
            "equal_numeric_value": "both int or float (bool excluded), types differ, "
                                   "exact Python numeric equality",
            "boolean_yes_no_spelling": "JSON/YAML true or false against the string "
                                       "'Yes' or 'No' with the same truth value",
            "null_empty_string": "null against the empty string",
            "unclassified": "any other value_or_type row, including value changes",
        },
        "waives_difference": False,
        "establishes_product_semantics": False,
        "missing_member_rows_classified": False,
    }


#: Missing-member classes (#2104). ``display_only`` names keys that OrcaFlex
#: documents on its "Drawing" data pages. The row is still reported, and
#: ``reference_compatible`` stays strict. Any other missing member is unclassified.
MEMBER_CLASSES = ("display_only", "unclassified")
_DISPLAY_ONLY = re.compile(
    r"/General/DefaultView(Mode|Size|Centre|Azimuth|Elevation)"
    r"|/Lines/[0-9]+/(ContactPen|DrawNodesAsDiscs|DrawShadedNodesAsSpheres)")
_HELP = "https://www.orcina.com/webhelp/OrcaFlex/Content/html/"


def _member_class(path, kind):
    """Classify one missing_key or missing_item row by its exact path."""
    if kind == "missing_key" and _DISPLAY_ONLY.fullmatch(path):
        return "display_only"
    return "unclassified"


def _missing_member_rule():
    return {
        "id": "digitalmodel.reference-missing-member.v1",
        "applies_to_kind": ["missing_key", "missing_item"],
        "classes": {
            "display_only": {
                "paths": ["/General/DefaultView{Mode,Size,Centre,Azimuth,Elevation}",
                          "/Lines/<index>/{ContactPen,DrawNodesAsDiscs,"
                          "DrawShadedNodesAsSpheres}"],
                "basis": [_HELP + "Generaldata,Drawing.htm", _HELP + "Linedata,Drawing.htm"],
                "blocking": False,
            },
            "unclassified": {"paths": ["any other missing member"], "blocking": True},
        },
        "waives_difference": False,
        "establishes_product_semantics": False,
    }


def _differences(reference, candidate, path=""):
    if isinstance(reference, dict) and isinstance(candidate, dict):
        for key in sorted(reference.keys() | candidate.keys(), key=str):
            child = path + "/" + str(key).replace("~", "~0").replace("/", "~1")
            if key not in reference or key not in candidate:
                reference_present = key in reference
                candidate_present = key in candidate
                present = candidate[key] if candidate_present else reference[key]
                if isinstance(present, dict) and present:
                    yield from _differences(reference.get(key, {}), candidate.get(key, {}), child)
                    continue
                yield {"path": child, "kind": "missing_key",
                       "member_class": _member_class(child, "missing_key"),
                       "reference_present": reference_present,
                       "candidate_present": candidate_present,
                       "reference_value_sha256": _value_hash(
                           reference.get(key), present=reference_present),
                       "candidate_value_sha256": _value_hash(
                           candidate.get(key), present=candidate_present)}
            else:
                yield from _differences(reference[key], candidate[key], child)
    elif isinstance(reference, list) and isinstance(candidate, list):
        for index in range(max(len(reference), len(candidate))):
            if index >= min(len(reference), len(candidate)):
                reference_present = index < len(reference)
                candidate_present = index < len(candidate)
                yield {"path": f"{path}/{index}", "kind": "missing_item",
                       "member_class": "unclassified",
                       "reference_present": reference_present,
                       "candidate_present": candidate_present,
                       "reference_value_sha256": _value_hash(
                           reference[index] if reference_present else None,
                           present=reference_present),
                       "candidate_value_sha256": _value_hash(
                           candidate[index] if candidate_present else None,
                           present=candidate_present)}
            else:
                yield from _differences(reference[index], candidate[index], f"{path}/{index}")
    elif type(reference) is not type(candidate) or reference != candidate:
        yield {"path": path, "kind": "value_or_type",
               "representation": _representation(reference, candidate),
               "reference_value_sha256": _value_hash(reference),
               "candidate_value_sha256": _value_hash(candidate)}


def _reference_report(root, manifest):
    reference = read_yaml(REFERENCE)
    generated = _generated_sections(root / "bundle")
    differences = list(_differences(reference, generated))
    counts = {name: 0 for name in REPRESENTATION_CLASSES}
    member_counts = {name: 0 for name in MEMBER_CLASSES}
    for item in differences:
        if item["kind"] == "value_or_type":
            counts[item["representation"]] += 1
        else:
            member_counts[item["member_class"]] += 1
    report = {"schema_version": 4,
              "missing_member_hash_rule": _missing_member_hash_rule(),
              "representation_rule": _representation_rule(),
              "value_or_type_representation_counts": counts,
              "missing_member_count": sum(
                  item["kind"] in ("missing_key", "missing_item") for item in differences),
              "missing_member_rule": _missing_member_rule(),
              "missing_member_class_counts": member_counts,
              "residual_unclassified_paths": [
                  item["path"] for item in differences
                  if "unclassified" in (item.get("representation"), item.get("member_class"))],
              "reference_sha256": digest(REFERENCE), "source_sha256": manifest["source"]["sha256"],
              "input_files": manifest["files"], "reference_compatible": not differences,
              "difference_count": len(differences), "differences": differences,
              "comparison": "Strict YAML (duplicate keys and aliases refused) with presence-aware "
                            "missing-member hashes; under a mapping-key parent, a missing non-empty "
                            "mapping recurses to descendant rows without a container row, so an absent "
                            "container and a present empty mapping can yield identical rows; a missing "
                            "list member hashes the whole member in one missing_item row; recursive "
                            "mapping merge in generated include order; lists compared in order; no "
                            "metadata exclusions.",
              "native_verified": False, "engineering_parity": False}
    (root / "reference-differences.json").write_text(json.dumps(report, indent=2), encoding="utf-8")


def prepare_bundle(output_root: Path) -> Path:
    if os.environ.get("PYTHONHASHSEED") != "0":
        raise ValueError("Python hash seed 0 required at process startup")
    root = Path(output_root).resolve()
    root.mkdir(parents=True, exist_ok=False)
    phase, source_sha256 = "source_copy", None
    try:
        source = root / "source/spec.yml"
        source.parent.mkdir()
        shutil.copyfile(SOURCE, source)
        source_sha256 = digest(source)
        phase = "generation"
        with contextlib.redirect_stdout(sys.stderr):
            ModularModelGenerator(source).generate(
                root / "bundle", failure_dir=root / "failed-generation",
            )
        phase = "manifest"
        contract = load_contract()
        files = [{"path": p.relative_to(root).as_posix(), "sha256": digest(p)}
                 for p in sorted(root.rglob("*")) if p.is_file()]
        revision = subprocess.check_output(["git", "-C", str(ROOT), "rev-parse", "HEAD"], text=True).strip()
        manifest = {"schema_version": 1, "case_id": contract["case_id"], "run_id": uuid.uuid4().hex,
                    "source_revision": revision, "source": {"path": "source/spec.yml", "sha256": digest(source)},
                    "master": "bundle/master.yml", "files": files, "contract": contract,
                    "python_hash_seed": "0", "outputs": dict(OUTPUTS)}
        path = root / "manifest.json"
        path.write_text(json.dumps(manifest, indent=2), encoding="utf-8")
        phase = "manifest_verification"
        verify_manifest(path)
        phase = "reference_comparison"
        _reference_report(root, manifest)
        return path
    except BaseException as exc:
        # Failed preparation is diagnostic evidence, not disposable cleanup.
        exc.add_note(f"Preparation evidence retained at {root}")
        try:
            with (root / "failure.json").open("x", encoding="utf-8") as stream:
                json.dump({"status": "failed", "phase": phase,
                           "source_sha256": source_sha256}, stream, sort_keys=True)
        except Exception as error:
            exc.add_note(f"Failure metadata could not be recorded ({type(error).__name__})")
        raise


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    print(prepare_bundle(args.output))


if __name__ == "__main__":
    main()
