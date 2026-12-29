#!/usr/bin/env python3
"""Add approved automatic test orphans to existing exception groups."""

import argparse
import json
import re
import sys
import tempfile
import tomllib
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
if __package__ in (None, ""):
    sys.path.insert(0, str(ROOT))


def approvals(source: Path) -> dict[str, int]:
    if not source.is_file():
        raise ValueError(f"missing approval file or not a regular file: {source}")
    # Inspect mapping entries before construction so duplicate keys cannot disappear.
    document = yaml.compose(source.read_text(encoding="utf-8"), Loader=yaml.SafeLoader)
    if (
        not isinstance(document, yaml.MappingNode)
        or document.tag != "tag:yaml.org,2002:map"
        or not document.value
    ):
        raise ValueError(
            "expected a nonempty mapping of exact test paths to issue numbers"
        )
    result = {}
    for key, value in document.value:
        if key.tag != "tag:yaml.org,2002:str" or not isinstance(key, yaml.ScalarNode):
            raise ValueError("expected a test path as the key")
        name = key.value
        if name in result:
            raise ValueError(f"duplicate approval for {name}")
        if (
            not isinstance(value, yaml.ScalarNode)
            or value.tag != "tag:yaml.org,2002:int"
            or not re.fullmatch("[1-9][0-9]*", value.value)
        ):
            raise ValueError(f"{name} requires an existing positive issue number")
        result[name] = int(value.value)
    return result


def insert_sibling(text: str, paths: list[str], name: str) -> str:
    """Insert one line without sorting old entries or rewriting comments."""
    siblings = [p for p in paths if Path(p).parent == Path(name).parent]
    following = next((p for p in siblings if p > name), None)
    anchor = following or siblings[-1]
    line = re.search(
        rf'^(?P<indent>[ \t]*)"{re.escape(anchor)}",[ \t]*(?:#[^\n]*)?\r?\n', text, re.M
    )
    if not line:
        raise ValueError(f"expected a comma-terminated ledger line for {anchor}")
    offset = line.start() if following else line.end()
    index = paths.index(anchor) + (following is None)
    paths.insert(index, name)
    newline = "\r\n" if line[0].endswith("\r\n") else "\n"
    addition = line["indent"] + json.dumps(name, ensure_ascii=False) + "," + newline
    return text[:offset] + addition + text[offset:]


def update(root: Path, source: Path, dry: bool) -> list[str]:
    from scripts.ci import orphan_tests as audit
    from scripts.ci.orphan_measure import measurement_lock

    requested = approvals(source)
    ledger = root / "scripts/ci/orphan_exceptions.toml"
    if ledger.resolve() != ledger:
        raise ValueError("refusing a symlinked ledger")
    original = ledger.read_bytes()
    text = original.decode("utf-8")
    expected = tomllib.loads(text)
    existing = audit.load_exceptions(ledger)["unselected"]
    # The working tree includes the newly added tests awaiting approval.
    data = audit.inventory(root, require_base=False)
    if data["unknown"]:
        raise ValueError(audit.selection_failure_message(data["unknown"]))
    missing = set(data["automatic_orphans"])
    additions = []
    for name, issue in sorted(requested.items()):
        if name not in missing:
            raise ValueError(f"not an exact automatic orphan: {name}")
        target = root / name
        if not target.is_file() or target.resolve() != target:
            raise ValueError(f"expected a regular test file without symlinks: {name}")
        directory = Path(name).parent
        matches = [
            group["paths"]
            for group in expected.get("unselected", [])
            if group["issue"] == issue
            and any(Path(p).parent == directory for p in group["paths"])
        ]
        if len(matches) != 1:
            raise ValueError(
                f"{name}: expected one sibling group for issue {issue}, found {len(matches)}"
            )
        paths = matches[0]
        if name in paths:
            continue
        if name in existing:
            raise ValueError(f"{name} already belongs to a different group")
        text = insert_sibling(text, paths, name)
        additions.append(name)

    if tomllib.loads(text) != expected:
        raise ValueError("edited TOML does not match the approved insertions")

    # Check the candidate with the same two guards as audit.selection_findings.
    # Only replace the live file once both pass, even for a batch of approvals.
    staged = tempfile.NamedTemporaryFile(
        dir=None if dry else ledger.parent, delete=False
    )
    candidate = Path(staged.name)
    try:
        with staged:
            staged.write(text.encode("utf-8"))
        exceptions = audit.load_exceptions(candidate)
        findings = audit.selection_violations(data, exceptions)
        gates = yaml.safe_load(
            (root / ".claude/quality-gates.yaml").read_text(encoding="utf-8")
        )
        automatic = set(data["selected"]) - missing
        findings += audit.gate_divergence(
            gates["gates"], *audit.candidates(root), root, exceptions, automatic
        )
        if findings:
            raise ValueError(audit.selection_failure_message(findings))
        if additions and not dry:
            # Lock a stable sibling since replacement changes the ledger inode.
            with measurement_lock(ledger.with_suffix(".toml.lock")):
                if ledger.read_bytes() != original:
                    raise ValueError(
                        "ledger changed during inventory, retry with the latest file"
                    )
                candidate.chmod(ledger.stat().st_mode)
                candidate.replace(ledger)
    finally:
        candidate.unlink(missing_ok=True)
    return additions


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(
        description=__doc__,
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="""Example approved-orphans.yaml (exact path to existing issue)
  tests/riser_database/test_flexible_riser_pair_point_7516.py: 2083
  tests/well_access/test_wed_calibration_inputs_7860.py: 2083

  python scripts/reusable/update_orphan_exception_ledger.py approved-orphans.yaml --dry

The issue and test directory must identify one existing unselected group.
Remove --dry to apply. Every outstanding automatic orphan needs approval.""",
    )
    parser.add_argument(
        "approvals", type=Path, help="YAML mapping of test paths to ledger issues"
    )
    parser.add_argument(
        "--dry",
        action="store_true",
        help="check and preview without replacing the ledger",
    )
    args = parser.parse_args(argv)
    try:
        additions = update(ROOT, args.approvals, args.dry)
    except (
        OSError,
        ValueError,
        KeyError,
        TypeError,
        AttributeError,
        yaml.YAMLError,
    ) as error:
        parser.error(str(error))
    for name in additions:
        print("Would add" if args.dry else "Added", name)
    print(f"Selection guard passed. New exceptions: {len(additions)}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
