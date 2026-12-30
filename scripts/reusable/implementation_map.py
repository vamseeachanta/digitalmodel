"""Join the implementation map, split an original snapshot or migrate a PR.

Each file holds literal YAML blocks. Resolve anchors only after putting all
blocks back in document order, including aliases between different modules.
"""

from __future__ import annotations

import argparse
from collections import defaultdict
from itertools import groupby
import os
from pathlib import Path
import re
import subprocess
import sys
from textwrap import indent

import yaml

ROOT = Path(__file__).resolve().parents[2]
LEGACY = "docs/registry/implementation-map.yaml"
PARTS = "docs/registry/implementation-map"
TEMPLATE = "manifest.yaml.in"
SLOT = re.compile(r"^# include ([\w-]+)\n", re.M)
BLOCK = re.compile(r"([\w-]+)(?:\.(\d+))?")
SafeLoader = getattr(yaml, "CSafeLoader", yaml.SafeLoader)


class InventorySafeLoader(SafeLoader):
    """Reject repeated inventory keys, including nested and merged mappings."""

    def flatten_mapping(self, node: yaml.MappingNode) -> None:
        """Reject repeated merge directives before expansion removes their keys."""
        merge_seen = False
        for key_node, _ in node.value:
            if key_node.tag == "tag:yaml.org,2002:merge":
                if merge_seen:
                    raise yaml.constructor.ConstructorError(
                        None, None, "duplicate mapping key", key_node.start_mark
                    )
                merge_seen = True
        super().flatten_mapping(node)

    def construct_mapping(self, node: yaml.MappingNode, deep: bool = False) -> dict:
        """Check keys before constructing a mapping that could discard entries."""
        if not isinstance(node, yaml.MappingNode):
            return super().construct_mapping(node, deep=deep)
        self.flatten_mapping(node)
        keys = set()
        for key_node, _ in node.value:
            key = self.construct_object(key_node, deep=deep)
            try:
                if key in keys:
                    raise yaml.constructor.ConstructorError(
                        None, None, "duplicate mapping key", key_node.start_mark
                    )
                keys.add(key)
            except TypeError as error:
                raise yaml.constructor.ConstructorError(
                    None, None, "unhashable mapping key", key_node.start_mark
                ) from error
        return super().construct_mapping(node, deep=deep)


def load(text: str):
    return yaml.load(text, Loader=InventorySafeLoader)


def _filename(module: str) -> str:
    if not isinstance(module, str) or not all(
        re.fullmatch(r"[\w-][\w.-]*", part) for part in module.split("/")
    ):
        raise ValueError(f"invalid module name: {module!r}")
    return f"{module}.yaml"


def _encode(blocks: dict[str, str]) -> str:
    return (
        "".join(f"{key}: |\n{indent(text, '  ')}" for key, text in blocks.items())
        or "{}\n"
    )


def _blocks(text: str) -> dict[str, str]:
    blocks = load(text)
    if not isinstance(blocks, dict):
        raise ValueError("expected a mapping of section names to YAML blocks")
    for key, body in blocks.items():
        if not isinstance(key, str) or not BLOCK.fullmatch(key):
            raise ValueError(f"invalid section key: {key!r}")
        if not isinstance(body, str) or not body.endswith("\n"):
            raise ValueError(f"{key} needs a literal block ending in a newline")
    return blocks


def join_parts(parts: dict[str, str]) -> str:
    """Numbered runs retain snapshot order. New modules sort by path after them."""
    template = parts[TEMPLATE]
    slots = SLOT.findall(template)
    if not slots or len(slots) != len(set(slots)):
        raise ValueError("missing or duplicate manifest slots")
    sections = {slot: [] for slot in slots}
    positions = set()
    for path, content in parts.items():
        if path == TEMPLATE:
            continue
        for key, body in _blocks(content).items():
            section, _, order = key.partition(".")
            if section not in sections:
                raise ValueError(f"{path}: unknown section {section}")
            position = int(order) if order else float("inf")
            if order:
                if (section, position) in positions:
                    raise ValueError(f"{path}: duplicate position {key}")
                positions.add((section, position))
            sections[section].append((position, path, body))

    def insert(match):
        section = match[1]
        body = "".join(text for _, _, text in sorted(sections[section]))
        return body if section == "rejected_candidates" else indent(body, "  ")

    return SLOT.sub(insert, template)


def read_parts(root: Path) -> dict[str, str]:
    folder = root / PARTS
    paths = [folder / TEMPLATE, *folder.rglob("*.yaml")]
    for path in paths:
        if path.resolve() != path or not path.is_file():
            raise ValueError(f"missing or unsafe map file: {path}")
    return {
        path.relative_to(folder).as_posix(): path.read_text(encoding="utf-8")
        for path in paths
    }


def joined_text(root: Path = ROOT) -> str:
    return join_parts(read_parts(root.resolve()))


def read_map(root: Path = ROOT) -> dict:
    return load(joined_text(root))


def split_map(text: str) -> dict[str, str]:
    """Slice at YAML node boundaries without reserializing the snapshot."""
    doc = load(text)
    tree = yaml.compose(text, Loader=SafeLoader)
    nodes = {key.value: value for key, value in tree.value}
    lines = text.splitlines(keepends=True)
    parts = defaultdict(dict)

    spans = []

    def extract(section, node, modules):
        if node.flow_style or not node.value:
            raise ValueError(f"{section} needs a nonempty block collection")
        rows = (
            [key for key, _ in node.value] if section == "agent_packs" else node.value
        )
        starts = [row.start_mark.line for row in rows] + [node.end_mark.line]
        spans.append((starts[0], starts[-1], section))
        prefix = 0 if section == "rejected_candidates" else 2
        # A module can recur later in the same family. Keep each run separate
        # so aliases never move ahead of the rows that define their anchors.
        index = 0
        for order, (module, run) in enumerate(groupby(modules)):
            start = starts[index]
            index += len(list(run))
            body = "".join(line[prefix:] for line in lines[start : starts[index]])
            parts[_filename(module)][f"{section}.{order}"] = body

    if doc.get("agent_packs"):
        packs = nodes["agent_packs"]
        extract("agent_packs", packs, doc["agent_packs"])
    for family, node in zip(doc["families"], nodes["families"].value, strict=True):
        entries = {key.value: value for key, value in node.value}["implementations"]
        extract(
            family["id"],
            entries,
            (entry["module"] for entry in family["implementations"]),
        )
    if doc.get("rejected_candidates"):
        rejected = nodes["rejected_candidates"]
        extract(
            "rejected_candidates",
            rejected,
            (
                "/".join(entry["path"].removeprefix("src/digitalmodel/").split("/")[:2])
                for entry in doc["rejected_candidates"]
            ),
        )
    for start, stop, section in sorted(spans, reverse=True):
        lines[start:stop] = [f"# include {section}\n"]
    files = {path: _encode(blocks) for path, blocks in parts.items()}
    files[TEMPLATE] = "".join(lines)
    if join_parts(files) != text:
        raise ValueError("split would change the original YAML")
    return files


def write_parts(root: Path, parts: dict[str, str]) -> None:
    """Validate every destination before touching the checkout."""
    folder = root / PARTS
    for name in parts:
        path = folder / name
        if path.resolve() != path or (path.exists() and not path.is_file()):
            raise ValueError(f"unsafe output path: {name}")
    for name, content in parts.items():
        path = folder / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(content, encoding="utf-8", newline="\n")


def refresh_parts(root: Path, text: str) -> None:
    """Replace the snapshot on explicit regeneration, emptying obsolete parts."""
    previous = read_parts(root)
    updated = split_map(text)
    for path in previous.keys() - updated.keys():
        updated[path] = "{}\n"
    write_parts(root, {k: v for k, v in updated.items() if previous.get(k) != v})


def _by_section(blocks):
    sections = defaultdict(dict)
    for key, body in blocks.items():
        sections[key.partition(".")[0]][key] = body
    return sections


def migrate(root: Path, dry: bool) -> None:
    """Apply only base-to-PR changes to main's current module files."""
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}

    def git(*args):
        return subprocess.check_output(["git", "-C", str(root), *args], env=env)

    stages = git("ls-files", "-u", "--", LEGACY).splitlines()
    if [row.split()[2] for row in stages] != [b"1", b"2"]:
        raise ValueError(
            "expected a modify/delete conflict while merging main into the PR"
        )
    original = git("show", f":2:{LEGACY}")
    old = root / LEGACY
    if old.resolve() != old or old.read_bytes() != original:
        raise ValueError("legacy working copy has edits")
    if git("diff", "--name-only", "--", PARTS) or git(
        "ls-files", "--others", "--", PARTS
    ):
        raise ValueError("resolve or stage pending module edits first")
    base = split_map(git("show", f":1:{LEGACY}").decode())
    branch = split_map(original.decode())
    current = read_parts(root)
    if base[TEMPLATE] != branch[TEMPLATE]:
        raise ValueError("review shared metadata changes manually")
    changes = {}
    for path in sorted((base.keys() | branch.keys()) - {TEMPLATE}):
        if base.get(path) == branch.get(path):
            continue
        before = _by_section(_blocks(base.get(path, "{}")))
        after = _by_section(_blocks(branch.get(path, "{}")))
        original_blocks = _blocks(current.get(path, "{}"))
        blocks = original_blocks.copy()
        main = _by_section(blocks)
        for section in sorted(before.keys() | after.keys()):
            previous = list(before[section].values())
            updated = list(after[section].values())
            existing = list(main[section].values())
            # Inserting a module between two rows splits the neighbouring
            # run in the old file, even when both rows are unchanged.
            if "".join(updated) in ("".join(previous), "".join(existing)):
                continue
            if previous != existing or (
                previous and updated and len(previous) != len(updated)
            ):
                raise ValueError(f"competing edits to {path} in {section}")
            if updated:
                keys = list(main[section]) or [section]
                blocks.update(zip(keys, updated, strict=True))
            else:
                for key in main[section]:
                    del blocks[key]
        if blocks != original_blocks:
            changes[path] = _encode(blocks)
    load(join_parts(current | changes))
    for path in sorted(changes):
        print(f"{PARTS}/{path}")
    if not dry:
        write_parts(root, changes)
        if changes:
            git("add", "--", *(f"{PARTS}/{path}" for path in changes))
        git("rm", "--", LEGACY)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=ROOT)
    commands = parser.add_subparsers(dest="command", required=True)
    commands.add_parser("join", help="write the joined YAML to stdout")
    commands.add_parser("stats", help="show live family and membership totals")
    commands.add_parser("split", help="populate a new map directory").add_argument(
        "source", type=Path
    )
    commands.add_parser(
        "migrate", help="resolve the old file when merging main"
    ).add_argument(
        "--dry", action="store_true", help="check and list changes without staging"
    )
    args = parser.parse_args()
    root = args.root.resolve()
    try:
        if args.command == "split":
            if (root / PARTS).exists():
                raise ValueError("map directory already exists")
            write_parts(root, split_map(args.source.read_text(encoding="utf-8")))
        elif args.command == "migrate":
            migrate(root, args.dry)
        elif args.command == "stats":
            families = read_map(root)["families"]
            count = sum(len(family["implementations"]) for family in families)
            print(f"{len(families)} families and {count:,} entries")
        else:
            text = joined_text(root)
            load(text)
            sys.stdout.buffer.write(text.encode())
    except (
        OSError,
        ValueError,
        KeyError,
        yaml.YAMLError,
        subprocess.CalledProcessError,
    ) as error:
        parser.exit(1, f"implementation map: {error}\n")


if __name__ == "__main__":
    main()
