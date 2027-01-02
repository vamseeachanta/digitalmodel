#!/usr/bin/env python3
"""Connect reviewed reference catalogues to the register, CI and shared loader.

Example (from the repository root, with the project's test dependencies):
  python scripts/reusable/reference_catalogue.py register examples/reusable/reference_catalogue.yml --dry

Use a YAML 'catalogues' list as in the example. Paths are repository-relative.
register needs path, category, selector, unit, expected_count and provenance.
It also applies domains if supplied. Use the exact provenance label from the
builder for citation_id, citation_ids or source_ids per row. Each selected
array gets an independent check. Existing declarations must agree.

routes accepts the same entries with domains, or a directory mapping such as
  data/slwr_design_bases/: [infrastructure-core, subsea]

loader needs path, database and validator. First build data.json, schema.json
and sources.yml separately and supply a check in engineering_databases.py
taking (row) or (row, citation) that raises on invalid input. Existing checks
and custom loaders stay intact. No command writes catalogue data or waivers.
"""
from __future__ import annotations

import argparse
import ast
import json
import re
import sys
from pathlib import Path
from types import ModuleType

import yaml

ROOT = Path(__file__).resolve().parents[2]
BUILDER = "scripts/riser_capability/build_database_register.py"
DETECTOR = "scripts/ci/detect_touched_domains.py"
LOADER = "src/digitalmodel/data_systems/engineering_databases.py"
FILES = ("data.json", "schema.json", "sources.yml")
REGISTER = ("category", "path", "selector", "unit", "expected_count", "provenance")
FIELDS = {*REGISTER, "domains", "database", "validator"}
POLICIES = {
    f"{field} per row resolved in sources.yml": field
    for field in ("citation_id", "citation_ids", "source_ids")
}
EXAMPLE = __doc__.splitlines()[3].strip()


def require(condition, message):
    if not condition:
        raise ValueError(message)


def unique(pairs):
    result = {}
    for key, value in pairs:
        require(isinstance(key, str) and key not in result, f"duplicate or invalid key {key!r}")
        result[key] = value
    return result


class StrictLoader(yaml.SafeLoader):
    def construct_mapping(self, node, deep=False):
        return unique(self.construct_pairs(node, deep=deep))


def invalid_number(token):
    raise ValueError(f"invalid JSON number {token}")


def read(path):
    text = path.read_text(encoding="utf-8")
    if path.suffix == ".json":
        return json.loads(text, object_pairs_hook=unique, parse_constant=invalid_number)
    return yaml.load(text, Loader=StrictLoader)


def local(name):
    path = ROOT / name
    require(path.resolve() == path and path.is_relative_to(ROOT), f"unsafe path {name}")
    return path


def entries(manifest, command):
    doc = read(manifest)
    require(isinstance(doc, dict) and doc, "expected a nonempty YAML mapping")
    if command == "routes" and "catalogues" not in doc:
        rows = [{"path": key.removesuffix("/") + "/data.json", "domains": value}
                for key, value in doc.items()]
    else:
        require(set(doc) == {"catalogues"}, "expected only 'catalogues' at top level")
        rows = doc["catalogues"]
    require(isinstance(rows, list) and rows, "expected a nonempty catalogues list")
    seen = set()
    for row in rows:
        require(isinstance(row, dict), "each catalogue must be a mapping")
        require(not row.keys() - FIELDS, f"unknown fields {sorted(row.keys() - FIELDS)}")
        for key in row.keys() - {"expected_count", "domains"}:
            value = row[key]
            require(isinstance(value, str) and value.strip() and value.isprintable()
                    and not set("|<>") & set(value), f"invalid {key}")
        path = row.get("path", "")
        require(re.fullmatch(r"data/(?:[\w-][\w.-]*/)+data\.json", path), f"unsafe path {path!r}")
        identity = (path, row.get("selector") if command == "register" else None)
        require(identity not in seen, f"duplicate catalogue {path}")
        seen.add(identity)
        for name in FILES:
            file = local(str(Path(path).with_name(name)))
            require(file.is_file(), f"missing {file.relative_to(ROOT)}")
        if command == "register":
            require(set(REGISTER) <= row.keys(), f"{path} missing {sorted(set(REGISTER) - row.keys())}")
            require(row["provenance"] in POLICIES, f"{path} unsupported provenance")
        if "expected_count" in row:
            count = row["expected_count"]
            require(type(count) is int and count >= 0, f"{path} invalid expected_count")
        if command == "routes" or "domains" in row:
            domains = row.get("domains")
            require(isinstance(domains, list) and domains and all(isinstance(d, str) for d in domains)
                    and len(set(domains)) == len(domains), f"{path} missing or duplicate domains")
        if command == "loader":
            for key in ("database", "validator"):
                require(re.fullmatch(r"[a-z_][a-z0-9_]*", row.get(key, "")), f"{path} invalid {key}")
    return rows


def check_schema(node):
    """Keep jsonschema resolution offline, including references nested in definitions."""
    if isinstance(node, list):
        for item in node:
            check_schema(item)
    elif isinstance(node, dict):
        for key, value in node.items():
            if key in ("$ref", "$dynamicRef", "$recursiveRef"):
                require(isinstance(value, str) and value.startswith("#"), "non-local schema reference")
            check_schema(value)


def recount(path, selector, provenance):
    """Independent of the register builder and the rendered count."""
    data = read(path)
    require(isinstance(data, dict) and selector in data, f"{path} missing selector {selector}")
    rows = data[selector]
    require(isinstance(rows, list), f"{path} expected an array at {selector}")
    field = POLICIES[provenance]
    sources = read(path.with_name("sources.yml"))
    refs = sources["sources" if field == "source_ids" else "citations"]
    if isinstance(refs, list):
        refs = unique((item["id"], item) for item in refs)
    require(isinstance(refs, dict), f"{path} invalid sources")
    for index, row in enumerate(rows):
        require(isinstance(row, dict) and field in row, f"{path} {selector}[{index}] missing {field}")
        ids = [row[field]] if field == "citation_id" else row[field]
        require(isinstance(ids, list) and ids and all(
            isinstance(key, str) and key.strip() and isinstance(refs.get(key), dict) and refs[key]
            for key in ids
        ), f"{path} {selector}[{index}] unresolved {field}")
    return len(rows)


def source(name):
    return local(name).read_text(encoding="utf-8")


def preview(name, text):
    """Run the proposed repository module in memory, including on --dry.

    Only the three fixed source files are used. Insertions are Python literals
    or checked identifiers. Never execute code or import paths from the YAML.
    """
    module = ModuleType("_reference_catalogue_preview")
    module.__file__ = str(ROOT / name)
    sys.modules[module.__name__] = module
    try:
        exec(compile(text, module.__file__, "exec"), vars(module))
    finally:
        del sys.modules[module.__name__]
    return module


def declaration(tree, name):
    matches = [node.value for node in tree.body
               if isinstance(node, (ast.Assign, ast.AnnAssign))
               and getattr(node.target if isinstance(node, ast.AnnAssign)
                           else node.targets[0], "id", None) == name]
    require(len(matches) == 1, f"expected one {name} declaration")
    return matches[0]


def insert(text, line, addition):
    lines = text.splitlines(keepends=True)
    lines.insert(line - 1, addition)
    return "".join(lines)


def extend_tuple(name, text, variable, current, additions, key):
    node = declaration(ast.parse(text), variable)
    require(isinstance(node, ast.Tuple), f"{variable} must be a tuple")
    pending = []
    for item in additions:
        matches = [old for old in current if key(old) == key(item)]
        require(not matches or matches == [item], f"duplicate or conflicting {variable} entry {item}")
        if not matches:
            pending.append(item)
    result = insert(text, node.end_lineno, "".join(f"    {item!r},\n" for item in pending))
    module = preview(name, result)
    require(getattr(module, variable) == current + tuple(pending), f"unexpected {variable} change")
    return result.encode(), module


def routes(rows):
    wanted = {}
    for row in rows:
        if "domains" in row:
            prefix = row["path"].removesuffix("data.json")
            domains = tuple(row["domains"])
            require(wanted.setdefault(prefix, domains) == domains, f"conflicting routes for {prefix}")
    if not wanted:
        return {}
    text = source(DETECTOR)
    detector = preview(DETECTOR, text)
    domains = detector.parse_domains(local("tests/DOMAINS.md"))
    known = {d.name for d in domains}
    for prefix, names in wanted.items():
        require(set(names) <= known, f"{prefix} unknown domains {sorted(set(names) - known)}")
    content, detector = extend_tuple(
        DETECTOR, text, "DOMAIN_PATHS", detector.DOMAIN_PATHS, wanted.items(), lambda item: item[0]
    )
    for prefix, names in wanted.items():
        for file in FILES:
            path = prefix + file
            selected = {d.name for d in detector.touched_domains([path], domains)}
            require(set(names) <= selected, f"{path} missed domains {sorted(set(names) - selected)}")
    return {DETECTOR: content}


TEST = '''"""Reviewed catalogue counts and citation policies. Generated by reference_catalogue."""
import json
from pathlib import Path

import pytest

from scripts.reusable.reference_catalogue import recount
from scripts.riser_capability import build_database_register as builder

ROOT = Path(__file__).resolve().parents[2]


@pytest.mark.parametrize("category,path,selector,unit,expected,provenance", [
{cases}])
def test_catalogue_registration(category, path, selector, unit, expected, provenance):
    inputs = [item for item in builder.INPUTS if item[1:3] == (path, selector)]
    assert inputs == [(category, path, selector, unit)]
    document = json.loads((ROOT / (builder.OUTPUT + ".json")).read_text(encoding="utf-8"))
    row, = [r for r in document["rows"] if (r["path"], r["selector"]) == (path, selector)]
    assert (row["category"], row["unit"], row["provenance"]) == (category, unit, provenance)
    assert recount(ROOT / path, selector, provenance) == expected == row["count"]
'''


def register(rows):
    outputs = routes(rows)
    cases = {}
    inputs = []
    for row in rows:
        case = tuple(row[key] for key in REGISTER)
        category, path, selector, unit, count, provenance = case
        check_schema(read(local(path).with_name("schema.json")))
        actual = recount(local(path), selector, provenance)
        require(actual == count, f"{path} expected {count}, recounted {actual}")
        inputs.append((category, path, selector, unit))
        cases.setdefault(path, []).append(case)
    for path, group in cases.items():
        slug = re.sub(r"\W", "_", path.removeprefix("data/").removesuffix("/data.json"))
        name = f"tests/riser_capability/test_catalogue_{slug}.py"
        test = TEST.format(cases="".join(f"    {case!r},\n" for case in group)).encode()
        require(name not in outputs and (not local(name).exists() or local(name).read_bytes() == test),
                f"refusing to replace existing test {name}")
        outputs[name] = test
    text = source(BUILDER)
    outputs[BUILDER], builder = extend_tuple(
        BUILDER, text, "INPUTS", preview(BUILDER, text).INPUTS, inputs, lambda item: item[1:3]
    )
    document = builder.build_register()
    for row in rows:
        matches = [r for r in document["rows"] if (r["path"], r["selector"]) ==
                   (row["path"], row["selector"])]
        require(len(matches) == 1 and matches[0]["count"] == row["expected_count"]
                and matches[0]["provenance"] == row["provenance"],
                f"{row['path']} expected one matching register count and provenance")
    # A global rebuild must not silently adopt a changed count elsewhere.
    reviewed = {(path, selector) for _, path, selector, _ in inputs}

    def unrelated(doc):
        return [r for r in doc["rows"] if (r["path"], r["selector"]) not in reviewed]

    previous = read(local(builder.OUTPUT + ".json"))
    require(unrelated(previous) == unrelated(document), "unreviewed register change outside manifest")
    outputs.update(builder.render(document))
    return outputs


def add_loader(text, name, validator):
    tree = ast.parse(text)
    databases = declaration(tree, "DATABASES").args[0]
    functions = {node.name: node for node in tree.body if isinstance(node, ast.FunctionDef)}
    require(validator in functions, f"missing validator {validator}")
    args = [a.arg for a in functions[validator].args.args]
    require(args in (["row"], ["row", "citation"]), f"unexpected signature for {validator}")
    call = f"{validator}({', '.join(args)})"
    branch, = functions["_engineering"].body
    matches = []
    while isinstance(branch, ast.If):
        if ast.unparse(branch.test) == f"database == {name!r}":
            matches.append(ast.unparse(branch.body))
        branch, = branch.orelse
    require(isinstance(branch, ast.Raise), "missing engineering fallback")
    wrapper = f"load_{name}"
    if name in ast.literal_eval(databases):
        require(matches == [call] and wrapper in functions, f"conflicting loader for {name}")
        return text
    require(not matches and wrapper not in functions, f"partial loader registration for {name}")
    # Insert from bottom to top so original line numbers stay valid.
    text = insert(text, branch.lineno - 1, f'    elif database == "{name}":\n        {call}\n')
    text = insert(text, databases.end_lineno, f'        "{name}",\n')
    return text + f'''


def {wrapper}(
    directory: str | Path, *, allow_synthetic: bool = False
) -> list[dict[str, Any]]:
    """Load the validated {name} catalogue."""
    return load_database("{name}", directory, allow_synthetic=allow_synthetic)
'''


def loader(rows):
    text = source(LOADER)
    seen = set()
    for row in rows:
        name = row["database"]
        require(name not in seen, f"duplicate database {name}")
        seen.add(name)
        check_schema(read(local(row["path"]).with_name("schema.json")))
        text = add_loader(text, name, row["validator"])
    module = preview(LOADER, text)
    for row in rows:
        directory = local(row["path"]).parent
        records = getattr(module, "load_" + row["database"])(directory)
        if "expected_count" in row:
            require(len(records) == row["expected_count"], f"{directory} unexpected loader count")
    return {LOADER: text.encode()}


def write(outputs, dry):
    changes = {}
    for name, content in outputs.items():
        path = local(name)
        if not path.exists() or path.read_bytes() != content:
            changes[path] = content
    for path, content in changes.items():
        print("would write" if dry else "write", path.relative_to(ROOT))
        if not dry:
            path.write_bytes(content)
    if not changes:
        print("up to date")


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    commands = parser.add_subparsers(required=True, dest="command")
    for name, operation, help_text in (
        ("register", register, "recount, register, generate tests and apply supplied routes"),
        ("routes", routes, "add CI routes and verify all three catalogue paths"),
        ("loader", loader, "connect a reviewed validator and verify the shared loader"),
    ):
        command = commands.add_parser(
            name, help=help_text, formatter_class=argparse.RawDescriptionHelpFormatter,
            epilog=EXAMPLE.replace(" register ", f" {name} "),
        )
        command.set_defaults(operation=operation)
        command.add_argument("manifest", type=Path, help="reviewed YAML input")
        command.add_argument("--dry", action="store_true", help="validate and report without writing")
    args = parser.parse_args(argv)
    try:
        write(args.operation(entries(args.manifest, args.command)), args.dry)
    except KeyError as error:
        parser.error(f"missing key {error}")
    except (OSError, ValueError, TypeError, AttributeError, ImportError,
            SyntaxError, RecursionError, yaml.YAMLError) as error:
        parser.error(str(error))


if __name__ == "__main__":
    sys.dont_write_bytecode = True
    sys.path.insert(0, str(ROOT / "src"))
    main()
