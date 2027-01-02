"""Refresh registers from the repository root. Use only reviewed YAML inputs.

All paths are relative to the repository. Use --dry after the subcommand to
preview the complete change. Nothing is published until every check succeeds.
"""

from __future__ import annotations

import argparse
import ast
from collections import Counter
from difflib import unified_diff
import hashlib
import json
from pathlib import Path, PureWindowsPath
import re
import runpy
import subprocess
import sys
from tempfile import NamedTemporaryFile, TemporaryDirectory
import textwrap

import yaml

ROOT = Path(__file__).resolve().parents[2]
sys.path[:0] = [str(ROOT / "scripts/docs"), str(ROOT / "src")]
import check_agent_pack_functions as checker  # noqa: E402
from digitalmodel.common.validate import positive  # noqa: E402
from build_orcaflex_pin_spans import definition_spans  # noqa: E402


def require(condition, message):
    if not condition:
        raise ValueError(message)


def one(items, label):
    items = list(items)
    require(len(items) == 1, f"{label}: expected one match, found {len(items)}")
    return items[0]


def path_for(value):
    """Accept a nonempty relative str or Path below the working repository, without links."""
    require(isinstance(value, (str, Path)) and str(value).strip(), "expected a path")
    # A Windows root without a drive overrides the working directory even though
    # is_absolute() is false. Check the Windows spelling on every platform.
    portable = PureWindowsPath(value)
    require(
        not portable.anchor
        and portable.parts
        and ".." not in portable.parts
        and str(value).isprintable()
        and all(
            part.casefold() != ".git" and ":" not in part and not part.endswith((".", " "))
            for part in portable.parts
        ),
        f"unsafe repository path: {value}",
    )
    path = Path(portable.as_posix())
    root = Path.cwd()
    resolved = path.resolve()
    require(
        root in resolved.parents and resolved == root / path and not path.is_symlink(),
        f"unsafe repository path: {value}",
    )
    return path


def read(path):
    return path_for(path).read_bytes().decode("utf-8")


def field(record, key):
    value = record[key]
    require(isinstance(value, str) and value.strip(), f"expected text for {key}")
    return value


def strings(values, label):
    require(
        isinstance(values, list)
        and values
        and all(isinstance(v, str) and v.strip() for v in values)
        and len(set(values)) == len(values),
        f"invalid or duplicate {label}",
    )
    return values


class ReviewLoader(yaml.SafeLoader):
    def construct_mapping(self, node, deep=False):
        result = super().construct_mapping(node, deep)
        require(
            len(result) == len(node.value), f"duplicate key near line {node.start_mark.line + 1}"
        )
        return result

    def compose_node(self, parent, index):
        """Compose alias-free YAML with plain decimal integers only."""
        require(not self.check_event(yaml.AliasEvent), "YAML aliases are unsupported")
        node = super().compose_node(parent, index)
        # Check the spelling before PyYAML interprets times as base 60 or leading zeros as octal.
        if node.tag == "tag:yaml.org,2002:int":
            require(
                isinstance(node, yaml.ScalarNode)
                and node.style is None
                and re.fullmatch(r"0|[1-9][0-9]*", node.value),
                f"expected plain decimal digits without leading zeros at line {node.start_mark.line + 1}",
            )
        return node


class CommentLoader(ReviewLoader):
    """Record the character index of every YAML comment the scanner skips."""

    def __init__(self, stream):
        self.comments = []
        super().__init__(stream)

    def scan_to_next_token(self):
        # PyYAML's scanner loop, recording each comment before skipping it.
        if self.index == 0 and self.peek() == "\ufeff":
            self.forward()
        while True:
            while self.peek() == " ":
                self.forward()
            if self.peek() == "#":
                self.comments.append(self.index)
                while self.peek() not in "\0\r\n\x85\u2028\u2029":
                    self.forward()
            if self.scan_line_break():
                if not self.flow_level:
                    self.allow_simple_key = True
            else:
                return

    def scan_block_scalar_ignored_line(self, start_mark):
        index = self.index
        while self.peek(index - self.index) == " ":
            index += 1
        if self.peek(index - self.index) == "#":
            self.comments.append(index)
        return super().scan_block_scalar_ignored_line(start_mark)


def compose_with_comments(text):
    loader = CommentLoader(text)
    try:
        return loader.get_single_node(), loader.comments
    finally:
        loader.dispose()


def comment_texts(text):
    _, comments = compose_with_comments(text)
    return Counter(text[i:].split("\n", 1)[0].rstrip("\r") for i in comments)


def load(text):
    data = yaml.load(text, Loader=ReviewLoader)
    require(isinstance(data, dict) and data, "expected a nonempty mapping")
    return data


def edits(text, replacements):
    for start, end, value in sorted(replacements, reverse=True):
        text = text[:start] + value + text[end:]
    return text


def replace(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    with NamedTemporaryFile(dir=path.parent, delete=False) as stream:
        temp = Path(stream.name)
        try:
            stream.write(data)
            stream.close()
            temp.chmod(path.stat().st_mode if path.exists() else 0o644)
            temp.replace(path)
        finally:
            temp.unlink(missing_ok=True)


def publish(outputs, dry):
    """Validate every target before writing. Roll back completed writes on I/O failure."""
    changes = {}
    for target, content in outputs.items():
        path = path_for(target)
        before = path.read_bytes() if path.exists() else None
        after = content.encode("utf-8") if isinstance(content, str) else content
        if before == after:
            continue
        changes[path] = before, after
        if dry and isinstance(content, str):
            print(
                "".join(
                    unified_diff(
                        (before or b"").decode().splitlines(True),
                        content.splitlines(True),
                        str(path),
                        str(path),
                    )
                ),
                end="",
            )
        else:
            print("would update" if dry else "update", path)
    if not changes:
        print("up to date")
    if dry:
        return
    written = []
    try:
        for path, (_, data) in changes.items():
            replace(path, data)
            written.append(path)
    except OSError:
        for path in reversed(written):
            original = changes[path][0]
            if original is None:
                path.unlink()
            else:
                replace(path, original)
        raise


def scoped(tree, scope=()):
    for node in ast.iter_child_nodes(tree):
        yield scope, node
        child = scope + (node.name,) if isinstance(node, checker.DEFINITIONS) else scope
        yield from scoped(node, child)


def definitions(path):
    return [
        (".".join((*scope, node.name)), node)
        for scope, node in scoped(ast.parse(read(path), filename=str(path)))
        if isinstance(node, checker.DEFINITIONS)
    ]


def table(text, heading, header):
    section = one(re.finditer(rf"(?ms)^## {heading}[^\n]*\n.*?(?=^## |\Z)", text), heading)
    match = one(
        re.finditer(
            rf"(?m)^\|\s*{header}\s*\|[^\n]*\n\|[ :|-]+\r?\n"
            r"(?P<rows>(?:\|[^\n]*(?:\n|$))*)",
            section[0],
        ),
        header,
    )
    start, end = match.span("rows")
    return section.start() + start, section.start() + end, match["rows"]


def symbols(pack, text):
    start, end, rows = table(text, r"2\.", "Public symbol")
    package = pack.parent.parent
    require(package.parts, "expected a package documentation path")
    cache, result = {}, []
    for row in rows.splitlines(keepends=True):
        name = row.split("|")[1].strip().strip("`")
        locator = one(checker.LOCATOR.finditer(row), name)
        path = path_for(locator[1])
        require(path.is_relative_to(package) and path.suffix == ".py", f"outside package: {path}")
        if not re.search(r"(?i)\bhistorical\b|\bat revision\b|\b[0-9a-f]{7,40}\b", row):
            if path not in cache:
                cache[path] = definition_spans(read(path))
            first, last = one(cache[path].get(name, []), f"{path}:{name}")
            row = row[: locator.start(2)] + f"{first}-L{last}" + row[locator.end(3) :]
        result.append(row)
    candidate = text[:start] + "".join(result) + text[end:]
    # Run the unmodified checker on a private candidate even for --dry.
    with TemporaryDirectory() as directory:
        root = Path(directory)
        for source in [pack, *package.rglob("*.py")]:
            target = root / source
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_bytes(
                candidate.encode() if source == pack else path_for(source).read_bytes()
            )
        errors = checker.check_pack(root / pack, root)
        require(not errors, "\n".join(errors))
    return {pack: candidate}


def launches(source):
    tree = ast.parse(source)
    modules, names = {"subprocess"}, {}
    for n in ast.walk(tree):
        if isinstance(n, ast.Import):
            modules.update(a.asname or a.name for a in n.names if a.name == "subprocess")
        elif isinstance(n, ast.ImportFrom) and n.module == "subprocess":
            names.update({a.asname or a.name: a.name for a in n.names})
    found = {}
    for scope, n in scoped(tree):
        if not isinstance(n, ast.Call):
            continue
        f = n.func
        name = None
        if isinstance(f, ast.Name):
            name = names.get(f.id)
        elif (
            isinstance(f, ast.Attribute) and isinstance(f.value, ast.Name) and f.value.id in modules
        ):
            name = f.attr
        if name in {"run", "Popen", "call", "check_call", "check_output"}:
            require(n.lineno not in found, f"multiple launches at line {n.lineno}")
            found[n.lineno] = (scope, name, ast.dump(n))
    return found


def previous(revision, path):
    """Read a repository-relative file at a Git revision without flags or pathspecs."""
    from digitalmodel.legacy_evidence import git_output

    require(
        isinstance(revision, str)
        and re.fullmatch(r"[\w./~^+-]+", revision)
        and not revision.startswith("-"),
        "provide --revision for the recorded calls",
    )
    path = path_for(path)
    try:
        return git_output([], "cat-file", "blob", f"{revision}:{path.as_posix()}").decode()
    except subprocess.CalledProcessError as exc:
        raise ValueError(f"cannot read {path} at {revision}") from exc


def relocation(path, revision, cache):
    """Compare a repository path to a Git revision, using one cache dict per run.

    Return the current line count, both launch indexes and a relocation map.
    Unchanged evidence may be any UTF-8 file. Only Python launches can be relocated.
    """
    path = path_for(path)
    require(isinstance(cache, dict), "expected a relocation cache")
    key = (revision, path)
    if key not in cache:
        old_source = previous(revision, path).replace("\r\n", "\n")
        source = read(path).replace("\r\n", "\n")
        old = launches(old_source) if path.suffix == ".py" else {}
        current = old
        mapping = None
        if old_source != source:
            require(path.suffix == ".py", f"{path}: evidence file changed, review required")
            current = launches(source)
            require(
                Counter(old.values()) == Counter(current.values()),
                f"{path}: changed launch, review required",
            )
            targets = {key: line for line, key in current.items()}
            require(len(targets) == len(old), f"{path}: ambiguous launches, review required")
            mapping = {line: targets[old[line]] for line in sorted(old)}
            require(
                list(mapping.values()) == sorted(current),
                f"{path}: reordered launches, review required",
            )
        cache[key] = len(source.splitlines()), old, current, mapping
    return cache[key]


def line_target(path, line, revision, cache):
    """Return the current line for one recorded citation, checked on its own.

    A positive Python int (YAML integer) must fit in the current file. The path,
    Git revision and per-run cache follow relocation's contract. A changed file
    requires an unambiguous launch at the recorded line in that revision.
    """
    positive(f"{path} line", line)
    require(type(line) is int, f"{path}: line must be an integer, got {line!r}")
    count, old, current, mapping = relocation(path, revision, cache)
    require(line <= count, f"{path}: line {line} is beyond the file's {count} lines")
    if mapping is None:
        return line
    require(
        line in old,
        f"{path}: line {line} was not a launch at {revision}, review required",
    )
    require(
        line not in current or mapping[line] == line,
        f"{path}: line {line} may refer to two different launches, review required",
    )
    return mapping[line]


def solver(path, text, args):
    """Read a YAML solver register with a Git revision and optional module paths.

    Call and evidence lines must be positive Python ints. Calls must match either
    complete launch list. Evidence is always checked against the given revision.
    """
    data = load(text)
    rows = data["rows"]
    require(isinstance(rows, list) and rows, "missing launch rows")
    revision, selected = args.revision, args.module
    # Patch only integer tokens. Preserve assessment prose, YAML styles and comments.
    nodes = yaml.compose(text, Loader=ReviewLoader)

    def mapping(node):
        return {key.value: value for key, value in node.value}

    cache, seen, replacements = {}, set(), []

    def relocate(module, line, node, target):
        require(node.value == str(line), f"invalid line in {module}")
        if target != line:
            replacements.append((node.start_mark.index, node.end_mark.index, str(target)))

    for row, node in zip(rows, mapping(nodes)["rows"].value, strict=True):
        require(isinstance(row, dict), "expected launch rows as mappings")
        module = field(row, "module")
        require(module not in seen, f"duplicate module {module}")
        seen.add(module)
        if selected and module not in selected:
            continue
        module = path_for(module)
        fields = mapping(node)
        _, old, current, moves = relocation(module, revision, cache)
        lines = row["calls"]
        require(isinstance(lines, list), f"{module}: expected a list of calls")
        for line in lines:
            positive(f"{module} call", line)
        require(
            old and lines in (sorted(old), sorted(current)) and all(type(n) is int for n in lines),
            f"{module}: unrecorded lines, review calls",
        )
        stale = moves is not None and lines == sorted(old)
        for line, token in zip(lines, fields["calls"].value, strict=True):
            relocate(module, line, token, moves[line] if stale else line)
        # Evidence is checked entry by entry, independent of the calls' state.
        for key, items in row.items():
            if key == "evidence" or key.endswith("_evidence"):
                require(isinstance(items, list), f"{module}: expected a list for {key}")
                for entry, token in zip(items, fields[key].value, strict=True):
                    require(
                        isinstance(entry, dict) and {"file", "line"} <= entry.keys(),
                        f"{module}: {key} entries need file and line",
                    )
                    cited = path_for(field(entry, "file"))
                    target = line_target(cited, entry["line"], revision, cache)
                    relocate(cited, entry["line"], mapping(token)["line"], target)
    require(not set(selected) - seen, f"unknown modules: {sorted(set(selected) - seen)}")
    candidate = edits(text, replacements)
    load(candidate)
    return {path: candidate}


def locators(path, text, args):
    if path.suffix == ".md":
        require(
            not args.revision and not args.module, "revision and module apply only to launch rows"
        )
        return symbols(path, text)
    return solver(path, text, args)


def inventory(path, text, args):
    review = load(text)
    package = path_for(field(review, "package"))
    output = package / "docs/method-inventory.md"
    original = read(output)
    classifications = review["definitions"]
    require(isinstance(classifications, dict), "expected file.py:symbol classifications")
    files, rows, missing = [], [], []
    seen = set()
    for source in sorted(package.glob("*.py")):
        functions = [
            (name, n) for name, n in definitions(source) if not isinstance(n, ast.ClassDef)
        ]
        files.append(f"| `{source.name}` | {len(functions)} |\n")
        for name, node in functions:
            key = f"{source.name}:{name}"
            require(key not in seen, f"ambiguous definition: {key}")
            seen.add(key)
            if key not in classifications:
                missing.append(key)
                continue
            cells = classifications[key]
            require(
                isinstance(cells, list)
                and len(cells) == 3
                and all(
                    isinstance(c, str) and c.strip() and not re.search(r"[|\r\n]", c) for c in cells
                )
                and cells[1] in ("helper", "wrapper", "independent"),
                f"{key}: expected [family, relation, map disposition]",
            )
            rows.append(f"| `{source.name}` | `{name}` | {node.lineno} | {' | '.join(cells)} |\n")
    require(files, f"no direct Python files under {package}")
    require(not missing, "missing classifications: " + ", ".join(missing))
    require(
        seen == classifications.keys(),
        f"stale classifications: {sorted(classifications.keys() - seen)}",
    )
    changes = []
    for section, body in [("Direct files", files), ("Direct definitions", rows)]:
        start, end, _ = table(original, section, "File")
        changes.append((start, end, "".join(body)))
    total = one(
        re.finditer(r"(?m)^Total: \d+ direct files and \d+ explicit definitions", original),
        "inventory total",
    )
    changes.append(
        (*total.span(), f"Total: {len(files)} direct files and {len(rows)} explicit definitions")
    )
    return {output: edits(original, changes)}


GENERATED = "# Generated by refresh_registers criteria from reviewed comparisons.\n"
SHARED_IMPORT = "digitalmodel.infrastructure.analysis_criteria"


def criterion(item):
    """Check one module, unique expression and class with its reviewed fields.

    Reasons and operators must be nonblank text. A supplied line or follow-up
    issue must be a positive Python int. The source determines the output line.
    Gap delegation depends on the complete register and is checked in criteria.
    """
    require(isinstance(item, dict), "expected a criterion mapping")
    module = path_for(field(item, "module")).as_posix()
    source = read(module)
    if "line" in item:
        positive(f"{module} line", item["line"])
        require(type(item["line"]) is int, f"{module}: expected an integer line")
    expression = field(item, "expression")
    tree = ast.parse(source, filename=module)
    expected = ast.parse(expression, mode="eval").body
    require(
        isinstance(expected, (ast.Compare, ast.Call, ast.BinOp, ast.BoolOp)),
        f"{module}: expected a comparison, operator call or calculation",
    )
    node = one(
        (
            n
            for n in ast.walk(tree)
            if type(n) is type(expected) and ast.dump(n) == ast.dump(expected)
        ),
        f"{module}: {expression}",
    )
    category = field(item, "class")
    require(category in ("shared-operator", "signed-by-design", "gap"), f"unknown class {category}")
    row = {
        "module": module,
        "line": node.lineno,
        "operator": item.get("operator", expression),
        "class": category,
    }
    field(row, "operator")
    if category == "signed-by-design" or "reason" in item:
        row["reason"] = field(item, "reason")
    if category == "gap" or "follow_up" in item:
        issue = item["follow_up"]
        positive(f"{module} follow_up", issue)
        require(type(issue) is int, f"{module}: expected an integer follow_up issue")
        row["follow_up"] = issue
    if category == "shared-operator":
        require(
            any(
                (isinstance(n, ast.ImportFrom) and n.module == SHARED_IMPORT)
                or (isinstance(n, ast.Import) and any(a.name == SHARED_IMPORT for a in n.names))
                for n in ast.walk(tree)
            ),
            f"{module}: missing shared operator import",
        )
    return row


def criteria(path, text, args):
    """Read YAML naming a register, generated test path and nonempty list of reviews.

    Require a module, expression and class per review. Retain omitted review fields
    from the matching row. Lines and issue IDs are positive plain decimal integers.
    Every gap needs a follow-up and readable source free of shared operator references.
    """
    review = load(text)
    register = path_for(field(review, "register"))
    tests = path_for(field(review, "tests"))
    require(
        tests.name.startswith("test_")
        and tests.suffix == ".py"
        and (not tests.exists() or read(tests).startswith(GENERATED)),
        "use a dedicated generated test file",
    )
    original = read(register)
    if not original.endswith("\n"):
        original += "\n"
    data = load(original)
    require(isinstance(data["rows"], list), "expected a list of coverage rows")
    existing = {}
    for row in data["rows"]:
        name = path_for(field(row, "module")).as_posix()
        # Check before comparing mappings. In Python True compares equal to 1.
        for key in ("line", "follow_up"):
            if key == "line" or key in row:
                positive(f"{name} {key}", row[key])
                require(type(row[key]) is int, f"{name}: expected an integer {key}")
        existing[name] = row
    require(len(existing) == len(data["rows"]), "duplicate coverage module")
    roots = []
    for package in data.get("packages", []):
        if package["status"] == "enumerated":
            roots.append(package["path"])
        elif package["status"] == "partly-enumerated":
            roots.extend(package["enumerated_paths"])
    cases = {}
    require(isinstance(review["rows"], list), "expected a list of reviews")
    for item in review["rows"]:
        name = path_for(field(item, "module")).as_posix()
        old = existing.get(name, {})
        retained = {k: old[k] for k in ("operator", "reason", "follow_up") if k in old}
        row = criterion(retained | item)
        require(name not in cases, f"duplicate review for {name}")
        require(
            "packages" not in data or any(Path(name).is_relative_to(root) for root in roots),
            f"{name}: outside enumerated paths",
        )
        cases[name] = (row["line"], item["expression"])
        existing[name] = old | row
    require(cases, "missing criterion rows")
    # Match test_gap_rows_do_not_delegate_to_a_shared_operator on the final rows.
    # Adding a shared module can invalidate a gap outside this review.
    markers = [SHARED_IMPORT]
    for name, row in existing.items():
        if field(row, "class") == "shared-operator":
            dotted = name.removeprefix("src/").removesuffix(".py").replace("/", ".")
            package, _, symbol = dotted.rpartition(".")
            markers.extend((dotted, f"from {package} import {symbol}"))
    for name, row in existing.items():
        if row["class"] == "gap":
            require("follow_up" in row, f"{name}: gap needs a follow_up issue")
            source = read(name)
            for marker in markers:
                require(marker not in source, f"{name}: gap delegates to {marker}")
            # Parentheses, aliases and multi-name imports can split a dotted path.
            for node in ast.walk(ast.parse(source, filename=name)):
                if isinstance(node, ast.ImportFrom):
                    for alias in node.names:
                        target = f"{node.module}.{alias.name}"
                        require(target not in markers, f"{name}: gap delegates to {target}")
    if tests.exists():
        previous_cases = one(
            (
                n.value
                for n in ast.parse(read(tests)).body
                if isinstance(n, ast.Assign)
                and isinstance(n.targets[0], ast.Name)
                and n.targets[0].id == "CASES"
            ),
            "generated CASES",
        )
        require(
            set(ast.literal_eval(previous_cases)) <= cases.keys(),
            "include every previously generated case or choose a new test file",
        )
    # Keep the register's search notes and all rows outside the review intact.
    nodes, comments = compose_with_comments(original)
    sequence = one((v for k, v in nodes.value if k.value == "rows"), "coverage rows")
    require(
        not sequence.flow_style or not data["rows"], "expected a block sequence of coverage rows"
    )
    changes = []

    def render(row):
        return textwrap.indent(
            yaml.safe_dump([row], sort_keys=False, width=100), " " * sequence.start_mark.column
        )

    for old, token in zip(data["rows"], sequence.value, strict=True):
        new = existing[path_for(old["module"]).as_posix()]
        if old != new:
            start = token.start_mark.index - token.start_mark.column
            end = token.end_mark.index - token.end_mark.column
            # PyYAML ends a row at the next row, so its span includes the comment and
            # blank lines between them. Keep those lines; refuse comments inside the row.
            lines = original[start:end].splitlines(True)
            while lines:
                body = lines[-1].lstrip(" ")
                if body.strip() and end - len(body) not in comments:
                    break
                end -= len(lines.pop())
            require(
                not any(start <= i < end for i in comments),
                f"{old['module']}: comment inside a rewritten row, review required",
            )
            changes.append((start, end, render(new)))
    added = list(existing.values())[len(data["rows"]) :]
    if added:
        if not data["rows"]:
            changes.append(
                (
                    sequence.start_mark.index,
                    sequence.end_mark.index,
                    "\n" + yaml.safe_dump(added, sort_keys=False),
                )
            )
        else:
            end = sequence.end_mark.index - sequence.end_mark.column
            changes.append((end, end, "".join(map(render, added))))
    candidate = edits(original, changes)
    require(
        load(candidate) == dict(data, rows=list(existing.values())), "unexpected coverage layout"
    )
    require(
        not comment_texts(original) - comment_texts(candidate), "a register comment would be lost"
    )
    code = GENERATED + textwrap.dedent(f"""\
        import ast
        from pathlib import Path

        import pytest
        import yaml

        ROOT = Path(__file__).resolve().parents[{len(tests.parts) - 1}]
        CASES = {cases!r}


        @pytest.mark.parametrize("module", CASES)
        def test_reviewed_comparison(module):
            line, expression = CASES[module]
            data = yaml.safe_load((ROOT / {register.as_posix()!r}).read_text(encoding="utf-8"))
            assert [r["line"] for r in data["rows"] if r["module"] == module] == [line]
            tree = ast.parse((ROOT / module).read_text(encoding="utf-8"))
            target = ast.parse(expression, mode="eval").body
            assert [n.lineno for n in ast.walk(tree) if type(n) is type(target)
                    and ast.dump(n) == ast.dump(target)] == [line]
        """)
    ast.parse(code)
    return {register: candidate, tests: code}


def replace_node(code, node, value):
    """AST columns count UTF-8 bytes, even for non-ASCII source."""
    lines = code.encode().splitlines(True)
    start = sum(map(len, lines[: node.lineno - 1])) + node.col_offset
    end = sum(map(len, lines[: node.end_lineno - 1])) + node.end_col_offset
    return edits(code.encode(), [(start, end, value.encode())]).decode()


def gate(path, text, args):
    review = load(text)
    pack = path_for(field(review, "pack"))
    records = pack.with_name("gate-dispositions.json")
    lint = path_for(field(review, "mapping"))
    tests = lint.with_name("test_pack_gates.py")
    key = field(review, "id")
    issue = field(review, "issue")
    reason = field(review, "explanation")
    status = field(review, "status")
    require(
        re.fullmatch(r"S\d{3}", key) and re.fullmatch(r"#[1-9]\d*", issue),
        "expected Snnn and #issue",
    )
    require(
        status in {"fixed", "deferred", "benign", "fail-closed", "test-only"}
        and not re.search(r"[|\r\n]|Resolved on main:|Disposition:", reason),
        "expected a reviewed disposition and single-line explanation",
    )
    names = review["tests"]
    if status == "fixed":
        strings(names, "regression names")
    else:
        require(names == [], "only fixed dispositions can bind regression tests")
    available = Counter(
        n.name for n in ast.parse(read(tests)).body if isinstance(n, ast.FunctionDef)
    )
    for name in names:
        require(
            name.startswith("test_") and available[name] == 1, f"missing or ambiguous test: {name}"
        )
    document = read(pack)
    row = one(re.finditer(rf"(?m)^\| {key} \| (.+?) \| ", document), key)
    symptom = re.split(r" (?:Resolved on main|Disposition):", row[1], maxsplit=1)[0]
    label = "Resolved on main" if status == "fixed" else "Disposition"
    updated = f"{symptom} {label}: {reason}"
    document = edits(document, [(*row.span(1), updated)])
    raw = read(records)
    load(raw)
    data = json.loads(raw)
    require(
        key in data and data[key]["status"] in ("deferred", status),
        f"{key}: conflicting disposition, review required",
    )
    data[key] = {
        "status": status,
        "reason": checker.LOCATOR.sub("", updated).strip(),
        "issue": issue,
    }
    token = one((v for k, v in yaml.compose(raw, Loader=ReviewLoader).value if k.value == key), key)
    output = edits(
        raw,
        [(token.start_mark.index, token.end_mark.index, json.dumps(data[key], ensure_ascii=False))],
    )
    require(json.loads(output) == data, "unexpected disposition layout")
    code = read(lint)
    assignment = one(
        (
            n
            for n in ast.parse(code).body
            if isinstance(n, ast.Assign)
            and any(isinstance(t, ast.Name) and t.id == "FIXED_REGRESSIONS" for t in n.targets)
        ),
        "FIXED_REGRESSIONS",
    )
    mapping = ast.literal_eval(assignment.value)
    require(
        isinstance(mapping, dict) and len(mapping) == len(assignment.value.keys),
        "expected unique FIXED_REGRESSIONS keys",
    )
    if status == "fixed" and mapping.get(key) != tuple(names):
        literal = assignment.value
        if key in mapping:
            target = literal.values[list(mapping).index(key)]
            code = replace_node(code, target, repr(tuple(names)))
        else:
            source = ast.get_source_segment(code, literal)
            prefix = source[:-1].rstrip()
            separator = "," if mapping and not prefix.endswith(",") else ""
            updated = f'{prefix}{separator}\n    "{key}": {tuple(names)!r},\n}}'
            code = replace_node(code, literal, updated)
        mapping[key] = tuple(names)
        ast.parse(code)
    require(
        set(mapping) == {k for k, v in data.items() if v["status"] == "fixed"},
        "fixed dispositions disagree with regression mapping",
    )
    return {pack: document, records: output, lint: code}


def check_grid(old, new, policy):
    import pandas as pd

    before, after = (pd.read_parquet(p, use_threads=False) for p in (old, new))
    require(not before.empty and not after.empty, "empty atlas grid")
    if policy == "unchanged":
        try:
            pd.testing.assert_frame_equal(before, after, check_exact=True)
        except AssertionError as exc:
            raise ValueError("unexpected grid change, review required") from exc
    else:
        require(
            isinstance(policy, dict)
            and policy
            == {
                "before_sha256": hashlib.sha256(old.read_bytes()).hexdigest(),
                "after_sha256": hashlib.sha256(new.read_bytes()).hexdigest(),
            },
            "grid pair does not match reviewed SHA-256 digests",
        )


def pin_versions(code, name, previous_id, current, retain):
    tree = ast.parse(code)

    def loads(function, count):
        return any(
            isinstance(n, ast.Call)
            and isinstance(n.func, ast.Attribute)
            and n.func.attr == "load"
            and len(n.args) == count
            and isinstance(n.args[1], ast.Constant)
            and n.args[1].value == name
            for n in ast.walk(function)
        )

    functions = [n for n in tree.body if isinstance(n, ast.FunctionDef)]
    default = one((n for n in functions if loads(n, 2)), "default load")
    pin = one(
        (
            n.test.comparators[0]
            for n in default.body
            if isinstance(n, ast.Assert)
            and isinstance(n.test, ast.Compare)
            and isinstance(n.test.left, ast.Attribute)
            and n.test.left.attr == "atlas_id"
            and len(n.test.ops) == 1
            and isinstance(n.test.ops[0], ast.Eq)
            and isinstance(n.test.comparators[0], ast.Constant)
        ),
        "default ID assertion",
    )
    require(pin.value in (previous_id, current), "unexpected default assertion")
    history = one((n for n in functions if loads(n, 3)), "historical load")
    pins = one(
        (
            d.args[1]
            for d in history.decorator_list
            if isinstance(d, ast.Call)
            and isinstance(d.func, ast.Attribute)
            and d.func.attr == "parametrize"
            and len(d.args) == 2
            and ast.literal_eval(d.args[0]) == "atlas_id"
            and isinstance(d.args[1], ast.List)
        ),
        "historical ID list",
    )
    listed = ast.literal_eval(pins)
    if listed:
        strings(listed, "historical pins")
    requested = [previous_id] if retain == "all" else strings(retain, "retention IDs")
    kept = list(dict.fromkeys(listed + [v for v in requested if v != current]))
    require(kept, "no historical pins")
    # Positions belong to the original source, so edit from the end.
    changes = [(pin, current), (pins, kept)]
    for node, value in sorted(changes, key=lambda item: item[0].lineno, reverse=True):
        if ast.literal_eval(node) != value:
            code = replace_node(code, node, json.dumps(value))
    ast.parse(code)
    return code, kept


def atlas(path, text, args):
    review = load(text)
    name = field(review, "atlas")
    previous_id = field(review, "previous_default")
    require(re.fullmatch(r"[a-z][a-z0-9_]*_[a-z0-9]+", name), "invalid atlas name")
    domain, kind = name.rsplit("_", 1)
    base = Path("atlases") / name
    pointer = base / "default.txt"
    pins = path_for(review.get("pins", "tests/parametric/test_atlas_pinned_versions.py"))
    require(re.fullmatch(r"[a-f0-9]{12}", previous_id), "invalid previous default")
    old = path_for(base / previous_id / "grid.parquet")
    require(old.is_file(), f"missing previous grid {old}")
    # Use the project's offline builders, never commands supplied by a record.
    builder = runpy.run_path(str(ROOT / f"scripts/parametric/build_{name}_atlas.py"))
    built = builder["build_atlas"]()
    current = built.atlas_id
    require(
        built.basename == name
        and re.fullmatch(r"[a-f0-9]{12}", current)
        and built.validation["passes"],
        "invalid or failed atlas build",
    )
    require(read(pointer).strip() in (previous_id, current), "unexpected default ID")
    code, kept = pin_versions(read(pins), name, previous_id, current, review["retain"])
    for version in kept:
        require(re.fullmatch(r"[a-f0-9]{12}", version), f"invalid pin {version}")
        path_for(base / version)
        require(
            type(built).load(Path("atlases"), name, version).atlas_id == version,
            f"cannot load pin {version}",
        )
    outputs = {pins: code, pointer: current}
    with TemporaryDirectory() as directory:
        root = Path(directory)
        folder = built.save(root)
        check_grid(old, folder / "grid.parquet", review["grid"])
        for artifact in sorted(folder.iterdir()):
            target = base / current / artifact.name
            if target.exists() and artifact.name == "grid.parquet":
                check_grid(path_for(target), artifact, "unchanged")
                continue
            outputs[target] = artifact.read_bytes()
        for page in ("explorer", "monitor"):
            script = ROOT / f"scripts/{domain}/build_{kind}_{page}.py"
            renderer = runpy.run_path(str(script))
            data = renderer["build_results"](atlas_root=root)
            html = renderer["render_html"](data)
            require(data["atlas_id"] == current and "://" not in html, f"invalid {page} output")
            outputs[renderer["_JSON"].relative_to(ROOT)] = (
                json.dumps(data, indent=2) + "\n"
            ).encode()
            outputs[renderer["_HTML"].relative_to(ROOT)] = html.encode()
    return outputs


COMMANDS = {
    "locators": (
        locators,
        "Refresh agent-pack.md spans or solver-control-register.yml calls and evidence. "
        "In changed files each citation must identify a launch at --revision. "
        "To recheck updated citations, use the revision containing the updated source.",
    ),
    "inventory": (
        inventory,
        "Read package and definitions mapping 'file.py:symbol' to "
        "[family, relation, historical map disposition].",
    ),
    "criteria": (
        criteria,
        "Read register, tests (dedicated generated path), rows of module, "
        "expression, optional operator and class. Use signed-by-design with reason, "
        "gap with a positive decimal follow_up issue (no leading zeros) or shared-operator. "
        "Gap modules cannot delegate to shared operators. Existing operator, "
        "reason and follow_up values are retained when omitted.",
    ),
    "gate": (
        gate,
        "Read pack, mapping (lint file), id, status, explanation, issue "
        "and tests (names in adjacent test_pack_gates.py for fixed, [] otherwise).",
    ),
    "atlas": (
        atlas,
        "Read atlas, previous_default, retain (all or list of IDs), grid "
        "(unchanged or mapping of before_sha256 and after_sha256) and optional pins.",
    ),
}
EXAMPLE = "python scripts/reusable/refresh_registers.py locators src/digitalmodel/tug/docs/agent-pack.md --dry"


def main(argv=None):
    parser = argparse.ArgumentParser(
        description=__doc__, epilog=EXAMPLE, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    commands = parser.add_subparsers(required=True)
    for name, (handler, description) in COMMANDS.items():
        sub = commands.add_parser(name, help=description, description=description)
        sub.add_argument("input", help="repository-relative file (reviewed YAML unless locators)")
        sub.add_argument(
            "--dry", action="store_true", help="validate and preview without publishing"
        )
        sub.set_defaults(handler=handler)
        if name == "locators":
            sub.add_argument("--revision", help="Git revision used to record solver evidence")
            sub.add_argument(
                "--module",
                action="append",
                default=[],
                help="limit solver review to this path (repeatable)",
            )
    args = parser.parse_args(argv)
    try:
        path = path_for(args.input)
        outputs = args.handler(path, read(path), args)
        require(path not in outputs or args.handler is locators, "cannot overwrite reviewed input")
        publish(outputs, args.dry)
    except (
        OSError,
        ValueError,
        KeyError,
        TypeError,
        SyntaxError,
        yaml.YAMLError,
        ImportError,
        RuntimeError,
        AttributeError,
    ) as exc:
        print(f"{args.input}: {type(exc).__name__}: {exc}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
