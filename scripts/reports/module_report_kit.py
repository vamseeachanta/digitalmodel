# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Shared pieces of the deterministic module-report builders (#3311, #3321-#3323, #3327).

A builder supplies a ``ReportSpec`` (title, sources, change history, the ten
section bodies) and a ``calculate(scratch)`` function that runs public package
functions.  This kit renders the page in the house style, encodes results at 13
significant digits, writes the five deliverables and binds them in a SHA-256
manifest.  ``check_delivery`` holds the integrity checks every report test runs:
byte rebuild, manifest digests, ten section anchors, offline links and the
revision table. A report needs no row in ``docs/README.md`` (#8157): the
``docs/reports/modules`` folder is the index.
"""
from dataclasses import dataclass, field
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re
import tempfile

ROOT = Path(__file__).resolve().parents[2]
STYLE = ["docs/api/_assets/brand.css", "docs/api/cfd/turbulent-flat-plate-verification.html"]
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
SECTION_TITLES = (
    "Summary", "Context and scope", "Input basis", "Method", "Worked calculation",
    "Checks", "Results", "Limits / NOT_EVALUATED and review findings", "Way forward",
    "References and evidence",
)


@dataclass
class ReportSpec:
    """Everything a module report varies on."""

    slug: str
    title: str
    subtitle: str
    package: str
    reviewed_revision: str
    builder: str
    report_test: str
    sources: list
    changes: list
    readme_intro: str
    inventory_modules: list = field(default_factory=list)
    extra_files: tuple = ()
    # Changed bound path -> SHA-256 at reviewed_revision, None if new (#9788).
    review_baseline: dict = field(default_factory=dict)


def json_text(value):
    """Canonical evidence encoding; no paths, clocks or non-finite numbers."""
    return json.dumps(value, sort_keys=True, indent=2, ensure_ascii=False, allow_nan=False) + "\n"


def canonical(value):
    """Encode floats to 13 significant digits; refuse non-finite values."""
    if isinstance(value, bool) or value is None or isinstance(value, (int, str)):
        return value
    if isinstance(value, float):
        if not math.isfinite(value):
            raise ValueError("Computed results must be finite")
        return float(f"{value:.13g}")
    if isinstance(value, dict):
        return {str(key): canonical(item) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [canonical(item) for item in value]
    if hasattr(value, "item"):  # numpy scalar
        return canonical(value.item())
    raise TypeError(f"unexpected result type {type(value).__name__}")


def check_scratch(scratch):
    """Return a fresh private directory inside the external scratch tree.

    The scratch tree must lie outside the checkout. Every run writes into its
    own new subdirectory, so files already in the tree are never overwritten
    and cannot stand in for the run's own inputs or absent-file probes.
    """
    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)
    return Path(tempfile.mkdtemp(prefix="module-report-", dir=scratch))


def source_link(path, label=None):
    """Link a repository file from docs/reports/modules/<slug>/."""
    return f'<a href="../../../../{html.escape(path, quote=True)}">{html.escape(label or path)}</a>'


def inventory(package, modules):
    """Table rows of public functions and classes read from source by AST."""
    rows = []
    for name, units in modules:
        path = f"{package}/{name}.py"
        tree = ast.parse((ROOT / path).read_text(encoding="utf-8"))
        items = []
        for node in tree.body:
            if isinstance(node, ast.FunctionDef) and not node.name.startswith("_"):
                args = ", ".join(a.arg for a in [*node.args.args, *node.args.kwonlyargs])
                items.append(f"{node.name}({args}) [line {node.lineno}]")
            elif isinstance(node, ast.ClassDef) and not node.name.startswith("_"):
                items.append(f"{node.name} [line {node.lineno}]")
                for method in node.body:
                    if isinstance(method, ast.FunctionDef) and not method.name.startswith("_"):
                        args = ", ".join(a.arg for a in method.args.args if a.arg not in {"self", "cls"})
                        items.append(f"{node.name}.{method.name}({args}) [line {method.lineno}]")
        entries = "<br>".join(html.escape(item) for item in items)
        rows.append(f"<tr><td>{source_link(path, name)}</td><td><code>{entries}</code></td>"
                    f"<td>{html.escape(units)}</td></tr>")
    return ("<table><thead><tr><th>Source</th><th>Public functions and classes (parameters)</th>"
            "<th>Inputs → outputs and units</th></tr></thead><tbody>" + "".join(rows) + "</tbody></table>")


def table(header, rows, caption):
    """A table with the caption below it (engineering register rule 6)."""
    head = "".join(f"<th>{html.escape(h)}</th>" for h in header)
    body = "".join("<tr>" + "".join(f"<td>{c}</td>" for c in row) + "</tr>" for row in rows)
    return (f"<table><thead><tr>{head}</tr></thead><tbody>{body}</tbody></table>"
            f'<p class="caption">{caption}</p>')


def number_rows(values, digits=3):
    """Rows (quantity, value, unit, source) with values formatted to fixed decimals."""
    return [(html.escape(label), f"{value:.{digits}f}" if isinstance(value, float) else str(value),
             html.escape(unit), source) for label, value, unit, source in values]


def _style():
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / STYLE[0]).read_text(encoding="utf-8"), flags=re.S)
    layout = re.search(r"<style>(.*?)</style>", (ROOT / STYLE[1]).read_text(encoding="utf-8"), re.S)[1]
    return "\n".join(line.rstrip() for line in f"{brand}\n{layout}".splitlines())


def render(spec, sections, data):
    """Render the ten sections, revision history, change panel and source register."""
    if len(sections) != 10:
        raise ValueError("A module report has exactly ten sections")
    history = "".join("<tr>" + "".join(f"<td>{html.escape(row[k])}</td>" for k in ("revision", "date", "change"))
                      + "</tr>" for row in spec.changes)
    register = "".join(f"<li>{source_link(path)}; SHA-256: <code>"
                       f"{hashlib.sha256((ROOT / path).read_bytes()).hexdigest()}</code></li>"
                       for path in all_sources(spec))
    body = []
    for index, (title, content) in enumerate(zip(SECTION_TITLES, sections), start=1):
        body.append(f'<h2 id="s{index}">{index}. {title}</h2>\n{content}')
        if index == 1:
            body.append("<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th>"
                        f"<th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>")
    payload = json_text(data).replace("<", "\\u003c").replace("&", "\\u0026")
    return f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>{html.escape(spec.title)}</title><style>{_style()}</style></head>
<body class="hs-doc"><main class="wrap">
<header><h1>{html.escape(spec.title)}</h1><p>{html.escape(spec.subtitle)}</p></header>
<nav aria-label="Evidence"><a href="results.json">Canonical results</a> · <a href="manifest.json">Byte manifest</a> · <a href="README.md">Rebuild instructions</a> · <a href="#changes-panel">Change history</a></nav>
{chr(10).join(body)}
<p>Source register bound by the manifest:</p><ul>{register}</ul>
<details><summary>Canonical calculation data</summary><pre>{html.escape(json_text(data))}</pre></details>
<details id="changes-panel"><summary>Change history</summary><pre>{html.escape(json_text(spec.changes))}</pre><a href="changes.json">Machine-readable change history</a></details>
<script id="calculation" type="application/json">{payload}</script>
</main></body></html>
'''


def all_sources(spec):
    """Package sources, tests and style files bound by the manifest."""
    return [*spec.sources, spec.report_test, *STYLE]


def readme(spec):
    """Deterministic delivery guide."""
    return f"""# {spec.title}

[index.html](index.html) {spec.readme_intro}

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python {spec.builder} --scratch <external-scratch> --output-dir docs/reports/modules/{spec.slug}
```

Scratch must be outside the checkout. Each run writes only into a new private
subdirectory of it, so existing files there are left untouched. Both arguments
are required. The output directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder, this kit and every source file by SHA-256; it excludes
itself. [changes.json](changes.json) matches the revision table.

Run `{spec.report_test}`. Its expected values are hand calculations, not
builder output, so a coherently regenerated wrong value fails even when every
digest matches. A change to a bound source file requires a rebuild.
"""


def apply_review_baseline(manifest, baseline):
    """Record the reviewed digests of bound paths that changed under a kept revision.

    A pull request that changes a bound source keeps the reviewed main revision
    and declares, in its builder or configuration, each changed path with its
    SHA-256 at that revision (None for a path new since the review). Accepts a
    manifest dict with a sources map and that declaration as a dict; an empty
    dict records nothing. Rebinding to a main commit holding the new bytes
    removes the declaration. check_report_revisions verifies the digests in Git.
    Raises ValueError for an unbound path, a malformed digest or a path whose
    bytes equal the reviewed digest.
    """
    if not isinstance(baseline, dict):
        raise ValueError("review_baseline must map bound paths to reviewed SHA-256 digests")
    if not baseline:
        return
    sources = manifest["sources"]
    for path, digest in baseline.items():
        if not isinstance(path, str) or path not in sources:
            raise ValueError(f"review_baseline path {path!r} is not bound by the manifest")
        if digest is not None and not (isinstance(digest, str) and SHA256.fullmatch(digest)):
            raise ValueError(f"review_baseline digest for {path} must be 64 lowercase hex characters or None")
        if digest == sources[path]:
            raise ValueError(f"{path} has its reviewed bytes; remove it from review_baseline")
    reviewed = {path: baseline.get(path, digest) for path, digest in sources.items()}
    manifest["reviewed_sources"] = {path: digest for path, digest in reviewed.items() if digest is not None}
    manifest["changed_since_review"] = sorted(baseline)


def reviewed_digests(manifest):
    """Return the digests the reviewed revision must hold and the paths changed since.

    Accepts a manifest dict whose sources map paths to SHA-256 strings. Without
    reviewed_sources and changed_since_review the reviewed digests are the
    sources. Raises AssertionError for a malformed baseline; check_report_revisions
    checks that the list matches the differing digests.
    """
    sources = manifest.get("sources")
    assert isinstance(sources, dict), "manifest sources must map paths to digests"
    if "reviewed_sources" not in manifest and "changed_since_review" not in manifest:
        return sources, []
    reviewed, listed = manifest.get("reviewed_sources"), manifest.get("changed_since_review", [])
    assert isinstance(reviewed, dict), "reviewed_sources must map bound sources to digests"
    assert isinstance(listed, list) and all(isinstance(p, str) for p in listed), \
        "changed_since_review must list paths"
    return reviewed, listed


def build(spec, data, sections, output_dir):
    """Write the deliverables, then bind their exact bytes in the manifest."""
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(spec, sections, data), "results.json": json_text(data),
               "changes.json": json_text(spec.changes), "README.md": readme(spec)}
    for name, content in outputs.items():
        (output_dir / name).write_text(content, encoding="utf-8", newline="\n")
    kit = Path(__file__).resolve().relative_to(ROOT).as_posix()
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 delivered bytes with LF line endings; manifest excludes itself.",
        "reviewed_source_revision": spec.reviewed_revision,
        "generator": spec.builder,
        "generator_sha256": hashlib.sha256((ROOT / spec.builder).read_bytes()).hexdigest(),
        "kit": kit,
        "kit_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
        "sources": {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in all_sources(spec)},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    apply_review_baseline(manifest, spec.review_baseline)
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main(build_function, description):
    """Command line with explicit scratch and output locations."""
    import argparse

    parser = argparse.ArgumentParser(description=description)
    parser.add_argument("--scratch", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, required=True)
    args = parser.parse_args()
    build_function(args.scratch, args.output_dir)


FULL_SHA = re.compile(r"[0-9a-f]{40}")
SHA256 = re.compile(r"[0-9a-f]{64}")


def _git(*args):
    import subprocess

    return subprocess.run(["git", "-C", str(ROOT), *args], capture_output=True, check=False)


def check_reviewed_revision(spec, manifest):
    """The named revision must hold the exact package bytes the manifest binds.

    Raises AssertionError on a mismatch, a short or malformed SHA, an unknown
    commit or a source absent at that commit. Raises LookupError only when the
    checkout is shallow and lacks the commit, so callers may skip, not pass.
    """
    revision = manifest["reviewed_source_revision"]
    assert revision == spec.reviewed_revision, "manifest revision differs from the builder"
    assert isinstance(revision, str) and FULL_SHA.fullmatch(revision), \
        f"reviewed revision must be a full lowercase 40-hex SHA, got {revision!r}"
    if _git("cat-file", "-e", f"{revision}^{{commit}}").returncode:
        shallow = _git("rev-parse", "--is-shallow-repository").stdout.strip() == b"true"
        if shallow:
            raise LookupError(f"{revision} is not in this shallow checkout")
        raise AssertionError(f"reviewed revision {revision} is not a commit of this repository")
    reviewed, changed = reviewed_digests(manifest)
    for path in spec.sources:
        assert path in manifest["sources"], f"{path} is not bound by the manifest"
        shown = _git("show", f"{revision}:{path}")
        if path not in reviewed and path in changed:
            # A source added since the review is listed and absent at the revision.
            assert shown.returncode, f"{path} exists at {revision} but has no reviewed digest"
            continue
        expected = reviewed.get(path, manifest["sources"][path])
        assert shown.returncode == 0, f"{path} does not exist at {revision}"
        digest = hashlib.sha256(shown.stdout).hexdigest()
        assert digest == expected, (
            f"{path} at {revision} has SHA-256 {digest[:12]}, manifest binds "
            f"{str(expected)[:12]}; set reviewed_revision to the commit the report was built from")


def check_delivery(spec, build_function, tmp_path):
    """Integrity checks shared by every report test; raises AssertionError."""
    from html.parser import HTMLParser
    from urllib.parse import unquote, urlsplit

    report = ROOT / "docs/reports/modules" / spec.slug
    build_function(tmp_path / "s1", tmp_path / "a")
    build_function(tmp_path / "s2", tmp_path / "b")
    assert {p.name for p in report.iterdir()} == set(ARTIFACTS) | set(spec.extra_files)
    for name in ARTIFACTS:
        first = (tmp_path / "a" / name).read_bytes()
        assert first == (tmp_path / "b" / name).read_bytes(), name
        assert first == (report / name).read_bytes(), f"{name} is stale; rebuild with {spec.builder}"
    manifest = json.loads((report / "manifest.json").read_text(encoding="utf-8"))
    assert set(manifest["artifacts"]) == set(ARTIFACTS) - {"manifest.json"}
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((report / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path

    class Links(HTMLParser):
        def __init__(self):
            super().__init__()
            self.hrefs, self.ids = [], set()

        def handle_starttag(self, tag, attrs):
            attrs = dict(attrs)
            if "id" in attrs:
                self.ids.add(attrs["id"])
            if tag == "a" and "href" in attrs:
                self.hrefs.append(attrs["href"])
            if tag in {"script", "link", "img"} and (attrs.get("src") or attrs.get("href")):
                raise AssertionError(f"external asset in report: {attrs}")

    page = (report / "index.html").read_text(encoding="utf-8")
    parser = Links()
    parser.feed(page)
    assert {f"s{i}" for i in range(1, 11)} <= parser.ids
    for href in parser.hrefs:
        parts = urlsplit(href)
        if parts.scheme in {"http", "https"}:
            continue
        if not parts.path:
            assert parts.fragment in parser.ids, href
            continue
        assert (report / unquote(parts.path)).resolve().exists(), href
    for row in json.loads((report / "changes.json").read_text(encoding="utf-8")):
        assert f"<td>{row['revision']}</td><td>{row['date']}</td>" in page
