# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Give each content-trim candidate one disposition before any removal (#2554).

Read-only. Code and configuration are classified before the documentation-directory
rule, so a script or input file under docs/ is never reported as removable. Every
candidate receives exactly one disposition:

- RETAIN_REQUIRED: code or configuration (by suffix, execute bit, shebang or an
  OpenFOAM ``FoamFile`` header), or a consumer names it.
- RETAIN_UNRESOLVED: the candidate is missing or resolves outside the root, or a
  file could not be read or resolves outside the root, so its consumers are not
  established.
- REVIEW_REQUIRED: no consumer was found; a person decides. This does not
  authorize removal by itself.

A consumer is a non-candidate file, or a candidate that is itself RETAIN_REQUIRED
(never the candidate itself), whose bytes contain the candidate's file name
(evidence consumer:<file>), or its name without the last extension as a whole token,
the way a solver is given a model argument such as ``run vessel`` for vessel.owd
(evidence argument:<file>). A whole token is not preceded or followed by a letter,
digit, "_" or "-", and is not followed by "." and a letter or digit (another file).
A non-candidate symbolic link to a candidate also retains it (evidence link:<file>).
Matching is case-sensitive. No file is read unless its resolved path lies inside the
root. Parameterized model names, directory consumers, compressed GIS datasources and
generated-output data flow are not resolved here (later slices of #2554).

Accepted inputs: root is a str or os.PathLike naming an existing directory;
candidates is a collection (not a single str or bytes) of str paths that are
non-empty, relative, normalized, name a file below the root and contain no NUL or
backslash. Anything else raises TypeError or ValueError. CLI fields are escaped
(see escape_field) so each row is one line of four tab-separated fields.
"""
import argparse
import os
import re
from pathlib import Path, PurePosixPath
import stat
import sys

CODE_SUFFIXES = {
    ".py", ".sh", ".bash", ".bat", ".cmd", ".ps1", ".m", ".r", ".js", ".ts", ".exe", ".dll", ".so", ".lsp",
    ".c", ".h", ".cpp", ".cc", ".cxx", ".hpp", ".hxx", ".jl", ".f", ".f90", ".f95", ".for", ".java", ".rs", ".go",
}
CONFIG_SUFFIXES = {".yml", ".yaml", ".json", ".toml", ".ini", ".cfg", ".conf", ".dat", ".inp", ".lis", ".geo"}
CONFIG_NAMES = {"makefile", "dockerfile", "pyproject.toml", "setup.cfg", "requirements.txt"}
DOC_DIRS = {"docs", "doc", "documentation", "00_docs"}
SKIP_DIRS = {".git", "__pycache__", ".venv", "node_modules"}
HEAD_BYTES = 4096
# An OpenFOAM dictionary opens with FoamFile after optional whitespace, // and /* */ comments.
FOAM_HEADER = re.compile(rb"(?:\s|//[^\n]*(?:\n|$)|/\*.*?\*/)*FoamFile(?![A-Za-z0-9_])", re.S)
NAMED_ESCAPES = {"\\": "\\\\", "\t": "\\t", "\n": "\\n", "\r": "\\r"}
ESCAPE = re.compile(r"\\(?:([\\tnr])|x([0-9a-f]{2})|u([0-9a-f]{4})|U([0-9a-f]{8})|(.?))", re.S)


def candidate_path(value):
    """Return a clean repository-relative POSIX path or refuse the value."""
    if not isinstance(value, str):
        raise TypeError(f"candidate path must be text, not {type(value).__name__}")
    if not value or "\x00" in value or "\\" in value:
        raise ValueError(f"malformed candidate path: {value!r}")
    path = PurePosixPath(value)
    if not path.parts or path.is_absolute() or ".." in path.parts or str(path) != value:
        raise ValueError(f"candidate path must be relative and normalized: {value!r}")
    try:
        os.fsencode(value)
    except UnicodeEncodeError:
        raise ValueError(f"candidate path has no file-system encoding: {value!r}") from None
    return value


def argument_pattern(rel):
    """Return a bytes pattern for the extensionless name of rel, or None without a suffix."""
    path = PurePosixPath(rel)
    if not path.suffix:
        return None
    stem = re.escape(os.fsencode(path.stem))
    return re.compile(rb"(?<![A-Za-z0-9_-])" + stem + rb"(?![A-Za-z0-9_-])(?!\.[A-Za-z0-9])")


def classify(root, rel):
    """Return executable, configuration, documentation or data for an existing file."""
    path = Path(root) / rel
    name = path.name.lower()
    if path.suffix.lower() in CODE_SUFFIXES or path.stat().st_mode & (stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH):
        return "executable"
    with open(path, "rb") as handle:
        head = handle.read(HEAD_BYTES)
    if head[:2] == b"#!":
        return "executable"
    if name in CONFIG_NAMES or path.suffix.lower() in CONFIG_SUFFIXES or FOAM_HEADER.match(head):
        return "configuration"
    if any(part.lower() in DOC_DIRS for part in PurePosixPath(rel).parts[:-1]):
        return "documentation"
    return "data"


def repository_files(root, onerror=None):
    for top, dirs, files in os.walk(root, onerror=onerror):
        dirs[:] = sorted(d for d in dirs if d not in SKIP_DIRS)
        for name in sorted(files):
            yield Path(top, name).relative_to(root).as_posix()


def repository_root(value):
    """Return value as a Path to an existing directory or refuse it."""
    if not isinstance(value, (str, os.PathLike)) or isinstance(os.fspath(value), bytes):
        raise TypeError(f"root must be a text path, not {type(value).__name__}")
    root = Path(value)
    if not root.is_dir():
        raise ValueError(f"root is not a directory: {value!r}")
    return root


def qualify(root, candidates):
    """Return one row (path, kind, disposition, evidence) per candidate, in input order."""
    root = repository_root(root)
    if isinstance(candidates, (str, bytes, bytearray)):
        raise TypeError("candidates must be a collection of paths, not a single path")
    rels = [candidate_path(value) for value in candidates]
    base = Path(os.path.realpath(root))

    def resolved(rel):
        """Return the real path of rel when it lies inside the root, else None."""
        real = Path(os.path.realpath(root / rel))
        return real if real.is_relative_to(base) else None

    wanted = {rel: os.fsencode(PurePosixPath(rel).name) for rel in rels}
    arguments = {rel: argument_pattern(rel) for rel in rels}
    reals = {rel: resolved(rel) for rel in rels}
    by_real = {}
    for rel in rels:
        if reals[rel] is not None:
            by_real.setdefault(reals[rel], []).append(rel)
    consumers, callers, links, unresolved = {}, {}, {}, []

    def record_error(error):
        unresolved.append("unreadable:" + Path(error.filename).relative_to(root).as_posix())

    def scan(source, content, targets):
        """Record source as consumer or caller of each target it names; return the new ones."""
        found = []
        for rel in targets:
            if rel not in consumers and wanted[rel] in content:
                consumers[rel] = source
                found.append(rel)
            pattern = arguments[rel]
            if rel not in callers and pattern is not None and pattern.search(content):
                callers[rel] = source
                found.append(rel)
        return found

    for other in repository_files(root, onerror=record_error):
        if other in wanted:
            continue
        real = resolved(other)
        if real is None:
            unresolved.append(f"outside:{other}")
            continue
        if (root / other).is_symlink():
            for rel in by_real.get(real, ()):
                links.setdefault(rel, other)
        try:
            content = real.read_bytes()
        except OSError:
            unresolved.append(f"unreadable:{other}")
            continue
        scan(other, content, rels)

    kinds, rows = {}, {}
    for rel in rels:
        if reals[rel] is None:
            rows[rel] = ("", "RETAIN_UNRESOLVED", f"outside:{rel}")
            continue
        try:
            kinds[rel] = classify(root, rel) if reals[rel].is_file() else None
        except OSError:
            rows[rel] = ("", "RETAIN_UNRESOLVED", f"unreadable:{rel}")
        else:
            if kinds[rel] is None:
                rows[rel] = ("", "RETAIN_UNRESOLVED", "missing")

    def retained(rel):
        if rel in rows:
            return False
        return kinds[rel] in ("executable", "configuration") or rel in consumers or rel in callers or rel in links

    # A retained candidate keeps what it reads: scan retained candidates until no new one is retained.
    pending = [rel for rel in rels if retained(rel)]
    done = set()
    while pending:
        source = pending.pop(0)
        if source in done:
            continue
        done.add(source)
        try:
            content = reals[source].read_bytes()
        except OSError:
            unresolved.append(f"unreadable:{source}")
            continue
        targets = [rel for rel in rels if not retained(rel) and rel not in rows]
        pending.extend(rel for rel in scan(source, content, targets) if rel not in done)

    out = []
    for rel in rels:
        kind = kinds.get(rel)
        if rel in rows:
            row = rows[rel]
        elif kind in ("executable", "configuration"):
            row = (kind, "RETAIN_REQUIRED", f"kind:{kind}")
        elif rel in consumers:
            row = (kind, "RETAIN_REQUIRED", f"consumer:{consumers[rel]}")
        elif rel in callers:
            row = (kind, "RETAIN_REQUIRED", f"argument:{callers[rel]}")
        elif rel in links:
            row = (kind, "RETAIN_REQUIRED", f"link:{links[rel]}")
        elif unresolved:
            row = (kind, "RETAIN_UNRESOLVED", unresolved[0])
        else:
            row = (kind, "REVIEW_REQUIRED", "")
        out.append(dict(zip(("path", "kind", "disposition", "evidence"), (rel, *row))))
    return out


def escape_field(text):
    """Escape text reversibly for one TSV field: backslash, tab, newline and CR by name,
    every other non-printable character (including lone surrogates) as \\xHH, \\uHHHH or \\UHHHHHHHH."""
    parts = []
    for ch in text:
        if ch in NAMED_ESCAPES:
            parts.append(NAMED_ESCAPES[ch])
        elif ch.isprintable():
            parts.append(ch)
        elif ord(ch) < 0x100:
            parts.append(f"\\x{ord(ch):02x}")
        elif ord(ch) < 0x10000:
            parts.append(f"\\u{ord(ch):04x}")
        else:
            parts.append(f"\\U{ord(ch):08x}")
    return "".join(parts)


def unescape_field(text):
    """Invert escape_field; refuse a malformed escape."""
    named = {value[1]: key for key, value in NAMED_ESCAPES.items()}

    def decode(match):
        name, *codes, stray = match.groups()
        if name is not None:
            return named[name]
        for code in codes:
            if code is not None:
                return chr(int(code, 16))
        raise ValueError(f"malformed escape {match.group()!r} at {match.start()} in {text!r}")

    return ESCAPE.sub(decode, text)


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--root", default=".", help="repository root")
    parser.add_argument("candidates", nargs="+", help="repository-relative candidate paths")
    args = parser.parse_args(argv)
    print("path\tkind\tdisposition\tevidence")
    for row in qualify(args.root, args.candidates):
        print("\t".join(escape_field(row[key]) for key in ("path", "kind", "disposition", "evidence")))
    return 0


if __name__ == "__main__":
    sys.exit(main())
