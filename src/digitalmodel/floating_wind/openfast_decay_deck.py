"""Write an OpenFAST free-decay case beside a public r-test case (#5780).

The OC4 basis is the OpenFAST r-test case ``5MW_OC4Semi_*`` (Apache-2.0,
revision in ``docs/domains/orcaflex/wind/fowt-oc4/basis.yml``). It is not
vendored: the caller passes the ``.fst`` of a downloaded case. The decay case
is written into the same folder, so the case's relative paths (for example
``../5MW_Baseline``) still resolve. The new ``.fst`` and copies of its
ElastoDyn, HydroDyn and (OpenFAST 4.0 and later) SeaState files are named
``<fst stem>_decay_<dof>``. The originals are not changed.

Changes made for a free decay in still water and no wind:
- ``.fst``: ``TMax``; ``CompInflow``, ``CompAero`` and ``CompServo`` set to 0;
  ``OutFileFmt`` set to 1 (text ``.out``, the file ``run_openfast`` reads; the
  r-test OC4 cases write binary ``.outb`` only).
- ElastoDyn: the initial platform displacement of the chosen DOF (m for
  surge, sway and heave; deg for roll, pitch and yaw); ``RotSpeed`` set to 0;
  ``GenDOF`` and ``YawDOF`` set to False. Without ServoDyn there is no
  generator torque, brake or nacelle-yaw spring, so these DOFs would be free;
  locked, the rotor stays parked and the nacelle stays aligned.
- ``WaveMod`` set to 0 (still water) in the SeaState file when the ``.fst``
  sets ``CompSeaSt`` non-zero, else in HydroDyn (OpenFAST before 4.0).
- HydroDyn: ``PotFile`` set to the given WAMIT root (for example from
  ``wamit_files.write_wamit``) when one is passed.

Input lines use the OpenFAST layout ``<value> <Key> - <description>``.
"""

from __future__ import annotations

import re
from pathlib import Path
from typing import Dict, Optional, Union

from digitalmodel.common.validate import finite, positive

PathLike = Union[str, Path]

DECAY_DOFS: Dict[str, str] = {
    "surge": "PtfmSurge", "sway": "PtfmSway", "heave": "PtfmHeave",
    "roll": "PtfmRoll", "pitch": "PtfmPitch", "yaw": "PtfmYaw",
}


# In list-directed input a doubled delimiter belongs to the quoted value.
_QUOTED = re.compile(r"""(?:"(?:[^"\n]|"")*"|'(?:[^'\n]|'')*')""")
_VALUE_TOKEN = rf"""{_QUOTED.pattern}|[^\s,'"][^\s,]*"""
_SEPARATOR = r"(?:[ \t]*,[ \t]*|[ \t]+)"


def _decode_value(token: str) -> str:
    """Decode one matched OpenFAST token, dropping Fortran trailing blanks."""
    quote = token[0]
    if quote in "\"'":
        return token[1:-1].replace(quote * 2, quote).rstrip(" ")
    return token


def _value_line(key: str) -> "re.Pattern[str]":
    """Match a single value followed by the literal OpenFAST key."""
    return re.compile(rf'^([ \t]*)({_VALUE_TOKEN})({_SEPARATOR}{re.escape(key)})(?=[\s,]|$)', re.MULTILINE)


def read_value(text: str, key: str) -> str:
    """Read one key from deck text, decoding quoted values and doubled delimiters."""
    matches = list(_value_line(key).finditer(text))
    if len(matches) != 1:
        raise ValueError(f"expected one {key!r} line, found {len(matches)}")
    return _decode_value(matches[0].group(2))


def set_value(text: str, key: str, value: str) -> str:
    """Replace the value token of the single ``<value> <key>`` line."""
    read_value(text, key)  # exactly one line, else ValueError
    return _value_line(key).sub(lambda m: m.group(1) + value + m.group(3), text)


_FILE_KEY_LINE = re.compile(
    rf'^[ \t]*({_VALUE_TOKEN}){_SEPARATOR}(\w*(?:File|FileName|Root|Name)\w*(?:\(\d+\))?)(?=[\s,]|$)',
    re.MULTILINE | re.IGNORECASE)
_MAX_SCAN_BYTES = 5_000_000
_MAX_SCAN_DEPTH = 3
# HydroDyn 4.0.5, sections 4.10.2.3.1–2. A Fortran repeat count (r*value)
# changes the number of bodies sharing a root, never the paths to protect.
_POTFILE_KEY = re.compile(r"(?<![^\s,])PotFile(?=[\s,!-]|$)", re.IGNORECASE)
_ROOT_TOKEN = re.compile(
    rf"""(?:0*[1-9][0-9]*\*)?({_QUOTED.pattern}|[^\s,/'"*]+){_SEPARATOR}""")
_WAMIT_SUFFIXES = (
    ".hst", ".1", ".3", ".ss", ".ssexctn", ".7", ".8", ".9",
    ".10d", ".11d", ".12d", ".10s", ".11s", ".12s",
)


def _referenced_files(start: Path) -> set:
    """Return every existing file reachable from ``start`` by named paths.

    A token is a reference when single or double quoted or the value of a key whose
    name contains ``File``, ``FileName``, ``Root`` or ``Name``. OpenFAST
    resolves a relative path from the folder of the file that names it.
    Referenced text files up to 5 MB are scanned in turn, three levels deep,
    so module inputs such as MoorDyn, ServoDyn or the ElastoDyn blade and
    tower files are protected as well as the files the writer copies.
    """
    found = {start.resolve()}
    frontier = [start]
    for _ in range(_MAX_SCAN_DEPTH):
        nxt = []
        for path in frontier:
            try:
                if path.stat().st_size > _MAX_SCAN_BYTES:
                    continue
                text = path.read_text(encoding="utf-8", errors="replace")
            except OSError:
                continue
            tokens = set(_QUOTED.findall(text))
            tokens.update(m.group(1) for m in _FILE_KEY_LINE.finditer(text))
            for raw in tokens:
                token = _decode_value(raw)
                if not token or token.lower() in {"unused", "none", "default"}:
                    continue
                try:
                    candidate = (path.parent / token)
                    if not candidate.is_file():
                        continue
                    resolved = candidate.resolve()
                except (OSError, ValueError):
                    continue
                if resolved not in found:
                    found.add(resolved)
                    nxt.append(candidate)
        frontier = nxt
    return found


def write_decay_case(
    fst_path: PathLike,
    dof: str,
    offset: float,
    *,
    tmax_s: float,
    wamit_root: Optional[PathLike] = None,
) -> Path:
    """Write the free-decay case and return the new ``.fst`` path.

    ``fst_path`` names an existing OpenFAST deck. ``dof`` is a key in
    ``DECAY_DOFS``, ``offset`` a finite non-zero real (m or deg) and
    ``tmax_s`` a finite positive real (s). Both paths accept strings or
    Path objects. Leave ``wamit_root`` as None to keep the case's PotFile.
    Otherwise supply a nonblank WAMIT root without a component extension,
    double quotes or line breaks. Relative roots are taken from the working
    directory and written as absolute paths. Directories are refused.
    The ElastoDyn, HydroDyn and SeaState files named by the ``.fst`` must
    sit in its folder. No output may be, or
    link to, a file the case names (any module input such as MooringFile or
    ServoFile, and the files those name, three levels deep). The writer
    refuses linked destinations and resolves WAMIT components of both the
    original and replacement PotFile roots before writing any output.
    PotFile roots may be separated by spaces or commas and repeated with
    a positive integer prefix such as ``2*"OC4"``. A replacement requires one
    root token and preserves its repeat prefix. Quote roots containing
    spaces, commas, slashes, asterisks, quotes or the key itself. Double a
    literal enclosing delimiter. Trailing blanks are ignored before
    appending extensions.

    Raises:
        FileNotFoundError: the ``.fst`` or a file it names does not exist.
        TypeError: ``offset`` or ``tmax_s`` is not a real scalar, or
            ``wamit_root`` is not a str or path.
        ValueError: unknown ``dof``, zero or non-finite ``offset``, bad
            ``tmax_s``, a blank, malformed or directory ``wamit_root``,
            an empty or ambiguous PotFile entry, a replacement for a list
            of roots, a missing or repeated key, or a named file outside
            the ``.fst`` folder.
        FileExistsError: an output path names an input or is a symbolic or hard link.
    """
    if not isinstance(dof, str) or dof not in DECAY_DOFS:
        raise ValueError(f"dof must be one of {sorted(DECAY_DOFS)}, got {dof!r}")
    offset = finite("offset", offset)
    if offset == 0.0:
        raise ValueError("offset must be non-zero for a free decay")
    tmax_s = positive("tmax_s", tmax_s)
    potfile = None
    if wamit_root is not None:
        root = Path(wamit_root)  # TypeError for a number or None-like value
        potfile = root.resolve().as_posix().rstrip(" ")
        if not root.name.strip() or root.is_dir() or Path(potfile).is_dir():
            raise ValueError(
                f"wamit_root must name a WAMIT root (no suffix), not a folder; got {wamit_root!r}")
        if any(c in potfile for c in '"\r\n'):
            raise ValueError("wamit_root must fit in one double-quoted PotFile token")
    fst = Path(fst_path)
    if not fst.is_file():
        raise FileNotFoundError(f"OpenFAST input file {fst} does not exist")
    folder, stem = fst.parent, f"{fst.stem}_decay_{dof}"

    fst_text = fst.read_text(encoding="utf-8")
    keys = ["EDFile", "HydroFile"]
    if _value_line("CompSeaSt").search(fst_text) and read_value(fst_text, "CompSeaSt") != "0":
        keys.append("SeaStFile")
    sources = [fst]
    texts = {}
    for key in keys:
        source = folder / read_value(fst_text, key)
        if not source.is_file():
            raise FileNotFoundError(f"{key} {source} named in {fst} does not exist")
        if source.resolve().parent != folder.resolve():
            # The copy is written beside the .fst; its own relative paths
            # (blade, tower, WAMIT files) would then point elsewhere.
            raise ValueError(f"{key} {source} is not in the folder of {fst}")
        sources.append(source)
        texts[key] = source.read_text(encoding="utf-8")

    for name in DECAY_DOFS.values():
        value = repr(offset) if name == DECAY_DOFS[dof] else "0"
        texts["EDFile"] = set_value(texts["EDFile"], name, value)
    texts["EDFile"] = set_value(texts["EDFile"], "RotSpeed", "0")
    for name in ("GenDOF", "YawDOF"):
        texts["EDFile"] = set_value(texts["EDFile"], name, "False")
    sea = "SeaStFile" if "SeaStFile" in texts else "HydroFile"
    texts[sea] = set_value(texts[sea], "WaveMod", "0")
    # Protect the original deck even if the decay copy uses a different root.
    # Append extensions before resolving links, since the root itself need not exist.
    roots = set()
    hydro = texts["HydroFile"].splitlines(keepends=True)
    for index, line in enumerate(hydro):
        # Walk from the first value. A quoted token can span a candidate
        # key, but an apostrophe inside a bare name cannot start a quote.
        pos = len(line) - len(line.lstrip(" \t"))
        entries = []
        for key in _POTFILE_KEY.finditer(line):
            while pos < key.start():
                token = _ROOT_TOKEN.match(line, pos)
                if not token:
                    raise ValueError("malformed PotFile root")
                entries.append(token)
                pos = token.end()
            if pos == key.start():
                break
        else:
            continue
        if roots or not entries or _POTFILE_KEY.search(line, key.end()):
            raise ValueError("expected one unambiguous, nonempty PotFile line")
        for entry in entries:
            root_name = _decode_value(entry.group(1))
            if not root_name:
                raise ValueError("expected a nonempty PotFile root")
            roots.add(folder / root_name)
        if potfile is not None:
            if len(entries) != 1:
                raise ValueError("wamit_root can replace only one PotFile root token")
            start, end = entries[0].span(1)
            hydro[index] = line[:start] + f'"{potfile}"' + line[end:]
    if potfile is not None:
        if not roots:
            raise ValueError("expected one 'PotFile' line, found 0")
        roots.add(Path(potfile))
        texts["HydroFile"] = "".join(hydro)
    wamit_inputs = {Path(f"{root}{ext}").resolve() for root in roots for ext in _WAMIT_SUFFIXES}

    suffix = {"EDFile": "ElastoDyn", "HydroFile": "HydroDyn", "SeaStFile": "SeaState"}
    out = folder / f"{stem}.fst"
    destinations = [out, *(folder / f"{stem}_{suffix[key]}.dat" for key in texts)]
    protected = _referenced_files(fst)
    protected.update(src.resolve() for src in sources)
    for destination in destinations:
        if destination.is_symlink() or (destination.exists() and destination.stat().st_nlink > 1):
            raise FileExistsError(f"linked decay output could replace an input: {destination}")
        resolved = destination.resolve()
        if resolved in wamit_inputs or resolved in protected or (
            destination.exists() and any(destination.samefile(src) for src in protected)
        ):
            raise FileExistsError(f"decay output would replace an input: {destination}")
    for key, text in texts.items():
        name = f"{stem}_{suffix[key]}.dat"
        (folder / name).write_text(text, encoding="utf-8")
        fst_text = set_value(fst_text, key, f'"{name}"')
    fst_text = set_value(fst_text, "TMax", repr(tmax_s))
    fst_text = set_value(fst_text, "OutFileFmt", "1")
    for key in ("CompInflow", "CompAero", "CompServo"):
        fst_text = set_value(fst_text, key, "0")
    out.write_text(fst_text, encoding="utf-8")
    return out
