# ABOUTME: APDL input-deck parser: commands, parameters, and the macro call chain (/INPUT, *USE, RESUME...)
# ABOUTME: Builds a catalogue of a folder of macros without ANSYS; flags missing inputs and binary dependencies

"""
APDL input-deck parser
======================

Turns a folder of APDL macros (``.ans``, ``.mac``, ``.inp``, ``.txt``) into
something a script can check:

* ``parse_deck(text)`` - commands with arguments, scalar parameter assignments,
  ``*DO``/``*IF`` depth, analysis steps (/PREP7, /SOLU, SOLVE, /POST1), loads
  (ACEL, F, D, SFE...), and file references.
* ``call_chain(path)`` - follows ``/INPUT``, ``*USE`` and macro-name calls
  starting from a batch file, and lists what each step reads (RESUME of a
  database, CDREAD, ``*VREAD``/``*TREAD`` tables) and writes (``/OUTPUT``,
  ``*CFOPEN``, SAVE, CDWRITE). Missing files are reported, not raised.

Comments start with ``!``; ``$`` separates commands on one line; arguments are
comma-separated and may be blank.

>>> d = parse_deck("/PREP7\\nACEL,0,-9.81,0 ! gravity\\nn=3\\n/INPUT,loads,ans\\nSOLVE\\n")
>>> d.acel, d.parameters["N"], d.solves, d.inputs
([(0.0, -9.81, 0.0)], '3', 1, [('loads', 'ans', '')])
"""

from __future__ import annotations

import re
from collections import Counter
from dataclasses import dataclass, field
from pathlib import Path

_ASSIGN = re.compile(r"^\s*([A-Za-z_][A-Za-z0-9_]*(?:\([^)]*\))?)\s*=\s*(.+?)\s*$")
_READ_CMDS = {"RESUME": "db", "CDREAD": "cdb", "*VREAD": "", "*TREAD": "", "/INPUT": "", "*USE": "",
              "NREAD": "node", "EREAD": "elem", "FILE": "rst", "/INQUIRE": ""}
_WRITE_CMDS = {"/OUTPUT", "*CFOPEN", "SAVE", "CDWRITE", "NWRITE", "EWRITE", "/COPY"}
_LOAD_CMDS = {"ACEL", "F", "FK", "D", "DK", "DA", "DL", "SF", "SFE", "SFA", "BF", "BFE", "OMEGA", "CMOMEGA"}


@dataclass
class Command:
    line: int
    name: str
    args: list[str]


@dataclass
class Deck:
    commands: list[Command] = field(default_factory=list)
    parameters: dict[str, str] = field(default_factory=dict)
    inputs: list[tuple[str, str, str]] = field(default_factory=list)      # (name, ext, dir) of /INPUT, *USE
    reads: list[tuple[str, str]] = field(default_factory=list)            # (command, file)
    writes: list[tuple[str, str]] = field(default_factory=list)
    acel: list[tuple[float, ...]] = field(default_factory=list)
    solves: int = 0
    processors: list[str] = field(default_factory=list)                   # /PREP7, /SOLU, /POST1 in order
    max_block_depth: int = 0
    element_types: dict[str, str] = field(default_factory=dict)           # ET id -> name

    @property
    def histogram(self) -> Counter:
        return Counter(c.name for c in self.commands)

    @property
    def loads(self) -> Counter:
        return Counter(c.name for c in self.commands if c.name in _LOAD_CMDS)


def _strip_comment(line: str) -> str:
    out, q = [], False
    for ch in line:
        if ch == "'":
            q = not q
        if ch == "!" and not q:
            break
        out.append(ch)
    return "".join(out)


def _split(stmt: str) -> list[str]:
    return [p.strip() for p in stmt.split(",")]


def _float(s: str) -> float | None:
    try:
        return float(s)
    except ValueError:
        return None


def _fname(args: list[str], ext_default: str = "") -> str:
    name = args[0].strip("'\"") if args else ""
    ext = args[1].strip("'\"") if len(args) > 1 and args[1] else ext_default
    return f"{name}.{ext}" if ext else name


def parse_deck(text: str) -> Deck:
    d = Deck()
    depth = 0
    for i, raw in enumerate(text.splitlines(), start=1):
        body = _strip_comment(raw)
        for stmt in body.split("$"):
            stmt = stmt.strip()
            if not stmt:
                continue
            a = _ASSIGN.match(stmt)
            if a and not stmt.lstrip().startswith(("*", "/")) and "," not in a.group(1):
                d.parameters[a.group(1).upper()] = a.group(2)
                continue
            parts = _split(stmt)
            name, args = parts[0].upper(), parts[1:]
            d.commands.append(Command(i, name, args))
            if name in ("*DO", "*IF", "*DOWHILE") and not (name == "*IF" and "THEN" not in
                                                           (args[3].upper() if len(args) > 3 else "THEN")):
                depth += 1
                d.max_block_depth = max(d.max_block_depth, depth)
            elif name in ("*ENDDO", "*ENDIF"):
                depth = max(0, depth - 1)
            if name in ("/PREP7", "/SOLU", "/POST1", "/POST26", "/AUX12"):
                d.processors.append(name)
            elif name == "SOLVE":
                d.solves += 1
            elif name == "ACEL":
                d.acel.append(tuple((_float(x) or 0.0) for x in (args + ["0", "0", "0"])[:3]))
            elif name == "ET" and len(args) > 1:
                d.element_types[args[0]] = args[1].upper()
            if name in ("/INPUT", "*USE"):
                ext = args[1] if len(args) > 1 else ""
                d.inputs.append((args[0].strip("'\"") if args else "", ext.strip("'\""),
                                 args[2].strip("'\"") if len(args) > 2 else ""))
            if name in ("*TREAD", "*VREAD") and len(args) > 1:
                d.reads.append((name, _fname(args[1:])))     # first argument is the array, then file, ext
            elif name in _READ_CMDS and name not in ("/INPUT", "*USE") and args:
                d.reads.append((name, _fname(args, _READ_CMDS[name])))
            if name in _WRITE_CMDS and args and args[0]:
                d.writes.append((name, _fname(args)))
    return d


def read_text(path: str | Path) -> str:
    with open(path, encoding="utf-8", errors="replace") as f:
        return f.read()


def _resolve(name: str, ext: str, folder: Path) -> Path | None:
    want = f"{name}.{ext}".lower() if ext else name.lower()
    for p in folder.iterdir():
        if p.is_file() and (p.name.lower() == want or (not ext and p.stem.lower() == want)):
            return p
    return None


@dataclass
class ChainStep:
    path: str
    depth: int
    missing: bool = False
    deck: Deck | None = None


def call_chain(batch: str | Path, max_depth: int = 8) -> list[ChainStep]:
    """Depth-first macro chain from a batch file; macros are looked up in the batch file's folder."""
    batch = Path(batch)
    folder = batch.parent
    steps: list[ChainStep] = []
    seen: set[str] = set()

    def walk(p: Path, depth: int) -> None:
        deck = parse_deck(read_text(p))
        steps.append(ChainStep(str(p.name), depth, False, deck))
        if depth >= max_depth:
            return
        for name, ext, _dir in deck.inputs:
            q = _resolve(name, ext, folder)
            key = (q.name.lower() if q else f"{name}.{ext}".lower())
            if q is None:
                steps.append(ChainStep(f"{name}.{ext}" if ext else name, depth + 1, True))
            elif key not in seen or depth == 0:
                seen.add(key)
                walk(q, depth + 1)

    walk(batch, 0)
    return steps
