#!/usr/bin/env python3
"""
ABOUTME: MYSTRAN result parser — reads the F06 text output (displacements,
SPC forces, element stresses, epsilon error estimate, error messages) and
optionally the OP2 binary via pyNastran.
"""

import math
import re
from pathlib import Path
from typing import Optional

_DISP_HEADER = "D I S P L A C E M E N T S"
_SPCF_HEADER = "S P C   F O R C E S"
_STRESS_HEADER = "E L E M E N T   S T R E S S E S"
_ETYPE_RE = re.compile(r"F O R\s+E L E M E N T\s+T Y P E\s+(.+)$")
_EPSILON_RE = re.compile(r"EPSILON ERROR ESTIMATE\s*=\s*([-+0-9.Ee]+)")
_SUBCASE_RE = re.compile(r"\bSUBCASE\s+\d+\b")
_VEC_KEYS = ("t1", "t2", "t3", "r1", "r2", "r3")


class MystranResultParser:
    """
    Parse MYSTRAN output for a job in ``work_dir``.

    MYSTRAN writes ``<job>.F06`` (upper-case extension); both cases are
    searched so parsing works on case-sensitive filesystems too.
    """

    def __init__(self, job_name: str, work_dir: Path):
        self.job_name = job_name
        self.work_dir = Path(work_dir)
        self._displacements: dict[int, dict[str, float]] = {}
        self._spc_forces: dict[int, dict[str, float]] = {}
        self._stresses: dict[str, dict[int, dict]] = {}
        self._errors: list[str] = []
        self._epsilon: Optional[float] = None
        self._parsed = False

    # ------------------------------------------------------------------
    # File discovery
    # ------------------------------------------------------------------

    def find_output(self, ext: str) -> Optional[Path]:
        """Return the output file with extension ``ext`` (any case) or None."""
        for candidate in (ext.upper(), ext.lower()):
            p = self.work_dir / f"{self.job_name}.{candidate}"
            if p.exists():
                return p
        return None

    @property
    def f06_path(self) -> Path:
        p = self.find_output("F06")
        if p is None:
            raise FileNotFoundError(
                f"F06 file not found for job {self.job_name!r} in {self.work_dir}"
            )
        return p

    # ------------------------------------------------------------------
    # Public API
    # ------------------------------------------------------------------

    def parse_f06(self) -> dict:
        """Parse the F06 file. Returns a dict summary of everything found."""
        text = self.f06_path.read_text(errors="replace")
        return self.parse_f06_text(text)

    def parse_f06_text(self, text: str) -> dict:
        """Parse F06 content given as a string (used by tests).

        *text* must be ``str``; anything else raises TypeError.
        """
        if not isinstance(text, str):
            raise TypeError(f"F06 text must be str, not {type(text).__name__}")
        # A parse that raises leaves no results that a getter would accept.
        self._parsed = False
        self._displacements.clear()
        self._spc_forces.clear()
        self._stresses.clear()
        self._errors.clear()
        self._epsilon = None

        lines = text.splitlines()
        # Diagnostics span the whole file, including unsupported/empty blocks.
        # Keep this scan independent of the result parsers' cursor advances.
        for line in lines:
            if "*ERROR" in line or "*FATAL" in line.upper():
                self._errors.append(line.strip())
            m = _EPSILON_RE.search(line)
            if m:
                try:
                    self._epsilon = float(m.group(1))
                except ValueError:
                    pass
        i = 0
        n = len(lines)
        while i < n:
            line = lines[i]
            if _DISP_HEADER in line:
                i = self._parse_vector_block(lines, i + 1, self._displacements)
                continue
            if _SPCF_HEADER in line:
                i = self._parse_vector_block(lines, i + 1, self._spc_forces)
                continue
            if _STRESS_HEADER in line:
                i = self._parse_stress_block(lines, i + 1)
                continue
            i += 1
        self._parsed = True
        return self.summary()

    def summary(self) -> dict:
        return {
            "displacements": dict(self._displacements),
            "spc_forces": dict(self._spc_forces),
            "element_stresses": {k: dict(v) for k, v in self._stresses.items()},
            "epsilon": self._epsilon,
            "errors": list(self._errors),
        }

    @property
    def has_errors(self) -> bool:
        self._ensure_parsed()
        return bool(self._errors)

    def get_displacement(self, grid_id: int) -> dict[str, float]:
        """Displacement vector at a 1-based grid ID."""
        self._ensure_parsed()
        if grid_id not in self._displacements:
            raise KeyError(f"No displacement for grid {grid_id}")
        return dict(self._displacements[grid_id])

    def get_max_displacement(self, component: str = "t3") -> float:
        """Maximum absolute displacement component (or ``"mag"``) over grids."""
        self._ensure_parsed()
        component = component.lower()
        if not self._displacements:
            # A missing block is not a zero displacement.
            raise ValueError("F06 has no displacement rows; displacement is unknown")
        if component == "mag":
            return max(
                (math.sqrt(d["t1"] ** 2 + d["t2"] ** 2 + d["t3"] ** 2)
                 for d in self._displacements.values()),
                default=0.0,
            )
        if component not in _VEC_KEYS:
            raise ValueError(f"Unknown component {component!r}")
        return max(
            (abs(d[component]) for d in self._displacements.values()),
            default=0.0,
        )

    def get_reaction_sum(self) -> dict[str, float]:
        """Sum of SPC forces over all constrained grids.

        Raises ValueError when the F06 has no SPC force rows: six zeros would
        look like equilibrium.
        """
        self._ensure_parsed()
        if not self._spc_forces:
            raise ValueError("F06 has no SPC force rows; reactions are unknown")
        total = {k: 0.0 for k in _VEC_KEYS}
        for f in self._spc_forces.values():
            for k in _VEC_KEYS:
                total[k] += f[k]
        return total

    def get_max_von_mises(self, element_type: Optional[str] = None) -> float:
        """Max von Mises over parsed solid/shell stress rows (center + grid).

        Raises ValueError when no parsed row (of *element_type*, if given)
        carries a von Mises value: a missing result is not a zero stress.
        """
        self._ensure_parsed()
        best: Optional[float] = None
        for etype, elems in self._stresses.items():
            if element_type and etype != element_type:
                continue
            for rec in elems.values():
                rows = [rec["center"]] if rec.get("center") else []
                rows += list(rec.get("grid", {}).values())
                for row in rows:
                    vm = row.get("von_mises")
                    if vm is not None:
                        best = abs(vm) if best is None else max(best, abs(vm))
        if best is None:
            which = f" for element type {element_type}" if element_type else ""
            raise ValueError(f"F06 has no von Mises stress rows{which}")
        return best

    def read_op2(self):
        """Load the OP2 with pyNastran (optional dependency). Returns OP2."""
        try:
            from pyNastran.op2.op2 import OP2
        except ImportError as exc:  # pragma: no cover - optional
            raise ImportError(
                "pyNastran is required for OP2 reading: "
                "install digitalmodel[nastran]"
            ) from exc
        p = self.find_output("OP2")
        if p is None:
            raise FileNotFoundError(f"OP2 not found for job {self.job_name!r}")
        model = OP2(debug=False)
        model.read_op2(str(p))
        return model

    # ------------------------------------------------------------------
    # Block parsers
    # ------------------------------------------------------------------

    def _ensure_parsed(self) -> None:
        if not self._parsed:
            self.parse_f06()

    @staticmethod
    def _parse_vector_block(lines: list[str], start: int, target: dict) -> int:
        """Parse GRID/COORD/T1..R3 rows. Returns index after the block."""
        i = start
        n = len(lines)
        started = False
        while i < n:
            if _is_block_boundary(lines[i]):
                return i
            tok = lines[i].split()
            is_row = bool(tok) and tok[0].isdigit()
            if is_row and (len(tok) != 8 or not tok[1].isdigit()):
                raise ValueError(f"Malformed F06 vector row for grid {tok[0]}")
            vals: list[float] = []
            if is_row:
                try:
                    vals = [float(v) for v in tok[2:8]]
                except ValueError:
                    # Ending the block here would drop this grid and the rest.
                    raise ValueError(
                        f"F06 vector row for grid {tok[0]} has a non-numeric value"
                    ) from None
                if not all(math.isfinite(v) for v in vals):
                    raise ValueError(f"F06 vector row for grid {tok[0]} is not finite")
                row = dict(zip(_VEC_KEYS, vals))
                if target.get(int(tok[0]), row) != row:
                    # A later subcase would overwrite, and hide, an earlier value.
                    raise ValueError(
                        f"F06 grid {tok[0]} listed twice with different values; "
                        "subcase identity unknown"
                    )
                target[int(tok[0])] = row
                started = True
            elif started:
                return i
            elif "-----" in lines[i] or "MAX*" in lines[i]:
                return i
            i += 1
        return i

    def _parse_stress_block(self, lines: list[str], start: int) -> int:
        """Parse an element stress block with CENTER/GRD rows."""
        i = start
        n = len(lines)
        etype = None
        headers: list[str] = []
        while i < n and etype is None:
            if _is_block_boundary(lines[i]):
                return i
            m = _ETYPE_RE.search(lines[i])
            if m:
                etype = m.group(1).replace(" ", "").strip()
            i += 1
        if etype is None:
            return i
        while i < n:
            if _is_block_boundary(lines[i]):
                return i  # different layout (e.g. BAR) — not parsed
            if "Location" in lines[i]:
                hdr = lines[i].replace("von Mises", "von_Mises")
                tok = hdr.split()
                headers = [_norm(h) for h in tok[tok.index("Location") + 1:]]
                i += 1
                break
            i += 1
        if not headers:
            return i
        block = self._stresses.setdefault(etype, {})
        current_eid: Optional[int] = None
        while i < n:
            line = lines[i]
            if _is_block_boundary(line):
                return i
            tok = line.split()
            if "-----" in line or "MAX*" in line:
                return i + 1
            if len(tok) >= 3 and _is_id(tok[0]) and tok[1] == "CENTER":
                current_eid = int(tok[0])
                center = dict(zip(headers, _row_values(tok[2:], headers)))
                if current_eid in block:
                    # The same rows listed again are harmless; different rows
                    # (a later subcase) would overwrite, and hide, an earlier peak.
                    if block[current_eid]["center"] != center:
                        raise ValueError(
                            f"F06 {etype} element {current_eid} listed twice with "
                            "different values; subcase identity unknown"
                        )
                else:
                    block[current_eid] = {"center": center, "grid": {}}
            elif tok and tok[0] == "GRD" and len(tok) >= 3 and _is_id(tok[1]):
                grid = int(tok[1])
                if current_eid is None:
                    raise ValueError(
                        f"F06 {etype} grid {grid} has no element row above it"
                    )
                values = dict(zip(headers, _row_values(tok[2:], headers)))
                grids = block[current_eid]["grid"]
                if grids.get(grid, values) != values:
                    raise ValueError(
                        f"F06 {etype} element {current_eid} grid {grid} listed twice "
                        "with different values"
                    )
                grids[grid] = values
            elif tok and (tok[0] == "GRD" or _is_id(tok[0]) or "CENTER" in tok):
                # Skipping it would drop this element or grid, and its peak.
                kind = "grid row" if tok[0] == "GRD" else "element row"
                raise ValueError(f"unrecognised F06 {etype} {kind}: {line.strip()!r}")
            i += 1
        return i


def _is_block_boundary(line: str) -> bool:
    """Leave recognized headers/subcases for the outer result dispatcher."""
    return (
        any(header in line for header in (_DISP_HEADER, _SPCF_HEADER, _STRESS_HEADER))
        or _SUBCASE_RE.search(line) is not None
    )


def _is_id(token: str) -> bool:
    """An ASCII integer ID; ``str.isdigit`` alone also accepts e.g. a superscript."""
    return token.isascii() and token.isdigit()


def _norm(h: str) -> str:
    return h.strip().lower().replace("-", "_")


def _row_values(tokens: list[str], headers: list[str]) -> list[float]:
    """One finite value per header column, or ValueError.

    Stopping at the first unreadable token (an overflow such as ``*****`` or a
    value whose exponent letter was dropped) would drop the later columns,
    including von Mises, and the row's peak with them.
    """
    if len(tokens) != len(headers):
        raise ValueError(
            f"F06 stress row has {len(tokens)} values for {len(headers)} columns"
        )
    values = []
    for token in tokens:
        try:
            value = float(token)
        except ValueError:
            raise ValueError(f"F06 stress value {token!r} is not a number") from None
        if not math.isfinite(value):
            raise ValueError(f"F06 stress value {token!r} is not finite")
        values.append(value)
    return values
