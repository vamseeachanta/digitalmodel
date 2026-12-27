#!/usr/bin/env python3
"""
ABOUTME: CalculiX result file parser — reads .dat and .frd output files to extract
displacement, stress, and strain fields from FEM solutions.
"""

import math
import re
from dataclasses import dataclass
from decimal import Decimal
from pathlib import Path

import numpy as np


@dataclass(frozen=True)
class DatStressFrame:
    """Global stresses in deck units, keyed by (element, integration point).

    Tensors follow stress_linearization.equivalent order (xx, yy, zz, xy, yz, zx).
    Step and increment come from STA and are checked against DAT labels when
    present. Total time and element set come from DAT.
    """

    solver_version: str
    element_set: str
    step: int
    increment: int
    total_time: float
    stresses: dict[tuple[int, int], tuple[float, float, float, float, float, float]]


# CalculiX 2.22 printout.f format 106 and printoutint.f global S records.
# Native 2.21 S8R and C3D8 runs use the same header, precision and shear order.
# The 2.23 source (ccx_2.23.src.tar.bz2, dhondt.de) leaves format 106, the S
# rows, writesta.f and the STEP/INCREMENT labels unchanged from 2.22.
DAT_STRESS_VERSIONS = ("2.21", "2.22", "2.23")
_STRESS_HEADER = re.compile(
    r"stresses \(elem, integ\.pnt\.,sxx,syy,szz,sxy,sxz,syz\) "
    r"for set (\S+) and time\s+(\d\.\d{7}[ED][+-]\d{2})"
)
_STRESS_VALUE = re.compile(r"[+-]?\d\.\d{6}[ED][+-]\d{2}")
# printout.f *NODE PRINT TOTALS header; the value line follows after blanks.
_REACTION_HEADER = re.compile(r"total force \(fx,fy,fz\)\s+for set (\S+)")
_REACTION_VALUE = re.compile(r"[+-]?(\d+\.?\d*|\.\d+)([EDed][+-]?\d+)?")


def _number(value: str) -> float:
    """Read solver reals, including Fortran double-precision exponents."""
    result = float(value.replace("D", "E").replace("d", "e"))
    if not math.isfinite(result):
        raise ValueError("Non-finite solver result")
    return result


def _same_printed_time(dat_time: float, sta_time: float) -> bool:
    """Check overlap of the rounding intervals for DAT and STA total time."""
    if dat_time == sta_time:
        return True
    if min(dat_time, sta_time) <= 0:
        return False
    # printout.f E14.7 and writesta.f E13.6 print seven and six digits.
    # At a power of ten the spacing below the boundary is ten times finer.
    dat, sta = Decimal(str(dat_time)), Decimal(str(sta_time))
    exponent = min(dat, sta).adjusted()
    half_widths = Decimal("0.5").scaleb(exponent - 6) + Decimal("0.5").scaleb(exponent - 5)
    return abs(dat - sta) <= half_widths


class CalculiXResultParser:
    """
    Parse CalculiX output files (.frd ASCII and .dat).

    Extracts displacement and stress fields for post-processing.
    """

    def __init__(self, job_name: str, work_dir: Path):
        self.job_name = job_name
        self.work_dir = Path(work_dir)
        self._displacements: dict[int, dict] = {}
        self._stresses: dict[int, dict] = {}
        self._strains: dict[int, dict] = {}
        self._plastic_strain: dict[int, float] = {}
        self._parsed = False

    # ------------------------------------------------------------------
    # Public API
    # ------------------------------------------------------------------

    def parse_frd_file(self) -> dict:
        """Parse ASCII .frd file for displacements and stresses."""
        frd_path = self.work_dir / f"{self.job_name}.frd"
        if not frd_path.exists():
            raise FileNotFoundError(f"FRD file not found: {frd_path}")

        self._parsed = False
        self._displacements, self._stresses = {}, {}
        self._strains, self._plastic_strain = {}, {}
        lines = frd_path.read_text().splitlines()
        self._parse_frd_blocks(lines)
        self._parsed = True

        return {
            "displacements": dict(self._displacements),
            "stresses": dict(self._stresses),
            "strains": dict(self._strains),
            "equivalent_plastic_strain": dict(self._plastic_strain),
        }

    def parse_dat_file(self) -> dict:
        """Read reactions and buckling factors. Use parse_dat_stresses for tensors."""
        dat_path = self.work_dir / f"{self.job_name}.dat"
        if not dat_path.exists():
            raise FileNotFoundError(f"DAT file not found: {dat_path}")

        content = dat_path.read_text()
        reactions = self._extract_reactions(content)
        return {"reactions": reactions,
                "buckling_factors": self._extract_buckling_factors(content)}

    def parse_dat_stresses(
        self, *, solver_version: str, expected_points: set[tuple[int, int]]
    ) -> DatStressFrame:
        """Read one CalculiX 2.21, 2.22 or 2.23 *EL PRINT, GLOBAL=YES stress table.

        Supply the run's version and expected (element, integration point) pairs
        from the mesh. DAT contains neither a version nor a record count. A
        matching STA file is required. FRD display fields remain independent.
        """
        if solver_version not in DAT_STRESS_VERSIONS:
            raise ValueError("DAT stress parsing requires CalculiX 2.21, 2.22 or 2.23")
        lines = (self.work_dir / f"{self.job_name}.dat").read_text().splitlines()
        headers = [i for i, line in enumerate(lines) if line.lstrip().startswith("stresses")]
        if not headers:
            raise ValueError("Missing DAT stress table")
        if len(headers) != 1:
            raise ValueError("Multiple DAT stress tables (duplicate or mixed increments)")
        start = headers[0]
        header = _STRESS_HEADER.fullmatch(lines[start].strip())
        if not header:
            raise ValueError("Unsupported or incomplete DAT stress header")
        element_set, time = header.groups()
        total_time = _number(time)
        stresses = self._read_dat_stresses(lines, start)
        if not stresses or stresses.keys() != expected_points:
            raise ValueError("Incomplete or unexpected DAT integration point coverage")

        matches = [
            row for row in self.parse_sta_file()["increments"]
            if _same_printed_time(total_time, row["total_time"])
        ]
        if len(matches) != 1:
            raise ValueError("DAT stress time requires a unique converged STA increment")
        row = matches[0]
        if row["step"] < 1 or row["increment"] < 1:
            raise ValueError("Invalid STA step or increment")
        self._check_dat_identity(lines[:start], row["step"], row["increment"])
        return DatStressFrame(solver_version, element_set, row["step"], row["increment"],
                              total_time, stresses)

    def parse_sta_file(self) -> dict:
        """Read converged increments, never equate solver failure to collapse.

        CalculiX 2.22 manual (2024), section 5 troubleshooting: .sta records
        increment convergence. U marks an unsuccessful attempt; this is solver
        evidence, not a strain-limit or physical-collapse acceptance criterion.
        """
        path = self.work_dir / f"{self.job_name}.sta"
        increments, unsuccessful = [], False
        for line in path.read_text().splitlines():
            fields = line.split()
            if not fields or not fields[0].isdigit():
                continue
            if len(fields) != 7:
                raise ValueError("Incomplete STA increment record")
            step, increment, attempt, iterations, total, time, size = fields
            if "U" in attempt.upper():
                unsuccessful = True
                continue
            increments.append({"step": int(step), "increment": int(increment),
                               "attempt": int(attempt), "iterations": int(iterations),
                               "total_time": _number(total), "step_time": _number(time),
                               "increment_time": _number(size)})
        return {"increments": increments,
                "last_converged": increments[-1] if increments else None,
                "has_unconverged_attempts": unsuccessful,
                "collapse_status": "NOT_EVALUATED"}

    def get_max_von_mises(self) -> float:
        """Return maximum von Mises stress across all nodes.

        CalculiX writes nodal stresses extrapolated from the integration
        points; this maximum is not an unaveraged integration-point peak.

        Raises
        ------
        ValueError
            If the FRD file has no STRESS field. A missing field is not a
            zero stress.
        """
        if not self._parsed:
            self.parse_frd_file()
        if not self._stresses:
            raise ValueError("FRD file has no STRESS field; von Mises is unknown")
        max_vm = 0.0
        for stress in self._stresses.values():
            vm = _von_mises(
                stress["sxx"], stress["syy"], stress["szz"],
                stress["sxy"], stress["syz"], stress["szx"],
            )
            max_vm = max(max_vm, vm)
        return max_vm

    def get_max_displacement(self) -> float:
        """Return maximum total displacement magnitude.

        Raises ValueError if the FRD file has no DISP field.
        """
        if not self._parsed:
            self.parse_frd_file()
        if not self._displacements:
            raise ValueError("FRD file has no DISP field; displacement is unknown")
        max_d = 0.0
        for disp in self._displacements.values():
            max_d = max(max_d, disp["magnitude"])
        return max_d

    def get_max_stress_component(self, component: str = "sxx") -> float:
        """Return maximum value of a specific stress component across all nodes."""
        if not self._parsed:
            self.parse_frd_file()
        if not self._stresses:
            raise ValueError("FRD file has no STRESS field; stress is unknown")
        return max(
            abs(s[component]) for s in self._stresses.values()
        )

    def get_stress_at_node(self, node_id: int) -> dict:
        """Return stress components at a specific node (1-based ID)."""
        if not self._parsed:
            self.parse_frd_file()
        if node_id not in self._stresses:
            raise KeyError(f"No stress data for node {node_id}")
        return dict(self._stresses[node_id])

    # ------------------------------------------------------------------
    # FRD parsing internals
    # ------------------------------------------------------------------

    def _parse_frd_blocks(self, lines: list[str]):
        """Keep the latest complete block of each field (not a synchronized frame).

        Labels follow CalculiX 2.22 (2024), section 7.51. TOSTRAIN is total
        Lagrangian strain for incremental plasticity; it is not plastic strain.
        """
        i = 0
        while i < len(lines):
            line = lines[i]
            if not line.startswith(" -4"):
                i += 1
                continue
            header = line.split()
            if len(header) < 2:
                raise ValueError("Missing label in FRD field header")
            label = header[1]
            specs = {"DISP": (3, self._displacements),
                     "STRESS": (6, self._stresses), "TOSTRAIN": (6, self._strains),
                     "PE": (1, self._plastic_strain), "PEEQ": (1, self._plastic_strain)}
            if label not in specs:
                i += 1
                continue
            count, target = specs[label]
            # CalculiX frdheader.c writes noutloc in columns 25 through 36.
            header_line = lines[i - 1] if i else ""
            rows, i = self._read_field(lines, i, count)
            if header_line.lstrip().startswith("100C") and len(rows) != int(header_line[24:36]):
                raise ValueError("FRD record count differs from the declared count")
            target.clear()
            for node, values in rows.items():
                if label == "DISP":
                    target[node] = dict(zip(("dx", "dy", "dz"), values))
                    target[node]["magnitude"] = math.sqrt(sum(v*v for v in values))
                elif label in {"PE", "PEEQ"}:
                    target[node] = values[0]
                else:
                    prefix = "e" if label == "TOSTRAIN" else "s"
                    target[node] = dict(zip((prefix + c for c in ("xx", "yy", "zz", "xy", "yz", "zx")), values))
                    if label == "TOSTRAIN":
                        xx, yy, zz, xy, yz, zx = values
                        tensor = [[xx, xy, zx], [xy, yy, yz], [zx, yz, zz]]
                        target[node]["principal"] = np.linalg.eigvalsh(tensor)[::-1].tolist()

    @staticmethod
    def _read_field(lines, start, count):
        rows, i = {}, start + 1
        while i < len(lines):
            line = lines[i]
            flag = line[:3].strip()
            if flag == "-3":
                return rows, i + 1
            if flag == "-1":
                if len(line) < 13 + 12*count:
                    raise ValueError("Truncated FRD field record")
                node = int(line[3:13])
                if node in rows:
                    raise ValueError("Duplicate node in FRD field")
                rows[node] = [_number(line[13 + 12*j:25 + 12*j]) for j in range(count)]
            elif flag != "-5":
                raise ValueError("Unsupported or incomplete ASCII FRD field")
            i += 1
        raise ValueError("Unterminated FRD field")

    # ------------------------------------------------------------------
    # DAT parsing
    # ------------------------------------------------------------------

    @staticmethod
    def _check_dat_identity(lines: list[str], step: int, increment: int) -> None:
        """Cross-check optional explicit labels preceding the stress table.

        Earlier output may belong to earlier increments. A new step resets the
        increment: never carry a previous step's label into the current frame.
        Headerless tables still require the unique STA time match.
        """
        dat_step = dat_increment = None
        for line in lines:
            compact = "".join(line.split())
            if compact.startswith("STEP"):
                value = compact.removeprefix("STEP")
                if not value.isdecimal() or int(value) < 1:
                    raise ValueError("Invalid DAT step identity")
                dat_step, dat_increment = int(value), None
            elif compact.startswith("INCREMENT"):
                value = compact.removeprefix("INCREMENT")
                if not value.isdecimal() or int(value) < 1 or dat_step is None:
                    raise ValueError("Invalid DAT increment identity")
                dat_increment = int(value)
        if dat_step is not None and (dat_step, dat_increment) != (step, increment):
            raise ValueError("DAT frame identity disagrees with converged STA identity")

    @staticmethod
    def _read_dat_stresses(lines: list[str], start: int) -> dict:
        stresses = {}
        for i in range(start + 1, len(lines)):
            fields = lines[i].split()
            if not fields:
                continue
            # A subsequent *PRINT section starts after a blank line.
            if stresses and not lines[i - 1].strip() and fields[0].isalpha():
                break
            if (
                len(fields) != 8
                or not all(s.isdecimal() for s in fields[:2])
                or not all(_STRESS_VALUE.fullmatch(s) for s in fields[2:])
            ):
                raise ValueError(f"Truncated or unsupported DAT stress record at line {i + 1}")
            key = int(fields[0]), int(fields[1])
            if min(key) < 1:
                raise ValueError(f"Invalid DAT element or integration point {key}")
            if key in stresses:
                raise ValueError(f"Duplicate DAT stress record {key}")
            xx, yy, zz, xy, xz, yz = map(_number, fields[2:])
            stresses[key] = xx, yy, zz, xy, yz, xz
        return stresses

    @staticmethod
    def _extract_buckling_factors(content):
        """Read buckling tables only; section 7.5 defines load-factor meaning."""
        factors, active, started = [], False, False
        for line in content.splitlines():
            compact = "".join(line.upper().split())
            if "BUCKLINGFACTOR" in compact:
                active, started = True, False
                continue
            if not active:
                continue
            fields = line.split()
            if len(fields) == 2 and fields[0].isdigit():
                factors.append({"mode": int(fields[0]), "factor": _number(fields[1])})
                started = True
            elif started or (compact and "OUTPUT" in compact):
                active = False
        return factors


    @staticmethod
    def _extract_reactions(content: str) -> list[dict]:
        """Read *NODE PRINT RF totals in the layout of native 2.21/2.22 runs.

        Each ``total force (fx,fy,fz) for set S`` header line must be followed,
        after blank lines only, by one line of exactly three finite reals.
        Anything else raises ``ValueError`` naming the set and line; a file
        with no header gives ``[]``. DAT prints no solver version.
        """
        from digitalmodel.common.validate import finite_values

        reactions = []
        lines = content.splitlines()
        for i, line in enumerate(lines):
            header = _REACTION_HEADER.search(line)
            if not header:
                continue
            name = header.group(1)
            j = next((k for k in range(i + 1, len(lines)) if lines[k].strip()), None)
            fields = lines[j].split() if j is not None else []
            where = f"DAT total force for set {name} at line {i + 1}"
            if len(fields) != 3 or not all(_REACTION_VALUE.fullmatch(f) for f in fields):
                raise ValueError(f"{where}: next line is not three reals: {fields}")
            fx, fy, fz = finite_values(where, [float(f.upper().replace("D", "E")) for f in fields]).tolist()
            reactions.append({"set": name, "fx": fx, "fy": fy, "fz": fz})
        return reactions


def _von_mises(
    sxx: float, syy: float, szz: float,
    sxy: float, syz: float, szx: float,
) -> float:
    """Compute von Mises equivalent stress from 3D stress components."""
    return math.sqrt(
        0.5 * (
            (sxx - syy) ** 2
            + (syy - szz) ** 2
            + (szz - sxx) ** 2
            + 6.0 * (sxy ** 2 + syz ** 2 + szx ** 2)
        )
    )
