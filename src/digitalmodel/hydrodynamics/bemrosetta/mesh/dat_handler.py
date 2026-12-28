"""AQWA/NEMOH DAT mesh format handler.

Reads the following DAT layouts and writes the Nemoh solver layout:

1. **Legacy count format** (simple mesh-only file):
   - Line 1: NVERT NPAN (number of vertices and panels)
   - Lines 2 to NVERT+1: X Y Z (vertex coordinates)
   - Lines NVERT+2 to end: V1 V2 V3 V4 (panel vertex indices, 1-based)
   - Final line: 0 0 0 0 (terminator)

2. **AQWA deck format** (full analysis file with embedded mesh):
   - Starts with ``*********1*********2...`` column header
   - DECK 1 contains COOR/NOD5 vertex blocks and QPPL/TPPL element lines
   - Vertex format: ``STRC_ID SEQ_NUM X Y Z``
   - Element format: ``STRC_ID QPPL PROP(BODY)(N1)(N2)(N3)(N4) ...``

3. **Nemoh** solver (numbered nodes) and coarse geometry (two count
   lines), per the Nemoh input-output documentation, Tables 4 and 6.
"""

from pathlib import Path
import re
from typing import List

import numpy as np
from loguru import logger

from digitalmodel.common import validate

from .mesh_handler import BaseMeshHandler, _expanded_mesh_in_metres
from ..core.exceptions import MeshError
from ..models import PanelMesh, MeshFormat


class DATHandler(BaseMeshHandler):
    """Handler for AQWA/NEMOH DAT mesh format."""

    @property
    def format_name(self) -> str:
        """Return format name."""
        return "DAT"

    @property
    def supported_extensions(self) -> List[str]:
        """Return supported file extensions."""
        return [".dat", ".DAT"]

    def read(self, file_path: Path) -> PanelMesh:
        """Read DAT mesh file.

        Args:
            file_path: Path to DAT file.

        Returns:
            PanelMesh containing the mesh data.

        Raises:
            MeshError: If file not found or parsing fails.
        """
        file_path = Path(file_path)
        if not file_path.exists():
            raise MeshError(f"File not found: {file_path}", mesh_file=str(file_path))

        logger.info(f"Reading DAT file: {file_path}")

        with open(file_path, 'r', errors='replace') as f:
            lines = f.readlines()

        # Auto-detect format: AQWA deck files start with *********
        if self._is_aqwa_deck(lines):
            logger.info("Detected AQWA deck format")
            return self._parse_aqwa_deck(lines, file_path)

        return self._parse_dat(lines, file_path)

    @staticmethod
    def _is_aqwa_deck(lines: List[str]) -> bool:
        """Check if lines are from an AQWA deck-format analysis file."""
        for line in lines[:10]:
            stripped = line.strip()
            if stripped and stripped.startswith("*********"):
                return True
        return False

    def _parse_dat(self, lines: List[str], file_path: Path) -> PanelMesh:
        """Read finite XYZ triples and one-based triangle or quad node indices.

        A blank or zero fourth node, or one collapsed edge, denotes a triangle.

        Args:
            lines: Lines from DAT file.
            file_path: Path for error reporting.

        Returns:
            PanelMesh with parsed data.

        Raises:
            MeshError: If parsing fails.
        """
        # Skip empty lines and comments at start
        line_idx = 0
        while line_idx < len(lines):
            line = lines[line_idx].strip()
            if line and not line.startswith('#') and not line.startswith('!'):
                break
            line_idx += 1

        if line_idx >= len(lines):
            raise MeshError(
                "Invalid DAT file: no data found",
                mesh_file=str(file_path)
            )

        header = lines[line_idx].split()
        if header in (["2", "0"], ["2", "1"]):
            return self._parse_nemoh(lines[line_idx + 1:], file_path, header[1] == "1")

        # Coarse geometry puts the two counts on successive lines.
        if (len(header) == 1 and line_idx + 1 < len(lines)
                and len(lines[line_idx + 1].split()) == 1):
            lines[line_idx + 1] = header[0] + " " + lines[line_idx + 1]
            line_idx += 1

        # Legacy header: NVERT NPAN
        try:
            parts = lines[line_idx].split()
            nvert = int(parts[0])
            npan = int(parts[1]) if len(parts) > 1 else 0
            line_idx += 1
        except (IndexError, ValueError) as e:
            raise MeshError(
                f"Invalid DAT header line: {lines[line_idx]}",
                mesh_file=str(file_path)
            ) from e

        # Read vertices
        vertices = []
        while len(vertices) < nvert:
            if line_idx >= len(lines):
                raise MeshError(
                    f"Unexpected end of file while reading vertices (expected {nvert})",
                    mesh_file=str(file_path)
                )

            line = lines[line_idx].strip()
            if not line:
                line_idx += 1
                continue

            try:
                x, y, z = map(float, line.split())
                vertices.append([x, y, z])
            except (IndexError, ValueError) as e:
                raise MeshError(
                    f"Invalid vertex line {line_idx + 1}: {line}",
                    mesh_file=str(file_path)
                ) from e
            line_idx += 1

        # Read panels (1-based indices in file, convert to 0-based)
        panels = []
        while line_idx < len(lines):
            line = lines[line_idx].strip()
            if not line:
                line_idx += 1
                continue

            try:
                indices = [int(p) for p in line.split()]
                if len(indices) not in (3, 4):
                    raise ValueError("a panel needs three or four nodes")

                # Check for terminator line (0 0 0 0)
                if all(i == 0 for i in indices):
                    break
                # 0 marks the absent fourth node of a triangle.
                if min(indices[:3]) < 1 or max(indices) > nvert or min(indices) < 0:
                    raise ValueError(f"node ids must be 1 to {nvert}")

                # The solver writer repeats the last node of a triangle.
                # A cyclic rotation can put the collapsed edge at any corner.
                if len(indices) == 4 and len(set(indices)) == 3 and any(
                    indices[i] == indices[i - 1] for i in range(4)
                ):
                    indices = list(dict.fromkeys(indices))
                if len(indices) == 3:
                    indices.append(0)
                panels.append([idx - 1 for idx in indices])
            except ValueError as e:
                raise MeshError(
                    f"Invalid panel line {line_idx + 1}: {line}: {e}",
                    mesh_file=str(file_path)
                ) from e

            line_idx += 1

        if not vertices:
            raise MeshError(
                "No vertices found in DAT file",
                mesh_file=str(file_path)
            )

        if not panels:
            raise MeshError(
                "No panels found in DAT file",
                mesh_file=str(file_path)
            )
        if npan and len(panels) != npan:
            raise MeshError(
                f"DAT file declares {npan} panels but holds {len(panels)}",
                mesh_file=str(file_path)
            )

        logger.info(f"Parsed DAT: {len(vertices)} vertices, {len(panels)} panels")

        try:
            coordinates = validate.finite_values("DAT vertices", vertices)
        except ValueError as exc:
            raise MeshError(str(exc), mesh_file=str(file_path)) from exc
        return PanelMesh(
            vertices=coordinates,
            panels=np.array(panels, dtype=np.int32),
            format_origin=MeshFormat.DAT,
            name=file_path.stem,
        )

    def _parse_nemoh(self, lines, file_path, symmetric):
        """Read numbered solver nodes and reuse the legacy connectivity checks."""
        vertices = []
        for i, line in enumerate(lines):
            fields = line.split()
            if not fields:
                continue
            if len(fields) != 4:
                raise MeshError("Expected a numbered Nemoh vertex")
            if fields[0] == "0":
                break
            if fields[0] != str(len(vertices) + 1):
                raise MeshError("Expected consecutive Nemoh node numbers")
            vertices.append(" ".join(fields[1:]))
        else:
            raise MeshError("Missing Nemoh node terminator")
        if len(vertices) < 3:
            raise MeshError("Expected at least three Nemoh nodes")
        faces = [line for line in lines[i + 1:] if line.strip()]
        if not faces or faces[-1].split() != ["0"] * 4:
            raise MeshError("Missing Nemoh panel terminator")
        mesh = self._parse_dat([f"{len(vertices)} {len(faces)-1}", *vertices, *faces], file_path)
        mesh.symmetry_plane = "y" if symmetric else None
        return mesh

    # Regex for floating-point numbers, including scientific notation.
    # Handles FORTRAN fixed-format where numbers touch: 149.10987-18.016252
    _FLOAT_RE = re.compile(
        r"[+-]?"
        r"(?:\d+\.?\d*(?:[eEdD][+-]?\d+)?|\.\d+(?:[eEdD][+-]?\d+)?)"
    )

    # Regex for QPPL/TPPL element lines (with optional DIFF/NOND modifier).
    # Captures the parenthesised node-index groups.
    _ELEM_RE = re.compile(
        r"^\s*\d+\s*[QT]PPL"          # STRC + QPPL/TPPL
        r"(?:\s+\w+)*"                 # optional modifiers (DIFF, NOND, …)
        r"\s+\d+\(\s*\d+\)"           # PROP(BODY)
        r"((?:\(\s*\d+\))+)"          # node groups: (N1)(N2)…
    )

    _ELEM_START_RE = re.compile(r"^\d+\s*[QT]PPL\b")

    def _parse_aqwa_deck(
        self, lines: List[str], file_path: Path
    ) -> PanelMesh:
        """Parse mesh from an AQWA deck-format analysis file.

        Extracts vertices from DECK 1 COOR/NOD5 blocks and panels from
        QPPL (quad) and TPPL (tri) element lines.

        Vertex lines (NOD5 format, FORTRAN fixed-width)::

            STRC_ID  SEQ_NUM       X            Y            Z

        Coordinates may touch when FORTRAN fields abut (e.g.
        ``149.10987-18.016252``).  A float-finding regex is used instead
        of naive whitespace splitting.

        Element lines::

            STRC_ID QPPL [DIFF]  PROP(BODY)(N1)(N2)(N3)(N4) ...
            STRC_ID TPPL [DIFF]  PROP(BODY)(N1)(N2)(N3) ...
        """
        vertices: List[List[float]] = []
        panels: List[List[int]] = []
        node_id_map: dict[int, int] = {}  # AQWA seq -> 0-based index

        in_coor = False

        for line in lines:
            trimmed = line.strip()

            # Skip blank, comment, and column-header lines
            if not trimmed or trimmed.startswith("*"):
                continue

            # Detect COOR section start
            if trimmed == "COOR":
                in_coor = True
                continue

            # Skip structural keywords inside COOR
            if trimmed.startswith("STRC") or trimmed == "NOD5":
                continue

            # COOR section ends at END or a DECK header
            if in_coor and (trimmed == "END" or "DECK" in trimmed):
                in_coor = False
                continue

            # Parse vertex lines inside COOR section
            if in_coor:
                self._parse_vertex_line(trimmed, vertices, node_id_map)
                continue

            # Parse QPPL/TPPL element lines (DECK 2 and beyond)
            m = self._ELEM_RE.match(trimmed)
            if m:
                node_groups = re.findall(r"\(\s*(\d+)\)", m.group(1))
                if len(node_groups) < (4 if "QPPL" in trimmed else 3):
                    raise MeshError(
                        f"The element line names too few nodes: {trimmed}",
                        mesh_file=str(file_path),
                    )
                panel = []
                for n in node_groups:
                    if int(n) not in node_id_map:
                        raise MeshError(
                            f"Element refers to node {n}, which has no "
                            f"coordinates: {trimmed}",
                            mesh_file=str(file_path),
                        )
                    panel.append(node_id_map[int(n)])
                while len(panel) < 4:
                    panel.append(-1)
                panels.append(panel[:4])
            elif self._ELEM_START_RE.match(trimmed):
                raise MeshError(
                    f"Cannot read the element line: {trimmed}",
                    mesh_file=str(file_path),
                )

        if not vertices:
            raise MeshError(
                "No vertices found in AQWA deck file",
                mesh_file=str(file_path),
            )

        if not panels:
            raise MeshError(
                "No QPPL/TPPL elements found in AQWA deck file",
                mesh_file=str(file_path),
            )

        logger.info(
            f"Parsed AQWA deck: {len(vertices)} vertices, {len(panels)} panels"
        )

        return PanelMesh(
            vertices=np.array(vertices, dtype=np.float64),
            panels=np.array(panels, dtype=np.int32),
            format_origin=MeshFormat.DAT,
            name=file_path.stem,
        )

    def _parse_vertex_line(
        self,
        trimmed: str,
        vertices: List[List[float]],
        node_id_map: dict,
    ) -> None:
        """Parse a single AQWA NOD5 vertex line.

        Handles FORTRAN fixed-format where coordinates may touch
        (e.g. ``149.10987-18.016252``).
        """
        parts = trimmed.split()
        if len(parts) < 3:
            return

        try:
            seq_num = int(parts[1])
        except (ValueError, IndexError):
            return

        # Join everything after STRC_ID and SEQ_NUM as coordinate string
        # (handles both space-separated and touching numbers)
        coord_str = trimmed
        # Strip the first two integer fields
        for _ in range(2):
            coord_str = coord_str.lstrip()
            idx = 0
            while idx < len(coord_str) and (
                coord_str[idx].isdigit() or coord_str[idx] in "+-"
            ):
                idx += 1
            coord_str = coord_str[idx:]

        nums = self._FLOAT_RE.findall(coord_str)
        if len(nums) != 3 or self._FLOAT_RE.sub("", coord_str).strip():
            raise MeshError(f"Invalid coordinates for node {seq_num}")
        point = [float(x.upper().replace("D", "E")) for x in nums]
        if not np.isfinite(point).all():
            raise MeshError(f"Non-finite coordinates for node {seq_num}")
        node_id_map[seq_num] = len(vertices)
        vertices.append(point)

    def write(self, mesh: PanelMesh, file_path: Path) -> Path:
        """Write finite triangle or quad coordinates in metres for Nemoh.

        Args:
            mesh: Metric mesh or GDF with positive ULEN and recognised GRAV.
            file_path: Output file path.

        Returns:
            Path to written file.
        """
        file_path = Path(file_path)

        logger.info(f"Writing DAT file: {file_path}")

        if mesh.format_origin is MeshFormat.GDF or mesh.symmetry_plane not in (None, "y"):
            mesh = _expanded_mesh_in_metres(mesh)
        elif reason := self._unusable_reason(mesh):
            raise MeshError(reason)
        with open(file_path, 'w') as f:
            f.write(f"2 {int(mesh.symmetry_plane == 'y')}\n")
            for number, (x, y, z) in enumerate(mesh.vertices, 1):
                f.write(f"{number} {x} {y} {z}\n")
            f.write("0 0 0 0\n")
            for panel in mesh.panels:
                indices = [int(idx) + 1 for idx in panel if idx >= 0]
                if len(indices) == 3:
                    indices.append(indices[-1])
                f.write(" ".join(map(str, indices)) + "\n")
            f.write("0 0 0 0\n")

        return file_path
