"""WAMIT GDF mesh format handler.

GDF (Geometry Definition Format) is used by WAMIT for defining panel meshes.
File structure:
- Line 1: Header comment (optional, starting with #)
- Line 2: ULEN GRAV (unit length and gravity)
- Line 3: ISX ISY (symmetry flags: ISX=1 for the plane x=0, ISY=1 for y=0)
- Line 4: NPAN (number of panels)
- Following lines: 4 vertices per panel (X Y Z for each)
"""

from pathlib import Path
from typing import List

import numpy as np
from loguru import logger

from digitalmodel.common.validate import finite, in_range, positive

from .mesh_handler import BaseMeshHandler
from ..core.exceptions import MeshError
from ..models import PanelMesh, MeshFormat


class GDFHandler(BaseMeshHandler):
    """Handler for WAMIT GDF mesh format."""

    @property
    def format_name(self) -> str:
        """Return format name."""
        return "GDF"

    @property
    def supported_extensions(self) -> List[str]:
        """Return supported file extensions."""
        return [".gdf", ".GDF"]

    def read(self, file_path: Path) -> PanelMesh:
        """Read GDF mesh file.

        Args:
            file_path: Path to GDF file.

        Returns:
            PanelMesh containing the mesh data.

        Raises:
            MeshError: If file not found or parsing fails.
        """
        file_path = Path(file_path)
        if not file_path.exists():
            raise MeshError(f"File not found: {file_path}", mesh_file=str(file_path))

        logger.info(f"Reading GDF file: {file_path}")

        with open(file_path, 'r') as f:
            lines = f.readlines()

        return self._parse_gdf(lines, file_path)

    def _parse_gdf(self, lines: List[str], file_path: Path) -> PanelMesh:
        """Parse GDF file content.

        Args:
            lines: GDF text with positive ULEN and GRAV, binary symmetry flags,
                a positive panel count and twelve finite real coordinates per panel.
                Each panel starts on a new line. Its final line may contain comments.
            file_path: Path for error reporting.

        Returns:
            PanelMesh with parsed data.

        Raises:
            MeshError: If parsing fails.
        """
        line_idx = 0

        # Line 1 is always a title/header line in GDF format.
        # Skip it plus any additional comment lines starting with #.
        if line_idx < len(lines):
            line_idx += 1  # skip title line
        while line_idx < len(lines) and lines[line_idx].strip().startswith('#'):
            line_idx += 1

        if line_idx >= len(lines):
            raise MeshError(
                "Invalid GDF file: no data after header",
                mesh_file=str(file_path)
            )

        def fail(message: str, index: int) -> MeshError:
            return MeshError(f"{message} (line {index + 1})", mesh_file=str(file_path))

        def record(name: str, convert) -> tuple:
            """Two leading values of the current header line."""
            try:
                first, second = lines[line_idx].split()[:2]
                if "_" in first or "_" in second:
                    raise ValueError("invalid numeric field")
                return convert(first), convert(second)
            except (IndexError, ValueError) as e:
                raise fail(f"Invalid {name} line", line_idx) from e

        # WAMIT v7 User Manual, 6.1: ULEN makes the output nondimensional. It
        # does not scale the vertices, which are read as metres.
        units = record("ULEN GRAV", float)
        try:
            positive("ULEN", units[0])
            positive("GRAV", units[1])
        except ValueError:
            raise fail(f"ULEN and GRAV must be finite and positive, got {units}", line_idx)
        line_idx += 1

        isx, isy = record("ISX ISY", int)
        try:
            in_range("ISX", isx, 0, 1)
            in_range("ISY", isy, 0, 1)
        except ValueError:
            raise fail(f"ISX and ISY must be 0 or 1, got {isx} {isy}", line_idx)
        line_idx += 1

        # WAMIT v7.4 User Manual, 6.1: ISX and ISY declare x = 0 and y = 0 as
        # symmetry planes. The label names the mirrored axes, as read by
        # mesh_orientation, curvature_screen and write().
        symmetry_plane = ("x" if isx else "") + ("y" if isy else "") or None

        # Read number of panels (line 4)
        try:
            count = lines[line_idx].split()[0]
            if "_" in count:
                raise ValueError("invalid panel count")
            npan = int(count)
            positive("NPAN", npan)
            line_idx += 1
        except (IndexError, ValueError) as e:
            raise fail("Invalid panel count line", line_idx) from e

        vertices = []
        vertex_map = {}
        corners = []
        coordinates = []
        for index in range(line_idx, len(lines)):
            fields = lines[index].split()
            if not fields:
                continue
            if len(corners) == 4 * npan:
                raise fail(f"Data after the declared {npan} panels", index)
            if len(coordinates) % 3 == 0:
                vertex_start = index
            # WAMIT 7.4 §§4.10 and 6.1 use one free-format READ per panel.
            # Anything after the twelfth coordinate on this record is ignored.
            for field in fields[:12 - len(coordinates)]:
                try:
                    if "_" in field:
                        raise ValueError("invalid coordinate")
                    coordinates.append(finite("vertex", float(field)))
                except ValueError as e:
                    prefix = "" if corners else "No valid panels: "
                    raise fail(f"{prefix}Invalid vertex {field!r}", index) from e
            if len(coordinates) == 12:
                for start in range(0, 12, 3):
                    vertex = tuple(coordinates[start:start + 3])
                    if vertex not in vertex_map:
                        vertex_map[vertex] = len(vertices)
                        vertices.append(vertex)
                    corners.append(vertex_map[vertex])
                coordinates.clear()
        if coordinates:
            raise fail("Incomplete vertex data for panel", vertex_start)
        if len(corners) != 4 * npan:
            raise MeshError(
                f"GDF file declares {npan} panels but holds {len(corners)} vertices",
                mesh_file=str(file_path),
            )
        panels = [corners[i:i + 4] for i in range(0, len(corners), 4)]

        if not vertices or not panels:
            raise MeshError(
                "No valid panels found in GDF file",
                mesh_file=str(file_path)
            )

        logger.info(f"Parsed GDF: {len(vertices)} vertices, {len(panels)} panels")

        return PanelMesh(
            vertices=np.array(vertices, dtype=np.float64),
            panels=np.array(panels, dtype=np.int32),
            symmetry_plane=symmetry_plane,
            format_origin=MeshFormat.GDF,
            name=file_path.stem,
        )

    def write(self, mesh: PanelMesh, file_path: Path) -> Path:
        """Write mesh to GDF format.

        Args:
            mesh: PanelMesh to write.
            file_path: Output file path.

        Returns:
            Path to written file.
        """
        file_path = Path(file_path)

        logger.info(f"Writing GDF file: {file_path}")

        # Determine symmetry flags from mesh
        isx, isy = 0, 0
        if mesh.symmetry_plane:
            if 'x' in mesh.symmetry_plane.lower():
                isx = 1
            if 'y' in mesh.symmetry_plane.lower():
                isy = 1

        with open(file_path, 'w') as f:
            # Header comment
            f.write("# GDF file generated by BEMRosetta module\n")

            # ULEN (unit length) and GRAV (gravity)
            f.write("1.0  9.81\n")

            # Symmetry flags
            f.write(f"{isx}  {isy}\n")

            # Filter out degenerate panels (no valid vertices)
            valid_panels = []
            for panel in mesh.panels:
                vi = [idx for idx in panel if idx >= 0]
                if len(vi) >= 3:
                    valid_panels.append(vi)

            # Number of panels
            f.write(f"{len(valid_panels)}\n")

            # Panel vertices (4 per panel)
            for valid_indices in valid_panels:
                for i in range(4):
                    if i < len(valid_indices):
                        v = mesh.vertices[valid_indices[i]]
                    else:
                        # Repeat last vertex for triangles
                        v = mesh.vertices[valid_indices[-1]]
                    f.write(f"{v[0]:.6f}  {v[1]:.6f}  {v[2]:.6f}\n")

        return file_path
