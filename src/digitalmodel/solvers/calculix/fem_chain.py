#!/usr/bin/env python3
# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""
ABOUTME: End-to-end FEM analysis chain — geometry creation via gmsh, INP export,
CalculiX solve, and result extraction in a single pipeline call.
"""

import numbers
import shutil
import subprocess
import tempfile
from pathlib import Path
from typing import Optional

import numpy as np

from digitalmodel.common.validate import positive

from .inp_writer import ELEMENT_TYPE_MAP, INPWriter
from .result_parser import CalculiXResultParser


# Gmsh puts the last two mid-edge nodes of a 10-node tetrahedron on corner
# pairs (2, 3) and (1, 3), zero-based (Gmsh reference manual, "Node ordering",
# Tetrahedron10). CalculiX C3D10 wants (1, 3) then (2, 3) (CalculiX 2.24
# manual, section 6.2.7 and Fig. 63). INPWriter copies connectivity unchanged,
# so the swap is made at extraction, as in ``digitalmodel.cad.bracket_sweep``.
GMSH_TET10_TO_C3D10 = [0, 1, 2, 3, 4, 5, 6, 7, 9, 8]


def _element_order(order) -> int:
    """Accept the integer 1 (linear) or 2 (quadratic) tetrahedron order."""
    if isinstance(order, bool) or not isinstance(order, numbers.Integral) or order not in (1, 2):
        raise ValueError(f"Expected element order 1 or 2, got {order!r}")
    return int(order)


def is_calculix_available() -> bool:
    """Check whether the CalculiX solver (ccx) is on PATH."""
    return shutil.which("ccx") is not None


class FEMChain:
    """
    Orchestrate: gmsh geometry -> INP file -> ccx solve -> result extraction.

    For validation, use ``run_plate_validation`` which sets up the classic
    plate-with-hole stress concentration problem.
    """

    JOB_NAME = "fem_analysis"

    def __init__(self, work_dir: Optional[Path] = None):
        if work_dir is None:
            work_dir = Path(tempfile.mkdtemp(prefix="calculix_"))
        self.work_dir = Path(work_dir)
        self.work_dir.mkdir(parents=True, exist_ok=True)

        self._nodes: Optional[np.ndarray] = None
        self._elements: Optional[dict] = None
        self._node_sets: dict[str, list[int]] = {}
        self._element_sets: dict[str, list[int]] = {}
        self._inp_path: Optional[Path] = None
        self._hole_radius: float | None = None

    # ------------------------------------------------------------------
    # Geometry creation
    # ------------------------------------------------------------------

    def set_mesh(self, nodes, elements: dict, *, node_sets=None, element_sets=None):
        """Accept a geometry-provider mesh with dense zero-based indices.

        Coordinates use the caller's consistent length unit. External gmsh tags
        must be remapped by the geometry provider, not decremented blindly.
        Installing a new mesh invalidates any previously generated input deck.
        """
        nodes = np.asarray(nodes, dtype=float)
        if nodes.ndim != 2 or nodes.shape[1] != 3 or not len(nodes) or not np.isfinite(nodes).all():
            raise ValueError("Nodes require a nonempty finite (n, 3) array")
        copied = {}
        for name, data in elements.items():
            if name not in ELEMENT_TYPE_MAP:
                raise ValueError(f"Unsupported mesh element type: {name}")
            conn = np.asarray(data["connectivity"])
            width = int(name.split()[-1])
            if (conn.ndim != 2 or conn.shape[1] != width or not len(conn)
                    or not np.issubdtype(conn.dtype, np.integer)
                    or (conn < 0).any() or (conn >= len(nodes)).any()):
                raise ValueError("Invalid zero-based element connectivity")
            copied[name] = {**data, "connectivity": conn.copy()}
        if not copied:
            raise ValueError("At least one element is required")
        total = sum(len(data["connectivity"]) for data in copied.values())
        for sets, limit in ((node_sets or {}, len(nodes)), (element_sets or {}, total)):
            for ids in sets.values():
                if any(not isinstance(i, (int, np.integer)) or isinstance(i, bool)
                       or i < 0 or i >= limit for i in ids):
                    raise ValueError("Mesh set index is outside the mesh")
        self._nodes, self._elements = nodes.copy(), copied
        self._node_sets = {k: list(v) for k, v in (node_sets or {}).items()}
        self._element_sets = {k: list(v) for k, v in (element_sets or {}).items()}
        self._inp_path = None
        self._hole_radius = None

    def create_plate_with_hole(
        self,
        plate_w: float,
        plate_h: float,
        hole_r: float,
        thickness: float,
        element_size: float,
        *,
        rim_size_mm: float | None = None,
        element_order: int = 1,
    ) -> dict:
        """
        Create a 3D plate-with-hole geometry via gmsh and mesh it.

        Uses quarter-symmetry: only the first quadrant is modelled, with
        symmetry boundary conditions on x=0 and y=0 faces.

        ``rim_size_mm`` is the mesh size next to the hole (the Threshold
        field's SizeMin). None keeps the original r/8.

        ``element_order`` 1 gives C3D4 tetrahedra; 2 gives C3D10, with the
        mid-edge nodes placed on the geometry (Gmsh ``setOrder(2)``).

        Returns dict with mesh statistics.
        """
        element_order = _element_order(element_order)
        try:
            import gmsh
        except (ImportError, OSError) as exc:
            raise ImportError("gmsh required for geometry creation") from exc

        gmsh.initialize()
        gmsh.option.setNumber("General.Terminal", 0)

        try:
            gmsh.clear()
            gmsh.model.add("plate_with_hole")

            hw = plate_w / 2.0
            hh = plate_h / 2.0

            # Quarter plate as a box, then subtract quarter cylinder
            plate = gmsh.model.occ.addBox(0, 0, 0, hw, hh, thickness)
            cyl = gmsh.model.occ.addCylinder(
                0, 0, -thickness, 0, 0, 3 * thickness, hole_r,
            )
            gmsh.model.occ.cut([(3, plate)], [(3, cyl)])
            gmsh.model.occ.synchronize()

            gmsh.model.mesh.setSize(gmsh.model.getEntities(0), element_size)
            # Refine near hole
            gmsh.model.mesh.field.add("Distance", 1)
            gmsh.model.mesh.field.setNumbers(
                1, "CurvesList",
                [t for d, t in gmsh.model.getEntities(1)],
            )
            gmsh.model.mesh.field.add("Threshold", 2)
            gmsh.model.mesh.field.setNumber(2, "InField", 1)
            gmsh.model.mesh.field.setNumber(
                2, "SizeMin", hole_r / 8 if rim_size_mm is None else rim_size_mm,
            )
            gmsh.model.mesh.field.setNumber(2, "SizeMax", element_size)
            gmsh.model.mesh.field.setNumber(2, "DistMin", hole_r * 0.2)
            gmsh.model.mesh.field.setNumber(2, "DistMax", hole_r * 5)
            gmsh.model.mesh.field.setAsBackgroundMesh(2)

            gmsh.option.setNumber("Mesh.Algorithm3D", 1)
            gmsh.model.mesh.generate(3)
            if element_order == 2:
                gmsh.model.mesh.setOrder(2)

            self._extract_gmsh_data(gmsh)
            self._identify_plate_sets(gmsh, hw, hh, thickness, hole_r)

            stats = {
                "n_nodes": len(self._nodes),
                "n_elements": sum(
                    len(e["connectivity"]) for e in self._elements.values()
                ),
            }

        finally:
            gmsh.finalize()

        self._hole_radius = hole_r
        return stats

    # ------------------------------------------------------------------
    # Analysis setup
    # ------------------------------------------------------------------

    def setup_analysis(
        self,
        material: dict,
        loads: list,
        boundary_conditions: list,
        *,
        shell_sections: list | None = None,
        step: dict | None = None,
    ) -> Path:
        """Write the INP file from current mesh and analysis parameters."""
        if self._nodes is None:
            raise RuntimeError("No mesh data — call set_mesh or create_plate_with_hole first")

        writer = INPWriter(self._nodes, self._elements)
        writer.add_material(material["name"], material["E"], material["nu"])
        if "plastic_rows" in material:
            writer.add_plasticity(material["name"], material["plastic_rows"])
        for section in shell_sections or []:
            writer.add_shell_section(**section)

        for name, ids in self._node_sets.items():
            writer.add_node_set(name, ids)
        for name, ids in self._element_sets.items():
            writer.add_element_set(name, ids)

        writer.add_step(**(step or {}))

        for bc in boundary_conditions:
            nset = bc["node_set"]
            if bc["dof_start"] > bc["dof_end"]:
                raise ValueError("dof_start cannot exceed dof_end")
            for dof in range(bc["dof_start"], bc["dof_end"] + 1):
                writer.add_boundary_condition(nset, dof, bc.get("value", 0.0))

        for ld in loads:
            if ld["type"].lower() == "pressure":
                writer.add_pressure(ld["element_set"], ld["magnitude"], ld.get("face", "P"))
                continue
            if ld["type"].lower() == "hydrostatic":
                writer.add_hydrostatic_pressure(**{k: v for k, v in ld.items() if k != "type"})
                continue
            direction = ld.get("direction")
            if "dof" in ld:
                dof = ld["dof"]
                if (isinstance(dof, bool) or not isinstance(dof, numbers.Integral)
                        or not 1 <= dof <= 3):
                    raise ValueError("Concentrated force dof must be 1, 2 or 3")
                axis = tuple(int(i == dof) for i in (1, 2, 3))
                if direction is not None and tuple(direction) != axis:
                    raise ValueError("Load direction conflicts with dof")
                direction = axis
            writer.add_load(
                ld["node_set"], ld["type"], ld["magnitude"], direction,
            )

        self._inp_path = writer.write(
            self.work_dir / f"{self.JOB_NAME}.inp"
        )
        return self._inp_path

    # ------------------------------------------------------------------
    # Solve
    # ------------------------------------------------------------------

    def solve(self, n_threads: int = 1) -> dict:
        """Run ccx solver. Returns dict with 'success' and 'message'.

        Domain (issue 3040): ``n_threads`` is a Python or NumPy integer >= 1,
        checked before launch. Booleans, floats (even 2.0), text, NaN, masked,
        complex, Decimal and time values are refused, not passed to ccx.

        ``ccx`` is resolved on the parent's ``PATH`` to an absolute path before
        launch. The child gets only ``OMP_NUM_THREADS``; no inherited variable
        (``PATH``, ``LD_PRELOAD``, ``LD_LIBRARY_PATH``) reaches it.
        """
        positive("FEMChain.solve n_threads", n_threads)  # bool, text, NaN, complex
        if not isinstance(n_threads, numbers.Integral):
            raise TypeError(f"n_threads must be an integer count, got {n_threads!r}")
        n_threads = int(n_threads)
        ccx = shutil.which("ccx")
        if ccx is None:
            raise RuntimeError("CalculiX (ccx) not found in PATH")
        if self._inp_path is None:
            raise RuntimeError("No INP file — call setup_analysis first")

        job = self._inp_path.stem

        result = subprocess.run(
            [str(Path(ccx).absolute()), "-i", job],
            cwd=str(self.work_dir),
            capture_output=True,
            text=True,
            timeout=300,
            env={"OMP_NUM_THREADS": str(n_threads)},
        )

        return {
            "success": result.returncode == 0,
            "message": result.stdout[-500:] if result.stdout else "",
            "stderr": result.stderr[-500:] if result.stderr else "",
        }

    # ------------------------------------------------------------------
    # Results
    # ------------------------------------------------------------------

    def extract_results(self) -> dict:
        """Parse solver results and return summary.

        Status parse errors are explicit and leave FRD/DAT results available.
        An unreadable history supplies no convergence or collapse conclusion.
        """
        parser = CalculiXResultParser(self.JOB_NAME, self.work_dir)
        frd = parser.parse_frd_file()
        max_vm = parser.get_max_von_mises() if frd["stresses"] else None
        max_disp = parser.get_max_displacement() if frd["displacements"] else None
        max_sxx = parser.get_max_stress_component("sxx") if frd["stresses"] else None

        # Find max stress near hole (exclude load/BC application nodes)
        hole_sxx = self._max_stress_near_hole(parser)

        status = None
        if (self.work_dir / f"{self.JOB_NAME}.sta").exists():
            try:
                status = {"parse_status": "OK", **parser.parse_sta_file()}
            except ValueError as exc:
                status = {"parse_status": "ERROR", "error": str(exc),
                          "collapse_status": "NOT_EVALUATED"}

        return {
            "fields": frd,
            "status": status,
            "dat": parser.parse_dat_file() if (self.work_dir / f"{self.JOB_NAME}.dat").exists() else None,
            "max_von_mises": max_vm,
            "max_sxx": max_sxx,
            "hole_sxx": hole_sxx,
            "max_displacement": max_disp,
            "n_disp_nodes": len(frd["displacements"]),
            "n_stress_nodes": len(frd["stresses"]),
        }

    def _max_stress_near_hole(self, parser: CalculiXResultParser) -> float | None:
        """Find max σ_xx near the hole, excluding boundary/load regions."""
        if self._nodes is None or self._hole_radius is None or not parser._stresses:
            return None
        max_sxx = None
        loaded = set(self._node_sets.get("LOAD", ()))
        hole_r = self._hole_radius
        search_r = hole_r * 3.0
        for node_id, stress in parser._stresses.items():
            # node_id is 1-based; nodes array is 0-based
            idx = node_id - 1
            if idx < 0 or idx >= len(self._nodes):
                continue
            x, y, z = self._nodes[idx]
            dist = (x * x + y * y) ** 0.5
            if idx not in loaded and dist < search_r:
                value = abs(stress["sxx"])
                max_sxx = value if max_sxx is None else max(max_sxx, value)
        return max_sxx

    # ------------------------------------------------------------------
    # Validation shortcut
    # ------------------------------------------------------------------

    def run_plate_validation(
        self, sigma_applied: float = 100.0, *, side_mm: float = 200.0,
        rim_size_mm: float | None = None,
        element_order: int = 1,
    ) -> dict:
        """
        Full chain: plate with hole -> mesh -> solve -> Kt.

        Uses quarter-symmetry and equal nodal forces on the x = W/2 face.
        The comparison is Kirsch's infinite-plate Kt = 3.0, referred to
        gross-section stress (the applied far-field stress):
        https://doc.comsol.com/6.3/doc/com.comsol.help.models.sme.kirsch_plate/kirsch_plate.html
        Net-section Kt = gross-section Kt * (W - d)/W, where d = 2 * hole_r.
        At W/d = 10 the finite-width strip correction is small but nonzero;
        the existing 5% test criterion is retained, without applying a correction.
        ``rim_size_mm`` sets the mesh size at the hole (default r/8 = 1.25 mm);
        it must be positive and no larger than the 8 mm global size.
        ``element_order`` is 1 (C3D4, the default) or 2 (C3D10). The far-edge
        load stays as equal nodal forces for both orders; on C3D10 this is not
        the consistent nodal load of a uniform traction, an assumption confined
        to the x = W/2 edge, 9 hole radii from the rim (Saint-Venant).
        """
        element_order = _element_order(element_order)
        hole_r = 10.0
        if not np.isfinite(side_mm) or side_mm <= 2 * hole_r:
            raise ValueError("Square side must exceed the hole diameter")
        if not np.isfinite(sigma_applied) or sigma_applied <= 0:
            raise ValueError("Expected positive uniaxial tension in MPa")
        plate_w = plate_h = side_mm
        thickness = 1.0
        element_size = 8.0
        if rim_size_mm is not None and not (
            np.isfinite(rim_size_mm) and 0 < rim_size_mm <= element_size
        ):
            raise ValueError("Expected a rim mesh size in (0, 8] mm")

        stats = self.create_plate_with_hole(
            plate_w, plate_h, hole_r, thickness, element_size,
            rim_size_mm=rim_size_mm, element_order=element_order,
        )

        # Equal nodal forces on the x = W/2 face of the quarter model
        # Far edge spans y=0..plate_h/2, total force = σ × t × (H/2)
        n_load = len(self._node_sets.get("LOAD", [1]))
        force_per_node = sigma_applied * thickness * (plate_h / 2.0) / n_load
        self.setup_analysis(
            material={"name": "STEEL", "E": 210000.0, "nu": 0.3},
            loads=[{
                "type": "cload",
                "node_set": "LOAD",
                "dof": 1,
                "magnitude": force_per_node,
                "direction": (1, 0, 0),
            }],
            boundary_conditions=[
                {"node_set": "SYM_X", "dof_start": 1, "dof_end": 1},
                {"node_set": "SYM_Y", "dof_start": 2, "dof_end": 2},
                {"node_set": "FIX_Z", "dof_start": 3, "dof_end": 3},
            ],
        )

        status = self.solve()
        if not status["success"]:
            raise RuntimeError(f"ccx failed: {status['stderr']}")

        results = self.extract_results()
        # Kt = max σ_xx near hole / σ_applied
        # Excludes boundary/load nodes where stress singularities occur
        if results["hole_sxx"] is None or not np.isfinite(results["hole_sxx"]):
            raise ValueError("Missing hole stress")
        kt = results["hole_sxx"] / sigma_applied

        return {
            **results,
            **stats,
            "sigma_applied": sigma_applied,
            "kt": kt,
        }

    # ------------------------------------------------------------------
    # Internal helpers
    # ------------------------------------------------------------------

    def _extract_gmsh_data(self, gmsh_module):
        """Install a volume mesh only after validating its one-based node tags."""
        node_tags, node_coords, _ = gmsh_module.model.mesh.getNodes()
        if not np.array_equal(node_tags, np.arange(1, len(node_tags) + 1)):
            raise ValueError("Gmsh node tags must be exactly 1..N in coordinate order")
        nodes = node_coords.reshape(-1, 3)

        elements = {}
        for etype in gmsh_module.model.mesh.getElementTypes(dim=3):
            etags, enodes = gmsh_module.model.mesh.getElementsByType(etype)
            props = gmsh_module.model.mesh.getElementProperties(etype)
            name, dim, npn = props[0], props[1], props[3]
            if not np.isin(enodes, node_tags).all():
                raise ValueError("Element connectivity references an absent node")
            conn = enodes.reshape(-1, npn)
            if name == "Tetrahedron 10":
                conn = conn[:, GMSH_TET10_TO_C3D10]
            elements[name] = {
                "connectivity": conn - 1,  # 0-based
                "dimension": dim,
            }
        if not elements or not any(len(e["connectivity"]) for e in elements.values()):
            raise ValueError("Gmsh mesh must contain volume elements")
        self.set_mesh(nodes, elements)

    def _identify_plate_sets(self, gmsh_module, hw, hh, thickness, hole_r):
        """Identify node sets for boundary conditions on the plate model."""
        tol = 1e-6
        nodes = self._nodes

        sym_x = [i for i, n in enumerate(nodes) if abs(n[0]) < tol]
        sym_y = [i for i, n in enumerate(nodes) if abs(n[1]) < tol]
        fix_z = [i for i, n in enumerate(nodes) if abs(n[2]) < tol]
        load_nodes = [
            i for i, n in enumerate(nodes) if abs(n[0] - hw) < tol
        ]

        self._node_sets["SYM_X"] = sym_x
        self._node_sets["SYM_Y"] = sym_y
        self._node_sets["FIX_Z"] = fix_z
        self._node_sets["LOAD"] = load_nodes
        self._node_sets["FIX"] = sym_x  # alias for generic BC tests
