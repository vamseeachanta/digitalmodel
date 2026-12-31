# ABOUTME: Parametric hull generator for CFD and hydrostatics: Wigley (analytic) and KCS
# ABOUTME: (workshop grid) scaled to L, B, T; watertight binary STL, offsets table, hydrostatics
"""
Parametric hull generator (job PRO-04).

One entry point, :func:`generate_hull`, returns a closed, consistently oriented triangle
mesh for a named hull form scaled to the requested length between perpendiculars ``L``,
beam ``B`` and draught ``T``. The mesh can be written as a binary STL, sampled into an
offsets table and passed to the existing hydrostatics adapter
(:mod:`digitalmodel.naval_architecture.mesh_hydrostatics`).

This module builds on, and does not duplicate, the geometry already in the repository:

* Wigley: :func:`digitalmodel.naval_architecture.hull_fixtures.wigley_mesh`.
* KCS: :func:`digitalmodel.naval_architecture.kcs_geometry.build_kcs_model_surface`
  (the Gothenburg 2000 / Tokyo 2005 workshop's structured surface grid, committed under
  ``docs/api/cfd/cases/kcs_resistance/geometry/``).
* Watertightness and hydrostatics: :class:`~.mesh_validation.TriMesh` (which refuses an
  open, non-manifold or inconsistently oriented mesh) and
  :func:`~.mesh_hydrostatics.compute_hydrostatics`.

Forms
-----
``wigley``
    Analytic parabolic hull, ``y = (B/2)(1 - (2x/L)^2)(1 - (zeta/T)^2)`` with ``x`` from
    midships and ``zeta`` the depth below the waterline. Exact hydrostatics:
    ``V = (4/9) L B T`` (``C_B = 4/9``), ``A_WP = (2/3) L B`` (``C_WP = 2/3``), LCB at
    midships. Source: Wigley, W.C.S., "A comparison of experiment and calculated
    wave-profiles and wave-resistances for a form having parabolic waterlines",
    Proc. Royal Society A 144 (1934) 144-159; the same equation is the ITTC cooperative
    test hull (Kajitani et al., 1983).

``kcs``
    KRISO Container Ship, from the workshop structured surface grid (bare hull, no
    rudder). Published particulars (full scale): ``Lpp = 230.0 m``, ``B = 32.2 m``,
    ``T = 10.8 m``, ``V = 52 030 m^3``, ``C_B = 0.6505``, ``LCB = -1.48 % Lpp`` (aft of
    midships). Sources: Tokyo 2015 CFD workshop KCS page
    (https://t2015.nmri.go.jp/kcs_gc.html) for ``C_B = 0.6505``; SIMMAN 2008 KCS geometry
    page (http://www.simman2008.dk/KCS/kcs_geometry.htm) for volume and LCB. The
    ``L, B, T`` inputs scale the grid affinely, which preserves ``C_B``, ``C_WP`` and LCB
    as a fraction of ``Lpp``.

Forms left out
--------------
``series_60``
    Not generated. The parent-form offsets are in Todd, F.H., "Series 60 - Methodical
    experiments with models of single-screw merchant ships", DTMB Report 1712 (1963),
    Table 3 (C_B = 0.60). The report could not be read when this module was written
    (its host was outside the session's network policy) and no offsets table is
    committed in the repository (see
    ``docs/domains/hull_library/public-benchmark-hull-sources.yaml``, row S7). Offsets
    are not reconstructed from memory or from unverified third-party transcriptions.

Block coefficient
-----------------
Neither available form admits a free ``C_B``: the Wigley value is fixed at 4/9 by the
equation and the KCS value is fixed by the published hull. A ``block_coefficient``
argument is accepted only as a consistency check and is refused if it disagrees with the
form's value by more than :data:`CB_TOLERANCE`.

Frame
-----
Canonical frame of the hydrostatics adapter: metres, x forward, y to port, z up, keel at
``z = 0``, midships (half-way between the perpendiculars) at ``x = 0``. The design
waterline is ``z = T``. Offsets tables report x from the aft perpendicular.
"""

from __future__ import annotations

import csv
import functools
import struct
from dataclasses import dataclass, field
from pathlib import Path
from typing import Optional

import numpy as np

from .hull_fixtures import wigley_mesh
from .mesh_hydrostatics import TriMesh, compute_hydrostatics

__all__ = [
    "CB_TOLERANCE",
    "FORMS",
    "FormInfo",
    "GeneratedHull",
    "OffsetsTable",
    "RESOLUTIONS",
    "UNAVAILABLE_FORMS",
    "edge_use_counts",
    "generate_hull",
    "read_binary_stl",
    "reference_hydrostatics",
]

#: Largest accepted difference between a requested and the form's block coefficient.
CB_TOLERANCE = 5e-4

#: Wigley parametric grid per named resolution: (nx, nz, n_topside), cosine spacing.
RESOLUTIONS = {
    "coarse": (40, 12, 2),
    "medium": (80, 24, 3),
    "fine": (160, 48, 4),
}


@dataclass(frozen=True)
class FormInfo:
    """Description of one hull form: what it accepts and where its definition comes from."""

    name: str
    block_coefficient: float
    resolution_selectable: bool
    source: str


FORMS: dict[str, FormInfo] = {
    "wigley": FormInfo(
        name="wigley",
        block_coefficient=4.0 / 9.0,
        resolution_selectable=True,
        source=(
            "Wigley (1934), Proc. R. Soc. A 144, 144-159; ITTC cooperative test hull. "
            "y = (B/2)(1-(2x/L)^2)(1-(zeta/T)^2)."
        ),
    ),
    "kcs": FormInfo(
        name="kcs",
        block_coefficient=0.6505,
        resolution_selectable=False,
        source=(
            "Gothenburg 2000 / Tokyo 2005 workshop structured surface grid (kcs_bow2.dat, "
            "kcs_stn2.dat); particulars from https://t2015.nmri.go.jp/kcs_gc.html and "
            "http://www.simman2008.dk/KCS/kcs_geometry.htm."
        ),
    ),
}

#: Forms named by the job but not generated, with the missing evidence.
UNAVAILABLE_FORMS: dict[str, str] = {
    "series_60": (
        "Series 60 is not generated: the parent offsets (Todd 1963, DTMB Report 1712, "
        "Table 3) were not readable from this environment and no verified offsets table "
        "is committed; offsets are not reconstructed from unverified transcriptions."
    ),
}

# KCS published full-scale particulars (SIMMAN 2008 page; C_B from Tokyo 2015).
_KCS_PUBLISHED = {
    "lpp": 230.0,
    "beam": 32.2,
    "draft": 10.8,
    "volume": 52030.0,
    "cb": 0.6505,
    "lcb_pct_lpp": -1.48,
}


# --------------------------------------------------------------------------- #
#  Result containers
# --------------------------------------------------------------------------- #


@dataclass(frozen=True)
class OffsetsTable:
    """Half-breadths ``half_breadth[i, j]`` (m) at ``x_from_ap[i]`` and ``z[j]`` above keel.

    Sampled from the physical submerged sections of the generated mesh (so the table
    describes the STL, including its tessellation), up to the design waterline.
    """

    x_from_ap: np.ndarray
    z: np.ndarray
    half_breadth: np.ndarray

    def write_csv(self, path: Path | str) -> Path:
        out = Path(path)
        out.parent.mkdir(parents=True, exist_ok=True)
        with out.open("w", newline="", encoding="utf-8") as fh:
            w = csv.writer(fh)
            w.writerow(["x_from_ap_m"] + [f"z={z:.6f}m" for z in self.z])
            for x, row in zip(self.x_from_ap, self.half_breadth):
                w.writerow([f"{x:.6f}"] + [f"{y:.6f}" for y in row])
        return out


@dataclass(frozen=True)
class GeneratedHull:
    """A generated closed hull mesh in the canonical frame (see module docstring)."""

    form: str
    length: float
    beam: float
    draft: float
    vertices: np.ndarray
    faces: np.ndarray
    resolution: str
    source: str
    _mesh: list = field(default_factory=list, repr=False, compare=False)

    def __post_init__(self) -> None:
        # Own immutable buffers so aliases cannot change the geometry after validation.
        for name in ("vertices", "faces"):
            a = getattr(self, name)
            object.__setattr__(self, name, np.frombuffer(a.tobytes(), dtype=a.dtype).reshape(a.shape))

    @property
    def mesh(self) -> TriMesh:
        """Contract-checked mesh; construction raises if the mesh is not watertight."""
        if not self._mesh:
            self._mesh.append(
                TriMesh(self.vertices, self.faces, units="m", axes=("forward", "port", "up"))
            )
        return self._mesh[0]

    @property
    def n_triangles(self) -> int:
        return int(self.faces.shape[0])

    def hydrostatics(self) -> dict[str, float]:
        """Upright hydrostatics at the design draught from the mesh.

        ``lcb_m`` is positive forward of midships; ``lcb_pct_lpp`` is that distance as a
        percentage of the input ``L`` (the adapter's own LCB is a percentage of ``L_wl``,
        which differs from ``Lpp`` for KCS).
        """
        r = compute_hydrostatics(self.mesh, self.draft, x_midship=0.0, l_pp=self.length)
        lwl = float(r["L_wl"].value)
        lcb_m = float(r["LCB"].value) / 100.0 * lwl
        volume = float(r["V"].value)
        return {
            "volume": volume,
            "waterplane_area": float(r["A_WP"].value),
            "lcb_m": lcb_m,
            "lcb_pct_lpp": 100.0 * lcb_m / self.length,
            "block_coefficient": volume / (self.length * self.beam * self.draft),
            "waterplane_coefficient_lpp": float(r["A_WP"].value) / (self.length * self.beam),
            "wetted_surface": float(r["S"].value),
            "l_wl": lwl,
            "b_wl": float(r["B_wl"].value),
        }

    def offsets(self, n_stations: int = 21, n_waterlines: int = 11) -> OffsetsTable:
        """Offsets at ``n_stations`` equally spaced stations AP..FP and waterlines keel..T."""
        if n_stations < 2 or n_waterlines < 2:
            raise ValueError("offsets need at least 2 stations and 2 waterlines")
        x_ap = np.linspace(0.0, self.length, n_stations)
        z = np.linspace(0.0, self.draft, n_waterlines)
        lo = float(self.vertices[:, 0].min())
        hi = float(self.vertices[:, 0].max())
        # stations are clipped into the mesh x-extent (Wigley ends exactly at AP/FP)
        x_c = np.clip(x_ap - self.length / 2.0, lo, hi)
        r = compute_hydrostatics(
            self.mesh, self.draft, x_midship=0.0, l_pp=self.length,
            grid_stations=x_c.tolist(), grid_waterlines=z.tolist(),
        )
        return OffsetsTable(x_ap, z, np.asarray(r["half_breadth"].value, dtype=float))

    def write_stl(self, path: Path | str, solid_name: str = "hull") -> Path:
        """Binary STL in metres, canonical frame. The mesh is contract-checked first."""
        self.mesh  # refuse to write a mesh that is not watertight
        out = Path(path)
        out.parent.mkdir(parents=True, exist_ok=True)
        tri = self.vertices[self.faces]
        n = np.cross(tri[:, 1] - tri[:, 0], tri[:, 2] - tri[:, 0])
        n /= np.linalg.norm(n, axis=1, keepdims=True)
        header = (
            f"{self.form} L={self.length:g} B={self.beam:g} T={self.draft:g} {solid_name}"
        ).encode()[:80]
        rec = np.zeros(
            self.n_triangles,
            dtype=[("n", "<f4", 3), ("v", "<f4", (3, 3)), ("attr", "<u2")],
        )
        rec["n"] = n
        rec["v"] = tri
        with out.open("wb") as fh:
            fh.write(header.ljust(80, b"\0"))
            fh.write(struct.pack("<I", self.n_triangles))
            fh.write(rec.tobytes())
        return out


# --------------------------------------------------------------------------- #
#  Generation
# --------------------------------------------------------------------------- #


def _check_inputs(length: float, beam: float, draft: float) -> None:
    for name, value in (("length", length), ("beam", beam), ("draft", draft)):
        if not np.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be a positive finite number, got {value!r}")


@functools.lru_cache(maxsize=1)
def _kcs_unit_mesh() -> tuple[np.ndarray, np.ndarray, float, float, float]:
    """KCS mesh in the canonical frame at workshop model scale, plus (Lpp, B, T)."""
    from .kcs_geometry import KCS_MODEL_PARTICULARS, build_kcs_model_surface

    surface = build_kcs_model_surface()
    pts = np.asarray(surface.triangles, dtype=float).reshape(-1, 3)
    # The seams of the workshop grid close at exactly equal coordinates, so exact
    # de-duplication recovers the shared vertices.
    uniq, inv = np.unique(pts, axis=0, return_inverse=True)
    faces = inv.reshape(-1, 3).astype(np.int64)
    keel = -float(uniq[:, 2].min())
    # Workshop frame: X downstream (bow at -X), Y starboard, Z up from the waterline.
    # Negating X and Y is a rotation about z, so the outward orientation is preserved.
    v = np.column_stack([-uniq[:, 0], -uniq[:, 1], uniq[:, 2] + keel])
    lpp = float(KCS_MODEL_PARTICULARS["lpp"])
    beam = float(uniq[:, 1].max() - uniq[:, 1].min())
    v.setflags(write=False)
    faces.setflags(write=False)
    return v, faces, lpp, beam, keel


def generate_hull(
    form: str,
    length: float,
    beam: float,
    draft: float,
    *,
    block_coefficient: Optional[float] = None,
    resolution: str = "medium",
    depth: Optional[float] = None,
) -> GeneratedHull:
    """Generate a closed hull mesh of the named form with the given ``L``, ``B``, ``T`` (m).

    ``resolution`` selects the Wigley parametric grid (:data:`RESOLUTIONS`). The KCS
    surface resolution is the workshop grid's and cannot be changed (subdividing it adds
    triangles but no geometric information); a non-default value is refused.
    ``depth`` (Wigley only) is the height of the deck above the keel, default ``1.5 T``;
    the KCS hull ends at the grid's flat top waterline, scaled with ``T``.
    """
    key = form.lower().replace("-", "_").replace(" ", "_")
    if key in UNAVAILABLE_FORMS:
        raise NotImplementedError(UNAVAILABLE_FORMS[key])
    if key not in FORMS:
        raise ValueError(f"unknown hull form {form!r}; available: {sorted(FORMS)}")
    info = FORMS[key]
    _check_inputs(length, beam, draft)
    if block_coefficient is not None and (
        not np.isfinite(block_coefficient) or abs(block_coefficient - info.block_coefficient) > CB_TOLERANCE
    ):
        raise ValueError(
            f"the {key} form has a fixed block coefficient {info.block_coefficient:.4f}; "
            f"{block_coefficient!r} cannot be produced by scaling L, B and T"
        )
    if resolution not in RESOLUTIONS:
        raise ValueError(f"unknown resolution {resolution!r}; choose from {sorted(RESOLUTIONS)}")

    if key == "wigley":
        nx, nz, n_top = RESOLUTIONS[resolution]
        v, f = wigley_mesh(
            length, beam, draft, depth=depth, nx=nx, nz=nz, n_topside=n_top,
            spacing="cosine",
        )
        return GeneratedHull(key, float(length), float(beam), float(draft),
                             np.asarray(v, float), np.asarray(f, np.int64), resolution,
                             info.source)

    # kcs
    if resolution != "medium":
        raise ValueError("the KCS surface resolution is fixed by the workshop grid")
    if depth is not None:
        raise ValueError("depth is not an input for KCS; the grid ends at its top waterline")
    v0, f0, lpp0, beam0, draft0 = _kcs_unit_mesh()
    scale = np.array([length / lpp0, beam / beam0, draft / draft0])
    return GeneratedHull(key, float(length), float(beam), float(draft), v0 * scale,
                         f0.copy(), "workshop grid", info.source)


def reference_hydrostatics(form: str, length: float, beam: float, draft: float) -> dict:
    """Analytic (Wigley) or published (KCS) hydrostatics for the given ``L, B, T``.

    Only quantities with an analytic or published value are returned. The KCS
    waterplane area is not included: no published value was available to this module.
    """
    for name, value in (("length", length), ("beam", beam), ("draft", draft)):
        if not (np.isfinite(value) and value > 0.0):
            raise ValueError(f"{name} must be finite and > 0, got {value}")
    key = form.lower()
    if key == "wigley":
        return {
            "volume": (4.0 / 9.0) * length * beam * draft,
            "waterplane_area": (2.0 / 3.0) * length * beam,
            "lcb_pct_lpp": 0.0,
            "block_coefficient": 4.0 / 9.0,
        }
    if key == "kcs":
        p = _KCS_PUBLISHED
        return {
            # published V scaled affinely; equal to C_B L B T to the stated digits
            "volume": p["volume"] * (length / p["lpp"]) * (beam / p["beam"]) * (draft / p["draft"]),
            "lcb_pct_lpp": p["lcb_pct_lpp"],
            "block_coefficient": p["cb"],
        }
    raise ValueError(f"no reference hydrostatics for {form!r}")


# --------------------------------------------------------------------------- #
#  Watertightness helpers (used by tests and callers checking a written file)
# --------------------------------------------------------------------------- #


def read_binary_stl(path: Path | str) -> tuple[np.ndarray, np.ndarray]:
    """Read a binary STL into (vertices, faces), merging exactly equal float32 vertices."""
    data = Path(path).read_bytes()
    (n,) = struct.unpack_from("<I", data, 80)
    rec = np.frombuffer(
        data, dtype=[("n", "<f4", 3), ("v", "<f4", (3, 3)), ("attr", "<u2")],
        count=n, offset=84,
    )
    pts = rec["v"].reshape(-1, 3)
    uniq, inv = np.unique(pts, axis=0, return_inverse=True)
    return uniq.astype(float), inv.reshape(-1, 3).astype(np.int64)


def edge_use_counts(faces: np.ndarray) -> dict[str, int]:
    """Counts of undirected edges used by 1, 2 and >2 faces, and repeated directed edges.

    A watertight, consistently oriented surface has ``open == nonmanifold ==
    misoriented == 0``.
    """
    f = np.asarray(faces, dtype=np.int64)
    directed = np.concatenate([f[:, [0, 1]], f[:, [1, 2]], f[:, [2, 0]]])
    _, dcount = np.unique(directed, axis=0, return_counts=True)
    undirected = np.sort(directed, axis=1)
    _, ucount = np.unique(undirected, axis=0, return_counts=True)
    return {
        "edges": int(ucount.size),
        "open": int((ucount == 1).sum()),
        "nonmanifold": int((ucount > 2).sum()),
        "misoriented": int((dcount > 1).sum()),
    }

