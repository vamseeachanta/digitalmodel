"""
ABOUTME: Curvature screening of hull panel meshes through HullProd (Serani & Maki 2026).
ABOUTME: Optional dependency (``digitalmodel[curvature]``); returns the HullProd signature plus per-vertex K, H.

HullProd (CNR-INM, BSD-3-Clause, https://github.com/cnr-inm-mao/hullprod) computes a
dimensionless curvature signature of a surface: ``I_D`` (area-averaged
``|K| L_ref^2``), its elliptic and saddle parts, and the area fractions of flat, singly
curved, elliptic and saddle regions. This module adapts a ``PanelMesh`` to that pipeline
so catalog hulls and parametric variants can carry a fairness fingerprint next to their
RAOs (#2170, decisions D1/D2/D6).

Interpretation limits (evaluation of 2026-09-25, docs/domains/hull_library/
hullprod-curvature-screening-evaluation.md):

- Mesh results are representation-sensitive; compare hulls at matched panel density and
  always pass ``lref`` (``length_bp``) explicitly.
- For pontoon-column hulls (semi-sub, spar, TLP, cylinder) the signature is dominated by
  creases at column/pontoon junctions and by facet edges, so it measures paneling, not plate
  curvature. ``CREASE_DOMINATED_HULL_TYPES`` marks those; the signature is still computed
  but annotated, and no saddle warning threshold applies.
- The descriptors are geometry screening values, not fabrication-cost or forming predictors.

Citation: Serani, A. & Maki, K. J. (2026). Geometry-Based Metrics for Early-Stage
Hull-Form Producibility Screening. arXiv:2609.27544.
"""

from __future__ import annotations

import importlib
import importlib.util
import inspect
import logging
import math
import tempfile
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import numpy as np
from numpy.typing import NDArray
from pydantic import BaseModel, Field

from digitalmodel.hydrodynamics.bemrosetta.models.mesh_models import PanelMesh

from .profile_schema import HullProfile, HullType

HULLPROD_REQUIREMENT = "hullprod>=1.0.1,<2"
HULLPROD_CITATION = (
    "Serani, A. & Maki, K. J. (2026). Geometry-Based Metrics for Early-Stage "
    "Hull-Form Producibility Screening. arXiv:2609.27544."
)

#: Hull types whose HullProd signature is crease-dominated (decision D6): the value is a
#: paneling-quality metric for these, not a plate-curvature or producibility metric.
CREASE_DOMINATED_HULL_TYPES: frozenset[HullType] = frozenset(
    {
        HullType.SEMI_PONTOON,
        HullType.SPAR,
        HullType.TLP,
        HullType.CYLINDER,
        HullType.LID,
    }
)

#: Monohull saddle-fraction warning thresholds (decision D4, warn-only). Seeded from the
#: Historical 2026-09-25 fixed-split coarse BEM evaluation (superseded 2026-09-27).
#: Thresholds remain warn-only; triangulation and winding affect the measured fractions.
_SADDLE_WARNING_THRESHOLDS: dict[HullType, float] = {
    HullType.TANKER: 0.35,
    HullType.SHIP: 0.35,
    HullType.FPSO: 0.35,
    HullType.LNGC: 0.35,
    HullType.BARGE: 0.35,
}


def hullprod_available() -> bool:
    """Return True when the optional ``hullprod`` package can be imported."""
    return importlib.util.find_spec("hullprod") is not None


def require_hullprod() -> Any:
    """Import and return the ``hullprod`` module or raise an actionable ImportError."""
    try:
        return importlib.import_module("hullprod")
    except ImportError as exc:  # pragma: no cover - exercised only without the extra
        raise ImportError(
            "Curvature screening needs the optional HullProd dependency: "
            f"pip install 'digitalmodel[curvature]' (or '{HULLPROD_REQUIREMENT}')."
        ) from exc


def saddle_warning_threshold(hull_type: HullType | str | None) -> float | None:
    """Return the warn-only ``a_C_saddle`` threshold for a hull type, or None.

    None means no saddle threshold applies (crease-dominated or unclassified types).
    """
    if hull_type is None:
        return None
    try:
        key = HullType(hull_type)
    except ValueError:
        return None
    return _SADDLE_WARNING_THRESHOLDS.get(key)


#: Smallest share of the surface with valid curvature for which the area
#: fractions are compared with a threshold. Local screening convention: below
#: one half, most of the surface is unmeasured.
MIN_VALID_AREA_FRACTION = 0.5

#: HullProd 1.0 statuses that carry a usable I_D. Every mesh signature has the
#: mesh-sensitive status; the other codes mean singular, unconverged,
#: insufficient or not evaluated.
_USABLE_STATUSES = frozenset(
    {
        "valid",
        "valid_improper_integral_convergent",
        "mesh_representation_sensitive",
    }
)


class CurvatureSignature(BaseModel):
    """HullProd 1.0 recommended signature with the provenance needed to compare values."""

    I_D: float = Field(
        ..., description="Area-averaged |K| L_ref^2 over the valid surface"
    )
    I_D_plus: float = Field(..., description="Elliptic (synclastic) part of I_D")
    I_D_minus: float = Field(..., description="Saddle (anticlastic) part of I_D")
    a_flat: float = Field(
        ..., description="Area fraction with both principal curvatures ~0"
    )
    a_single: float = Field(
        ..., description="Area fraction singly curved (developable)"
    )
    a_elliptic: float = Field(
        ..., description="Area fraction elliptic double curvature"
    )
    a_saddle: float = Field(
        ..., description="Area fraction saddle/reverse double curvature"
    )
    lref: float = Field(..., description="Reference length in mesh units")
    lref_mode: str = Field(
        ..., description="'explicit_user' or HullProd automatic mode"
    )
    reliability: str = Field(
        ..., description="HullProd mesh curvature reliability: good/caution/poor"
    )
    status: str = Field(..., description="HullProd validity status of I_D")
    valid_area_fraction: float = Field(
        ..., description="Fraction of surface area with valid K"
    )
    panel_count: int = Field(
        ..., description="Triangles assessed after symmetry expansion"
    )
    vertex_count: int = Field(
        ..., description="Vertices assessed after symmetry expansion"
    )
    hullprod_version: str
    representation: str = "mesh"
    quad_split: str | None = None
    source: str | None = None
    hull_type: str | None = None
    crease_dominated: bool = Field(
        False,
        description="Hull type is crease-dominated; treat as paneling metric only (D6)",
    )
    notes: list[str] = Field(default_factory=list)

    def as_vector(self) -> list[float]:
        """Return ``[I_D, I_D_plus, I_D_minus, a_flat, a_single, a_elliptic, a_saddle]``."""
        return [
            self.I_D,
            self.I_D_plus,
            self.I_D_minus,
            self.a_flat,
            self.a_single,
            self.a_elliptic,
            self.a_saddle,
        ]

    def saddle_warning(self) -> str | None:
        """Return a warning line when ``a_saddle`` exceeds the hull-type threshold.

        A signature that cannot support the comparison gives a "not evaluated"
        warning instead of None (HL-15): unusable HullProd status, poor
        mesh reliability, a non-finite metric, or a valid area below
        ``MIN_VALID_AREA_FRACTION``. None means no threshold applies to the hull
        type, or the fraction was measured and is within it.
        """
        threshold = saddle_warning_threshold(self.hull_type)
        if threshold is None:
            return None
        reasons = []
        if self.status not in _USABLE_STATUSES:
            reasons.append(f"I_D status is {self.status!r}")
        if self.reliability == "poor":
            reasons.append("mesh reliability is poor")
        if not all(math.isfinite(value) for value in self.as_vector()):
            reasons.append("a curvature metric is not finite")
        if any(not 0 <= f <= 1 for f in (*self.as_vector()[3:], self.valid_area_fraction)):
            reasons.append("area fraction outside [0, 1]")
        if not self.valid_area_fraction >= MIN_VALID_AREA_FRACTION:
            reasons.append(
                f"valid area fraction {self.valid_area_fraction:.2f} is below "
                f"{MIN_VALID_AREA_FRACTION:.2f}"
            )
        if reasons:
            return (
                f"saddle screen not evaluated for hull type '{self.hull_type}': "
                + "; ".join(reasons)
            )
        if self.a_saddle <= threshold:
            return None
        return (
            f"saddle (reverse-curvature) area fraction {self.a_saddle:.2f} exceeds "
            f"{threshold:.2f} for hull type '{self.hull_type}'; check station lofting "
            "or fairness before diffraction"
        )


@dataclass
class CurvatureFields:
    """Per-vertex curvature fields on the assessed (symmetry-expanded) triangle mesh."""

    vertices: NDArray[np.float64]
    K: NDArray[np.float64]
    H: NDArray[np.float64]
    class_id: NDArray[np.int64]
    valid: NDArray[np.bool_]


@dataclass
class CurvatureScreenResult:
    """Signature plus optional fields and the raw HullProd provenance dictionary."""

    signature: CurvatureSignature
    fields: CurvatureFields | None
    provenance: dict[str, Any]


# ---------------------------------------------------------------------------
# Mesh conversion
# ---------------------------------------------------------------------------


def _alternate_diagonals(panels: NDArray[np.int32]) -> NDArray[np.bool_]:
    """Use checkerboard parity on complete grids, else source-panel-index parity."""
    alternate = np.arange(len(panels)) % 2 == 1
    if panels.ndim != 2 or panels.shape[1] != 4 or not len(panels):
        return alternate
    ordered = np.sort(panels, axis=1)
    stride = int(ordered[0, 2] - ordered[0, 0])
    if stride < 2 or not np.all(ordered == ordered[:, :1] + [0, 1, stride, stride + 1]):
        return alternate
    nx, remainder = divmod(len(panels), stride - 1)
    if remainder or nx == 0:
        return alternate
    starts = (np.arange(nx)[:, None] * stride + np.arange(stride - 1)).ravel()
    if not np.array_equal(np.sort(ordered[:, 0]), starts):
        return alternate
    i, j = np.divmod(ordered[:, 0], stride)
    # Account for cyclically rotated panel winding: canonical 0-2 may be 1-3.
    return (i + j + np.argmin(panels, axis=1)) % 2 == 1


def _triangles_from_panels(
    panels: NDArray[np.int32], vertices: NDArray[np.float64], quad_split: str
) -> list[list[int]]:
    """Split quads without changing winding; padded/collapsed triangles stay single."""
    alternate = _alternate_diagonals(panels)
    faces: list[list[int]] = []
    for number, panel in enumerate(np.asarray(panels)):
        idx = list(dict.fromkeys(int(i) for i in panel if int(i) >= 0))
        if len(idx) == 4:
            a, b, c, d = idx
            other = bool(alternate[number]) if quad_split != "fixed" else False
            if quad_split == "shortest":
                d02 = float(np.sum((vertices[a] - vertices[c]) ** 2))
                d13 = float(np.sum((vertices[b] - vertices[d]) ** 2))
                if not np.isclose(d02, d13, rtol=1e-12, atol=0):
                    other = d13 < d02
            # An exterior diagonal gives one triangle opposing the polygon
            # area vector. Test the two splits before accepting the preference.
            points = vertices[idx]
            edges = np.roll(points, -1, axis=0) - points
            turns = np.cross(edges, np.roll(edges, -1, axis=0))
            signs = turns @ (turns[0] + turns[2])
            valid = [np.all(signs[::2] > 0), np.all(signs[1::2] > 0)]
            if not valid[other] and valid[not other]:
                other = not other
            faces.extend(([a, b, d], [b, c, d]) if other else ([a, b, c], [a, c, d]))
        elif len(idx) == 3:
            faces.append(idx)
    return faces


def panel_mesh_to_trimesh(
    mesh: PanelMesh, *, expand_symmetry: bool = True, quad_split: str = "shortest"
) -> Any:
    """Convert a ``PanelMesh`` to a merged ``trimesh.Trimesh``.

    ``symmetry_plane`` letters name mirrored axes in the WAMIT ISX/ISY sense (``'y'`` is
    the half hull with y >= 0, as ``HullMeshGenerator`` produces). Mirrored copies get
    reversed winding so normals stay outward. ``quad_split`` chooses the shorter
    3-D diagonal, checkerboard/index alternation, or the legacy fixed diagonal.
    Equal lengths use alternation (relative tolerance 1e-12, no absolute floor).
    """
    if quad_split not in {"shortest", "alternate", "fixed"}:
        raise ValueError("quad_split must be shortest, alternate or fixed")
    trimesh = importlib.import_module("trimesh")
    vertices = np.asarray(mesh.vertices, dtype=float)
    faces = np.asarray(
        _triangles_from_panels(mesh.panels, vertices, quad_split), dtype=np.int64
    )
    if len(faces) == 0:
        raise ValueError("PanelMesh has no usable panels for curvature screening")

    if expand_symmetry and mesh.symmetry_plane:
        for axis_name, column in (("x", 0), ("y", 1), ("z", 2)):
            if axis_name in mesh.symmetry_plane.lower():
                mirrored = vertices.copy()
                mirrored[:, column] *= -1.0
                offset = len(vertices)
                vertices = np.vstack([vertices, mirrored])
                faces = np.vstack([faces, faces[:, ::-1] + offset])

    tri = trimesh.Trimesh(vertices, faces, process=True)
    tri.merge_vertices()
    tri.update_faces(tri.nondegenerate_faces())
    has_quads = any(
        len({int(i) for i in panel if i >= 0}) == 4 for panel in mesh.panels
    )
    tri.metadata["quad_split"] = quad_split if has_quads else None
    return tri


# ---------------------------------------------------------------------------
# Screening
# ---------------------------------------------------------------------------


def _metric_status(metadata: dict[str, Any]) -> str:
    """Pull the I_D validity status out of HullProd metadata across key spellings."""
    container = metadata.get("metric_validity") or {}
    for key in ("developability_deviation", "I_D"):
        entry = container.get(key)
        if isinstance(entry, dict) and entry.get("status"):
            return str(entry["status"])
        if isinstance(entry, str):
            return entry
    return "unknown"


def _fields_from_result(result: Any, tri: Any) -> CurvatureFields | None:
    local = getattr(result, "local_fields", None) or {}
    if "K" not in local or "H" not in local:
        return None
    K = np.asarray(local["K"], dtype=float)
    if len(K) != len(tri.vertices):
        return None
    class_id = np.asarray(
        local.get("curvature_class_id", np.full(len(K), -1)), dtype=np.int64
    )
    valid = np.asarray(local.get("K_valid", np.isfinite(K)), dtype=bool)
    return CurvatureFields(
        vertices=np.asarray(tri.vertices, dtype=float),
        K=K,
        H=np.asarray(local["H"], dtype=float),
        class_id=class_id,
        valid=valid,
    )


def _worker_keyword(parameters):
    for name in ("workers", "parallel_workers", "parallel"):
        if name in parameters:
            return name
    return None


def _assess(hullprod, path, *, lref, workers, **config_options):
    """Preserve the backend defaults unless a worker count is requested."""
    options = {}
    if workers is not None:
        parameters = inspect.signature(hullprod.assess).parameters
        keyword = _worker_keyword(parameters)
        if keyword:
            options[keyword] = workers
        elif "config" in parameters:
            from hullprod.types import ProducibilityConfig

            keyword = _worker_keyword(inspect.signature(ProducibilityConfig).parameters)
            if keyword:
                config_options[keyword] = workers
        if keyword is None:
            logging.getLogger(__name__).warning(
                "HullProd has no worker-count option. Ignoring workers=%s.", workers
            )
    if config_options:
        from hullprod.types import ProducibilityConfig

        options["config"] = ProducibilityConfig(**config_options)
    return hullprod.assess(path, lref=lref, **options)


def screen_trimesh(
    tri: Any,
    *,
    lref: float | None,
    hull_type: HullType | str | None = None,
    keep_fields: bool = True,
    workdir: str | Path | None = None,
    workers: int | None = None,
) -> CurvatureScreenResult:
    """Run HullProd on an in-memory ``trimesh.Trimesh`` and return the signature."""
    hullprod = require_hullprod()

    with tempfile.TemporaryDirectory(dir=workdir) as tmp:
        # OBJ keeps vertex order, so per-vertex fields map back onto ``tri.vertices``.
        path = Path(tmp) / "hull.obj"
        tri.export(path)
        result = _assess(hullprod, path, lref=lref, workers=workers)

    sig = result.signature
    md = dict(result.metadata)
    ref = md.get("reference_length") or {}
    resolved_type = None
    if hull_type is not None:
        try:
            resolved_type = HullType(hull_type)
        except ValueError:
            resolved_type = None

    notes: list[str] = []
    crease = resolved_type in CREASE_DOMINATED_HULL_TYPES
    if crease:
        notes.append(
            "crease-dominated hull type: signature reflects column/pontoon junctions and "
            "facet edges, use as a paneling metric only (decision D6)"
        )
    if lref is None:
        notes.append(
            "automatic reference length used; pass lref=length_bp for comparability"
        )
    reliability = str(md.get("curvature_reliability_status", "unknown"))
    if reliability == "poor":
        notes.append(
            "HullProd mesh reliability is poor; curvature values are not trustworthy"
        )

    signature = CurvatureSignature(
        I_D=float(sig["I_D"]),
        I_D_plus=float(sig["I_D_plus"]),
        I_D_minus=float(sig["I_D_minus"]),
        a_flat=float(sig["a_C"]["flat"]),
        a_single=float(sig["a_C"]["single"]),
        a_elliptic=float(sig["a_C"]["elliptic"]),
        a_saddle=float(sig["a_C"]["saddle"]),
        lref=float(ref.get("value", lref if lref is not None else float("nan"))),
        lref_mode=str(
            ref.get("mode", "explicit_user" if lref is not None else "unknown")
        ),
        reliability=reliability,
        status=_metric_status(md),
        valid_area_fraction=float(
            md.get("developability_valid_area_fraction", float("nan"))
        ),
        panel_count=int(md.get("n_faces", len(tri.faces))),
        vertex_count=int(md.get("n_vertices", len(tri.vertices))),
        hullprod_version=str(
            md.get("hullprod_version", getattr(hullprod, "__version__", ""))
        ),
        hull_type=resolved_type.value if resolved_type else None,
        quad_split=tri.metadata.get("quad_split"),
        crease_dominated=crease,
        notes=notes,
    )
    fields = _fields_from_result(result, tri) if keep_fields else None
    # Arrays are large and already surfaced through ``fields``.
    provenance = {k: v for k, v in md.items() if not isinstance(v, np.ndarray)}
    provenance["citation"] = HULLPROD_CITATION
    provenance["quad_split"] = signature.quad_split
    return CurvatureScreenResult(
        signature=signature, fields=fields, provenance=provenance
    )


def screen_panel_mesh(
    mesh: PanelMesh,
    *,
    lref: float | None,
    hull_type: HullType | str | None = None,
    keep_fields: bool = True,
    expand_symmetry: bool = True,
    quad_split: str = "shortest",
    workdir: str | Path | None = None,
    workers: int | None = None,
) -> CurvatureScreenResult:
    """Screen a ``PanelMesh`` (quads or triangles, optional symmetry) with HullProd.

    Args:
        mesh: Panel mesh, typically from ``HullMeshGenerator`` or a GDF loader.
        lref: Reference length in mesh units; use ``length_bp`` for catalog hulls.
        hull_type: Drives the crease-dominated annotation and saddle threshold.
        keep_fields: Keep per-vertex K, H, class and validity arrays.
        expand_symmetry: Mirror the mesh across its ``symmetry_plane`` first.
        quad_split: Shortest 3-D diagonal (default), alternate, or legacy fixed.
        workdir: Directory for the temporary OBJ handed to HullProd.
        workers: Optional HullProd worker count. None keeps the backend default.
    """
    tri = panel_mesh_to_trimesh(
        mesh, expand_symmetry=expand_symmetry, quad_split=quad_split
    )
    return screen_trimesh(
        tri,
        lref=lref,
        hull_type=hull_type,
        keep_fields=keep_fields,
        workdir=workdir,
        workers=workers,
    )


def screen_step(
    path: str | Path,
    *,
    lref: float,
    hull_type: HullType | str | None = None,
    workdir: str | Path | None = None,
    workers: int | None = None,
) -> CurvatureScreenResult:
    """Screen STEP/IGES using an explicit reference length in metres.

    HullProd imports CAD into millimetres; its raw provenance retains those units.
    No fields or report files are produced; workdir is accepted for API symmetry.
    """
    if not np.isfinite(lref) or lref <= 0:
        raise ValueError("lref must be finite and positive (metres)")
    path = Path(path)
    if path.suffix.lower() not in {".step", ".stp", ".iges", ".igs"}:
        raise ValueError("screen_step requires a STEP or IGES file")
    hullprod = require_hullprod()
    from .hull_surface_brep import _step_settings

    with _step_settings("M"):
        result = _assess(
            hullprod,
            path,
            lref=float(lref) * 1000.0,
            workers=workers,
            brep_cache=False,
            brep_display_mesh=False,
        )
    md = dict(result.metadata)
    signature = _brep_signature(result, hullprod, path, lref, hull_type)
    provenance = {k: v for k, v in md.items() if not isinstance(v, np.ndarray)}
    for key, path_key in (("input_geometry", "path"), ("brep_import", "source_path")):
        if isinstance(provenance.get(key), dict):
            provenance[key] = {**provenance[key], path_key: path.name}
    provenance["citation"] = HULLPROD_CITATION
    provenance["lref_input_unit"] = "metre"
    provenance["quad_split"] = None
    return CurvatureScreenResult(signature, None, provenance)


def _brep_signature(result, hullprod, path, lref, hull_type):
    sig, md = result.signature, dict(result.metadata)
    values = {
        key: float(sig[key]) if sig[key] is not None else float("nan")
        for key in ("I_D", "I_D_plus", "I_D_minus")
    }
    try:
        resolved_type = HullType(hull_type) if hull_type is not None else None
    except ValueError:
        resolved_type = None
    return CurvatureSignature(
        **values,
        **{
            f"a_{key}": float(sig["a_C"][key])
            for key in ("flat", "single", "elliptic", "saddle")
        },
        lref=float(lref),
        lref_mode=str(md.get("reference_length", {}).get("mode", "explicit_user")),
        reliability="not_applicable",
        status=_metric_status(md),
        valid_area_fraction=float(
            md.get("curvature_valid_area_fraction", float("nan"))
        ),
        panel_count=0,
        vertex_count=0,
        hullprod_version=str(
            md.get("hullprod_version", getattr(hullprod, "__version__", ""))
        ),
        hull_type=resolved_type.value if resolved_type else None,
        representation="brep",
        source=path.name,
    )


def representation_delta(
    brep: CurvatureSignature, mesh: CurvatureSignature
) -> dict[str, dict[str, float | None]]:
    """Absolute differences and relative differences against the BRep reference.

    Relative delta is zero when both values vanish, None for a nonzero difference
    against zero. Both signatures must use the same finite, positive lref.
    """
    if (
        not np.isfinite([brep.lref, mesh.lref]).all()
        or min(brep.lref, mesh.lref) <= 0
        or not np.isclose(brep.lref, mesh.lref, rtol=1e-12, atol=0)
    ):
        raise ValueError("signatures must have the same positive reference length")
    names = (
        "I_D",
        "I_D_plus",
        "I_D_minus",
        "a_flat",
        "a_single",
        "a_elliptic",
        "a_saddle",
    )
    deltas = {}
    for name in names:
        reference, value = getattr(brep, name), getattr(mesh, name)
        if not np.isfinite([reference, value]).all():
            deltas[name] = {"absolute": None, "relative": None}
            continue
        absolute = abs(value - reference)
        relative = (
            absolute / abs(reference) if reference else (0.0 if absolute == 0 else None)
        )
        deltas[name] = {"absolute": absolute, "relative": relative}
    return deltas


def _screen_profile_brep(
    profile, *, workdir=None, n_x=None, n_z=None, mirror=True, bottom=True
):
    from .hull_surface_brep import profile_to_step

    with tempfile.TemporaryDirectory(dir=workdir) as tmp:
        path = profile_to_step(
            profile,
            Path(tmp) / "hull.step",
            mirror=mirror,
            bottom=bottom,
            n_x=n_x,
            n_z=n_z,
        )
        result = screen_step(
            path, lref=float(profile.length_bp), hull_type=profile.hull_type
        )
    result.provenance["profile_surface"] = {
        "mirror": mirror,
        "bottom": bottom,
        "n_x": n_x,
        "n_z": n_z,
    }
    if not bottom:
        result.signature.notes.append(
            "bottom omitted: all area-normalized values may differ from meshes with bottom panels"
        )
    return result


def screen_profile(
    profile: HullProfile,
    config: Any = None,
    *,
    keep_fields: bool = False,
    representation: str = "mesh",
    quad_split: str = "shortest",
    workdir: str | Path | None = None,
    n_x: int | None = None,
    n_z: int | None = None,
    mirror: bool = True,
    bottom: bool = True,
) -> CurvatureScreenResult:
    """Generate the profile's mesh with ``HullMeshGenerator`` and screen it.

    ``lref`` is ``profile.length_bp`` so signatures of catalog hulls and parametric
    variants are comparable.
    """
    if representation not in ("mesh", "brep", "both"):
        raise ValueError("representation must be mesh, brep or both")
    if representation != "mesh":
        brep = _screen_profile_brep(
            profile,
            workdir=workdir,
            n_x=n_x,
            n_z=n_z,
            mirror=mirror,
            bottom=bottom,
        )
        if representation == "brep":
            return brep
        mesh_result = screen_profile(
            profile,
            config,
            keep_fields=keep_fields,
            workdir=workdir,
            quad_split=quad_split,
        )
        mesh_result.provenance["brep_signature"] = brep.signature.model_dump()
        mesh_result.provenance["representation_delta"] = representation_delta(
            brep.signature, mesh_result.signature
        )
        return mesh_result
    from .mesh_generator import HullMeshGenerator

    mesh = HullMeshGenerator().generate(profile, config)
    return screen_panel_mesh(
        mesh,
        lref=float(profile.length_bp),
        hull_type=profile.hull_type,
        keep_fields=keep_fields,
        quad_split=quad_split,
        workdir=workdir,
    )


__all__ = [
    "CREASE_DOMINATED_HULL_TYPES",
    "HULLPROD_CITATION",
    "HULLPROD_REQUIREMENT",
    "CurvatureFields",
    "CurvatureScreenResult",
    "CurvatureSignature",
    "hullprod_available",
    "panel_mesh_to_trimesh",
    "representation_delta",
    "require_hullprod",
    "saddle_warning_threshold",
    "screen_panel_mesh",
    "screen_profile",
    "screen_step",
    "screen_trimesh",
]
