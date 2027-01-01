# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

# ABOUTME: API 579-1 Part 6 pitting assessment — pit-field characterization,
# ABOUTME: conservative Level 1 screening, Level 2 via equivalent-LTA bounding.
"""Pitting assessment per the METHODOLOGY of API 579-1/ASME FFS-1 Part 6.

Honesty statement (assessment basis)
------------------------------------
API 579-1 Part 6 Level 1 works by comparing the observed pit field to the
standard's coupled-pit damage charts, and Level 2 computes an RSF from the
pit-couple grid.  Those charts / tabulated coefficients are NOT transcribed
here (no verified copy is available to this implementation, and fabricating
table values is prohibited).  Instead this module implements the documented,
conservative bounding practice that Part 6 itself sanctions for widespread
pitting:

1. **Pit-field characterization** — pure data reduction from a UT C-scan grid:
   pits are connected components of readings below a threshold fraction of
   nominal WT (default 0.90, i.e. > 10 % loss) that stand against a sounder
   background (contrast is inherent to the component labelling: every cell
   bordering a pit reads at/above the threshold).  Reported: pit count, max
   and average pit depth ratio w/t, pit-couple centre-to-centre spacing
   statistics, and pitted-region extent.  Derivation-anchored — no standard
   values involved.

2. **Level 1 screening (conservative closed form)** — consistent with the
   Part 6 Level 1 philosophy (average remaining thickness in the pitted
   region must satisfy the code minimum, and no single pit may approach
   through-wall):

   * average criterion:  t_avg_pit - FCA >= t_min
   * deep-pit criterion: R_t = (t_min_pit - FCA) / t_nom >= R_t_min
     (default R_t_min = 0.20 — a configurable conservative screening
     parameter chosen consistent with the remaining-thickness-ratio
     applicability limits used across API 579-1 metal-loss parts; it is NOT
     a transcription of a Part 6 chart value).

3. **Level 2 via equivalent LTA** — the pit field is bounded by an
   equivalent local thin area: effective uniform depth = average pit depth
   over the pitted cells plus FCA, longitudinal extent = pitted-region length. The
   equivalent LTA is then assessed with the EXISTING validated Part 5 Level 2
   engine (:class:`~digitalmodel.asset_integrity.assessment.level2_engine.Level2Engine`,
   Folias/RSF).  Treating a pit field as an equivalent region of local metal
   loss is the documented conservative practice for widespread pitting
   (API 579-1 Part 6 permits assessing pitting as an equivalent LTA per
   Part 5); the result carries an ``assessment_basis`` note stating exactly
   this.

4. **Pit-couple data (reported only)** — :func:`pit_couple_data` pairs each pit
   with its nearest neighbour and reports spacing, diameters, depths and the
   ligament of each couple.  It is grid geometry, carries no RSF and does not
   change the Level 2 result.

5. **Crack examination action** — :func:`crack_examination_action` states the
   surface examination that is required wherever pits are found.  A thickness
   grid cannot detect cracks.

What a full Part 6 implementation would add later: the standard pit-couple
charts (Level 1) and the pit-couple RSF summation (Level 2), which can credit
ligament interaction between pit pairs and is therefore typically less
conservative than the equivalent-LTA bound used here.

Units: inches throughout (grids are normalised by
:class:`~digitalmodel.asset_integrity.assessment.grid_parser.GridParser`).

References (methodology only):
  API 579-1/ASME FFS-1 2021 Edition, Part 6 (pitting corrosion) — assessment
  philosophy and the Part-5-equivalent-LTA bounding option; Part 5 §5.4
  (Level 2 RSF / Folias factor, implemented in ``level2_engine``).
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from numbers import Integral
from typing import Optional

import numpy as np
import pandas as pd
from scipy import ndimage
from scipy.spatial import KDTree

from digitalmodel.common.limits import within_limit

from ..applicability import flagged, merge
from .ffs_router import _wall_threshold, below_wall_cutoff
from .grid_parser import (
    GENERATED_COORDINATES,
    SUPPLIED_COORDINATES,
    GridParser,
    is_default_unit_range,
)
from .level2_engine import Level2Engine
from .screening_report import numeric_grid
from digitalmodel.common import validate as _v

# --- Characterization defaults --------------------------------------------
# Readings below this fraction of nominal WT are pit candidates (>10 % loss).
DEFAULT_PIT_THRESHOLD_FRACTION = 0.90

_ASSESSMENT_BASIS = (
    "Pit field bounded by an equivalent local thin area (effective depth = "
    "average pit depth over the pitted cells plus FCA, longitudinal extent = "
    "pitted-region length) and assessed with the validated API 579-1 Part 5 "
    "Level 2 LML engine (Folias/RSF). This is the documented conservative "
    "bounding practice API 579-1 Part 6 permits for widespread pitting; the "
    "standard's coupled-pit charts are NOT transcribed here."
)

# TODO(#4944): confirm the couple selection and ligament definition against a
# verified copy of API 579-1/ASME FFS-1 Para. 6.3.3.2, then implement the
# pit-couple RSF from that copy.  Do not transcribe either from memory.
_PIT_COUPLE_SELECTION = (
    "Each pit is coupled with its nearest pit by centre spacing and with the "
    "pit that leaves the smallest ligament; duplicate couples are removed. "
    "This is a digitalmodel selection, not a rule quoted from API 579-1."
)
_PIT_COUPLE_STATUS = (
    "Reported data only. The pit-couple RSF of API 579-1/ASME FFS-1 Part 6 "
    "Level 2 (Para. 6.3.3.2) is not evaluated because no verified copy of its "
    "equations is available; the equivalent-LTA result governs."
)

# Number of deepest pits named in the crack-examination action (display only;
# the action covers every pit).
_CRACK_EXAM_LISTED_PITS = 3


@dataclass
class PitFieldCharacterization:
    """Pure data reduction of a UT grid's pit morphology (inches)."""

    nominal_wt_in: float
    pit_threshold_in: float        # absolute threshold used (inches)
    pit_count: int                 # connected components below threshold
    pitted_cell_count: int
    total_valid_cells: int
    pitted_cell_fraction: float
    max_pit_depth_in: float        # w_max = t_nom - min reading in any pit
    max_pit_depth_ratio: float     # w_max / t_nom
    avg_pit_depth_in: float        # mean (t_nom - reading) over pitted cells
    avg_pit_depth_ratio: float
    t_min_pit_in: float            # pit minimum; grid minimum when no pits
    t_avg_pit_in: float            # pit mean; grid mean when no pits
    background_median_in: float    # non-pitted median; NaN when absent
    largest_pit_cells: int         # size (cells) of the largest component
    pit_spacing_mean_in: Optional[float]   # nearest-neighbour centre spacing
    pit_spacing_min_in: Optional[float]
    pitted_region_row_count: int   # axial rows spanned by the pit field
    pitted_region_length_in: float # axial extent (rows x row spacing)
    pitted_region_col_count: int   # circumferential columns spanned
    row_spacing_in: float          # explicit, index-inferred, or assumed pitch
    pit_sizes_cells: list = field(default_factory=list)
    row_spacing_source: str = "assumed_unit_spacing"
    # One record per pit, numbered from 1 in grid scan order; see _pit_records.
    pits: list = field(default_factory=list)
    # Multiple pits need their cropped 0/1 pattern to verify four-connectivity.
    pitted_region_mask: Optional[list[list[int]]] = None

    def to_dict(self) -> dict:
        """Serialize the characterized field, retaining multi-pit geometry."""
        d = {k: getattr(self, k) for k in (
            "nominal_wt_in", "pit_threshold_in", "pit_count",
            "pitted_cell_count", "total_valid_cells", "pitted_cell_fraction",
            "max_pit_depth_in", "max_pit_depth_ratio", "avg_pit_depth_in",
            "avg_pit_depth_ratio", "t_min_pit_in", "t_avg_pit_in",
            "background_median_in", "largest_pit_cells",
            "pit_spacing_mean_in", "pit_spacing_min_in",
            "pitted_region_row_count", "pitted_region_length_in",
            "pitted_region_col_count", "row_spacing_in", "row_spacing_source",
        )}
        if self.pitted_region_mask is not None:
            d["pitted_region_mask"] = [row.copy() for row in self.pitted_region_mask]
        return d


_is_default_unit_range = is_default_unit_range


def _row_spacing(
    index: pd.Index,
    explicit: Optional[float],
    coordinate_origin: Optional[str] = None,
) -> tuple[float, str]:
    """Resolve pitch without presenting a fallback as measured geometry.

    A positive finite real pitch in inches gives ``explicit``. With None,
    parser-generated labels (``coordinate_origin == "generated"``) and a default
    ``RangeIndex(0, n, 1)`` carry no physical coordinate, so they give
    ``assumed_unit_spacing``; a real 1 in pitch must be passed as
    ``row_spacing_in=1.0``.  A supplied coordinate column, a non-default
    ``RangeIndex`` or another finite, strictly increasing, uniform numeric
    index gives ``index``.  Anything else is ``assumed_unit_spacing``.
    """
    if explicit is not None:
        try:
            return _v.positive("row_spacing_in", explicit), "explicit"
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
    if coordinate_origin == GENERATED_COORDINATES:
        return 1.0, "assumed_unit_spacing"
    if coordinate_origin != SUPPLIED_COORDINATES and _is_default_unit_range(index):
        return 1.0, "assumed_unit_spacing"
    try:
        coordinates = _v.finite_values("axial coordinates", index)
        return Level2Engine._infer_spacing(coordinates), "index"
    except ValueError:
        return 1.0, "assumed_unit_spacing"


def _pit_records(
    values: np.ndarray, labels: np.ndarray, centroids: np.ndarray,
    nominal_wt_in: float, pitch_in: float,
) -> list[dict]:
    """Reduce each labelled pit to its centre, diameter and deepest reading.

    The diameter is the larger side of the pit's bounding box at the pit
    threshold.  An elongated pit therefore takes its long dimension, which
    gives a smaller ligament than an equal-area circle would.
    """
    records = []
    for number, box in enumerate(ndimage.find_objects(labels), start=1):
        walls = np.where(labels[box] == number, values[box], np.inf)
        row, col = np.unravel_index(int(np.argmin(walls)), walls.shape)
        remaining = float(walls[row, col])
        records.append({
            "pit": number,
            "centre_axial_in": float(centroids[number - 1][0]) * pitch_in,
            "centre_circ_in": float(centroids[number - 1][1]) * pitch_in,
            "diameter_in": float(max(walls.shape)) * pitch_in,
            "depth_in": float(nominal_wt_in) - remaining,
            "remaining_wall_in": remaining,
            # zero-based grid position of the deepest reading
            "deepest_row": int(box[0].start + row),
            "deepest_col": int(box[1].start + col),
        })
    return records


def characterize_pit_field(
    grid_df: pd.DataFrame,
    nominal_wt_in: float,
    *,
    pit_threshold_fraction: float = DEFAULT_PIT_THRESHOLD_FRACTION,
    row_spacing_in: Optional[float] = None,
) -> PitFieldCharacterization:
    """Characterize the pit field in a normalised wall-thickness grid.

    Pits are 4-connected components of cells reading below
    ``pit_threshold_fraction * nominal_wt_in``.  Because components are cut at
    the threshold, every cell bordering a pit reads at or above the threshold
    — i.e. detected pits are genuine local minima with neighbourhood contrast
    by construction.

    Args:
        grid_df: DataFrame of finite nonnegative real walls in inches, rows
            axial. NaN, None and pd.NA are gaps. A wholly unobserved field
            gives no pits.
        nominal_wt_in: Positive finite real nominal wall thickness in inches.
        pit_threshold_fraction: Finite real fraction in (0, 1] below which
            a reading is a pit candidate (default 0.90).
        row_spacing_in: Optional positive finite real axial pitch in inches.
            An explicit pitch overrides index labels.
            Without usable index gaps, unit pitch is recorded as an assumption.
            Generated row labels (NumPy, CSV without an index column, a
            default ``RangeIndex``) are not physical coordinates and also
            record unit pitch as an assumption (#3851).

    Returns:
        :class:`PitFieldCharacterization` (all lengths in inches; spacing in
        grid units scaled by the inferred row spacing).
    """
    nominal_wt_in = _v.positive("nominal_wt_in", nominal_wt_in)
    pit_threshold_fraction = _v.in_range(
        "pit_threshold_fraction", pit_threshold_fraction, 0.0, 1.0, low_inclusive=False,
    )
    if not isinstance(grid_df, pd.DataFrame):
        raise ValueError("grid_df must be a DataFrame with axial row labels")
    values = numeric_grid(grid_df)
    valid = np.isfinite(values)
    n_valid = int(valid.sum())
    # Preserve the unobserved-field result when no finite cell exists.
    if n_valid and (np.isinf(values).any() or (values < 0).any()):
        raise ValueError("grid readings must be finite and nonnegative, or NaN if unmeasured")
    threshold = _wall_threshold(nominal_wt_in, pit_threshold_fraction)
    row_spacing, spacing_source = _row_spacing(
        grid_df.index, row_spacing_in, GridParser.axial_coordinate_origin(grid_df))

    # Non-finite cells reach here only in an all-unobserved grid (refused above otherwise).
    pit_mask = below_wall_cutoff(np.where(valid, values, np.nan), nominal_wt_in,
                                 pit_threshold_fraction)
    labels, n_pits = ndimage.label(pit_mask)  # 4-connectivity default

    if n_pits == 0 or n_valid == 0:
        return PitFieldCharacterization(
            nominal_wt_in=nominal_wt_in,
            pit_threshold_in=threshold,
            pit_count=0,
            pitted_cell_count=0,
            total_valid_cells=n_valid,
            pitted_cell_fraction=0.0,
            max_pit_depth_in=0.0,
            max_pit_depth_ratio=0.0,
            avg_pit_depth_in=0.0,
            avg_pit_depth_ratio=0.0,
            t_min_pit_in=float(values[valid].min()) if n_valid else float("nan"),
            t_avg_pit_in=float(values[valid].mean()) if n_valid else float("nan"),
            background_median_in=(
                float(np.median(values[valid])) if n_valid else float("nan")
            ),
            largest_pit_cells=0,
            pit_spacing_mean_in=None,
            pit_spacing_min_in=None,
            pitted_region_row_count=0,
            pitted_region_length_in=0.0,
            pitted_region_col_count=0,
            row_spacing_in=row_spacing,
            pit_sizes_cells=[],
            row_spacing_source=spacing_source,
        )

    pitted_values = values[pit_mask]
    sizes = np.bincount(labels.ravel())[1:]  # per-component cell counts

    # Pit-couple spacing: nearest-neighbour distance between pit centroids,
    # in grid-cell units scaled by the row spacing (columns treated at the
    # same pitch — a documented simplification of the physical arc length).
    centroids = np.asarray(
        ndimage.center_of_mass(pit_mask, labels, range(1, n_pits + 1)),
        dtype=float,
    )
    spacing_mean: Optional[float] = None
    spacing_min: Optional[float] = None
    if n_pits >= 2:
        deltas = centroids[:, None, :] - centroids[None, :, :]
        dist = np.sqrt((deltas ** 2).sum(axis=2))
        np.fill_diagonal(dist, np.inf)
        nearest = dist.min(axis=1) * row_spacing
        spacing_mean = float(nearest.mean())
        spacing_min = float(nearest.min())

    pit_rows = np.where(pit_mask.any(axis=1))[0]
    pit_cols = np.where(pit_mask.any(axis=0))[0]
    row_count = int(pit_rows[-1] - pit_rows[0] + 1)
    col_count = int(pit_cols[-1] - pit_cols[0] + 1)
    region = pit_mask[pit_rows[0]:pit_rows[-1] + 1, pit_cols[0]:pit_cols[-1] + 1]

    t_min_pit = float(pitted_values.min())
    t_avg_pit = float(pitted_values.mean())
    background = values[valid & ~pit_mask]

    return PitFieldCharacterization(
        nominal_wt_in=nominal_wt_in,
        pit_threshold_in=threshold,
        pit_count=int(n_pits),
        pitted_cell_count=int(pit_mask.sum()),
        total_valid_cells=n_valid,
        pitted_cell_fraction=float(pit_mask.sum()) / float(n_valid),
        max_pit_depth_in=float(nominal_wt_in - t_min_pit),
        max_pit_depth_ratio=float(nominal_wt_in - t_min_pit) / nominal_wt_in,
        avg_pit_depth_in=float(nominal_wt_in - t_avg_pit),
        avg_pit_depth_ratio=float(nominal_wt_in - t_avg_pit) / nominal_wt_in,
        t_min_pit_in=t_min_pit,
        t_avg_pit_in=t_avg_pit,
        background_median_in=(
            float(np.median(background)) if background.size else float("nan")
        ),
        largest_pit_cells=int(sizes.max()),
        pit_spacing_mean_in=spacing_mean,
        pit_spacing_min_in=spacing_min,
        pitted_region_row_count=row_count,
        pitted_region_length_in=float(row_count) * row_spacing,
        pitted_region_col_count=col_count,
        pitted_region_mask=region.astype(np.uint8).tolist() if n_pits > 1 else None,
        row_spacing_in=row_spacing,
        pit_sizes_cells=[int(s) for s in sizes],
        row_spacing_source=spacing_source,
        pits=_pit_records(values, labels, centroids, nominal_wt_in, row_spacing),
    )


# --- Pit couples (reported data) and crack examination ----------------------

def pit_couple_data(characterization: PitFieldCharacterization) -> dict:
    """Report the representative pit couples and the ligament of each.

    The ligament is the centre-to-centre spacing less half of each pit
    diameter (geometry only).  A value of zero or less means the two pits
    touch or overlap at their bounding diameters.  Depths are as measured;
    FCA is not deducted.  No strength factor is calculated.
    """
    _v.non_negative("characterization.pit_count", characterization.pit_count)
    c = characterization
    data = {
        "status": _PIT_COUPLE_STATUS,
        "selection": _PIT_COUPLE_SELECTION,
        "spacing_basis": (
            f"Axial pitch {c.row_spacing_in} in ({c.row_spacing_source}); "
            "equal circumferential pitch assumed"
        ),
        "rsf": None,
        "pit_count": c.pit_count,
        "couple_count": 0,
        "min_ligament_in": None,
        "couples": [],
    }
    if len(c.pits) < 2:
        return data

    centres = np.array([(p["centre_axial_in"], p["centre_circ_in"]) for p in c.pits])
    diameters = np.array([p["diameter_in"] for p in c.pits])
    spacing = np.sqrt(((centres[:, None, :] - centres[None, :, :]) ** 2).sum(axis=2))
    ligament = spacing - (diameters[:, None] + diameters[None, :]) / 2.0
    chosen = set()
    for distance in (spacing, ligament):
        masked = distance.copy()
        np.fill_diagonal(masked, np.inf)
        chosen |= {(min(i, int(j)), max(i, int(j)))
                   for i, j in enumerate(masked.argmin(axis=1))}

    for i, j in sorted(chosen):
        first, second = c.pits[i], c.pits[j]
        data["couples"].append({
            "pit_i": first["pit"],
            "pit_j": second["pit"],
            "spacing_in": float(spacing[i, j]),
            "diameter_i_in": first["diameter_in"],
            "diameter_j_in": second["diameter_in"],
            "depth_i_in": first["depth_in"],
            "depth_j_in": second["depth_in"],
            "ligament_in": float(ligament[i, j]),
        })
    data["couple_count"] = len(data["couples"])
    data["min_ligament_in"] = min(x["ligament_in"] for x in data["couples"])
    return data


def crack_examination_action(
    characterization: PitFieldCharacterization,
) -> Optional[dict]:
    """Return the required crack surface-examination action, None without pits."""
    c = characterization
    if not c.pits:
        return None
    deepest = sorted(c.pits, key=lambda p: -p["depth_in"])[:_CRACK_EXAM_LISTED_PITS]
    locations = [
        {key: p[key] for key in ("pit", "deepest_row", "deepest_col", "depth_in")}
        for p in deepest
    ]
    where = "; ".join(
        f"pit {p['pit']} at grid row {p['deepest_row']}, column {p['deepest_col']} "
        f"({p['depth_in']:.3f} in deep)" for p in locations
    )
    return {
        "action": "CRACK_SURFACE_EXAMINATION",
        "required": True,
        "status": "OPEN",
        "description": (
            "REQUIRED: surface examination for cracks at the pits (e.g. MT or PT), "
            f"starting at the deepest: {where}. Wall-thickness readings do not "
            "detect cracks, so no verdict in this assessment means crack-free."
        ),
        "locations": locations,
        # TODO(#4944): cite the governing paragraph once it is read from a
        # verified copy of API 579-1/ASME FFS-1.
        "reference": "API 579-1/ASME FFS-1 paragraph not yet confirmed (#4944)",
    }


# --- Level 1 ---------------------------------------------------------------

# Conservative deep-pit screening floor: minimum remaining thickness ratio at
# the deepest pit, R_t = (t_min_pit - FCA) / t_nom.  Configurable screening
# parameter chosen consistent with the remaining-thickness-ratio applicability
# limits used across the API 579-1 metal-loss parts — NOT a Part 6 chart value.
DEFAULT_RT_MIN = 0.20


def _check_pit_mean_feasible(c: PitFieldCharacterization) -> None:
    """Check a populated field or its serialized summary, before FCA.

    Counts are positive whole numbers with pits <= pitted cells <= valid
    cells. Nominal wall and threshold are positive. Depths and remaining
    walls are nonnegative. All are finite real scalars in inches except
    counts. Maximum and average depth must reproduce the minimum and mean
    wall, respectively, even when the summary omits per-pit minima.
    """
    try:
        pits = _v.positive("characterization.pit_count", c.pit_count)
        cells = _v.positive("characterization.pitted_cell_count", c.pitted_cell_count)
        total = _v.non_negative("characterization.total_valid_cells", c.total_valid_cells)
        threshold = _v.positive("characterization.pit_threshold_in", c.pit_threshold_in)
        nominal = _v.positive("characterization.nominal_wt_in", c.nominal_wt_in)
        t_min = _v.non_negative("characterization.t_min_pit_in", c.t_min_pit_in)
        t_avg = _v.non_negative("characterization.t_avg_pit_in", c.t_avg_pit_in)
        max_depth = _v.non_negative("characterization.max_pit_depth_in", c.max_pit_depth_in)
        avg_depth = _v.non_negative("characterization.avg_pit_depth_in", c.avg_pit_depth_in)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if not pits.is_integer() or not cells.is_integer() or cells < pits:
        raise ValueError("pitted_cell_count must be a whole number of at least pit_count")
    cells = int(cells)
    if not total.is_integer():
        raise ValueError("total_valid_cells must be a whole number")
    if cells > total:
        raise ValueError("pitted_cell_count cannot exceed total_valid_cells")
    # Each of the k pits holds at least one cell at its own deepest wall; the
    # other n - k cells lie between the field minimum and the threshold.
    minima = [t_min]
    if c.pits:
        if len(c.pits) != int(pits):
            raise ValueError("pits must hold one record per counted pit")
        try:
            minima = list(_v.non_negative_values(
                "characterization.pits remaining_wall_in",
                [p["remaining_wall_in"] for p in c.pits],
            ))
        except (KeyError, TypeError) as exc:
            raise ValueError(f"pit records need a real remaining_wall_in: {exc}") from exc
        if not math.isclose(min(minima), t_min, rel_tol=1e-9):
            raise ValueError("t_min_pit_in must equal the deepest pit record")
        if max(minima) >= threshold:
            raise ValueError("every pit record must lie below the pit threshold")
    free = cells - len(minima)
    low = (sum(minima) + free * t_min) / cells
    high = (sum(minima) + free * threshold) / cells
    # Readings are strictly below the threshold, so the upper bound is open
    # unless every cell is a pit minimum (free == 0, mean fixed).
    above_low = within_limit(low, t_avg)
    below_high = (within_limit(t_avg, high) and within_limit(high, t_avg)) if free == 0 \
        else t_avg < high and not math.isclose(t_avg, high, rel_tol=1e-9)
    if not (above_low and below_high):
        raise ValueError(
            f"t_avg_pit_in {t_avg!r} cannot be the mean of {cells} pitted reading(s) "
            f"with minimum {t_min!r} below the {threshold!r} in threshold"
        )
    if not math.isclose(t_min, nominal - max_depth, rel_tol=1e-9, abs_tol=1e-12):
        raise ValueError("t_min_pit_in must equal nominal_wt_in less max_pit_depth_in")
    if not math.isclose(t_avg, nominal - avg_depth, rel_tol=1e-9, abs_tol=1e-12):
        raise ValueError("t_avg_pit_in must equal nominal_wt_in less avg_pit_depth_in")


def _net_pit_walls(c: PitFieldCharacterization, fca_in: float) -> tuple[float, float]:
    """Return the mean and deepest remaining pit walls after FCA (inches).

    Accepted domain: ``fca_in`` is a finite, nonnegative real scalar (booleans,
    timedelta, datetime, complex, None and text are refused).  With pits, the
    mean and minimum pit walls must be ones the recorded population can
    produce: ``pitted_cell_count`` is a whole number of at least
    ``pit_count``; every pitted reading lies in ``[t_min_pit, threshold)``, so
    the mean lies in ``[t_min_pit, (t_min_pit + (n - 1) * threshold) / n)``
    for ``n`` pitted cells, and a single pitted cell has mean equal to its
    minimum.  When per-pit records are present, their deepest walls bound the
    mean more tightly: each pit holds at least one cell at its own minimum.
    The minimum and mean must equal nominal wall less maximum and average
    depth respectively (1e-9 relative or 1e-12 in absolute tolerance).
    The pitted count cannot exceed the number of valid readings.

    A deepest ligament within 1e-9 of the FCA is consumed: a wall converted
    from millimetres can sit one rounding step above an equal inch value.
    """
    try:
        fca_in = _v.non_negative("fca_in", fca_in)
    except TypeError as exc:
        raise ValueError(f"fca_in must be nonnegative and finite: {exc}") from exc
    # Only an unobserved field has no minimum or mean wall.
    if c.pit_count or c.total_valid_cells:
        _v.non_negative("characterization.t_min_pit_in", c.t_min_pit_in)
        _v.non_negative("characterization.t_avg_pit_in", c.t_avg_pit_in)
        if not within_limit(c.t_min_pit_in, c.t_avg_pit_in):
            raise ValueError("t_min_pit_in cannot exceed t_avg_pit_in")
    if c.pit_count and (c.t_min_pit_in >= c.pit_threshold_in
                        or not within_limit(c.t_avg_pit_in, c.pit_threshold_in)):
        raise ValueError("t_min_pit_in and t_avg_pit_in must represent readings below the pit threshold")
    if c.pit_count:
        _check_pit_mean_feasible(c)
    net_min = c.t_min_pit_in - fca_in
    if math.isclose(c.t_min_pit_in, fca_in, rel_tol=1e-9):
        net_min = 0.0
    # The mean of equal readings can round just below the deepest reading.
    return max(c.t_avg_pit_in, c.t_min_pit_in) - fca_in, net_min


def screen_pitting_level1(
    characterization: PitFieldCharacterization,
    *,
    t_min_in: float,
    fca_in: float = 0.0,
    rt_min: float = DEFAULT_RT_MIN,
) -> dict:
    """Conservative closed-form Level 1 pitting screen.

    Consistent with the API 579-1 Part 6 Level 1 philosophy (widespread
    pitting screened on average remaining thickness, with a separate limit on
    the deepest single pit) WITHOUT using the standard's pit charts:

    * average criterion:  t_avg_pit - FCA >= t_min
    * deep-pit criterion: R_t = (t_min_pit - FCA) / t_nom >= rt_min

    Args:
        characterization: output of :func:`characterize_pit_field`.
        t_min_in: code-required minimum wall thickness (inches).
        fca_in: future corrosion allowance (inches).
        rt_min: deep-pit remaining-thickness-ratio floor (default 0.20,
            conservative screening parameter — see module docstring).

    Returns:
        dict with ``verdict`` ('ACCEPT'/'FAIL_LEVEL_1'), both criteria, and
        the numbers behind them.
    """
    _v.positive("t_min_in", t_min_in)
    _v.in_range("rt_min", rt_min, 0.0, 1.0, low_inclusive=False)
    _v.positive("characterization.nominal_wt_in", characterization.nominal_wt_in)
    _v.non_negative("characterization.pit_count", characterization.pit_count)
    c = characterization
    net_avg, net_min = _net_pit_walls(c, fca_in)
    if c.pit_count == 0:
        return {
            "verdict": "NOT_EVALUATED",
            "average_criterion_pass": None,
            "deep_pit_criterion_pass": None,
            "t_avg_pit_in": c.t_avg_pit_in,
            "t_min_in": t_min_in,
            "fca_in": fca_in,
            "rt_deepest_pit": float("nan"),
            "rt_min": rt_min,
            "basis": "No pit population; use measured-wall metal-loss assessment.",
        }

    avg_ok = within_limit(t_min_in, net_avg)
    rt_deepest = net_min / c.nominal_wt_in
    deep_ok = within_limit(rt_min, rt_deepest)

    return {
        "verdict": "ACCEPT" if (avg_ok and deep_ok) else "FAIL_LEVEL_1",
        "average_criterion_pass": bool(avg_ok),
        "deep_pit_criterion_pass": bool(deep_ok),
        "t_avg_pit_in": c.t_avg_pit_in,
        "t_min_in": t_min_in,
        "fca_in": fca_in,
        "rt_deepest_pit": float(rt_deepest),
        "rt_min": rt_min,
        "basis": (
            "Conservative closed-form screen (average pitted-region thickness "
            "vs t_min; deepest-pit remaining-thickness ratio vs floor) "
            "consistent with API 579-1 Part 6 Level 1 philosophy; standard "
            "pit charts not transcribed."
        ),
    }


# --- Level 2 (equivalent LTA) ----------------------------------------------

def assess_pitting_level2_equivalent_lta(
    characterization: PitFieldCharacterization,
    *,
    nominal_od_in: float,
    nominal_wt_in: float,
    t_min_in: float,
    rsf_a: float = 0.9,
    fca_in: float = 0.0,
    rt_min: float = DEFAULT_RT_MIN,
) -> dict:
    """Level 2 pitting assessment by bounding the pit field as an LTA.

    The pit field is replaced by an equivalent local thin area of uniform
    thickness ``t_avg_pit - fca_in`` (mean net pit wall in inches) spanning
    the pitted region's axial extent, and assessed with the existing validated
    Part 5 Level 2 engine (Folias factor / RSF). Strength requires a
    positive remaining ligament at the deepest pit after FCA.

    Inputs are a characterized field with matching nominal wall and finite
    real scalars. OD and both walls are positive inches, FCA is nonnegative
    and both ratio limits lie in (0, 1]. For a populated LTA the cutoff is
    in (0, nominal wall], rows and columns are positive integers whose
    product is at least the pitted cell count, and length equals rows times
    positive pitch. A single connected pit must reach both dimensions.
    Multiple pits require a finite numeric 0/1 mask spanning the rectangle
    with the recorded cell count, four-connected pit count, largest pit
    size and finite nonnegative nearest-centre spacings in inches.
    Recharacterize older multi-pit summaries from the measured grid.
    The engine requires OD greater than twice either wall.

    The mean-wall representation is not established when the deepest net
    ligament ratio is below ``rt_min`` (``pitting.deep_ligament``) or the pit
    depths are nonuniform (``pitting.nonuniform_depth``), and the
    equivalent-LTA length is not established when the axial pitch is assumed
    (``pitting.row_spacing_assumed``, #3279 A20).  Any of these flags is
    raised and a favourable equivalent-LTA verdict is withheld as
    ``NOT_EVALUATED`` (the numeric RSF is kept for reference only); a failing
    verdict is retained (#3279 A19).

    Returns:
        The Level 2 result dict (same keys as
        :meth:`Level2Engine.evaluate` for LML) with
        ``assessment_type='PITTING'``, an ``assessment_basis`` note, an
        ``equivalent_lta`` sub-dict describing the bounding region and the
        gross wall cutoff used to select its cells, and
        ``pit_couples`` (:func:`pit_couple_data`, reported beside the result).
    """
    if not isinstance(characterization, PitFieldCharacterization):
        raise ValueError("characterization must be a PitFieldCharacterization")
    c = characterization
    _v.non_negative("characterization.pit_count", c.pit_count)
    nominal_od_in = _v.positive("nominal_od_in", nominal_od_in)
    t_min_in = _v.positive("t_min_in", t_min_in)
    rsf_a = _v.in_range("rsf_a", rsf_a, 0.0, 1.0, low_inclusive=False)
    rt_min = _v.in_range("rt_min", rt_min, 0.0, 1.0, low_inclusive=False)
    nominal_wt_in = _v.positive("nominal_wt_in", nominal_wt_in)
    nominal = _v.positive("characterization.nominal_wt_in", c.nominal_wt_in)
    if not math.isclose(nominal, nominal_wt_in, rel_tol=1e-9):
        raise ValueError("nominal_wt_in must match the characterized wall")
    net_avg, net_min = _net_pit_walls(c, fca_in)
    if c.pit_count == 0 or net_min <= 0:
        if c.pit_count == 0:
            basis = ("No pit population; pitting strength is not evaluated. "
                     "Use measured-wall metal-loss assessment.")
            applicability = flagged("pitting.no_pits", "No pit population to assess.")
        else:
            basis = "FCA consumes the deepest ligament; strength is not evaluated."
            applicability = flagged("pitting.consumed_ligament", basis)
        return {
            "verdict": "NOT_EVALUATED",
            "rsf": float("nan"),
            "rsf_a": rsf_a,
            "t_am_in": net_avg if c.pit_count else c.t_avg_pit_in,
            "t_mm_in": net_min if c.pit_count else c.t_min_pit_in,
            "assessment_type": "PITTING",
            "folias_factor": float("nan"),
            "flaw_length_in": c.pitted_region_length_in,
            "rt": float("nan"),
            "assessment_basis": basis,
            "equivalent_lta": None,
            "pit_couples": pit_couple_data(c),
            "applicability": applicability,
        }

    cutoff = _v.in_range("pit_threshold_in", c.pit_threshold_in, 0.0, nominal, low_inclusive=False)
    pitch = _v.positive("row_spacing_in", c.row_spacing_in)
    length = _v.positive("pitted_region_length_in", c.pitted_region_length_in)
    for name, count in (("pitted_region_row_count", c.pitted_region_row_count),
                        ("pitted_region_col_count", c.pitted_region_col_count),
                        ("largest_pit_cells", c.largest_pit_cells)):
        try:
            _v.positive(name, count)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if not isinstance(count, Integral):
            raise ValueError(f"{name} must be a positive integer")
    n_rows = int(c.pitted_region_row_count)
    n_cols = int(c.pitted_region_col_count)
    if not math.isclose(length, n_rows * pitch, rel_tol=1e-9):
        raise ValueError("pitted_region_length_in must equal pitted_region_row_count times row_spacing_in")
    if c.pit_count == 1 and c.pitted_region_mask is None:
        # Each step in a connected pit adds at most one new row or column.
        if not n_rows + n_cols - 1 <= c.pitted_cell_count <= n_rows * n_cols:
            raise ValueError("pitted_region dimensions cannot span one pit of pitted_cell_count cells")
        largest = c.pitted_cell_count
    else:
        # Counts alone cannot distinguish adjacent cells from diagonal pits.
        if c.pitted_region_mask is None:
            raise ValueError("Missing pitted_region_mask for multiple pits. Recharacterize the grid.")
        mask = _v.non_negative_values("pitted_region_mask", c.pitted_region_mask)
        if mask.shape != (n_rows, n_cols) or not ((mask == 0) | (mask == 1)).all():
            raise ValueError("pitted_region_mask must contain 0 or 1 for each cell in the region")
        if (np.count_nonzero(mask) != c.pitted_cell_count or not mask[0].any()
                or not mask[-1].any() or not mask[:, 0].any() or not mask[:, -1].any()):
            raise ValueError("pitted_region_mask must span the region and mark every pitted cell")
        labels, count = ndimage.label(mask)
        if count != c.pit_count:
            raise ValueError("pitted_region_mask disagrees with the four-connected pit_count")
        largest = np.bincount(labels.ravel())[1:].max()
        if count > 1:
            centres = ndimage.center_of_mass(mask, labels, range(1, count + 1))
            # The first neighbour is the point itself. Cropping preserves distances.
            nearest = KDTree(centres).query(centres, k=2)[0][:, 1] * pitch
            for name, expected in (("pit_spacing_min_in", nearest.min()),
                                   ("pit_spacing_mean_in", nearest.mean())):
                recorded = _v.non_negative(name, getattr(c, name))
                if not math.isclose(recorded, expected, rel_tol=1e-9, abs_tol=1e-12):
                    raise ValueError(f"{name} disagrees with pitted_region_mask and row_spacing_in")
    if largest != c.largest_pit_cells:
        raise ValueError("largest_pit_cells disagrees with the pitted region")
    # Equivalent LTA grid: uniform effective thickness over the pitted-region
    # axial extent. Explicit pitch preserves even a single physical row's
    # extent without inferring geometry from a one-index grid.
    eq_grid = pd.DataFrame(
        np.full((n_rows, 1), net_avg),
        index=np.arange(n_rows, dtype=float) * pitch,
    )

    # The characterized extent is passed as the flaw length: the engine's own
    # flaw mask (0.9 x nominal) can disagree with a custom population
    # threshold and would otherwise shorten the equivalent LTA (#3851).
    engine = Level2Engine(
        assessment_type="LML",
        nominal_od_in=nominal_od_in,
        nominal_wt_in=nominal_wt_in,
        t_min_in=t_min_in,
        rsf_a=rsf_a,
        row_spacing_in=pitch,
        flaw_length_in=length,
    )
    result = engine.evaluate(eq_grid)

    representation = []
    # An assumed axial pitch sets the equivalent-LTA length; an ACCEPT built
    # on it is withheld like the other representation flags (#3279 A20).
    if c.row_spacing_source == "assumed_unit_spacing":
        representation.append(flagged(
            "pitting.row_spacing_assumed",
            "Axial pitch is assumed; supply row_spacing_in or physical index spacing.",
        ))
    if not within_limit(rt_min, net_min / c.nominal_wt_in):
        representation.append(flagged(
            "pitting.deep_ligament",
            "Remaining deepest ligament after FCA is below rt_min; the mean-wall "
            "equivalent LTA does not represent the deepest pit.",
        ))
    if c.t_min_pit_in < c.t_avg_pit_in and not math.isclose(
            c.t_min_pit_in, c.t_avg_pit_in, rel_tol=1e-9):
        representation.append(flagged(
            "pitting.nonuniform_depth",
            "Nonuniform pit depths: mean-depth equivalent-LTA conservatism is not established.",
        ))
    if representation:
        result["applicability"] = merge(result.get("applicability"), *representation)
        result["equivalent_lta_verdict"] = result["verdict"]
        if result["verdict"] == "ACCEPT":
            result["verdict"] = "NOT_EVALUATED"

    result["assessment_type"] = "PITTING"
    result["assessment_basis"] = _ASSESSMENT_BASIS
    result["equivalent_lta"] = {
        "pit_threshold_in": cutoff,
        "effective_thickness_in": net_avg,
        "effective_depth_in": c.avg_pit_depth_in + fca_in,
        "axial_extent_in": length,
        "axial_rows": n_rows,
        "row_spacing_in": pitch,
        "row_spacing_source": c.row_spacing_source,
        "source_pit_count": c.pit_count,
    }
    result["pit_couples"] = pit_couple_data(c)
    return result


# --- One-call convenience ---------------------------------------------------

def assess_pitting(
    grid_df: pd.DataFrame,
    *,
    nominal_od_in: float,
    nominal_wt_in: float,
    t_min_in: float,
    rsf_a: float = 0.9,
    fca_in: float = 0.0,
    pit_threshold_fraction: float = DEFAULT_PIT_THRESHOLD_FRACTION,
    rt_min: float = DEFAULT_RT_MIN,
    row_spacing_in: Optional[float] = None,
) -> dict:
    """Characterize + Level 1 screen + Level 2 equivalent-LTA in one call.

    Returns:
        dict with keys ``characterization`` (:class:`PitFieldCharacterization`),
        ``level1`` (dict), ``level2`` (dict incl. ``assessment_basis`` and
        ``pit_couples``), ``routing`` (the router's ``routing_basis``) and
        ``required_actions`` (list; crack examination whenever pits exist).
    """
    char = characterize_pit_field(
        grid_df, nominal_wt_in, pit_threshold_fraction=pit_threshold_fraction,
        row_spacing_in=row_spacing_in,
    )
    l1 = screen_pitting_level1(char, t_min_in=t_min_in, fca_in=fca_in, rt_min=rt_min)
    l2 = assess_pitting_level2_equivalent_lta(
        char,
        nominal_od_in=nominal_od_in,
        nominal_wt_in=nominal_wt_in,
        t_min_in=t_min_in,
        rsf_a=rsf_a,
        fca_in=fca_in,
        rt_min=rt_min,
    )
    from .ffs_router import routing_basis_or_unavailable

    routing = routing_basis_or_unavailable(grid_df, nominal_od_in, nominal_wt_in)
    action = crack_examination_action(char)
    return {"characterization": char, "level1": l1, "level2": l2,
            "routing": routing,
            "required_actions": [action] if action else []}


def router(cfg):
    """Dispatch the offline screening workflow without changing assessment physics."""
    from .pitting_workflow import router as workflow_router

    return workflow_router(cfg)
