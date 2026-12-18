"""Area-intensity screen for equal-area thickness grids on one face.

Rec. 84 Rev.1 discusses pitting extent on container ships. UR Z10.4 Rev.18
1.2.16, Fig. 1 and 8.2.1 supply the separate scattered-pitting reference.
No local relaxation of the general renewal floor is taken.
"""
from .screen import (
    decimal, fraction, governing_status, lower_bound_mm, not_evaluated, number,
    source, thickness_status,
)

_MM_PER_INCH = 25.4


def _field(grid, row, threshold, limit):
    import pandas as pd

    from digitalmodel.asset_integrity.assessment.pitting import characterize_pit_field

    if (not isinstance(grid, list) or not grid
            or any(not isinstance(line, list) or not line or len(line) != len(grid[0])
                   for line in grid)):
        raise ValueError("grids_mm requires nonempty rectangular grids")
    for line in grid:
        for reading in line:
            number({"grid reading": reading}, "grid reading")
    # Estimate local contrast against representative background, not as-built
    # thickness. Uniform general corrosion must not turn every cell into a pit.
    background = row["measured_mm"]
    if background == 0:
        return {"status": "RENEW", "reason": "Fully consumed representative thickness"}
    readings = pd.DataFrame(grid, dtype=float)
    # Preserve exact threshold ties in the caller's units. Changing the
    # multiplication order during conversion can otherwise create a false pit.
    nominal_in = background / _MM_PER_INCH
    cutoff_mm = float(decimal(background) * decimal(threshold))
    grid_in = (readings / _MM_PER_INCH).mask(readings == cutoff_mm, threshold * nominal_in)
    field = characterize_pit_field(grid_in, nominal_in, pit_threshold_fraction=threshold)
    intensity = field.pitted_cell_fraction
    label = "NONE" if intensity == 0 else "SCATTERED" if intensity < limit else "AT_OR_ABOVE_LIMIT"
    # Keep the minimum in the original units for comparisons at renewal.
    minimum = float(readings.to_numpy().min())
    lower = lower_bound_mm(minimum, row["uncertainty_mm"])
    status = thickness_status(lower, row["renewal_mm"], row["monitor_boundary_mm"])
    if intensity >= limit and status != "RENEW":
        status = "NOT_EVALUATED"
    result = {"status": status, "intensity_class": label, "intensity_percent": 100 * intensity,
              "pit_count": field.pit_count, "pitted_cells": field.pitted_cell_count,
              "total_cells": field.total_valid_cells, "threshold_mm": cutoff_mm,
              "minimum_mm": minimum, "lower_bound_mm": lower}
    if status == "NOT_EVALUATED":
        result["reason"] = "At or above the selected scattered-pitting limit. Obtain survey review."
    return result


def pitting_screen(block, local):
    """Missing grid coverage cannot clear a survey or mask a known renewal."""
    if block is None:
        return not_evaluated("Supply equal-area thickness grids for pitting intensity")
    source(block)
    threshold = fraction(block, "pit_threshold_fraction")
    limit = fraction(block, "scattered_limit_fraction")
    grids = block.get("grids_mm")
    if not isinstance(grids, dict) or not grids or grids.keys() - local.keys():
        raise ValueError("grids_mm must map known element IDs to thickness grids")
    fields = {key: _field(grid, local[key], threshold, limit) for key, grid in grids.items()}
    missing = sorted(local.keys() - grids.keys())
    statuses = [field["status"] for field in fields.values()]
    if missing:
        statuses.append("NOT_EVALUATED")
    return {"status": governing_status(statuses), "fields": fields, "missing_grids": missing,
            "pit_threshold_fraction": threshold, "scattered_limit_fraction": limit,
            "source": block["source"],
            "basis": "IACS Rec. 84 Rev.1 gives survey context. UR Z10.4 Rev.18 Fig. 1 and "
                     "8.2.1 provide the scattered-pitting reference for double-hull oil tankers.",
            "limitation": "Equal-area cell coverage estimates intensity. The grid minimum is "
                          "screened against general renewal without local pit credit."}
