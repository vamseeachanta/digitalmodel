"""
ABOUTME: Data models for parametric hull analysis — configuration, sweep
results, shallow water classification, and bank effect containers.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from decimal import Decimal
from enum import Enum
from typing import Any, Optional

import numpy as np
from pydantic import BaseModel, Field, field_validator

from digitalmodel.common import validate


# ---------------------------------------------------------------------------
# Enums
# ---------------------------------------------------------------------------


class DepthClassification(str, Enum):
    """PIANC (1992) bands, reported by Rzeszutko et al. (2026), section 1.

    Exact boundaries are assigned to the shallower class by convention here.
    """

    DEEP = "deep"                  # h/T > 3.0
    MEDIUM = "medium"              # 1.5 < h/T <= 3.0
    SHALLOW = "shallow"            # 1.2 < h/T <= 1.5
    VERY_SHALLOW = "very_shallow"  # h/T <= 1.2


class BankSlopeType(str, Enum):
    """PIANC 121 bank slope categories."""

    GENTLE = "gentle"      # >= 1:3 (or flatter)
    MODERATE = "moderate"  # ~1:2
    STEEP = "steep"        # 1:1 or vertical


# ---------------------------------------------------------------------------
# Configuration models
# ---------------------------------------------------------------------------


class SweepConfig(BaseModel):
    """Full configuration for a parametric hull BEM sweep."""

    # Hull parametric space
    base_hull_id: str
    ranges: dict[str, Any] = Field(
        default_factory=dict,
        description="Dict of param_name -> ParametricRange",
    )
    fixed_params: dict[str, float] = Field(default_factory=dict)

    # Wave conditions
    t_min: float = Field(3.0, description="Min wave period [s]")
    t_max: float = Field(25.0, description="Max wave period [s]")
    n_periods: int = Field(30, description="Number of wave periods")
    headings_deg: list[float] = Field(
        default_factory=lambda: [0.0, 45.0, 90.0, 135.0, 180.0],
    )
    water_depth: float = Field(
        default=float("inf"), description="Water depth [m], inf=deep"
    )
    rho: float = 1025.0

    # Mesh generation
    target_panels: int = Field(1000, ge=100, le=10000)
    symmetry: bool = True

    # Solver
    n_jobs: int = Field(1, ge=1)

    # Forward speed (optional)
    forward_speed_ms: Optional[float] = Field(
        None, description="Forward speed [m/s], None=stationary"
    )


# Fewest samples over the 4 LOA (-2 to +2 LOA) passing window: the step is
# then at most 4 LOA / 100 = LOA/25, and the sampled peaks stay within 0.4 %
# of a 4000-sample reference for the test case (#6744 round 3).
MIN_STAGGER_N_POINTS = 100


class PassingShipSweepConfig(BaseModel):
    """Configuration for parametric passing ship force sweeps."""

    separations_m: list[float] = Field(
        ..., description="Lateral separation distances [m]"
    )
    speeds_ms: list[float] = Field(
        ..., description="Passing ship speeds [m/s]"
    )
    water_depths_m: list[float] = Field(
        ..., description="Water depths to evaluate [m]"
    )
    stagger_n_points: Optional[int] = Field(
        None,
        description=(
            "Samples over the -2 to +2 LOA track of each time history, a whole "
            "number of at least 100 so that the step is at most LOA/25; None "
            "keeps the 1 s time step (#6744). Each peak is the largest sampled "
            "value, so a coarser count would under-read it (-27 % sway at 11 "
            "samples for 200 m hulls 60 m apart at 3 m/s)"
        ),
    )
    parallel: bool = Field(
        False,
        strict=True,
        description="Must be False: scenarios run in series (#6744)",
    )
    accept_placeholder_depth_factor: bool = Field(
        False,
        strict=True,
        description=(
            "Accept the uncited finite-depth factor of the passing-ship "
            "calculator (#4979 PS-04); a finite depth is refused otherwise"
        ),
    )

    @field_validator("stagger_n_points", mode="before")
    @classmethod
    def _whole_sample_count(cls, value: object) -> Optional[int]:
        if value is None:
            return None
        try:
            count = validate.finite("stagger_n_points", value)
        except TypeError as exc:  # pydantic reports ValueError only
            raise ValueError(str(exc)) from exc
        if count < MIN_STAGGER_N_POINTS or count != int(count):
            raise ValueError(
                "stagger_n_points must be a whole number of at least "
                f"{MIN_STAGGER_N_POINTS} (step at most LOA/25), got {value!r}"
            )
        return int(count)

    @field_validator("parallel")
    @classmethod
    def _serial_only(cls, value: bool) -> bool:
        if value:
            raise ValueError(
                "parallel=True is not implemented; scenarios run in series (#6744)"
            )
        return value


# ---------------------------------------------------------------------------
# Result containers
# ---------------------------------------------------------------------------


@dataclass
class SweepResultEntry:
    """One hull variation's BEM + RAO results."""

    variation_id: str
    hull_params: dict[str, float]
    length_bp: float
    beam: float
    draft: float
    block_coefficient: Optional[float]
    bem_result: Any  # capytaine.BEMResult
    rao_result: Any  # capytaine.RAOResult
    depth_class: DepthClassification
    forward_speed_ms: float = 0.0
    metadata: dict = field(default_factory=dict)


@dataclass
class PassingShipSweepEntry:
    """One passing ship scenario result."""

    variation_id: str
    hull_params: dict[str, float]
    separation_m: float
    speed_ms: float
    water_depth_m: float
    peak_surge_N: float
    peak_sway_N: float
    peak_yaw_Nm: float
    depth_class: DepthClassification


@dataclass
class BankEffectResult:
    """Bank suction force result per PIANC 121."""

    lateral_force_N: float
    yaw_moment_Nm: float
    bank_clearance_m: float
    slope_type: BankSlopeType
    speed_ms: float
    water_depth_m: float


# ---------------------------------------------------------------------------
# Utility functions
# ---------------------------------------------------------------------------


def classify_depth(water_depth: float, draft: float) -> DepthClassification:
    """Classify h/T using the PIANC (1992) bands.

    Source: Rzeszutko, Zentari, Stachel and el Moctar (2026), Applied Ocean
    Research 176, 105289, section 1, doi:10.1016/j.apor.2026.105289.
    Independently reported in ITTC (2002), 23rd ITTC proceedings, volume I,
    Appendix A.1, p. 201: https://www.vliz.be/imisdocs/publications/139636.pdf.
    Both sources attribute the bands to PIANC (1992); no clause in PIANC 121
    or DNV-RP-C205 is asserted. Equalities are assigned to the shallower class by local convention:
    deep > 3; medium 1.5 < h/T <= 3; shallow 1.2 < h/T <= 1.5;
    very shallow <= 1.2. MEDIUM retains its API name for medium-deep water.
    Classification alone does not establish navigability or under-keel clearance.

    Parameters
    ----------
    water_depth : float
        Water depth in metres.  Use ``float('inf')`` for deep water.
    draft : float
        Vessel draft in metres (must be > 0).

    Returns
    -------
    DepthClassification
    """
    for name, value in (("water_depth", water_depth), ("draft", draft)):
        if isinstance(value, (bool, np.bool_)) or np.ma.is_masked(value):
            raise ValueError(f"{name} must be a measured dimension")
    if not np.isfinite(draft) or draft <= 0:
        raise ValueError("draft must be finite and > 0")
    if np.isnan(water_depth) or water_depth <= 0:
        raise ValueError("water_depth must be positive (or +inf)")
    if water_depth == float("inf"):
        return DepthClassification.DEEP
    # Compare the supplied decimal dimensions before binary division can
    # move an exact boundary into the deeper band. Keep adjacent inputs distinct.
    depth, draught = Decimal(str(water_depth)), Decimal(str(draft))
    if depth > 3 * draught:
        return DepthClassification.DEEP
    elif depth > Decimal("1.5") * draught:
        return DepthClassification.MEDIUM
    elif depth > Decimal("1.2") * draught:
        return DepthClassification.SHALLOW
    else:
        return DepthClassification.VERY_SHALLOW


__all__ = [
    "DepthClassification",
    "BankSlopeType",
    "SweepConfig",
    "PassingShipSweepConfig",
    "SweepResultEntry",
    "PassingShipSweepEntry",
    "BankEffectResult",
    "classify_depth",
]
