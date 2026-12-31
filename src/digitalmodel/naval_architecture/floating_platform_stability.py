# ABOUTME: Floating platform stability — FPSO/semi/sub/spar/TLP/barge stability analysis
# ABOUTME: Intact and damaged stability per SNAME PNA and IMO IS Code
"""
Floating platform stability analysis.

Computes intact stability criteria (GM, GZ curves, wind heel, area criteria)
for FPSO, semi-submersible, spar, TLP, and barge platforms.

References:
    - SNAME, Principles of Naval Architecture, Ch. 3
    - IMO IS Code (Intact Stability Code)
    - DNV-OS-C101: Design of offshore steel structures
    - API RP 2SK: Stationkeeping systems
"""

import math
from dataclasses import dataclass
from enum import Enum
from typing import Optional

import numpy as np

from digitalmodel.naval_architecture._checks import finite, positive
from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.naval_architecture.reference_constants import IMO_AREA_30_40_MIN


class PlatformType(Enum):
    FPSO = "fpso"
    SEMISUB = "semisubmersible"
    SPAR = "spar"
    TLP = "tlp"
    BARGE = "barge"


@dataclass
class StabilityCriteria:
    """IMO IS Code stability criteria."""
    min_gm_m: float           # Minimum metacentric height, m
    max_gz_m: float           # Maximum GZ arm, m (at heel > 30 deg)
    min_gz_at_30deg: float     # GZ at 30 deg heel, m
    min_area_0_to_30: float    # Area under GZ curve 0-30 deg, m-rad
    min_area_0_to_40: float    # Area under GZ curve 0-40 deg, m-rad
    min_angle_max_gz: float    # Angle of max GZ, degrees
    # Area under GZ from 30 deg to 40 deg (or the flooding angle if less),
    # m-rad. None: the row sets no such limit (#6301).
    min_area_30_to_40: Optional[float] = None
    # True: IS Code Part A 2.2.2 reading, the largest GZ at a heel of 30 deg
    # or more (up to the flooding angle when given) meets min_gz_at_30deg.
    # False: GZ at 30 deg itself must meet it.
    gz_at_or_beyond_30: bool = False


# Intact stability criteria by platform type.
# The FPSO and barge rows apply the general criteria of the 2008 IS Code
# (IMO MSC.267(85)), Part A 2.2.1 to 2.2.4. The semisubmersible, spar and TLP
# rows are not traced to a source (#6239) and set no 30-40 deg area limit.
STABILITY_CRITERIA = {
    PlatformType.FPSO: StabilityCriteria(
        min_gm_m=0.15,
        max_gz_m=0.20,
        min_gz_at_30deg=0.20,
        min_area_0_to_30=0.055,
        min_area_0_to_40=0.090,
        min_angle_max_gz=25.0,
        min_area_30_to_40=IMO_AREA_30_40_MIN,
        gz_at_or_beyond_30=True,
    ),
    PlatformType.SEMISUB: StabilityCriteria(
        min_gm_m=1.0,
        max_gz_m=0.15,
        min_gz_at_30deg=0.15,
        min_area_0_to_30=0.05,
        min_area_0_to_40=0.08,
        min_angle_max_gz=20.0,
    ),
    PlatformType.SPAR: StabilityCriteria(
        min_gm_m=2.0,
        max_gz_m=0.40,
        min_gz_at_30deg=0.35,
        min_area_0_to_30=0.10,
        min_area_0_to_40=0.18,
        min_angle_max_gz=35.0,
    ),
    PlatformType.TLP: StabilityCriteria(
        min_gm_m=1.0,
        max_gz_m=0.15,
        min_gz_at_30deg=0.15,
        min_area_0_to_30=0.05,
        min_area_0_to_40=0.08,
        min_angle_max_gz=20.0,
    ),
    PlatformType.BARGE: StabilityCriteria(
        min_gm_m=0.15,
        max_gz_m=0.20,
        min_gz_at_30deg=0.20,
        min_area_0_to_30=0.055,
        min_area_0_to_40=0.090,
        min_angle_max_gz=25.0,
        min_area_30_to_40=IMO_AREA_30_40_MIN,
        gz_at_or_beyond_30=True,
    ),
}


@dataclass
class StabilityResult:
    """Stability analysis result."""
    gm_m: float               # Metacentric height, m
    kz_m: Optional[float]     # KG, m, when known
    kb_m: Optional[float]     # KB, m, when known
    bm_m: Optional[float]     # BM, m, when known
    max_gz_m: float           # Maximum righting arm, m
    heel_at_max_gz: float     # Heel angle at max GZ, degrees
    gz_at_30deg: Optional[float]  # GZ at 30 degrees, m, if covered
    area_0_to_30: float       # Area under GZ, 0-30 deg, m-rad
    area_0_to_40: float       # Area under GZ, 0-40 deg (or flooding), m-rad
    wind_criterion_ok: bool    # Wind heel passing
    intact: bool               # All IMO criteria satisfied
    area_30_to_40: float = 0.0  # Area under GZ, 30-40 deg (or flooding), m-rad
    area_limit_deg: float = 40.0  # Upper limit of the 0-40 and 30-40 areas, deg
    flooding_angle_deg: Optional[float] = None  # Flooding angle used, deg
    gz_at_or_beyond_30_m: Optional[float] = None  # Largest GZ at 30 deg or more, m
    heel_at_gz_beyond_30_deg: Optional[float] = None  # Heel of that GZ, deg
    wind_equilibrium_deg: Optional[float] = None


@dataclass
class WindHeelResult:
    """Wind heel analysis."""
    heel_angle_deg: float     # Steady wind heel, degrees
    wind_pressure_kpa: float  # Design wind pressure
    heeling_arm_m: float      # Heeling moment arm
    passing: bool              # Within allowable limit
    wind_arm_m: Optional[float] = None  # moment divided by displacement weight
    limit_deg: float = 16.0


def compute_gm(
    displacement_t: float,
    kg_m: float,
    kb_m: float,
    waterplane_area_m2: float,
    gamma_sw: float = 1.025,
    *,
    waterplane_inertia_m4: Optional[float] = None,
) -> float:
    """Compute metacentric height.

    GM = KB + BM - KG, with BM = I_wp / V.

    Args:
        displacement_t: displacement in tonnes
        kg_m: vertical center of gravity from keel
        kb_m: vertical center of buoyancy from keel
        waterplane_area_m2: waterplane area; checked, but not used in BM
        gamma_sw: density of the water, t/m³
        waterplane_inertia_m4: second moment of the waterplane area about the
            heel axis, m⁴. For a rectangle of length L and breadth B it is
            L B³ / 12. For a column-stabilised unit, sum I + A d² over the
            columns.

    Returns:
        GM in meters.

    Raises:
        ValueError: For a nonpositive or nonfinite displacement, area, density
            or inertia, or when ``waterplane_inertia_m4`` is not given. The
            area alone does not define BM.
    """
    positive(
        displacement_t=displacement_t,
        waterplane_area_m2=waterplane_area_m2,
        gamma_sw=gamma_sw,
    )
    finite(kg_m=kg_m, kb_m=kb_m)
    # NA-06: the previous term, area**1.5 / (12 V), has no unit of length.
    if waterplane_inertia_m4 is None:
        raise ValueError(
            "waterplane_inertia_m4 is required: the waterplane area alone does "
            "not define BM = I_wp / V"
        )
    positive(waterplane_inertia_m4=waterplane_inertia_m4)
    volume_m3 = displacement_t / gamma_sw
    return kb_m + waterplane_inertia_m4 / volume_m3 - kg_m


def compute_gz_curve(
    gm_m: float,
    heel_angles_deg: Optional[list[float]] = None,
    kg_m: Optional[float] = None,
    kn_values: Optional[list[float]] = None,
    kn_angles_deg: Optional[list[float]] = None,
) -> list[tuple[float, float]]:
    """Compute GZ curve from GM or cross curves.

    GZ = GM * sin(heel)  (small angles, wall-sided)
    GZ = KN - KG * sin(heel)  (cross curves method)

    Args:
        gm_m: metacentric height. Not used with ``kn_values``: GZ then comes
            from KN and KG only (#5484).
        heel_angles_deg: list of heel angles
        kg_m: KG for the cross-curve method; required with ``kn_values``
        kn_values: optional KN values from cross curves
        kn_angles_deg: heel angle of each KN value, increasing. The default is
            5 degree steps from 0.

    Returns:
        List of (heel_deg, gz_m) pairs.

    Raises:
        ValueError: For nonfinite input, KN without KG, KG or KN angles
            without KN values, KN values that do not match their angles, or
            a heel angle outside the KN table.
    """
    if heel_angles_deg is None:
        heel_angles_deg = list(range(0, 91, 5))
    finite(gm_m=gm_m)
    for heel in heel_angles_deg:
        finite(heel_angles_deg=heel)

    if kn_values is None:
        if kn_angles_deg is not None:
            raise ValueError("kn_angles_deg needs kn_values")
        if kg_m is not None:
            raise ValueError(
                "kg_m needs kn_values: GZ = GM sin(heel) does not use KG"
            )
        return [(heel, gm_m * math.sin(math.radians(heel))) for heel in heel_angles_deg]

    if kg_m is None:
        raise ValueError("kg_m is required with kn_values (GZ = KN - KG sin(heel))")
    finite(kg_m=kg_m)
    if kn_angles_deg is None:
        kn_angles_deg = [5.0 * i for i in range(len(kn_values))]
    if not kn_values or len(kn_values) != len(kn_angles_deg):
        raise ValueError("kn_values and kn_angles_deg need equal, nonzero lengths")
    for angle, kn in zip(kn_angles_deg, kn_values):
        finite(kn_angles_deg=angle, kn_values=kn)
    if any(b <= a for a, b in zip(kn_angles_deg, kn_angles_deg[1:])):
        raise ValueError("kn_angles_deg must be increasing")

    return [
        (
            heel,
            _interpolate_kn(heel, kn_angles_deg, kn_values)
            - kg_m * math.sin(math.radians(heel)),
        )
        for heel in heel_angles_deg
    ]


def _interpolate_kn(heel: float, angles: list[float], values: list[float]) -> float:
    """Linear KN at ``heel``; refuses to extrapolate."""
    if not angles[0] <= heel <= angles[-1]:
        raise ValueError(
            f"heel angle {heel} deg is outside the KN table "
            f"({angles[0]} to {angles[-1]} deg)"
        )
    for i, angle in enumerate(angles):
        if heel == angle:
            return values[i]
        if heel < angle:
            t = (heel - angles[i - 1]) / (angle - angles[i - 1])
            return values[i - 1] + t * (values[i] - values[i - 1])
    raise AssertionError("unreachable: heel is inside the table")


def compute_area_under_gz(
    gz_curve: list[tuple[float, float]],
    angle_start: float,
    angle_end: float,
) -> float:
    """Integrate the piecewise linear GZ curve over the covered interval (m-radians)."""
    finite(angle_start=angle_start, angle_end=angle_end)
    area = 0.0
    for (h0, gz0), (h1, gz1) in zip(gz_curve, gz_curve[1:]):
        if h1 <= h0:
            raise ValueError("gz_curve heel angles must be strictly increasing")
        a, b = max(angle_start, h0), min(angle_end, h1)
        if b > a:
            slope = (gz1 - gz0) / (h1 - h0)
            left = gz0 + slope * (a - h0)
            right = gz1 - slope * (h1 - b)
            area += 0.5 * (left + right) * math.radians(b - a)

    return area


#: 2008 IS Code Part A 2.3.1.2: the fixed steady-wind heel limit, deg.
STEADY_WIND_HEEL_MAX_DEG = 16.0
#: Part A 2.3.1.2: fraction of the deck-edge immersion angle, applied when less.
STEADY_WIND_HEEL_DECK_EDGE_FRACTION = 0.8


def steady_wind_heel_limit_deg(deck_edge_immersion_deg: Optional[float] = None) -> float:
    """Lesser of 16 deg and 0.8 x the deck-edge immersion angle, deg.

    None gives 16 deg. A deck-edge angle must be finite and positive.
    """
    if deck_edge_immersion_deg is None:
        return STEADY_WIND_HEEL_MAX_DEG
    positive(deck_edge_immersion_deg=deck_edge_immersion_deg)
    return min(
        STEADY_WIND_HEEL_MAX_DEG,
        STEADY_WIND_HEEL_DECK_EDGE_FRACTION * float(deck_edge_immersion_deg),
    )


def compute_wind_heel(
    wind_pressure_kpa: float,
    projected_area_m2: float,
    heeling_arm_m: float,
    displacement_t: float,
    gm_m: float,
    *,
    deck_edge_immersion_deg: Optional[float] = None,
    draught_m: Optional[float] = None,
    gz_curve: Optional[list[tuple[float, float]]] = None,
) -> WindHeelResult:
    """Compute steady wind heel angle.

    Wind heeling moment = p * A * l
    Righting moment = W * GZ, using GM * sin(heel) only without a curve.
    All inputs are finite reals. Pressure, area and arm are nonnegative.
    Displacement, GM and any supplied draught and deck angle are positive.

    Args:
        wind_pressure_kpa: design wind pressure
        projected_area_m2: projected area above water
        heeling_arm_m: full separation of wind and underwater pressure centres.
            With draught_m supplied, give the height above the waterplane.
        draught_m: optional draft for a reaction at half draft (IS Code A 2.3.2).
        displacement_t: displacement
        gm_m: metacentric height
        deck_edge_immersion_deg: heel at which the deck edge immerses, deg.
            When given, the limit is the lesser of 16 deg and 80 % of this
            angle (2008 IS Code, Part A 2.3.1.2). None applies 16 deg only:
            the deck-edge part of the limit is then not evaluated.
        gz_curve: optional finite (heel in degrees, GZ in metres) pairs at
            strictly increasing heels. Use the first rising intersection at
            nonnegative heel (MSC.267(85), Part A, figure 2.3.1).

    Returns:
        WindHeelResult with heel angle and pass/fail. As for an overloaded
        GM curve, 90 degrees denotes failure if no equilibrium is covered.
    """
    try:
        wind_pressure_kpa = validate.non_negative("wind_pressure_kpa", wind_pressure_kpa)
        projected_area_m2 = validate.non_negative("projected_area_m2", projected_area_m2)
        heeling_arm_m = validate.non_negative("heeling_arm_m", heeling_arm_m)
        displacement_t = validate.positive("displacement_t", displacement_t)
        gm_m = validate.positive("gm_m", gm_m)
        if draught_m is not None:
            heeling_arm_m += validate.positive("draught_m", draught_m) / 2
        if deck_edge_immersion_deg is not None:
            deck_edge_immersion_deg = validate.positive(
                "deck_edge_immersion_deg", deck_edge_immersion_deg)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc

    # kPa times m² gives kN, and a tonne times m/s² gives kN.
    lever = validate.finite(
        "wind lever", wind_pressure_kpa * projected_area_m2 * heeling_arm_m / (displacement_t * 9.81)
    )
    if gz_curve is None:
        heel_deg = math.degrees(math.asin(min(1.0, lever / gm_m)))
    else:
        curve = validate.finite_values("gz_curve", gz_curve)
        if curve.ndim != 2 or curve.shape[1] != 2 or len(curve) < 2:
            raise ValueError("gz_curve needs at least two (heel, GZ) pairs")
        if (curve[1:, 0] <= curve[:-1, 0]).any():
            raise ValueError("gz_curve heel angles must be strictly increasing")
        heel_deg = 90.0
        for (h0, g0), (h1, g1) in zip(curve, curve[1:]):
            if g0 <= lever <= g1 and g1 > g0:
                angle = h0 + (h1 - h0) * (lever - g0) / (g1 - g0)
                if angle >= 0:
                    heel_deg = float(angle)
                    break

    # 2008 IS Code Part A 2.3.1.2: steady wind heel not more than 16 deg or
    # 80 % of the deck-edge immersion angle, whichever is less (#6239).
    # A heeling moment above W*GM has no equilibrium (heel clamped to 90 deg),
    # which fails this limit.
    limit_deg = steady_wind_heel_limit_deg(deck_edge_immersion_deg)
    passing = within_limit(abs(heel_deg), limit_deg)

    return WindHeelResult(
        heel_angle_deg=heel_deg,
        wind_pressure_kpa=wind_pressure_kpa,
        heeling_arm_m=heeling_arm_m,
        passing=passing,
        wind_arm_m=lever,
        limit_deg=limit_deg,
    )


def _gz_at(curve: list[tuple[float, float]], heel: float) -> Optional[float]:
    """Linear GZ at ``heel``; None outside the curve."""
    for h, gz in curve:
        if h == heel:
            return gz
    for (h0, gz0), (h1, gz1) in zip(curve, curve[1:]):
        if h0 <= heel <= h1:
            return gz0 + (heel - h0) / (h1 - h0) * (gz1 - gz0)
    return None


def check_intact_stability(
    platform_type: str,
    gm_m: float,
    gz_curve: list[tuple[float, float]],
    wind_result: WindHeelResult,
    *,
    flooding_angle_deg: Optional[float] = None,
) -> StabilityResult:
    """Screen intact stability against the selected thresholds.

    For the FPSO and barge rows these are the general criteria of the 2008
    IS Code, Part A 2.2: areas under GZ to 30 deg (0.055 m-rad), to 40 deg
    or the flooding angle (0.090 m-rad) and between 30 deg and 40 deg or the
    flooding angle (0.030 m-rad); GZ of 0.20 m at a heel of 30 deg or more;
    maximum GZ at 25 deg or more; initial GM of 0.15 m. Even at zero wind,
    the first nonnegative rising intersection of GZ with the wind arm must
    meet the supplied heel limit, capped at 16 deg (Part A 2.3.1.2).

    Args:
        platform_type: one of 'fpso', 'semisubmersible', 'spar', 'tlp',
            'barge', or a PlatformType
        gm_m: finite signed metacentric height in metres
        gz_curve: finite real (heel_deg, gz_m) pairs with strictly increasing
            heels. An empty or incomplete curve cannot pass.
        wind_result: WindHeelResult with finite signed heel, nonnegative
            pressure and arms, positive limit and Boolean passing flag.
            A missing wind_arm_m uses the legacy GM and heel estimate.
        flooding_angle_deg: finite positive angle at which openings without
            weathertight closures immerse. Below 40 deg it ends the 0-40 and 30-40
            areas, and the curve beyond it is not counted. None means
            40 deg is used: no opening is taken to flood before 40 deg.

    Returns:
        A pass requires data spanning 0 deg through 40 deg (or the flooding
        angle, which must then be 30 deg or more). Areas on shorter records
        cover only the supplied interval. GM alone cannot determine the
        individual values of KG, KB and BM.

    Raises:
        ValueError: for an unknown platform type, nonfinite input, heel
            angles that do not strictly increase, or a flooding angle that
            is not finite and positive.
    """
    pt = PlatformType(
        platform_type
        if isinstance(platform_type, PlatformType)
        else str(platform_type).lower()
    )
    criteria = STABILITY_CRITERIA[pt]
    if not isinstance(wind_result, WindHeelResult):
        raise ValueError("wind_result must be a WindHeelResult")
    if not isinstance(wind_result.passing, (bool, np.bool_)):
        raise ValueError("wind_result.passing must be boolean")
    try:
        gm_m = validate.finite("gm_m", gm_m)
        heel_deg = abs(validate.finite("heel_angle_deg", wind_result.heel_angle_deg))
        validate.non_negative("wind_pressure_kpa", wind_result.wind_pressure_kpa)
        validate.non_negative("heeling_arm_m", wind_result.heeling_arm_m)
        wind_limit = validate.positive("limit_deg", wind_result.limit_deg)
        arm = wind_result.wind_arm_m
        if arm is None:
            arm = gm_m * math.sin(math.radians(heel_deg))
        else:
            arm = validate.non_negative("wind_arm_m", arm)
        if flooding_angle_deg is not None:
            flooding_angle_deg = validate.positive("flooding_angle_deg", flooding_angle_deg)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc

    values = validate.finite_values("gz_curve", gz_curve)
    if values.shape != (0,) and (values.ndim != 2 or values.shape[1] != 2):
        raise ValueError("gz_curve must contain (heel, GZ) pairs")
    curve = list(map(tuple, values.tolist()))
    if any(h1 <= h0 for (h0, _), (h1, _) in zip(curve, curve[1:])):
        raise ValueError("gz_curve heel angles must be strictly increasing")

    limit = 40.0
    if flooding_angle_deg is not None:
        limit = min(limit, flooding_angle_deg)
        # IS Code 2.2.1: the curve beyond the flooding angle does not count.
        end_gz = _gz_at(curve, flooding_angle_deg)
        if end_gz is not None:
            curve = [p for p in curve if p[0] < flooding_angle_deg]
            curve.append((flooding_angle_deg, end_gz))

    # Extract GZ curve metrics
    max_gz = 0.0
    heel_at_max = 0.0
    for heel, gz in curve:
        if gz > max_gz:
            max_gz = gz
            heel_at_max = heel

    gz_at_30 = _gz_at(curve, 30.0)
    gz_beyond, heel_beyond = gz_at_30, (30.0 if gz_at_30 is not None else None)
    if gz_at_30 is not None:
        for heel, gz in curve:
            if heel > 30.0 and gz > gz_beyond:
                gz_beyond, heel_beyond = gz, heel

    area_30 = compute_area_under_gz(curve, 0, 30)
    area_40 = compute_area_under_gz(curve, 0, limit)
    area_30_40 = compute_area_under_gz(curve, 30, limit) if limit > 30 else 0.0

    covers_range = (
        len(curve) >= 2 and curve[0][0] <= 0 and curve[-1][0] >= limit and limit >= 30
    )
    gz_checked = gz_beyond if criteria.gz_at_or_beyond_30 else gz_at_30
    gz_at_30_ok = gz_checked is not None and within_limit(criteria.min_gz_at_30deg, gz_checked)
    area_30_ok = within_limit(criteria.min_area_0_to_30, area_30)
    area_40_ok = within_limit(criteria.min_area_0_to_40, area_40)
    area_30_40_ok = criteria.min_area_30_to_40 is None or within_limit(
        criteria.min_area_30_to_40, area_30_40
    )
    max_gz_ok = within_limit(criteria.max_gz_m, max_gz)
    angle_max_ok = within_limit(criteria.min_angle_max_gz, heel_at_max)
    # A listed hull can have nonzero equilibrium heel even in calm water.
    equilibrium = None
    for (a, g0), (b, g1) in zip(curve, curve[1:]):
        if g0 <= arm < g1:
            angle = a + (arm - g0) * (b - a) / (g1 - g0)
            if angle >= 0:
                equilibrium = angle
                break
    wind_ok = (
        bool(wind_result.passing)
        and within_limit(heel_deg, STEADY_WIND_HEEL_MAX_DEG)
        and equilibrium is not None
        and within_limit(equilibrium, min(STEADY_WIND_HEEL_MAX_DEG, wind_limit))
    )

    intact = (
        covers_range and within_limit(criteria.min_gm_m, gm_m)
        and gz_at_30_ok
        and area_30_ok
        and area_40_ok
        and area_30_40_ok
        and max_gz_ok
        and angle_max_ok
        and wind_ok
    )

    return StabilityResult(
        gm_m=float(gm_m),
        kz_m=None,
        kb_m=None,
        bm_m=None,
        max_gz_m=max_gz,
        heel_at_max_gz=heel_at_max,
        gz_at_30deg=gz_at_30,
        area_0_to_30=area_30,
        area_0_to_40=area_40,
        wind_criterion_ok=wind_ok,
        wind_equilibrium_deg=equilibrium,
        intact=bool(intact),
        area_30_to_40=area_30_40,
        area_limit_deg=limit,
        flooding_angle_deg=flooding_angle_deg,
        gz_at_or_beyond_30_m=gz_beyond,
        heel_at_gz_beyond_30_deg=heel_beyond,
    )
