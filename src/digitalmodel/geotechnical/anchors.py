# ABOUTME: Anchor holding capacity: drag anchors (US Navy power law) and suction caissons in clay.
# ABOUTME: Suction capacity is the lower of two failure mechanisms, never their sum.
"""Anchor holding capacity for drag anchors and suction caissons.

Implements:
- drag_anchor_capacity: holding capacity from the published US Navy curves
- suction_anchor_capacity: lower of two uplift mechanisms for a caisson in clay
- check_anchor_fos: capacity-to-demand comparison with a caller-selected criterion

References, by title only:
- NAVFAC SP-2209-OCN, Handbook for Marine Geotechnical Engineering (February
  2012, approved for public release): Section 7.5.2, Equation 7-2 and Table 7.5-1.
- DNV-RP-E301, Design and Installation of Fluke Anchors. This is the DNV practice
  for drag (fluke) anchors. DNV-RP-E302 covers plate anchors and does not apply.
- DNV-RP-E303, Geotechnical Design and Installation of Suction Anchors in Clay.

The drag anchor numbers come from the handbook, not from DNV-RP-E301.
Ratio checks do not verify standard acceptance factors.
"""
from dataclasses import dataclass, field
import math

from digitalmodel.common.limits import within_limit


# One kip (1000 lbf) in kN.
KN_PER_KIP = 4.4482216152605

# Handbook limits for Equation 7-2: valid from 200 lb; curves drawn to 100 kips.
MIN_DRAG_ANCHOR_WEIGHT_KN = 0.2 * KN_PER_KIP
MAX_PLOTTED_DRAG_ANCHOR_WEIGHT_KN = 100.0 * KN_PER_KIP

# (m, b) in H = m * W**b, with H and W in kips: anchor model -> handbook soil group.
# NAVFAC SP-2209-OCN, Table 7.5-1. None: the handbook gives no value.
DRAG_ANCHOR_POWER_LAW: dict[str, dict[str, tuple[float, float] | None]] = {
    "boss": {"soft": (24.1, 0.94), "hard": (31.0, 0.94)},
    "bruce_cast": {"soft": (3.9, 0.92), "hard": (39.6, 0.80)},
    "bruce_ffts": {"soft": (30.0, 0.92), "hard": (34.4, 0.94)},
    "bruce_ffts_mk4": {"soft": (42.5, 0.92), "hard": None},
    "bruce_twin_shank": {"soft": (22.7, 0.92), "hard": (24.1, 0.94)},
    "danforth": {"soft": (10.5, 0.92), "hard": (20.0, 0.80)},
    "flipper_delta": {"soft": (16.7, 0.92), "hard": None},
    "gs_ac14": {"soft": (10.5, 0.92), "hard": (20.0, 0.80)},
    "hook": {"soft": (22.7, 0.92), "hard": (15.9, 0.80)},
    "lwt": {"soft": (10.5, 0.92), "hard": (20.0, 0.80)},
    "moorfast": {"soft": (10.5, 0.92), "hard": (15.9, 0.80)},  # hard: 28 deg fluke
    "navmoor": {"soft": (24.1, 0.94), "hard": (31.0, 0.80)},
    "offdrill_ii": {"soft": (10.5, 0.92), "hard": (15.9, 0.80)},  # hard: 28 deg fluke
    "stato": {"soft": (24.1, 0.94), "hard": (28.7, 0.94)},  # hard: 30 deg fluke
    "stevdig": {"soft": (16.7, 0.92), "hard": (46.0, 0.80)},
    "stevfix": {"soft": (22.7, 0.92), "hard": (46.0, 0.80)},
    "stevin": {"soft": (16.7, 0.92), "hard": (26.2, 0.80)},
    "stevmud": {"soft": (30.0, 0.92), "hard": None},  # not suitable in hard soil
    "stevpris_mk3": {"soft": (22.7, 0.92), "hard": (24.1, 0.94)},
    "stevpris_mk5": {"soft": (42.5, 0.92), "hard": None},
    "stockless_fixed_fluke": {"soft": (5.5, 0.92), "hard": (11.1, 0.80)},
    # hard: 35 deg fluke angle; the next row is the same anchor at 48 deg.
    "stockless_movable_fluke": {"soft": (2.9, 0.92), "hard": (11.1, 0.80)},
    "stockless_movable_fluke_48deg": {"soft": None, "hard": (7.0, 0.80)},
}

# The handbook uses one set of curves for sand and for very stiff to hard clay.
DRAG_ANCHOR_SOIL_GROUP: dict[str, str] = {
    "soft_clay": "soft",
    "stiff_clay": "hard",
    "sand": "hard",
}

# Names accepted before December 2026 that do not identify one anchor model.
_RETIRED_ANCHOR_NAMES: dict[str, str] = {
    "stevpris": "state the model: stevpris_mk3 or stevpris_mk5",
    "bruce": (
        "state the model: bruce_cast, bruce_ffts, bruce_ffts_mk4 or bruce_twin_shank"
    ),
    "vryhof_stevshark": "the handbook publishes no curve for this anchor",
}

VALID_SOIL_TYPES = set(DRAG_ANCHOR_SOIL_GROUP)

# Default wall thickness for suction caissons (m).
DEFAULT_WALL_THICKNESS_M = 0.04


def _finite(name: str, value, requirement: str = "finite") -> float:
    """The value as a finite Python float, else ``ValueError``.

    A boolean (Python or NumPy) is refused: ``True`` would otherwise be read as
    1 (a 1 kN anchor, a 1 kPa strength). An integer too large for a float is
    refused with ``ValueError`` instead of the ``OverflowError`` of ``float()``.
    Text and other non-numbers keep the ``TypeError`` of ``math.isfinite``.
    """
    kind = getattr(getattr(value, "dtype", None), "kind", None)
    if isinstance(value, complex) or kind == "c":
        raise ValueError(f"{name} must be real")
    if isinstance(value, bool) or kind == "b":
        raise ValueError(f"{name} must be a number, not a boolean, got {bool(value)}")
    try:
        out = float(value) if math.isfinite(value) else math.nan
    except OverflowError:
        raise ValueError(
            f"{name} must be {requirement}, got an integer too large for a float"
        ) from None
    if not math.isfinite(out):
        raise ValueError(f"{name} must be {requirement}, got {value}")
    return out


def _finite_result(name: str, value: float) -> float:
    """Refuse a result that overflowed to infinity from finite inputs."""
    if not math.isfinite(value):
        raise ValueError(f"{name} is not finite for these inputs (float overflow)")
    return value


@dataclass
class DragAnchorResult:
    """Result of drag anchor holding capacity calculation.

    ``efficiency`` is holding capacity over weight in air at this weight. It
    falls as the anchor gets heavier, so it must not be reused at another weight.
    ``standard`` is the source of the numbers; ``design_standard`` names the DNV
    practice for this anchor type, which is not evaluated here.
    """

    holding_capacity_kn: float
    anchor_weight_kn: float
    efficiency: float
    soil_type: str
    anchor_type: str
    standard: str = "NAVFAC SP-2209-OCN"
    design_standard: str = "DNV-RP-E301"
    notes: list[str] = field(default_factory=list)


@dataclass
class SuctionAnchorResult:
    """Result of suction anchor capacity calculation.

    ``total_capacity_kn`` is the lower of ``plug_uplift_capacity_kn`` and
    ``wall_pullout_capacity_kn``. ``skin_friction_kn`` and
    ``reverse_end_bearing_kn`` are the two parts of that governing mechanism, so
    they add up to the total. ``governing_mechanism`` is ``"plug_uplift"`` or
    ``"wall_pullout"``.
    """

    total_capacity_kn: float
    skin_friction_kn: float
    reverse_end_bearing_kn: float
    governing_mechanism: str
    plug_uplift_capacity_kn: float
    wall_pullout_capacity_kn: float
    standard: str = "DNV-RP-E303"


@dataclass(frozen=True)
class FoSResult:
    """Capacity-to-demand ratio and outcome for an unverified caller criterion."""

    actual_fos: float
    required_fos: float
    passes: bool


def check_anchor_fos(
    capacity_kn: float,
    demand_kn: float,
    required_fos: float,
) -> FoSResult:
    """Compare capacity / demand with an explicit caller-selected ratio.

    Args:
        capacity_kn: Finite, nonnegative holding capacity (kN).
        demand_kn: Finite, positive load demand (kN).
        required_fos: Finite, positive dimensionless criterion. The caller
            selects this value; it is not a verified standard acceptance factor.

    Returns:
        FoSResult carrying the actual and required ratios and whether the actual
        ratio is greater than or equal to the required ratio. Equality passes;
        zero capacity fails every valid positive criterion.

    Raises:
        ValueError: If an input is nonfinite or outside its stated domain.
    """
    # Zero is the mathematical bound for nonnegative/positive quantities.
    capacity_kn = _finite("capacity_kn", capacity_kn, "finite and nonnegative")
    demand_kn = _finite("demand_kn", demand_kn, "finite and positive")
    required_fos = _finite("required_fos", required_fos, "finite and positive")
    if capacity_kn < 0:
        raise ValueError("capacity_kn must be finite and nonnegative")
    if demand_kn <= 0:
        raise ValueError("demand_kn must be finite and positive")
    if required_fos <= 0:
        raise ValueError("required_fos must be finite and positive")

    actual_fos = _finite_result("capacity_kn / demand_kn", capacity_kn / demand_kn)
    return FoSResult(
        actual_fos=actual_fos,
        required_fos=required_fos,
        passes=within_limit(required_fos, actual_fos),
    )


def drag_anchor_capacity(
    anchor_weight_kn: float,
    soil_type: str,
    anchor_type: str,
) -> DragAnchorResult:
    """Ultimate drag anchor holding capacity from the US Navy power law.

    H = m * W**b, with H and W in kips and (m, b) by anchor model and soil:
    NAVFAC SP-2209-OCN, Handbook for Marine Geotechnical Engineering, Equation
    7-2 and Table 7.5-1.

    Handbook warning for large anchors (Section 7.5.1): field tests showed that a
    fixed ratio of holding capacity to weight "may produce unsafe holding capacity
    predictions for large anchors", because the ratio falls as weight rises. This
    function used such a fixed ratio before December 2026.

    Conditions stated by the handbook:
    - The line pulls parallel to the seafloor, and the anchor is correctly set and
      dragged far enough to develop its full capacity.
    - The value covers the anchor and its buried chain together, with no factor of
      safety.
    - The equation applies to anchors of 200 lb (0.89 kN) or more.
    - The curves are drawn up to 100 kips (445 kN). Some stop earlier or are
      dashed: check Figures 7.5-1 and 7.5-2 before using a heavy anchor.
    - One set of curves covers sand and very stiff to hard clay.

    DNV-RP-E301, Design and Installation of Fluke Anchors, is the DNV practice for
    this anchor type. Its method is not implemented here.

    Args:
        anchor_weight_kn: Anchor weight in air (kN).
        soil_type: One of soft_clay, stiff_clay, sand.
        anchor_type: Anchor model, a key of DRAG_ANCHOR_POWER_LAW
            (e.g. stevpris_mk3, bruce_ffts).

    Returns:
        DragAnchorResult with holding capacity, the ratio at this weight, and a
        note when the weight is above the range of the published curves.

    Raises:
        ValueError: If the weight is not finite or is below 200 lb, the soil or
            anchor type is unknown, or the handbook gives no value for the pair.
    """
    anchor_weight_kn = _finite("anchor_weight_kn", anchor_weight_kn, "finite and positive")
    if anchor_weight_kn <= 0:
        raise ValueError("anchor_weight_kn must be finite and positive")

    for name, value in (("soil_type", soil_type), ("anchor_type", anchor_type)):
        if not isinstance(value, str):
            raise ValueError(f"{name} must be text, got {type(value).__name__}")

    if soil_type not in DRAG_ANCHOR_SOIL_GROUP:
        raise ValueError(
            f"Unknown soil type: {soil_type!r}. "
            f"Valid: {sorted(DRAG_ANCHOR_SOIL_GROUP)}"
        )

    if anchor_type not in DRAG_ANCHOR_POWER_LAW:
        hint = _RETIRED_ANCHOR_NAMES.get(
            anchor_type, f"Valid: {sorted(DRAG_ANCHOR_POWER_LAW)}"
        )
        raise ValueError(f"Unknown anchor type: {anchor_type!r}. {hint}")

    if anchor_weight_kn < MIN_DRAG_ANCHOR_WEIGHT_KN:
        raise ValueError(
            "anchor_weight_kn is below 200 lb (0.89 kN), the lower limit of the "
            "handbook power law"
        )

    parameters = DRAG_ANCHOR_POWER_LAW[anchor_type][DRAG_ANCHOR_SOIL_GROUP[soil_type]]
    if parameters is None:
        raise ValueError(
            f"No published holding capacity for {anchor_type!r} in {soil_type!r}"
        )

    m, b = parameters
    try:
        holding_capacity = m * (anchor_weight_kn / KN_PER_KIP) ** b * KN_PER_KIP
    except OverflowError:
        holding_capacity = math.inf
    holding_capacity = _finite_result("holding_capacity_kn", holding_capacity)

    notes = []
    if anchor_weight_kn > MAX_PLOTTED_DRAG_ANCHOR_WEIGHT_KN:
        notes.append(
            "anchor weight is above 100 kips (445 kN), the end of the published "
            "curves: extrapolated value"
        )

    return DragAnchorResult(
        holding_capacity_kn=holding_capacity,
        anchor_weight_kn=anchor_weight_kn,
        efficiency=holding_capacity / anchor_weight_kn,
        soil_type=soil_type,
        anchor_type=anchor_type,
        notes=notes,
    )


def suction_anchor_capacity(
    diameter_m: float,
    length_m: float,
    su_kpa: float,
    alpha: float = 0.65,
    nc: float = 9.0,
    wall_thickness_m: float = DEFAULT_WALL_THICKNESS_M,
) -> SuctionAnchorResult:
    """Undrained uplift capacity of a suction caisson in uniform clay.

    Reference, by title only: DNV-RP-E303, Geotechnical Design and Installation of
    Suction Anchors in Clay. The capacity is that of the governing (weakest)
    mechanism. Two mechanisms are checked, with Di = D - 2t:

    - Plug uplift: the soil plug comes up with the caisson.
      alpha*Su*pi*D*L + Nc*Su*pi/4*D**2
      (outer friction + reverse end bearing on the full base)
    - Wall pull-out: the caisson slides out and leaves the plug behind.
      alpha*Su*pi*(D + Di)*L + Nc*Su*pi/4*(D**2 - Di**2)
      (outer and inner friction + end bearing on the steel rim)

    Inner friction and full-base end bearing cannot act together: if the plug moves
    with the wall there is no slip on the inner face, and if the wall slips past the
    plug the base is not lifted. This function added them before December 2026.

    Limits: the top is sealed and loading is short enough to stay undrained. With an
    open top the plug can stay behind or lift without suction at the base, which is
    not checked here. Caisson and plug weights are not included. Inclined or
    horizontal load is not covered.

    Args:
        diameter_m: Outer diameter (m).
        length_m: Embedded length (m).
        su_kpa: Undrained shear strength (kPa).
        alpha: Adhesion factor (default 0.65).
        nc: Bearing capacity factor (default 9.0).
        wall_thickness_m: Caisson wall thickness (default 0.04 m).

    Returns:
        SuctionAnchorResult with the governing capacity, its two parts, the name of
        the governing mechanism, and the capacity of both mechanisms.

    Raises:
        ValueError: If any input is not a finite positive number. Zero is the
            mathematical bound of each quantity, not a design limit.
    """
    checked = []
    for name, value in (
        ("diameter_m", diameter_m),
        ("length_m", length_m),
        ("su_kpa", su_kpa),
        ("alpha", alpha),
        ("nc", nc),
        ("wall_thickness_m", wall_thickness_m),
    ):
        number = _finite(name, value, "finite and positive")
        if number <= 0:
            raise ValueError(f"{name} must be finite and positive")
        checked.append(number)
    diameter_m, length_m, su_kpa, alpha, nc, wall_thickness_m = checked

    inner_diameter = diameter_m - 2.0 * wall_thickness_m
    if inner_diameter <= 0:
        raise ValueError(
            "Wall thickness too large for given diameter"
        )

    try:
        outer_friction = alpha * su_kpa * math.pi * diameter_m * length_m
        inner_friction = alpha * su_kpa * math.pi * inner_diameter * length_m
        base_bearing = nc * su_kpa * math.pi / 4.0 * diameter_m ** 2
        rim_bearing = nc * su_kpa * math.pi / 4.0 * (diameter_m ** 2 - inner_diameter ** 2)
    except OverflowError:
        outer_friction = inner_friction = base_bearing = rim_bearing = math.inf
    for name, value in (("outer_friction_kn", outer_friction),
                        ("inner_friction_kn", inner_friction),
                        ("base_bearing_kn", base_bearing),
                        ("rim_bearing_kn", rim_bearing)):
        _finite_result(name, value)

    plug_uplift = outer_friction + base_bearing
    wall_pullout = outer_friction + inner_friction + rim_bearing

    if plug_uplift <= wall_pullout:
        mechanism, friction, bearing = "plug_uplift", outer_friction, base_bearing
    else:
        mechanism = "wall_pullout"
        friction, bearing = outer_friction + inner_friction, rim_bearing

    return SuctionAnchorResult(
        total_capacity_kn=min(plug_uplift, wall_pullout),
        skin_friction_kn=friction,
        reverse_end_bearing_kn=bearing,
        governing_mechanism=mechanism,
        plug_uplift_capacity_kn=plug_uplift,
        wall_pullout_capacity_kn=wall_pullout,
    )
