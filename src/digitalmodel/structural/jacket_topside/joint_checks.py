"""
Tubular joint classification and strength check, API RP 2A-WSD Section 4.3.

Edition: API RP 2A-WSD, 21st edition, December 2000, with Errata and
Supplement 2 (October 2005) and Supplement 3 (October 2007). Supplement 2
replaced the punching shear method of the December 2000 text with the strength
formulas used here: Eq. 4.3-1a and 4.3-1b (capacity), Table 4.3-1 (Qu),
Eq. 4.3-2 and 4.3-3 with Table 4.3-2 (Qf), Eq. 4.3-4 (thickened can) and
Eq. 4.3-5 (interaction ratio).

Not covered, and refused where the input shows it: overlapping joints
(Sec. 4.4), grouted joints (Sec. 4.5) and joints outside the validity range of
Sec. 4.3.1. The minimum joint capacity rule of Sec. 4.2.3 is not checked.

Unit system: US customary (kips, inches, ksi).
"""

import math
from dataclasses import dataclass, field
from enum import Enum
from numbers import Integral
from typing import Dict, List, Mapping, Optional

from digitalmodel.common.limits import within_limit

STANDARD = "API RP 2A-WSD, 21st edition, Errata and Supplement 3 (October 2007)"

FS_BASIC = 1.60
"""Safety factor, Sec. 4.3.2."""

FS_ONE_THIRD_INCREASE = 1.20
"""1.60 / (4/3), stated in Sec. 4.3.4 where the 1/3 increase applies."""

FY_MAX_KSI = 72.0
"""Upper yield stress of the validity range, Sec. 4.3.1."""


# ---------------------------------------------------------------------------
# Joint type enumeration
# ---------------------------------------------------------------------------

class JointType(Enum):
    """API RP 2A tubular joint classification."""

    T_Y = "T/Y"   # Single brace (T) or single inclined brace (Y)
    K = "K"        # Two braces on same chord face, loads balance in chord
    X = "X"        # Two braces on opposite chord faces (cross joint)


# ---------------------------------------------------------------------------
# Data structures
# ---------------------------------------------------------------------------

@dataclass
class JointGeometry:
    """
    Geometry of a tubular joint (all dimensions in inches / degrees).

    Parameters
    ----------
    chord_od : float
        Chord outside diameter D (inches).
    chord_wt : float
        Chord wall thickness T (inches).
    brace_angles : list of float
        Angle of each brace measured from the chord axis (degrees).
        Length determines number of braces.
    brace_ods : list of float
        Outside diameter of each brace d (inches).
    brace_wts : list of float
        Wall thickness of each brace t_b (inches).
    gap : float, optional
        Gap g between brace footprints on chord (inches).  Required for K joints.
    braces_on_same_side : bool
        True when both braces are on the same side of the chord (K joint).
        False when braces are on opposite sides (X joint).
        Ignored for single-brace joints.
    brace_eccentricity : float, optional
        Eccentricity e between the two braces of an X joint (inches), used for
        axial tension at beta > 0.9 (Table 4.3-1 note d). When it is not given,
        the lower of the coaxial and the non-coaxial value is used.
    """

    chord_od: float
    chord_wt: float
    brace_angles: List[float]
    brace_ods: List[float]
    brace_wts: List[float]
    gap: Optional[float] = None
    braces_on_same_side: bool = True
    brace_eccentricity: Optional[float] = None

    # ------------------------------------------------------------------
    # Derived parameters
    # ------------------------------------------------------------------

    @property
    def gamma(self) -> float:
        """Chord radius-to-thickness ratio: gamma = R/T = (D/2)/T."""
        return (self.chord_od / 2.0) / self.chord_wt

    @property
    def beta(self) -> List[float]:
        """
        Brace-to-chord diameter ratios: beta_i = d_i / D.
        Returns a list, one entry per brace.
        """
        return [d / self.chord_od for d in self.brace_ods]

    @property
    def tau(self) -> List[float]:
        """
        Brace-to-chord wall thickness ratios: tau_i = t_b_i / T.
        Returns a list, one entry per brace.
        """
        return [tb / self.chord_wt for tb in self.brace_wts]

    @property
    def num_braces(self) -> int:
        """Number of braces at this joint."""
        return len(self.brace_angles)


@dataclass
class JointLoads:
    """
    Applied loads on a single brace at the joint (kips / kip-inches).

    Parameters
    ----------
    axial_load : float
        Brace axial load (kips), positive = compression.
    ipb_moment : float
        In-plane bending moment at brace-chord intersection (kip-in).
    opb_moment : float
        Out-of-plane bending moment at brace-chord intersection (kip-in).
    """

    axial_load: float = 0.0
    ipb_moment: float = 0.0
    opb_moment: float = 0.0


@dataclass
class ChordLoads:
    """
    Nominal chord loads at the joint (kips / kip-inches), Sec. 4.3.4.

    Give the average of the loads on either side of the brace intersection.
    There are no defaults: zeros must be stated.

    Parameters
    ----------
    axial_load : float
        Chord axial load Pc, positive = TENSION (opposite to ``JointLoads``).
    ipb_moment : float
        Chord in-plane moment, positive when it compresses the joint footprint.
    opb_moment : float
        Chord out-of-plane moment.
    """

    axial_load: float
    ipb_moment: float
    opb_moment: float


@dataclass
class JointCheckResult:
    """Result of a single joint strength check (Eq. 4.3-5)."""

    check_type: str
    allowable_axial: float        # Pa (kips)
    allowable_ipb_moment: float   # Ma, in-plane (kip-in)
    allowable_opb_moment: float   # Ma, out-of-plane (kip-in)
    unity_check: float            # IR, Eq. 4.3-5
    passes: bool
    joint_type: JointType = JointType.T_Y
    details: Dict = field(default_factory=dict)


# ---------------------------------------------------------------------------
# Joint classification
# ---------------------------------------------------------------------------

def classify_joint(geometry: JointGeometry) -> JointType:
    """
    Classify a one- or two-brace joint from its geometry.

    - Single brace                 -> T/Y
    - Two braces, same chord face  -> K (only if the axial loads balance)
    - Two braces, opposite faces   -> X

    This is a label only and sets no capacity. API RP 2A-WSD Sec. 4.2.4
    classifies each brace by how its axial load is reacted: K needs the load
    balanced to within 10 % by other braces in the plane on the same side. Pass
    the ``classification`` fractions to :func:`joint_strength_uc`.

    Raises
    ------
    ValueError
        For any other number of braces.
    """
    n = geometry.num_braces
    if n == 1:
        return JointType.T_Y
    if n == 2:
        return JointType.K if geometry.braces_on_same_side else JointType.X
    raise ValueError(
        f"a joint with {n} braces cannot be classified from geometry; give the "
        "K, T/Y and X load fractions of the brace (API RP 2A-WSD Sec. 4.3.2)"
    )


# ---------------------------------------------------------------------------
# Joint strength check
# ---------------------------------------------------------------------------

def _finite(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    return float(value)


def _positive(name: str, value: float) -> float:
    if _finite(name, value) <= 0.0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return float(value)


def _in_range(name: str, value: float, low: float, high: float) -> None:
    # The tolerance only absorbs floating-point noise at the range ends.
    if not low - 1e-9 <= value <= high + 1e-9:
        raise ValueError(
            f"{name} = {value:.4g} is outside the validity range {low:g} to {high:g} "
            "of API RP 2A-WSD Sec. 4.3.1"
        )


def _gap_factor(
    gap_ratio: float, gamma: float, tau: float, chord_fy: float, brace_fy: Optional[float]
) -> float:
    """Gap factor Qg, Table 4.3-1 note (b), for g/D >= 0.

    Between g/D = -0.05 and 0.05 the note permits linear interpolation, which
    needs the brace yield stress through phi = t Fyb / (T Fy).
    """
    if gap_ratio < 0.0:
        raise ValueError(
            "negative gap: overlapping joints need the additional checks of "
            "API RP 2A-WSD Sec. 4.4, which are not implemented"
        )
    if gap_ratio >= 0.05:
        return max(1.0, 1.0 + 0.2 * (1.0 - 2.8 * gap_ratio) ** 3)
    if brace_fy is None:
        raise ValueError(
            "brace_fy is required for a K joint with g/D < 0.05 "
            "(API RP 2A-WSD Table 4.3-1 note b)"
        )
    phi = tau * _positive("brace_fy", brace_fy) / chord_fy
    at_overlap = 0.13 + 0.65 * phi * math.sqrt(gamma)
    at_gap = 1.0 + 0.2 * (1.0 - 2.8 * 0.05) ** 3
    return at_overlap + (at_gap - at_overlap) * (gap_ratio + 0.05) / 0.10


def _qu_axial(
    joint_type: JointType,
    beta: float,
    gamma: float,
    tension: bool,
    gap_factor: Optional[float] = None,
    eccentricity_ratio: Optional[float] = None,
) -> float:
    """Strength factor Qu for brace axial load, Table 4.3-1."""
    if joint_type == JointType.K:
        return min(16.0 + 1.2 * gamma, 40.0) * beta**1.2 * gap_factor
    if joint_type == JointType.T_Y:
        if tension:
            return 30.0 * beta
        return 2.8 + min(20.0 + 0.8 * gamma, 36.0) * beta**1.6
    if tension:
        non_coaxial = 23.0 * beta
        if beta <= 0.9:
            return non_coaxial
        coaxial = 20.7 + (beta - 0.9) * (17.0 * gamma - 220.0)
        if eccentricity_ratio is None:
            return min(coaxial, non_coaxial)
        return coaxial if eccentricity_ratio <= 0.2 else non_coaxial
    q_beta = 0.3 / (beta * (1.0 - 0.833 * beta)) if beta > 0.6 else 1.0
    return (2.8 + (12.0 + 0.1 * gamma) * beta) * q_beta


def _qu_ipb(beta: float, gamma: float) -> float:
    """Strength factor Qu for in-plane bending, all joints, Table 4.3-1."""
    return (5.0 + 0.7 * gamma) * beta**1.2


def _qu_opb(beta: float, gamma: float) -> float:
    """Strength factor Qu for out-of-plane bending, all joints, Table 4.3-1."""
    return 2.5 + (4.5 + 0.2 * gamma) * beta**2.6


def _chord_coefficients(joint_type: JointType, beta: float) -> tuple[float, float, float]:
    """C1, C2, C3 for brace axial load, Table 4.3-2."""
    if joint_type == JointType.K:
        return 0.2, 0.2, 0.3
    if joint_type == JointType.T_Y:
        return 0.3, 0.0, 0.8
    # X joints: linear between beta = 0.9 and beta = 1.0.
    x = min(max((beta - 0.9) / 0.1, 0.0), 1.0)
    return 0.2 - 0.4 * x, 0.0, 0.5 - 0.3 * x


_MOMENT_COEFFICIENTS = (0.2, 0.0, 0.4)
"""C1, C2, C3 for brace moment load, all joints, Table 4.3-2."""


def _qf_factor(
    coefficients: tuple[float, float, float],
    axial_ratio: float,
    ipb_ratio: float,
    moment_ratio: float,
) -> float:
    """Chord load factor Qf, Eq. 4.3-2 and 4.3-3.

    The ratios are FS Pc / Py (tension positive), FS M_ipb / Mp and FS Mc / Mp.
    """
    c1, c2, c3 = coefficients
    a_squared = axial_ratio**2 + moment_ratio**2
    return max(0.0, 1.0 + c1 * axial_ratio - c2 * ipb_ratio - c3 * a_squared)


def _can_reduction(
    beta: float, chord_od: float, can_wt: float, nominal_wt: float, can_length: float
) -> float:
    """Ratio Pa / (Pa)c for a thickened can, Eq. 4.3-4."""
    if nominal_wt > can_wt:
        raise ValueError("nominal_chord_wt must not exceed chord_wt, the can thickness")
    if beta <= 0.9:
        r = can_length / (2.5 * chord_od)
    else:
        r = (4.0 * beta - 3.0) * can_length / (1.5 * chord_od)
    r = min(r, 1.0)
    return r + (1.0 - r) * (nominal_wt / can_wt) ** 2


def _load_fractions(
    geometry: JointGeometry, classification: Optional[Mapping]
) -> Optional[Dict[JointType, float]]:
    """Fractions by joint type, or None when a two-brace joint gives none."""
    if classification is None:
        if classify_joint(geometry) == JointType.T_Y:
            return {JointType.T_Y: 1.0}
        return None
    fractions: Dict[JointType, float] = {}
    for key, value in classification.items():
        joint_type = key if isinstance(key, JointType) else JointType(key)
        if _finite(f"classification[{joint_type.value}]", value) < 0.0:
            raise ValueError("classification fractions must not be negative")
        if value > 0.0:
            fractions[joint_type] = float(value)
    if not math.isclose(sum(fractions.values()), 1.0, abs_tol=1e-6):
        raise ValueError("classification fractions must add up to 1.0")
    return fractions


def _ratio(demand: float, capacity: float) -> float:
    if demand == 0.0:
        return 0.0
    return abs(demand) / capacity if capacity > 0.0 else math.inf


def joint_strength_uc(
    geometry: JointGeometry,
    loads: JointLoads,
    chord_fy: float,
    chord_loads: ChordLoads,
    brace_index: int = 0,
    *,
    chord_fu: Optional[float] = None,
    brace_fy: Optional[float] = None,
    classification: Optional[Mapping] = None,
    one_third_increase: bool = False,
    nominal_chord_wt: Optional[float] = None,
    can_length: Optional[float] = None,
) -> JointCheckResult:
    """
    Simple tubular joint strength check, API RP 2A-WSD (2007) Sec. 4.3.

    Pa = Qu Qf Fyc T^2 / (FS sin theta)      (Eq. 4.3-1a)
    Ma = Qu Qf Fyc T^2 d / (FS sin theta)    (Eq. 4.3-1b)
    IR = |P/Pa| + (M/Ma)_ipb^2 + |M/Ma|_opb  (Eq. 4.3-5)

    Parameters
    ----------
    geometry : JointGeometry
        ``chord_wt`` is the wall at the joint (the can, if there is one).
    loads : JointLoads
        Applied loads for the brace indicated by brace_index, compression positive.
    chord_fy : float
        Chord yield strength (ksi), at most 72.
    chord_loads : ChordLoads
        Nominal chord loads, tension positive. Required: state zeros for none.
    brace_index : int
        Index into geometry.brace_angles/brace_ods/brace_wts.
    chord_fu : float, optional
        Chord tensile strength (ksi). Fyc is the lower of chord_fy and
        0.8 chord_fu (Sec. 4.3.2). Without it the result says Fyc = chord_fy
        was assumed.
    brace_fy : float, optional
        Brace yield strength (ksi), needed for a K joint with g/D < 0.05.
    classification : mapping, optional
        Load fractions of the brace by joint type, e.g. ``{"K": 0.6, "T/Y": 0.4}``,
        from the load path of Sec. 4.2.4, for the weighted average of Sec. 4.3.2.
        Required for more than two braces. Without it a one-brace joint is T/Y,
        and a two-brace joint gets the lowest axial capacity of the types its
        geometry permits: K, T/Y and X on the same chord face, T/Y and X on
        opposite faces. Every load split has at least that capacity.
    one_third_increase : bool
        True when the 1/3 increase in allowables applies (Sec. 3.1.2).
    nominal_chord_wt, can_length : float, optional
        Nominal chord wall Tn and effective can length Lc (Figure 4.3-2) for a
        thickened can, applied to the T/Y and X axial capacity (Sec. 4.3.5).

    Raises
    ------
    IndexError
        If brace_index is out of range.
    ValueError
        If an input is missing or not finite, or if the joint is outside the
        validity range of Sec. 4.3.1.
    """
    if not isinstance(one_third_increase, bool):
        raise ValueError("one_third_increase must be boolean")
    if not isinstance(geometry.braces_on_same_side, bool):
        raise ValueError("braces_on_same_side must be boolean")
    if isinstance(brace_index, bool) or not isinstance(brace_index, Integral):
        raise ValueError("brace_index must be an integer")
    if brace_index < 0 or brace_index >= geometry.num_braces:
        raise IndexError(
            f"brace_index {brace_index} out of range for joint with "
            f"{geometry.num_braces} brace(s)."
        )
    if not len(geometry.brace_ods) == len(geometry.brace_wts) == geometry.num_braces:
        raise ValueError("brace_angles, brace_ods and brace_wts must have equal lengths")
    if not isinstance(chord_loads, ChordLoads):
        raise ValueError("chord_loads is required; state zeros if the chord carries no load")

    D = _positive("chord_od", geometry.chord_od)
    T = _positive("chord_wt", geometry.chord_wt)
    d = _positive("brace_od", geometry.brace_ods[brace_index])
    t = _positive("brace_wt", geometry.brace_wts[brace_index])
    if T >= D / 2 or t >= d / 2:
        raise ValueError("tubular wall must be less than the radius")
    theta_deg = _finite("brace_angle", geometry.brace_angles[brace_index])
    P = _finite("axial_load", loads.axial_load)
    m_ipb = _finite("ipb_moment", loads.ipb_moment)
    m_opb = _finite("opb_moment", loads.opb_moment)
    if _positive("chord_fy", chord_fy) > FY_MAX_KSI:
        raise ValueError(
            f"chord_fy = {chord_fy:g} ksi is above the {FY_MAX_KSI:g} ksi limit of "
            "API RP 2A-WSD Sec. 4.3.1"
        )

    beta, gamma, tau = d / D, D / (2.0 * T), t / T
    _in_range("beta", beta, 0.2, 1.0)
    _in_range("gamma", gamma, 10.0, 50.0)
    _in_range("theta", theta_deg, 30.0, 90.0)

    assumptions = []
    if chord_fu is None:
        fyc = float(chord_fy)
        assumptions.append("chord_fu not given: Fyc = chord_fy, not checked against 0.8 Fu")
    else:
        fyc = min(float(chord_fy), 0.8 * _positive("chord_fu", chord_fu))

    if geometry.gap is not None and _finite("gap", geometry.gap) < 0:
        raise ValueError(
            "negative gap: overlapping joints are outside scope (Sec. 4.4, "
            "clause attribution assumed, not confirmed in the published text)")
    fractions = _load_fractions(geometry, classification)
    if fractions is not None:
        candidates = list(fractions)
        basis = "load fractions from the caller"
        if classification is None:
            basis = "single brace"
            assumptions.append(
                "single brace taken as T/Y: its axial load is reacted as beam shear in the "
                "chord, not carried through to the opposite side (Sec. 4.2.4)"
            )
    else:
        candidates = [JointType.T_Y, JointType.X]
        if geometry.braces_on_same_side:
            candidates.insert(0, JointType.K)
        basis = "lowest capacity of " + ", ".join(c.value for c in candidates)

    gap_factor = None
    if JointType.K in candidates:
        if geometry.num_braces < 2 or not geometry.braces_on_same_side:
            raise ValueError("K requires a balancing brace on the same face")
        if geometry.gap is None:
            raise ValueError("gap is required for a K joint (API RP 2A-WSD Table 4.3-1 note b)")
        gap_factor = _gap_factor(_finite("gap", geometry.gap) / D, gamma, tau, fyc, brace_fy)
    eccentricity_ratio = None
    if geometry.brace_eccentricity is not None:
        eccentricity_ratio = abs(_finite("brace_eccentricity", geometry.brace_eccentricity)) / D

    if (nominal_chord_wt is None) != (can_length is None):
        raise ValueError("give both nominal_chord_wt and can_length for a thickened can")
    can_factor = 1.0
    if nominal_chord_wt is None:
        assumptions.append("no thickened can: chord_wt taken as the chord member wall (Sec. 4.3.5)")
    else:
        can_factor = _can_reduction(
            beta, D, T,
            _positive("nominal_chord_wt", nominal_chord_wt),
            _positive("can_length", can_length),
        )

    fs = FS_ONE_THIRD_INCREASE if one_third_increase else FS_BASIC
    inner = D - 2.0 * T
    p_yield = fyc * math.pi / 4.0 * (D**2 - inner**2)
    m_plastic = fyc * (D**3 - inner**3) / 6.0
    chord_ipb = _finite("chord ipb_moment", chord_loads.ipb_moment)
    chord_moment = math.hypot(chord_ipb, _finite("chord opb_moment", chord_loads.opb_moment))
    ratios = (
        fs * _finite("chord axial_load", chord_loads.axial_load) / p_yield,
        fs * chord_ipb / m_plastic,
        fs * chord_moment / m_plastic,
    )

    unit = fyc * T**2 / (fs * math.sin(math.radians(theta_deg)))
    qu_axial, qf_axial, capacities = {}, {}, {}
    for joint_type in candidates:
        qu = _qu_axial(joint_type, beta, gamma, P < 0.0, gap_factor, eccentricity_ratio)
        qf = _qf_factor(_chord_coefficients(joint_type, beta), *ratios)
        reduction = 1.0 if joint_type == JointType.K else can_factor
        capacities[joint_type] = qu * qf * unit * reduction
        qu_axial[joint_type.value], qf_axial[joint_type.value] = qu, qf

    if fractions is None:
        lowest = min(capacities, key=capacities.get)
        fractions = {lowest: 1.0}
        assumptions.append(
            f"brace load path not given (Sec. 4.2.4): {lowest.value} taken, the {basis}"
        )
    allowable_axial = sum(f * capacities[joint_type] for joint_type, f in fractions.items())

    qu_ipb, qu_opb = _qu_ipb(beta, gamma), _qu_opb(beta, gamma)
    qf_moment = _qf_factor(_MOMENT_COEFFICIENTS, *ratios)
    allowable_ipb = qu_ipb * qf_moment * unit * d
    allowable_opb = qu_opb * qf_moment * unit * d

    uc = (
        _ratio(P, allowable_axial)
        + _ratio(m_ipb, allowable_ipb) ** 2
        + _ratio(m_opb, allowable_opb)
    )

    return JointCheckResult(
        check_type="joint_strength",
        allowable_axial=allowable_axial,
        allowable_ipb_moment=allowable_ipb,
        allowable_opb_moment=allowable_opb,
        unity_check=uc,
        passes=within_limit(uc, 1.0),
        joint_type=max(fractions, key=fractions.get),
        details={
            "standard": STANDARD,
            "clause": "Sec. 4.3, Eq. 4.3-1 to 4.3-5, Tables 4.3-1 and 4.3-2",
            "classification": {k.value: v for k, v in fractions.items()},
            "classification_basis": basis,
            "safety_factor": fs,
            "Fyc": fyc,
            "Qu_axial": qu_axial,
            "Qf_axial": qf_axial,
            "allowable_axial_by_type": {k.value: v for k, v in capacities.items()},
            "Qu_ipb": qu_ipb,
            "Qu_opb": qu_opb,
            "Qf_moment": qf_moment,
            "Qg": gap_factor,
            "can_factor": can_factor,
            "gamma": gamma,
            "beta": beta,
            "theta_deg": theta_deg,
            "assumptions": assumptions,
        },
    )


def punching_shear_uc(*_args, **_kwargs) -> JointCheckResult:
    """Withdrawn. Use :func:`joint_strength_uc`.

    This function divided by 0.6 sqrt(gamma) where the December 2000 text
    (Sec. 4.3.1.a) divides by 0.6 gamma. Its axial capacity was up to 4.3 times
    the API RP 2A-WSD (2007) value, so it no longer returns a number.
    """
    raise NotImplementedError(
        "punching_shear_uc was withdrawn: it overstated the joint capacity up to 4.3 times. "
        "Use joint_strength_uc (API RP 2A-WSD 2007, Sec. 4.3)."
    )
