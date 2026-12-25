# ABOUTME: Scour screening with sourced thresholds and explicit missing basis.
# ABOUTME: Pipeline scour, monopile scour, and rock armour scour protection.
"""Guarded scour screening with explicit sediment-motion and armour criteria.

The legacy pipeline and monopile functions leave nonzero scour depths
NOT_EVALUATED. A current motion threshold alone does not predict local scour.
monopile_scour_depth_hec18 screens maximum local depth around an isolated
circular pier using the riverine FHWA HEC-18 method (2012), section 7.2.
Critical current uses FHWA-RD-03-052 (2005), chapter 5, equation 3 (SI).
The existing Shields stress helper cites USACE HEC-RAS v6.4.1 (2023).
DNV-RP-F107 concerns accidental pipeline protection; it is not claimed as
qualification of these scour or armour calculations. DNV-RP-0618 (2022),
Rock scour protection for monopiles, is a relevant design reference whose
licensed calculation clauses have not been verified here.
"""

from dataclasses import dataclass, field
import math
from numbers import Real
from pathlib import Path

from digitalmodel.citations.schema import Citation, validate_citation
from digitalmodel.common.limits import within_limit

STANDARD = "NOT_ESTABLISHED"
# Public research report, not a design standard or a compliance assertion.
CURRENT_SOURCE = (
    "FHWA-RD-03-052 (2005), chapter 5, equation 3 (SI); "
    "https://www.fhwa.dot.gov/publications/research/infrastructure/"
    "hydraulics/03052/05b.cfm"
)


@dataclass
class PipelineScourResult:
    """Result of pipeline scour depth calculation."""

    scour_depth_m: float | None
    pipe_od_m: float
    keulegan_carpenter: float | None
    current_wave_ratio: float
    standard: str = STANDARD
    status: str = "NOT_EVALUATED"
    reason: str = ""
    critical_velocity_ms: float | None = None
    sediment_motion_status: str = "NOT_EVALUATED"
    sources: list[str] = field(default_factory=list)


@dataclass
class MonopileScourResult:
    """Result of monopile scour depth calculation."""

    scour_depth_m: float | None
    pile_diameter_m: float
    scour_to_diameter_ratio: float | None
    standard: str = STANDARD
    status: str = "NOT_EVALUATED"
    reason: str = ""
    critical_velocity_ms: float | None = None
    sediment_motion_status: str = "NOT_EVALUATED"
    sources: list[str] = field(default_factory=list)


HEC18_CITATION = Citation(
    code_id="FHWA-HIF-12-003",
    publisher="FHWA",
    revision="2012-04",
    section="Ch. 7, Eqs. 7.1-7.3 (p. 7.3), Eq. 7.4 and Tables 7.1-7.3 (pp. 7.4-7.5)",
    wiki_path="wikis/fhwa-hif-12-003.md",
    source_sibling="generic",
)

# HEC-18 Table 7.3, p. 7.5. The medium dune row gives a range.
_HEC18_FIXED_K3 = {
    "clear_water": 1.1,
    "plane_bed": 1.1,
    "antidune": 1.1,
    "small_dunes": 1.1,
    "large_dunes": 1.3,
}


@dataclass(frozen=True)
class Hec18ScourResult:
    """Maximum local pier scour for the input current, including its equation basis."""

    scour_depth_m: float
    scour_to_diameter_ratio: float
    uncapped_scour_depth_m: float
    froude_number: float
    k3: float
    status: str
    citations: tuple[Citation, ...]


@dataclass
class RockArmourResult:
    """Result of rock armour thickness calculation."""

    thickness_m: float | None
    stability_number: float | None
    standard: str = STANDARD
    stability_limit: float | None = None
    stability_status: str = "NOT_EVALUATED"
    status: str = "NOT_EVALUATED"
    reason: str = ""


@dataclass(frozen=True)
class CriticalSedimentMotionResult:
    """Noncohesive incipient-motion thresholds, not a scour-depth assessment.

    Shear stress is in Pa; shear (friction) velocity is in m/s and must not
    be substituted for a depth-averaged or near-bed current velocity.
    """

    critical_shear_stress_pa: float
    critical_shear_velocity_ms: float


def critical_sediment_motion(
    *,
    sediment_d50_m: float,
    sediment_density_kg_m3: float,
    water_density_kg_m3: float,
    critical_shields_parameter: float,
    gravity_ms2: float,
) -> CriticalSedimentMotionResult:
    """Convert a supplied critical Shields parameter to motion thresholds.

    Source: USACE, HEC-RAS 2D Sediment Technical Reference Manual, v6.4.1
    (2023), section 2.14.1, equation 132; section 2.13.1, bed shear velocity
    definition following equation 111 (pages 77 and 69, respectively):
    https://www.hec.usace.army.mil/software/hec-ras/documentation/HEC-RAS%202D%20Sediment%20Technical%20Reference%20Manual-v6.4.1.pdf

    tau_cr = theta_cr * (rho_s - rho_w) * g * d50
    u_star_cr = sqrt(tau_cr / rho_w)

    All inputs are required: median grain diameter in m, grain and water
    densities in kg/m^3, dimensionless critical Shields parameter, and
    gravity in m/s^2. The caller must select and qualify the critical Shields
    parameter for the noncohesive sediment and transport criterion; no
    universal critical parameter or environmental properties are assumed.

    This is a threshold conversion, not a scour predictor. Cohesive erosion,
    depth-averaged critical current velocity, local flow amplification and
    scour depth are not evaluated. In particular, the returned friction
    velocity is distinct from the mean-current threshold returned by
    critical_current_velocity.

    Raises:
        ValueError: Inputs violate the positive submerged-weight domain or
            the thresholds cannot be represented as positive finite floats.
    """
    for name, value in (
        ("sediment_d50_m", sediment_d50_m),
        ("sediment_density_kg_m3", sediment_density_kg_m3),
        ("water_density_kg_m3", water_density_kg_m3),
        ("critical_shields_parameter", critical_shields_parameter),
        ("gravity_ms2", gravity_ms2),
    ):
        # Positive finite quantities are the domain of the cited equations,
        # not an empirical sediment-size range or an acceptance limit.
        _positive(name, value)
    if sediment_density_kg_m3 <= water_density_kg_m3:
        raise ValueError("sediment_density_kg_m3 must exceed water_density_kg_m3")

    # USACE v6.4.1 (2023), section 2.14.1, equation 132, rearranged.
    stress = (
        critical_shields_parameter
        * (sediment_density_kg_m3 - water_density_kg_m3)
        * gravity_ms2
        * sediment_d50_m
    )
    # USACE v6.4.1 (2023), section 2.13.1, definition after equation 111.
    velocity = math.sqrt(stress / water_density_kg_m3)
    if not all(math.isfinite(value) and value > 0.0 for value in (stress, velocity)):
        raise ValueError("thresholds must be representable as positive finite floats")

    return CriticalSedimentMotionResult(
        critical_shear_stress_pa=stress,
        critical_shear_velocity_ms=velocity,
    )


def _real(name: str, value: float) -> None:
    """Refuse a boolean or a non-number, which math.isfinite would read or reject (F27)."""
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number")


def _positive(name: str, value: float) -> None:
    """Enforce a mathematical positive finite domain, not a design limit."""
    _real(name, value)
    if not math.isfinite(value) or value <= 0.0:
        raise ValueError(f"{name} must be positive and finite")


def _velocity(name: str, value: float) -> None:
    """Inputs are magnitudes; signed components need a separate flow model."""
    _real(name, value)
    if not math.isfinite(value) or value < 0.0:
        raise ValueError(f"{name} must be nonnegative and finite")


def critical_current_velocity(
    *,
    sediment_d50_mm: float,
    water_depth_m: float,
    critical_shields_parameter: float,
) -> float:
    """Mean incipient-transport current (m/s), Neill/Shields SI relation.

    Source: FHWA-RD-03-052 (May 2005), chapter 5, eq. 3:
    Ucrit = 31.08 * sqrt(theta_cr) * h**(1/6) * d50**(1/3).
    d50 and h are in metres. This empirical SI coefficient shall not be
    used with other units. The caller supplies a qualified Shields value;
    the report's temperature/material-specific theta fits are not defaults.
    The coefficient's sediment specific gravity, fluid and roughness basis
    are not established for marine use. The source concerns riverine bridge
    field data; the synthetic 64 m example is outside that data domain.
    The relation concerns steady noncohesive approach flow, not wave motion,
    cohesive erosion, local pile amplification, or an equilibrium depth.
    """
    for name, value in (
        ("sediment_d50_mm", sediment_d50_mm),
        ("water_depth_m", water_depth_m),
        ("critical_shields_parameter", critical_shields_parameter),
    ):
        _positive(name, value)
    # SI prefix definition: 1000 millimetres per metre, not an empirical value.
    diameter_m = sediment_d50_mm / 1000.0
    # FHWA-RD-03-052 (2005), ch. 5, eq. 3: SI coefficient and exponents.
    velocity = (
        31.08
        * math.sqrt(critical_shields_parameter)
        * water_depth_m ** (1.0 / 6.0)
        * math.cbrt(diameter_m)
    )
    _positive("critical velocity result", velocity)
    return velocity


def _motion(
    current: float, diameter: float | None, depth: float | None, shields: float | None
) -> tuple[float | None, str, str]:
    inputs = {
        "sediment_d50_mm": diameter,
        "water_depth_m": depth,
        "critical_shields_parameter": shields,
    }
    for name, value in inputs.items():
        if value is not None:
            _positive(name, value)
    missing = [name for name, value in inputs.items() if value is None]
    if missing:
        return None, "NOT_EVALUATED", "Missing motion inputs: " + ", ".join(missing)
    critical = critical_current_velocity(**inputs)
    status = "AT_OR_ABOVE_THRESHOLD" if current >= critical else "BELOW_THRESHOLD"
    return critical, status, "Current motion only; local scour is not established."


def pipeline_scour_depth(
    pipe_od_m: float,
    current_velocity_ms: float,
    wave_orbital_velocity_ms: float,
    sediment_d50_mm: float,
    burial_ratio: float = 0.0,
    wave_period_s: float | None = None,
    *,
    water_depth_m: float | None = None,
    critical_shields_parameter: float | None = None,
) -> PipelineScourResult:
    """Return diagnostics and an explicitly unevaluated nonzero scour depth.

    Sediment size is in mm, geometry/depth in m, velocity magnitudes in m/s
    and period in s. Existing positional calls remain valid. No unsupported
    current/wave curve, burial reduction or default period is assumed.
    KC = Uw*T/D is the Keulegan-Carpenter dimensionless definition, not a
    depth model. Sediment-motion status describes only the steady current.
    """
    _positive("pipe_od_m", pipe_od_m)
    _positive("sediment_d50_mm", sediment_d50_mm)
    _velocity("current_velocity_ms", current_velocity_ms)
    _velocity("wave_orbital_velocity_ms", wave_orbital_velocity_ms)
    _real("burial_ratio", burial_ratio)
    if not math.isfinite(burial_ratio) or not 0.0 <= burial_ratio <= 1.0:
        raise ValueError("burial_ratio must be finite and in [0, 1]")
    if wave_period_s is not None:
        _positive("wave_period_s", wave_period_s)
    critical, motion, reason = _motion(
        current_velocity_ms,
        sediment_d50_mm,
        water_depth_m,
        critical_shields_parameter,
    )
    no_flow = current_velocity_ms == wave_orbital_velocity_ms == 0.0
    kc = 0.0 if wave_orbital_velocity_ms == 0.0 else None
    if wave_period_s is not None:
        kc = wave_orbital_velocity_ms * wave_period_s / pipe_od_m
    if kc is not None and not math.isfinite(kc):
        raise ValueError("keulegan_carpenter must be finite")
    # Ratio of nonnegative magnitudes; scaling avoids overflow in Uc+Uw.
    scale = max(current_velocity_ms, wave_orbital_velocity_ms)
    ratio = (
        current_velocity_ms
        / scale
        / (current_velocity_ms / scale + wave_orbital_velocity_ms / scale)
        if scale
        else 0.0
    )
    if wave_orbital_velocity_ms and wave_period_s is None:
        reason += " Missing wave_period_s for KC."
    reason += " No qualified pipeline depth model or wave/burial model."
    return PipelineScourResult(
        scour_depth_m=0.0 if no_flow else None,
        pipe_od_m=pipe_od_m,
        keulegan_carpenter=kc,
        current_wave_ratio=ratio,
        status="NO_FLOW" if no_flow else "NOT_EVALUATED",
        reason=reason,
        critical_velocity_ms=critical,
        sediment_motion_status=motion,
        sources=[CURRENT_SOURCE] if critical is not None else [],
    )


def monopile_scour_depth(
    pile_diameter_m: float,
    current_velocity_ms: float,
    water_depth_m: float,
    *,
    sediment_d50_mm: float | None = None,
    critical_shields_parameter: float | None = None,
) -> MonopileScourResult:
    """Assess steady approach-current motion; nonzero depth is NOT_EVALUATED.

    Water depth and sediment size enter the sourced mean-current threshold.
    Being below that threshold does not exclude local clear-water scour.
    Use monopile_scour_depth_hec18 for a separate steady-current depth screen
    when the upstream hydraulics and applicable bed condition are known.
    """
    _positive("pile_diameter_m", pile_diameter_m)
    _positive("water_depth_m", water_depth_m)
    _velocity("current_velocity_ms", current_velocity_ms)
    critical, motion, reason = _motion(
        current_velocity_ms,
        sediment_d50_mm,
        water_depth_m,
        critical_shields_parameter,
    )
    no_flow = current_velocity_ms == 0.0
    return MonopileScourResult(
        scour_depth_m=0.0 if no_flow else None,
        pile_diameter_m=pile_diameter_m,
        scour_to_diameter_ratio=0.0 if no_flow else None,
        status="NO_FLOW" if no_flow else "NOT_EVALUATED",
        reason=reason + " No qualified monopile depth model.",
        critical_velocity_ms=critical,
        sediment_motion_status=motion,
        sources=[CURRENT_SOURCE] if critical is not None else [],
    )


def monopile_scour_depth_hec18(
    *,
    pile_diameter_m: float,
    current_velocity_ms: float,
    water_depth_m: float,
    bed_condition: str,
    medium_dune_k3: float | None = None,
) -> Hec18ScourResult:
    """Screen maximum local scour at a single vertical circular pier on an alluvial sand bed.

    HEC-18 (FHWA-HIF-12-003, April 2012) is a riverine bridge-pier method.
    For marine monopiles under waves and tide this is a screening value only.
    Use the mean steady approach speed (m/s) and flow depth (m) directly
    upstream of the pier. Supply its diameter in metres. The returned depth
    is in metres below the approach bed. Zero current describes the imposed
    forcing only and says nothing about an existing scour hole.

    Section 7.2, p. 7.3, Eq. 7.1 in the equivalent form of Eq. 7.3:
    ys/a = 2 K1 K2 K3 (y1/a)**0.35 Fr1**0.43, Fr1 = V1/sqrt(9.81*y1).
    Eq. 7.2 caps ys/a at 2.4 for Fr1 <= 0.8 and 3.0 for Fr1 > 0.8.
    For a circular cylinder K1 = 1 and the flow sees no skew, K2 = 1
    (Tables 7.1 and 7.2 and Eq. 7.4, p. 7.4).

    Select the bed condition from Table 7.3, p. 7.5: clear_water, plane_bed,
    antidune, small_dunes, medium_dunes or large_dunes. For medium_dunes
    supply medium_dune_k3 in [1.1, 1.2]. The caller classifies the bed.
    The basic method excludes debris, ice, pressure flow, pile groups and exposed
    footings. With positive subcritical flow and y1/a < 0.8, a wide-pier
    correction may apply (section 7.4, p. 7.10). This interface cannot
    resolve that case without bed grain size and raises ValueError.
    """
    for name, value in (
        ("pile_diameter_m", pile_diameter_m),
        ("water_depth_m", water_depth_m),
        ("current_velocity_ms", current_velocity_ms),
    ):
        if isinstance(value, bool) or not isinstance(value, Real):
            raise TypeError(f"{name} must be a real number in the indicated SI unit")
    _positive("pile_diameter_m", pile_diameter_m)
    _positive("water_depth_m", water_depth_m)
    _velocity("current_velocity_ms", current_velocity_ms)

    if not isinstance(bed_condition, str):
        raise TypeError("bed_condition must be a Table 7.3 condition name")
    if bed_condition == "medium_dunes":
        if not isinstance(medium_dune_k3, Real) or not 1.1 <= medium_dune_k3 <= 1.2:
            raise ValueError("medium_dune_k3 must be in [1.1, 1.2] for medium_dunes")
        k3 = float(medium_dune_k3)
    else:
        if bed_condition not in _HEC18_FIXED_K3:
            raise ValueError("bed_condition must identify a supported Table 7.3 bed condition")
        if medium_dune_k3 is not None:
            raise ValueError("medium_dune_k3 applies only to medium_dunes")
        k3 = _HEC18_FIXED_K3[bed_condition]

    validate_citation(HEC18_CITATION, repo_root=Path(__file__).parent / "basis")
    gravity_wave_speed = math.sqrt(9.81 * water_depth_m)
    froude = current_velocity_ms / gravity_wave_speed
    ratio = uncapped_depth = 0.0
    if current_velocity_ms > 0.0:
        _positive("Froude number", froude)
        relative_depth = water_depth_m / pile_diameter_m
        _positive("upstream depth to diameter ratio", relative_depth)
        # Compare dimensions before division can round a boundary quotient.
        if (
            current_velocity_ms < gravity_wave_speed
            and 5.0 * water_depth_m < 4.0 * pile_diameter_m
        ):
            raise ValueError("Shallow subcritical flow requires a section 7.4 wide-pier check")
        # Eq. 7.3 with K1 = K2 = 1, followed by the Eq. 7.2 upper bound.
        uncapped_ratio = 2.0 * k3 * relative_depth**0.35 * froude**0.43
        uncapped_depth = uncapped_ratio * pile_diameter_m
        _positive("uncapped scour depth", uncapped_depth)
        cap = 2.4 if current_velocity_ms <= 0.8 * gravity_wave_speed else 3.0
        ratio = min(uncapped_ratio, cap)
    return Hec18ScourResult(
        scour_depth_m=ratio * pile_diameter_m,
        scour_to_diameter_ratio=ratio,
        uncapped_scour_depth_m=uncapped_depth,
        froude_number=froude,
        k3=k3,
        status="SCREENING" if current_velocity_ms else "NO_FLOW",
        citations=(HEC18_CITATION,),
    )


def rock_armour_thickness(
    current_velocity_ms: float,
    rock_density_kg_m3: float,
    water_density_kg_m3: float,
    rock_d50_m: float,
    *,
    gravity_ms2: float | None = None,
    stability_limit: float | None = None,
    layer_count: float | None = None,
) -> RockArmourResult:
    """Compare a dimensionless velocity number with a supplied upper limit.

    Ns=U/sqrt(g*d50*(rho_rock/rho_water-1)) is a nondimensionalization,
    not an Izbash calibration. The caller qualifies the matching velocity
    basis and limit; no universal limit is implied. Nominal thickness is
    layer_count*d50, not a minimum design thickness. A supplied layer_count
    must be a positive integer value; integral floats are accepted.
    Full protection design remains NOT_EVALUATED even when this single comparison passes: filter,
    grading, placement, waves and edge scour are outside this calculation.
    """
    _velocity("current_velocity_ms", current_velocity_ms)
    for name, value in (
        ("rock_density_kg_m3", rock_density_kg_m3),
        ("water_density_kg_m3", water_density_kg_m3),
        ("rock_d50_m", rock_d50_m),
    ):
        _positive(name, value)
    if rock_density_kg_m3 <= water_density_kg_m3:
        raise ValueError("rock_density must exceed water_density")
    inputs = {
        "gravity_ms2": gravity_ms2,
        "stability_limit": stability_limit,
        "layer_count": layer_count,
    }
    for name, value in inputs.items():
        if value is not None:
            _positive(name, value)
    if layer_count is not None and (
        isinstance(layer_count, bool) or not float(layer_count).is_integer()
    ):
        raise ValueError("layer_count must be an integer")
    stability = None
    status = "NOT_EVALUATED"
    if gravity_ms2 is not None:
        delta = (rock_density_kg_m3 - water_density_kg_m3) / water_density_kg_m3
        scale_squared = gravity_ms2 * rock_d50_m * delta
        _positive("stability velocity scale squared", scale_squared)
        stability = current_velocity_ms / math.sqrt(scale_squared)
        if not math.isfinite(stability):
            raise ValueError("stability_number must be finite")
        if stability_limit is not None:
            status = "PASS" if within_limit(stability, stability_limit) else "FAIL"
    thickness = None if layer_count is None else layer_count * rock_d50_m
    if thickness is not None:
        _positive("nominal layer thickness", thickness)
    missing = [name for name, value in inputs.items() if value is None]
    reason = "Full protection design NOT_EVALUATED; nominal layer geometry only."
    if missing:
        reason += " Missing inputs: " + ", ".join(missing)
    if status == "FAIL":
        reason += " Stability number exceeds supplied limit; revise grading or loading."
    return RockArmourResult(
        thickness_m=thickness,
        stability_number=stability,
        stability_limit=stability_limit,
        stability_status=status,
        reason=reason,
    )


def post_scour_vertical_stress_kpa(
    *,
    depth_below_scour_base_m: float,
    effective_unit_weight_kn_m3: float,
    scour_depth_m: float,
    pile_diameter_m: float,
    top_width_m: float | None,
    radial_steps: int = 200,
    angular_steps: int = 180,
) -> float:
    """Vertical effective stress (kPa) in the soil at the pile face below scour.

    The scoured soil is removed. The remaining soil is then loaded only by
    what is left of the original overburden, as set out below.

    General scour (``top_width_m=None``): the whole layer of thickness
    ``scour_depth_m`` is removed, so sigma'v = gamma' z', with z' the depth
    below the new seabed.

    Local scour: a conical hole around a pile of diameter D, ``scour_depth_m``
    deep at the pile face and reaching the original seabed ``top_width_m``
    from the pile face (Shen et al. 2023, J. Mar. Sci. Eng. 11, 183, Fig. 5b
    and Table 4; no flat bottom). The soil left above the scour base acts as a
    surcharge q(r) = gamma' Sd min((r - D/2)/Sw, 1) on the base plane, and
    q = 0 inside the pile. The stress it adds at the pile face, depth z'
    below the base, is the Boussinesq point-load solution integrated over the
    plane (Boussinesq 1885; public form in Poulos and Davis, Elastic Solutions
    for Soil and Rock Mechanics, 1974, eq. 2.1):
    d sigma_z = 3 q dA z'^3 / (2 pi rho^5).
    Polar coordinates centred on the point with w = 1 - (1 + (s/z')^2)^-1.5
    map the kernel to a unit measure, so midpoint quadrature in w and angle
    is smooth. sigma'v = gamma' z' + that surcharge stress.

    This is an elastic half-space stress estimate. Stress history (unloading
    leaves the soil overconsolidated), arching and the stiffness of the pile
    are NOT_EVALUATED. Quadrature counts are numerical controls only.
    """
    for name, value in (
        ("depth_below_scour_base_m", depth_below_scour_base_m),
        ("scour_depth_m", scour_depth_m),
    ):
        if not math.isfinite(value) or value < 0.0:
            raise ValueError(f"{name} must be nonnegative and finite")
    _positive("effective_unit_weight_kn_m3", effective_unit_weight_kn_m3)
    _positive("pile_diameter_m", pile_diameter_m)
    z = float(depth_below_scour_base_m)
    gamma = float(effective_unit_weight_kn_m3)
    if top_width_m is None or scour_depth_m == 0.0:
        return gamma * z
    _positive("top_width_m", top_width_m)
    if (
        isinstance(radial_steps, bool) or isinstance(angular_steps, bool)
        or not isinstance(radial_steps, int) or not isinstance(angular_steps, int)
        or radial_steps < 1 or angular_steps < 1
    ):
        raise ValueError("quadrature step counts must be positive integers")
    if z == 0.0:
        # The surcharge is continuous and zero at the pile face, so the
        # Boussinesq stress tends to its local value of zero.
        return 0.0
    radius = pile_diameter_m / 2.0
    full = gamma * scour_depth_m

    def surcharge(r: float) -> float:
        if r <= radius:
            return 0.0
        return full * min((r - radius) / top_width_m, 1.0)

    total = 0.0
    for i in range(radial_steps):
        w = (i + 0.5) / radial_steps
        s = z * math.sqrt((1.0 - w) ** (-2.0 / 3.0) - 1.0)
        ring = 0.0
        for j in range(angular_steps):
            psi = 2.0 * math.pi * (j + 0.5) / angular_steps
            # The point lies on the pile face at (radius, 0) in plan.
            r = math.hypot(radius + s * math.cos(psi), s * math.sin(psi))
            ring += surcharge(r)
        total += ring / angular_steps
    return gamma * z + total / radial_steps
