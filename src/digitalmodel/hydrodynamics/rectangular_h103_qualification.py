"""Qualification diagnostics for the legacy rectangular H103 approximation.

This opt-in API neither imports the legacy solver adapter nor changes its
coefficients. It reports geometry, supplied finite table coverage and flow
numbers; it does not establish hydrodynamic validity. Overall qualification
remains NOT_EVALUATED pending a geometry/flow-specific engineering basis and
an independent force benchmark. Horizontal use of the heave correction is
unqualified; each axis reports the size of that factor.
``beyond_table_sensitivity`` reports how far the legacy infinity-sentinel
interpolation can move a coefficient. The heave basis also needs independent
source readback.

Sources opened for the dimensionless definitions:
* NASA Glenn, 'Reynolds Number' (undated), Re = U D / nu:
  https://www.grc.nasa.gov/www/k-12/airplane/reynolds.html
* 'Forces on Cylinders and Plates in an Oscillating Fluid' (1958), Journal of
  Research of the National Bureau of Standards 60(5), p.423, UT/D:
  https://nvlpubs.nist.gov/nistpubs/jres/60/jresv60n5p423_A1b.pdf

DNV-RP-H103 (April 2011), Table A-2 and section 4.6.3.3 are the issue's
requested qualification targets, not independently verified sources here.
No licensed table values or inferred applicability thresholds are supplied.
"""

import math
from dataclasses import dataclass

from digitalmodel.common import validate


REYNOLDS_SOURCE = (
    "NASA Glenn, Reynolds Number (undated), Re=UD/nu; "
    "https://www.grc.nasa.gov/www/k-12/airplane/reynolds.html"
)
KC_SOURCE = (
    "Forces on Cylinders and Plates in an Oscillating Fluid (1958), "
    "J. Res. NBS 60(5), p.423, UT/D; "
    "https://nvlpubs.nist.gov/nistpubs/jres/60/jresv60n5p423_A1b.pdf"
)


def _positive(name: str, value: float) -> float:
    """Return a finite positive real scalar; booleans and non-reals are refused."""
    return validate.positive(name, value)


@dataclass(frozen=True)
class FiniteLookupDomain:
    """Caller-sourced finite tabulated ratio endpoints, excluding sentinels.

    The source should identify document, edition and table. Its authenticity
    is not verified by this class. A large finite substitute for infinity is
    not a tabulated endpoint and shall not be passed as ``upper``. Only the
    caller with access to the original table can establish that distinction.
    """

    lower: float
    upper: float
    source: str

    def __post_init__(self) -> None:
        _positive("lower", self.lower)
        _positive("upper", self.upper)
        if self.lower > self.upper:
            raise ValueError("lower must not exceed upper")
        if not isinstance(self.source, str) or not self.source.strip():
            raise ValueError("source must identify the finite table domain")

    def coverage(self, ratio: float) -> str:
        """Report inclusive numeric coverage, never engineering acceptance."""
        _positive("ratio", ratio)
        if self.lower <= ratio <= self.upper:
            return "WITHIN_SUPPLIED_DOMAIN"
        return "OUTSIDE_SUPPLIED_DOMAIN"


@dataclass(frozen=True)
class SuppliedFlowRange:
    """Caller-sourced inclusive range for a Reynolds or KC number.

    The source should identify the document, edition and clause or figure
    that sets the range. This class does not verify it, so a range never
    makes the result qualified. Accepted domain: lower is a finite
    non-negative real scalar, upper a finite positive one, lower <= upper
    (booleans, None, NaN, complex, text, dates and masked values refused by
    digitalmodel.common.validate); source is non-empty text.
    """

    lower: float
    upper: float
    source: str

    def __post_init__(self) -> None:
        validate.non_negative("lower", self.lower)
        _positive("upper", self.upper)
        if self.lower > self.upper:
            raise ValueError("lower must not exceed upper")
        if not isinstance(self.source, str) or not self.source.strip():
            raise ValueError("source must identify the flow range basis")

    def coverage(self, value: float) -> str:
        """Report inclusive coverage; a value on an edge (rel_tol=1e-9) is inside."""
        number = validate.non_negative("value", value)
        lower = validate.non_negative("lower", self.lower)
        upper = _positive("upper", self.upper)
        on_edge = math.isclose(number, lower, rel_tol=1e-9) or math.isclose(
            number, upper, rel_tol=1e-9
        )
        if on_edge or lower <= number <= upper:
            return "WITHIN_SUPPLIED_RANGE"
        return "OUTSIDE_SUPPLIED_RANGE"


def flow_numbers(
    *,
    speed_m_s: float,
    characteristic_length_m: float,
    kinematic_viscosity_m2_s: float | None = None,
    period_s: float | None = None,
    reynolds_range: SuppliedFlowRange | None = None,
    kc_range: SuppliedFlowRange | None = None,
) -> dict:
    """Return Re and KC without assuming a fluid property or acceptance limit.

    Speed is a nonnegative magnitude; for sinusoidal flow it is the peak
    relative velocity. The caller supplies the characteristic length justified
    by the selected reference geometry; sqrt(projected area) is not selected
    automatically. Missing viscosity or period yields None, not a true zero.
    A missing period does not establish steady flow.

    ``reynolds_range`` and ``kc_range`` are optional caller-sourced ranges.
    Each status is WITHIN_SUPPLIED_RANGE or OUTSIDE_SUPPLIED_RANGE, or
    NOT_EVALUATED when the range or the number it bounds is missing. The
    overall status stays NOT_EVALUATED: a supplied range is unverified here.
    Each range must be a SuppliedFlowRange or None; anything else is refused.
    """
    for name, limits in (("reynolds_range", reynolds_range), ("kc_range", kc_range)):
        if limits is not None and not isinstance(limits, SuppliedFlowRange):
            raise TypeError(f"{name} must be a SuppliedFlowRange or None")
    speed_m_s = validate.non_negative("speed_m_s", speed_m_s)
    characteristic_length_m = _positive("characteristic_length_m", characteristic_length_m)
    missing = []
    if kinematic_viscosity_m2_s is None:
        missing.append("kinematic_viscosity_m2_s")
    else:
        kinematic_viscosity_m2_s = _positive("kinematic_viscosity_m2_s", kinematic_viscosity_m2_s)
    if period_s is None:
        missing.append("period_s")
    else:
        period_s = _positive("period_s", period_s)
    # NASA Glenn, Reynolds Number (undated): Re=UD/nu; no fitted coefficient.
    reynolds = (
        None
        if kinematic_viscosity_m2_s is None
        else speed_m_s * characteristic_length_m / kinematic_viscosity_m2_s
    )
    # J. Res. NBS 60(5) (1958), p.423: period parameter UT/D.
    kc = None if period_s is None else speed_m_s * period_s / characteristic_length_m
    for name, value in (
        ("reynolds_number", reynolds),
        ("keulegan_carpenter_number", kc),
    ):
        if value is not None and not math.isfinite(value):
            raise ValueError(f"{name} exceeds finite arithmetic range")

    def _range_status(number: float | None, limits: SuppliedFlowRange | None) -> str:
        if number is None or limits is None:
            return "NOT_EVALUATED"
        return limits.coverage(number)

    limitation = (
        "No geometry-specific Reynolds or oscillatory-flow limits supplied"
        if reynolds_range is None and kc_range is None
        else "Caller-supplied flow ranges are unverified by this function"
    )
    return {
        "reynolds_number": reynolds,
        "keulegan_carpenter_number": kc,
        "reynolds_range_status": _range_status(reynolds, reynolds_range),
        "kc_range_status": _range_status(kc, kc_range),
        "range_sources": {
            "reynolds": None if reynolds_range is None else reynolds_range.source,
            "kc": None if kc_range is None else kc_range.source,
        },
        "status": "NOT_EVALUATED",
        "limitation": limitation,
        "missing_inputs": missing,
        "sources": [REYNOLDS_SOURCE, KC_SOURCE],
    }


# lambda = sqrt(ab)/(c + sqrt(ab)) lies in (0, 1) for positive sides, so
# 1 + sqrt((1 - lambda^2)/(2(1 + lambda^2))) lies in (1, 1 + sqrt(1/2)).
HEAVE_CORRECTION_BOUNDS = (1.0, 1 + math.sqrt(0.5))


def _axis_diagnostics(
    axis: str,
    a: float,
    b: float,
    c: float,
    plate: FiniteLookupDomain | None,
    prism: FiniteLookupDomain | None,
    added_mass: FiniteLookupDomain | None,
) -> dict:
    """Mirror legacy projection arithmetic, without evaluating coefficients."""
    area = a * b  # Rectangular projected face area; geometric identity.
    _positive("derived geometry", area)
    equivalent_width = math.sqrt(area)
    projected_ratio = b / a
    streamwise_ratio = c / equivalent_width
    for value in (area, equivalent_width, projected_ratio, streamwise_ratio):
        _positive("derived geometry", value)
    # Existing code_dnvrph103_hydrodynamics_rectangular.get_translational_cd:
    # aspect_ratio < 1 selects plate; equality selects prism. This is a legacy
    # branch boundary, not a source-backed engineering applicability limit.
    branch = "plate" if streamwise_ratio < 1 else "prism"
    # Bound the sqrt(ab) reference: a <= sqrt(ab) <= b, so the streamwise
    # ratio over any face width between the shortest and longest side lies
    # in [c/b, c/a]. A ratio on unity (rel_tol=1e-9) counts as prism, as
    # equality does in the legacy branch.
    ratio_bounds = (c / b, c / a)
    for value in ratio_bounds:
        _positive("derived geometry", value)

    def _is_prism(ratio: float) -> bool:
        return ratio >= 1 or math.isclose(ratio, 1, rel_tol=1e-9)

    # Stable only when both bounds sit on the side the legacy solver actually
    # takes. The reported branch keeps the solver's strict rule, so a legacy
    # ratio of 0.9999999999999998 (plate) with a bound on unity (prism) is
    # sensitive: the branch changes across the range (follow-up to #7265).
    on_branch = branch == "prism"
    sensitivity = (
        "BRANCH_STABLE"
        if _is_prism(ratio_bounds[0]) == _is_prism(ratio_bounds[1]) == on_branch
        else "BRANCH_SENSITIVE"
    )
    # Existing get_translational_ca finite-height factor, applied on every
    # axis. It was written for heave (z); x and y reuse it by permutation.
    heave_lambda = equivalent_width / (c + equivalent_width)
    heave_factor = 1 + math.sqrt((1 - heave_lambda**2) / (2 * (1 + heave_lambda**2)))
    domain = plate if branch == "plate" else prism
    geometry = "PLATE_APPROXIMATION"
    if branch == "prism":
        geometry = (
            "SQUARE_ROD_GEOMETRY_ONLY" if a == b else "NON_SQUARE_ROD_APPROXIMATION"
        )
    return {
        "projected_area_m2": area,
        "equivalent_width_m": equivalent_width,
        "projected_aspect_ratio": projected_ratio,
        "streamwise_aspect_ratio": streamwise_ratio,
        "drag_branch": branch,
        "streamwise_ratio_bounds": ratio_bounds,
        "drag_branch_sensitivity": sensitivity,
        "drag_geometry": geometry,
        "drag_lookup_status": (
            "NOT_EVALUATED"
            if domain is None
            else domain.coverage(
                projected_ratio if branch == "plate" else streamwise_ratio
            )
        ),
        "added_mass_lookup_status": (
            "NOT_EVALUATED"
            if added_mass is None
            else added_mass.coverage(projected_ratio)
        ),
        "added_mass_applicability": "NOT_EVALUATED",
        "heave_lambda": heave_lambda,
        "heave_correction_factor": heave_factor,
        "heave_correction_increase": heave_factor - 1,
        "heave_correction_bounds": HEAVE_CORRECTION_BOUNDS,
        "heave_correction_axis_role": (
            "HEAVE_SOURCE_AXIS" if axis == "z" else "HORIZONTAL_PERMUTATION"
        ),
        "heave_correction_applicability": (
            "NOT_EVALUATED" if axis == "z" else "UNQUALIFIED"
        ),
    }


def qualify_rectangular_h103(
    *,
    length_m: float,
    width_m: float,
    height_m: float,
    plate_drag_domain: FiniteLookupDomain | None = None,
    prism_drag_domain: FiniteLookupDomain | None = None,
    added_mass_domain: FiniteLookupDomain | None = None,
) -> dict:
    """Return axis diagnostics alongside, rather than modifying, legacy output.

    x is along length, y along width, z along height. Each projected face is
    sorted into a<=b; c is streamwise depth. Areas are gross outer-envelope
    projections, before perforation corrections. Supplied domains describe
    original finite table nodes, never the infinity replacement. Beyond them
    the API reports OUTSIDE_SUPPLIED_DOMAIN and performs no interpolation.

    ``streamwise_ratio_bounds`` is (c/b, c/a): the streamwise ratio with the
    longest and the shortest face side in place of the legacy sqrt(ab)
    reference, which lies between them. ``drag_branch_sensitivity`` is
    BRANCH_STABLE only when both ends fall on the side of the reported
    ``drag_branch`` (a bound on unity, rel_tol=1e-9, is prism), and
    BRANCH_SENSITIVE otherwise. ``drag_branch`` keeps the legacy solver's
    strict rule (plate below 1), so a legacy ratio just under unity with a
    bound on unity is sensitive. These bound the reference-width choice only;
    they are not drag coefficients.

    ``heave_correction_factor`` is the legacy finite-height factor
    1 + sqrt((1 - L^2)/(2(1 + L^2))), L = ``heave_lambda`` = sqrt(ab)/(c +
    sqrt(ab)), that multiplies the plate added mass on every axis; the
    ``heave_correction_increase`` (factor - 1) is the share it adds over the
    uncorrected plate value. For positive sides L lies in (0, 1), so the
    factor lies in ``heave_correction_bounds`` = (1, 1 + sqrt(1/2)). z is the
    HEAVE_SOURCE_AXIS (applicability NOT_EVALUATED); x and y are a
    HORIZONTAL_PERMUTATION with applicability UNQUALIFIED, since no basis for
    horizontal use is established.

    Accepted domain: each dimension is a finite positive real scalar (Python
    or NumPy, including NumPy integers and 0-d arrays; booleans, None, NaN,
    inf, complex, text, dates, timedeltas, np.timedelta64 and masked values
    are refused by digitalmodel.common.validate.positive). Extreme sizes
    whose face area or ratios overflow or underflow (for example two sides of
    2e154, or one side of 5e-324) raise ValueError "derived geometry".

    Example: qualify_rectangular_h103(length_m=8, width_m=2, height_m=1).
    These synthetic dimensions define geometry only; no engineering properties
    or applicability limits are assumed. Inspect status and each axis record.
    """
    length_m = _positive("length_m", length_m)
    width_m = _positive("width_m", width_m)
    height_m = _positive("height_m", height_m)
    for name, domain in (
        ("plate_drag_domain", plate_drag_domain),
        ("prism_drag_domain", prism_drag_domain),
        ("added_mass_domain", added_mass_domain),
    ):
        if domain is not None and not isinstance(domain, FiniteLookupDomain):
            raise TypeError(f"{name} must be a FiniteLookupDomain or None")
    faces = {
        "x": (width_m, height_m, length_m),
        "y": (length_m, height_m, width_m),
        "z": (length_m, width_m, height_m),
    }
    axes = {}
    for axis, (first, second, depth) in faces.items():
        axes[axis] = _axis_diagnostics(
            axis,
            min(first, second),
            max(first, second),
            depth,
            plate_drag_domain,
            prism_drag_domain,
            added_mass_domain,
        )
    return {
        "status": "NOT_EVALUATED",
        "axes": axes,
        "lookup_sources": {
            name: None if domain is None else domain.source
            for name, domain in (
                ("plate_drag", plate_drag_domain),
                ("prism_drag", prism_drag_domain),
                ("added_mass", added_mass_domain),
            )
        },
        "limitations": [
            "Horizontal permutation of the heave correction lacks an established basis",
            "Heave source readback and independent force benchmark remain outstanding",
            "Square-rod geometry alone does not establish drag applicability",
            "Finite table coverage does not establish physical applicability",
        ],
    }


def beyond_table_sensitivity(
    *,
    ratio: float,
    last_ratio: float,
    last_value: float,
    limit_value: float,
    sentinel_ratio: float,
    source: str,
) -> dict:
    """Bound a coefficient looked up above the last finite tabulated ratio.

    The legacy solver (buoy_base._interpolate, scipy interp1d) replaces the
    table's infinite-ratio row by a finite ``sentinel_ratio`` and interpolates
    linearly from (last_ratio, last_value) to (sentinel_ratio, limit_value).
    That value depends on the arbitrary sentinel. This function reports it
    next to the interval [min, max] of last_value and limit_value, which
    contains the coefficient only if it approaches the limit monotonically.
    Monotonicity is an assumption the caller must establish from the source.

    Accepted domain: every ratio and coefficient is a finite positive real
    scalar (Python or NumPy; booleans, None, NaN, complex, text, dates and
    masked values are refused); last_ratio < ratio; last_ratio <
    sentinel_ratio; source is non-empty text naming the table. Scalars are
    checked by digitalmodel.common.validate.positive. For every finite input
    in this domain the legacy value is finite and lies between last_value and
    limit_value; on the sentinel node it is limit_value exactly, as in
    interp1d. Above the sentinel the legacy call raises, so
    legacy_linear_value is None.
    """
    r = validate.positive("ratio", ratio)
    r_last = validate.positive("last_ratio", last_ratio)
    c_last = validate.positive("last_value", last_value)
    c_inf = validate.positive("limit_value", limit_value)
    r_sentinel = validate.positive("sentinel_ratio", sentinel_ratio)
    if not isinstance(source, str) or not source.strip():
        raise ValueError("source must identify the table and edition")
    if r <= r_last:
        raise ValueError("ratio must exceed last_ratio; use the table itself")
    if r_sentinel <= r_last:
        raise ValueError("sentinel_ratio must exceed last_ratio")
    within = r <= r_sentinel
    legacy = None
    deviation = None
    if within:
        # Linear interpolation between the last node and the sentinel node.
        # Divide first: the fraction lies in (0, 1], so the product cannot
        # overflow or underflow for finite inputs (the difference product can).
        fraction = (r - r_last) / (r_sentinel - r_last)
        # On the sentinel node return the node value, as interp1d does:
        # c_last + (c_inf - c_last) * 1.0 rounds the difference and can land
        # an ulp outside the bounds, or give 0.0 when c_last/c_inf > 2**53.
        if fraction == 1.0:
            legacy = c_inf
        else:
            legacy = c_last + (c_inf - c_last) * fraction
        deviation = abs(c_inf - legacy)
    low, high = min(c_last, c_inf), max(c_last, c_inf)
    return {
        "legacy_linear_value": legacy,
        "legacy_deviation_from_limit": deviation,
        "sentinel_coverage": "WITHIN_SENTINEL" if within else "ABOVE_SENTINEL",
        "monotone_bounds": (low, high),
        "bound_width": high - low,
        "bound_basis": "ASSUMED_MONOTONE",
        "status": "NOT_EVALUATED",
        "source": source,
    }
