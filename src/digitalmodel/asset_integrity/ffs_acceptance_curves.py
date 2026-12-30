# ABOUTME: FFS acceptance-curve / envelope extraction — the locus of the
# ABOUTME: safe=MAOP and utilisation=1 boundaries from the validated engines.
"""FFS acceptance curves (the classic FFS acceptance envelopes).

Where :mod:`ffs_lookup` answers point queries, this module extracts the
*boundary* — the curve separating acceptable from unacceptable — by inverting
the validated calculations:

- ``pipe_acceptance_curve`` — maximum acceptable defect **length vs depth** for a
  corroded pipe at its MAOP (the B31G-style acceptance chart, for any method).
- ``plate_acceptance_curve`` — maximum acceptable **metal loss vs applied stress**
  for a plate (the utilisation = 1 envelope).
- ``general_metal_loss_curves`` — re-rated **MAWP vs FCA** and
  **remaining life vs corrosion rate** for general metal loss.

No physics here — boundaries are found by bisecting the golden-tested method
functions. Pipe units in/psi, plate units mm/MPa.
"""

from __future__ import annotations

import math
from typing import Optional

from .applicability import merge
from .corroded_pipe import (
    SMYS_PSI,
    b31g_original,
    modified_b31g,
    rstreng_effective_area,
)
from .dnv_rp_f101 import (
    PART_B_DEFAULT_OPERATIONAL_FACTOR,
    PART_B_MODELLING_FACTOR,
    SMTS_PSI,
    dnv_f101_single_defect,
)
from .ffs_lookup import barlow_maop_psi
from ..structural.structural_analysis.models import MARINE_GRADES, PlateGeometry
from ..structural.structural_analysis.plate_metal_loss_ffs import (
    max_acceptable_loss as _plate_max_loss,
)
from digitalmodel.common import validate as _v


# ---------------------------------------------------------------------------
# Pipe acceptance envelope (length vs depth at MAOP)
# ---------------------------------------------------------------------------
def _pipe_safe_result(method, D, t, d, L, grade):
    """(safe pressure, applicability record) from the selected engine."""
    smys = SMYS_PSI[grade]
    m = method.lower().replace("-", "_").replace(" ", "_")
    if m in ("b31g", "b31g_original"):
        r = b31g_original(D, t, d, L, smys)
        return r.safe_pressure_psi, r.applicability
    if m in ("modified_b31g", "mod_b31g", "modified"):
        r = modified_b31g(D, t, d, L, smys)
        return r.safe_pressure_psi, r.applicability
    if m == "rstreng":
        r = rstreng_effective_area(D, t, [0.0, L], [d, d], smys)
        return r.safe_pressure_psi, r.applicability
    if m in ("dnv_f101", "dnv_rp_f101", "dnv"):
        # Part B F1 x F2 = 0.9 x 0.72, DNV-RP-F101 (Oct 2010) Sec. 8.2 (#5154).
        r = dnv_f101_single_defect(
            D, t, d, L, SMTS_PSI[grade],
            modelling_factor=PART_B_MODELLING_FACTOR,
            operational_usage_factor=PART_B_DEFAULT_OPERATIONAL_FACTOR,
        )
        return r.allowable_pressure_psi, r.applicability
    raise ValueError(f"unknown method '{method}'.")


def _pipe_safe_pressure(method, D, t, d, L, grade) -> float:
    return _pipe_safe_result(method, D, t, d, L, grade)[0]


def _finite_positive(name, value) -> float:
    try:
        return _v.positive(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _sweep(name, values):
    try:
        items = list(values)
    except TypeError as exc:
        raise ValueError(f"{name} must be a sequence") from exc
    if not items:
        raise ValueError(f"{name} must not be empty")
    return items


def _max_acceptable_length_checked(method, D, t, d, grade, maop, max_length_in):
    """(largest length meeting MAOP or None, merged applicability) — #3279 A48.

    Every evaluated length contributes its applicability record; when any is
    not ok the cell is not evaluated (length ``None``) instead of returning an
    extrapolated positive length.
    """
    _finite_positive("maop_psi", maop)
    _finite_positive("max_length_in", max_length_in)
    records = []

    def safe(L):
        p, app = _pipe_safe_result(method, D, t, d, L, grade)
        records.append(app)
        return p

    # Safe pressure decreases monotonically with length.
    if safe(1.0e-4) < maop:
        length = 0.0  # even a vanishing flaw of this depth fails at MAOP
    elif safe(max_length_in) >= maop:
        length = max_length_in
    else:
        lo, hi = 1.0e-4, max_length_in
        for _ in range(60):
            mid = 0.5 * (lo + hi)
            if safe(mid) >= maop:
                lo = mid
            else:
                hi = mid
        length = lo
    applicability = merge(*records)
    return (length if applicability.ok else None), applicability


def _max_acceptable_length(method, D, t, d, grade, maop, max_length_in) -> float:
    """Largest defect length whose safe pressure still meets MAOP.

    Returns 0.0 (no acceptable length) where the method is outside its
    applicability range, never an extrapolated positive length (#3279 A48).
    """
    length, _ = _max_acceptable_length_checked(method, D, t, d, grade, maop, max_length_in)
    return 0.0 if length is None else length


def pipe_acceptance_curve(
    D: float, t: float, grade: str, method: str = "modified_b31g", *,
    maop_psi: Optional[float] = None, depth_fracs: Optional[list] = None,
    max_length_in: float = 40.0,
) -> dict:
    """Max acceptable defect length for a range of depths, at the pipe's MAOP.

    Demand, geometry and search bounds must be finite and positive and each
    depth fraction must lie in (0, 1). Cells outside the method's
    applicability carry ``None`` length and status
    ``NOT_EVALUATED_OUTSIDE_APPLICABILITY`` with their applicability record
    (#3279 A48).
    """
    if not isinstance(grade, str) or grade not in SMYS_PSI:
        raise ValueError(f"Unknown pipe grade: {grade}")
    if not isinstance(method, str):
        raise ValueError("method must be text")
    if 2.0 * _finite_positive("t", t) >= _finite_positive("D", D):
        raise ValueError("t must be less than D/2")
    _finite_positive("max_length_in", max_length_in)
    maop = (_finite_positive("maop_psi", maop_psi) if maop_psi is not None
            else barlow_maop_psi(D, t, SMYS_PSI[grade]))
    if depth_fracs is None:
        depth_fracs = [round(0.1 * i, 2) for i in range(1, 9)]  # 0.1..0.8
    depth_fracs = _sweep("depth_fracs", depth_fracs)
    for frac in depth_fracs:
        if (isinstance(frac, bool) or not isinstance(frac, (int, float))
                or not math.isfinite(frac) or not 0.0 < frac < 1.0):
            raise ValueError(f"depth fraction must be finite and in (0, 1), got {frac!r}")
    depth_in, max_len, status, applicability = [], [], [], []
    for frac in depth_fracs:
        d = frac * t
        # Keep the same coordinates used by the pressure inversion.
        depth_in.append(d)
        length, app = _max_acceptable_length_checked(method, D, t, d, grade, maop, max_length_in)
        # Rounding up can cross the original B31G long-flaw pressure step.
        max_len.append(length)
        status.append("EVALUATED" if length is not None
                      else "NOT_EVALUATED_OUTSIDE_APPLICABILITY")
        applicability.append(app.to_dict())
    return {
        "domain": "pipe_acceptance_envelope",
        "D_in": D, "t_in": t, "grade": grade, "method": method,
        "maop_psi": float(maop),
        "depth_frac": depth_fracs, "depth_in": depth_in,
        "max_acceptable_length_in": max_len,
        "cell_status": status,
        "applicability": applicability,
    }


# ---------------------------------------------------------------------------
# Bounded preliminary pressure-demand wall screen
# ---------------------------------------------------------------------------
def pipe_pressure_wall_screen(
    D: float, t: float, grade: str, method: str, *, axial_length_in: float,
    pressure_psi: float, safety_factor: float, max_depth_fraction: float = 0.80,
    flaw_orientation: str = 'longitudinal', load_case: str = 'internal-pressure',
) -> dict:
    """Bounded preliminary arithmetic; no API 579 or asset acceptance.

    Reuses raw B31G-2012-labelled methods with retained applicability. Uniform
    loss gives RSTRENG a rectangular two-point axial profile; B31G methods use
    their own area approximations. Width/axial load/instability are not assessed.
    """
    D = _finite_positive("D", D)
    t = _finite_positive("t", t)
    axial_length_in = _finite_positive("axial_length_in", axial_length_in)
    pressure_psi = _finite_positive("pressure_psi", pressure_psi)
    safety_factor = _finite_positive("safety_factor", safety_factor)
    max_depth_fraction = _finite_positive("max_depth_fraction", max_depth_fraction)
    if 2*t >= D or max_depth_fraction >= 1 or safety_factor < 1:
        raise ValueError('Invalid geometry, depth fraction or safety factor')
    if method not in {'b31g', 'modified_b31g', 'rstreng'}:
        raise ValueError('Use b31g, modified_b31g or rstreng')
    try:
        smys = SMYS_PSI[grade]
    except KeyError as exc:
        raise ValueError(f'Unknown pipe grade: {grade}') from exc
    result = dict(
        evidence_status='PRELIMINARY_ARITHMETIC_ONLY',
        method=method, code_basis='ASME B31G-2012 label; historical arithmetic anchors',
        api579_allowable_remaining_wall_in=None, asset_acceptance=None,
        preliminary_remaining_wall_in=None, reason_codes=[],
        inputs=dict(od_in=D, nominal_wall_in=t, smys_psi=smys, grade=grade,
                    axial_length_in=axial_length_in, pressure_psi=pressure_psi,
                    safety_factor=safety_factor, max_depth_fraction=max_depth_fraction,
                    flaw_orientation=flaw_orientation, load_case=load_case),
        monotonicity_samples=[], passing_bracket=None, failing_bracket=None,
        limitations=['HOOP_CONTAINMENT_ONLY', 'WIDTH_DOMAIN_NOT_QUALIFIED',
                     'NO_SEPARATE_AXIAL_STRESS_OR_INSTABILITY_CHECK',
                     'NOT_FULL_EDITION_SPECIFIC_COMPLIANCE_AUDIT'],
        wall_bracket_tolerance_in=1e-6,
        monotonicity_basis='Fixed nominal geometry/length: area ratio increases with depth; '
                           'constant M>=1 makes capacity nonincreasing with depth. '
                           'Original long-flaw branch is linear. Sampling also checked.')
    if flaw_orientation != 'longitudinal' or load_case != 'internal-pressure':
        result.update(status='INAPPLICABLE', reason_codes=['UNSUPPORTED_LOAD_OR_ORIENTATION'])
        return result
    if max_depth_fraction > .80:
        result.update(status='INAPPLICABLE', reason_codes=['B31G_DEPTH_BOUND_EXCEEDED'])
        return result

    def evaluate(wall, depth_override=None):
        depth = t-wall if depth_override is None else depth_override
        kw = dict(maop_psi=pressure_psi, safety_factor=safety_factor)
        if method == 'rstreng':
            raw = rstreng_effective_area(D, t, [0., axial_length_in], [depth, depth], smys, **kw)
        else:
            fn = b31g_original if method == 'b31g' else modified_b31g
            raw = fn(D, t, depth, axial_length_in, smys, **kw)
        return dict(remaining_wall_in=wall, depth_in=depth,
                    safe_pressure_psi=raw.safe_pressure_psi,
                    pressure_margin_psi=raw.safe_pressure_psi-pressure_psi,
                    applicability=raw.applicability.to_dict(),
                    failure_pressure_psi=raw.failure_pressure_psi,
                    flow_stress_psi=raw.flow_stress_psi, area_ratio=raw.area_ratio,
                    folias_factor=(raw.folias_factor if math.isfinite(raw.folias_factor) else None),
                    folias_factor_reason=('FINITE' if math.isfinite(raw.folias_factor)
                                          else 'ORIGINAL_B31G_INFINITE_LENGTH_REGIME'),
                    code_reference=raw.code_reference)

    samples = []
    for i in range(101):
        depth = max_depth_fraction*t*(100-i)/100
        # Correct construction roundoff only; caller bounds above .80 are rejected.
        while depth/t > max_depth_fraction:
            depth = math.nextafter(depth, 0.)
        samples.append(evaluate(t-depth, depth_override=depth))
    result['monotonicity_samples'] = samples
    if not all(row['applicability']['ok'] for row in samples):
        result.update(status='INAPPLICABLE', reason_codes=['UNDERLYING_APPLICABILITY_FLAG'])
        return result
    if any(b['safe_pressure_psi'] < a['safe_pressure_psi']-1e-9
           for a, b in zip(samples, samples[1:])):
        result.update(status='INAPPLICABLE', reason_codes=['NONMONOTONIC_PRESSURE'])
        return result
    passing, failing = samples[-1], samples[0]
    if failing['pressure_margin_psi'] >= 0:
        result.update(status='LOWER_BOUND_CENSORED', passing_bracket=failing,
                      reason_codes=['LOWEST_STUDY_WALL_MEETS_PRESSURE'])
        return result
    if passing['pressure_margin_psi'] < 0:
        result.update(status='NO_PRESSURE_SOLUTION', failing_bracket=passing,
                      reason_codes=['NOMINAL_WALL_BELOW_PRESSURE_DEMAND'])
        return result
    for _ in range(60):
        if passing['remaining_wall_in']-failing['remaining_wall_in'] <= 1e-6:
            break
        mid = evaluate((passing['remaining_wall_in']+failing['remaining_wall_in'])/2)
        if not mid['applicability']['ok']:
            result.update(status='INAPPLICABLE', flagged_evaluation=mid,
                          reason_codes=['UNDERLYING_APPLICABILITY_FLAG'])
            return result
        if mid['pressure_margin_psi'] >= 0:
            passing = mid
        else:
            failing = mid
    result.update(status='PRELIMINARY_THRESHOLD',
                  preliminary_remaining_wall_in=passing['remaining_wall_in'],
                  passing_bracket=passing, failing_bracket=failing)
    return result


# ---------------------------------------------------------------------------
# Plate acceptance envelope (metal loss vs applied stress)
# ---------------------------------------------------------------------------
def plate_acceptance_curve(
    grade: str, length_mm: float, width_mm: float, thickness_mm: float, *,
    sigma_x_values: Optional[list] = None, fca_mm: float = 0.0,
) -> dict:
    """Max acceptable metal loss for a range of applied stresses."""
    if not isinstance(grade, str) or grade not in MARINE_GRADES:
        raise ValueError(f"Unknown plate grade: {grade}")
    material = MARINE_GRADES[grade]
    geometry = PlateGeometry(length_mm, width_mm, thickness_mm)
    if sigma_x_values is None:
        sigma_x_values = [50.0, 75.0, 100.0, 125.0, 150.0, 175.0, 200.0, 225.0, 250.0]
    sx, loss_mm, loss_pct = [], [], []
    for s in _sweep("sigma_x_values", sigma_x_values):
        r = _plate_max_loss(geometry, material, s, fca_mm=fca_mm)
        sx.append(s)
        # Keep the passing side of the solver's buckling or perforation limit.
        loss_mm.append(r["metal_loss_mm"])
        loss_pct.append(r["metal_loss_pct"])
    return {
        "domain": "plate_acceptance_envelope",
        "grade": grade, "length_mm": length_mm, "width_mm": width_mm,
        "thickness_mm": thickness_mm, "fca_mm": fca_mm,
        "sigma_x_mpa": sx,
        "max_acceptable_loss_mm": loss_mm,
        "max_acceptable_loss_pct": loss_pct,
    }


# ---------------------------------------------------------------------------
# General metal loss curves
# ---------------------------------------------------------------------------
def _exact_non_negative(name: str, value: object) -> float:
    """A finite nonnegative float; a zero only when the input is exactly zero.

    ``_v.non_negative`` checks the sign after the float conversion, so a
    nonzero value outside the float range (``Decimal("-1e-400")``) would pass
    as -0.0. Negative zero is returned as 0.0.
    """
    number = _v.non_negative(name, value)
    if number == 0.0:
        if value != 0:
            raise ValueError(
                f"{name} must be zero or a nonzero value representable as a "
                f"float, got {value!r}"
            )
        return 0.0
    return number


def _positive_margin_life(margin: float, rate: float) -> float:
    """Remaining life for a positive margin; infinite only at an exact zero rate.

    A positive rate so small that ``margin / rate`` overflows the float range
    (for example 0.30 in at 1e-309 in/yr, 3e308 yr) is rejected, so that
    infinity stays reserved for a measured zero rate.
    """
    if rate == 0.0:
        return float("inf")
    life = margin / rate
    if not math.isfinite(life):
        raise ValueError(
            f"remaining life overflows the float range for corrosion rate "
            f"{rate!r} in/yr and wall margin {margin!r} in"
        )
    # Tenths of a year can overstate a few weeks of remaining life.
    return round(life, 12)


def general_metal_loss_curves(
    D: float, t: float, grade: str, t_min_in: float, *,
    fca_values_in: Optional[list] = None, corrosion_rates_in_yr: Optional[list] = None,
    current_t_in: Optional[float] = None, design_factor: float = 0.72,
) -> dict:
    """Re-rated MAWP vs FCA and remaining life vs corrosion rate.

    FCA values and corrosion rates must be finite and nonnegative (#3279 A51).
    A nonzero input that converts to a float zero (for example
    ``Decimal("-1e-400")``) is rejected rather than read as an exact zero.
    The wall margin ``current_t_in - t_min_in`` is checked before the rate:
    at or below the minimum wall the margin is exhausted, every remaining
    life is 0.0 and ``wall_margin_exhausted`` is True. Only with a positive
    margin does a rate of exactly zero (a measured zero) give infinite life;
    a positive rate whose life overflows the float range is rejected.
    Both the re-rated pressure and life start from the current wall.
    When ``current_t_in`` is omitted the nominal wall is used and the result
    says so in ``current_wall_basis`` and ``assumptions``.
    """
    # Keep the validated Python floats: a NumPy scalar left in place would make
    # the margin a NumPy scalar, whose round() can overflow a finite life.
    D = _v.positive("D", D)
    t = _v.positive("t", t)
    t_min_in = _v.positive("t_min_in", t_min_in)
    design_factor = _v.in_range("design_factor", design_factor, 0, 1, low_inclusive=False)
    if grade not in SMYS_PSI:
        raise ValueError(f"Unknown pipe grade: {grade}")
    s_allow = SMYS_PSI[grade] * design_factor
    if fca_values_in is None:
        fca_values = [round(0.02 * i, 3) for i in range(0, 11)]  # 0..0.2 in
    else:
        fca_values = [_exact_non_negative("fca_values_in", f)
                      for f in _sweep("fca_values_in", fca_values_in)]

    assumptions = []
    if current_t_in is None:
        ct, wall_basis = t, "nominal_assumed"
        assumptions.append("CURRENT_WALL_NOT_SUPPLIED_NOMINAL_USED")
    else:
        ct, wall_basis = _v.positive("current_t_in", current_t_in), "supplied"
    if 2 * max(t, ct, t_min_in) >= D:
        raise ValueError("t, current_t_in and t_min_in must each be less than D/2")
    mawp = [2.0 * s_allow * max(ct - f, 0.0) / D for f in fca_values]
    if corrosion_rates_in_yr is None:
        rates = [round(0.002 * i, 3) for i in range(1, 11)]
    else:
        rates = [_exact_non_negative("corrosion_rates_in_yr", r)
                 for r in _sweep("corrosion_rates_in_yr", corrosion_rates_in_yr)]
    margin = ct - t_min_in
    exhausted = margin <= 0.0
    if exhausted:
        # At or below the minimum wall nothing remains, whatever the rate.
        life = [0.0 for _ in rates]
    else:
        life = [_positive_margin_life(margin, r) for r in rates]
    return {
        "domain": "general_metal_loss",
        "D_in": D, "t_in": t, "grade": grade, "t_min_in": t_min_in,
        "current_t_in": ct, "current_wall_basis": wall_basis,
        "assumptions": assumptions,
        "wall_margin_in": round(margin, 6), "wall_margin_exhausted": exhausted,
        "fca_in": fca_values, "mawp_psi": mawp,
        "corrosion_rate_in_yr": rates, "remaining_life_yr": life,
    }
