"""API RP 1102 crossing stresses: stress checks and weld fatigue checks.

Basis: API RP 1102, 7th edition (December 2007), with Errata 5. Later
reaffirmation years are not checked. Part of #4670.

NOT a full RP 1102 crossing check. ``crossing_stress_check`` evaluates the
effective (von Mises) stress and the internal-pressure hoop stress; its
verdict is named ``stress_checks_pass`` because it does not include the
fatigue checks. ``weld_fatigue_check`` evaluates the girth-weld check
dS_L <= F * S_FG and the longitudinal-weld check dS_H <= F * S_FL, with the
endurance limits S_FG and S_FL supplied by the caller: the standard's table
of them by grade and seam type is not included. A crossing passes these
four checks only when both verdicts are true.

It also does not compute the earth load stress S_He or the cyclic live-load
stresses dS_H and dS_L, because those need the stiffening and geometry
factors read from the standard's figures; the caller supplies them.

The equation forms agree with the published API-1102-Loading calculation
(app/calculations/shared.py, revision 433a3db, lines 107 to 116).
The attribution to RP 1102 Section 4.8 is assumed. The licensed text and
the effect of Errata 5 on these equations have not been checked.

* internal pressure hoop stress (mean diameter), used in S1 and S2:
  S_Hi = p (D - t_w) / (2 t_w)
* Barlow hoop stress (outside diameter), used in the hoop check:
  S_Hb = p D / (2 t_w)
* S1 = S_He + dS_H + S_Hi                        (circumferential)
* S2 = dS_L - E_s alpha_T (T2 - T1) + nu_s (S_He + S_Hi)   (longitudinal)
* S3 = -p                                        (radial)
* S_eff = sqrt(((S1 - S2)^2 + (S2 - S3)^2 + (S3 - S1)^2) / 2) <= F * SMYS
* girth weld fatigue: dS_L <= F * S_FG; longitudinal weld fatigue:
  dS_H <= F * S_FL. The published calc forms the same products
  (shared.py, lines 118 and 119) and compares dS_L with the girth limit
  (highway.py, line 79); the attribution to RP 1102 is assumed.
* Barlow hoop check: S_Hb = p D / (2 t_w) <= F * E * T * SMYS, with E the
  longitudinal joint factor and T the temperature derating factor (both
  default 1.0). This is the form of the design-pressure formula in 49 CFR
  192.105(a), P = (2 S t / D) F E T, and 195.106(a), P = (2 S t / D) E F,
  with D the nominal outside diameter. That RP 1102 itself uses this form
  and applies E and T is assumed, not checked against the standard's text.

Units: any consistent stress unit (psi or MPa) and any consistent length
unit. Every input must be a real, finite scalar (Python or NumPy, including
NumPy integers and 0-d arrays); booleans, NaN, None, complex, masked,
datetime, timedelta, text and 1-element or larger arrays are refused. Nonzero inputs
that convert to zero and results that overflow a float raise ValueError.
Stress combinations and ratios use a wider exponent range internally so
intermediate products need not fit in a float.
"""

from dataclasses import dataclass
from decimal import Context, Decimal, localcontext

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit


def _scalar(name, value, *, signed=False) -> Decimal:
    number = validate.finite(name, value) if signed else validate.non_negative(name, value)
    if number == 0 and value != 0:
        raise ValueError(f"{name} underflows to zero")
    return Decimal.from_float(number + 0.0)  # normalise negative zero


def _factor(name, value) -> Decimal:
    number = validate.in_range(name, value, 0.0, 1.0, low_inclusive=False)
    if number == 1 and value > 1:
        raise ValueError(f"{name} must be at most 1")
    return Decimal.from_float(number)


def _pipe(pressure, outside_diameter, wall_thickness):
    p = _scalar("pressure", pressure)
    d = validate.positive("outside_diameter", outside_diameter)
    t = validate.positive("wall_thickness", wall_thickness)
    if 2 * t >= d:
        raise ValueError("wall_thickness must be less than half the outside_diameter")
    # Keep both products in range even when p*D or D/t cannot fit in a float.
    with localcontext(Context(prec=40)):
        d, t = Decimal.from_float(d), Decimal.from_float(t)
        return p, p * (d - t) / (2 * t), p * d / (2 * t)


def mean_diameter_hoop_stress(pressure, outside_diameter, wall_thickness) -> float:
    """Return S_Hi = p (D - t_w) / (2 t_w), the hoop term of S1 and S2.

    Domain: pressure >= 0, outside_diameter > 0, 0 < wall_thickness < D / 2,
    and a finite result.
    """
    _, mean, _ = _pipe(pressure, outside_diameter, wall_thickness)
    return validate.finite("hoop_pressure_stress", mean)


def barlow_hoop_stress(pressure, outside_diameter, wall_thickness) -> float:
    """Return the Barlow hoop stress S_Hb = p D / (2 t_w), with D the outside diameter.

    Domain as in ``mean_diameter_hoop_stress``.
    """
    _, _, barlow = _pipe(pressure, outside_diameter, wall_thickness)
    return validate.finite("barlow_hoop_stress", barlow)


@dataclass(frozen=True)
class CrossingStressResult:
    """Effective- and hoop-stress results. Fatigue checks are not evaluated.

    ``hoop_pressure_stress`` is the mean-diameter S_Hi used in S1 and S2;
    ``barlow_hoop_stress`` is p D / (2 t_w), the stress the hoop check uses;
    ``hoop_allowable_stress`` is F * E * T * SMYS.
    """

    hoop_pressure_stress: float
    barlow_hoop_stress: float
    s1: float
    s2: float
    s3: float
    effective_stress: float
    allowable_stress: float
    hoop_allowable_stress: float
    effective_utilisation: float
    hoop_utilisation: float

    def __post_init__(self) -> None:
        for name, value in vars(self).items():
            if name in ("allowable_stress", "hoop_allowable_stress"):
                validate.positive(name, value)
            elif name in ("s2", "s3"):
                validate.finite(name, value)
            else:
                validate.non_negative(name, value)

    @property
    def stress_checks_pass(self) -> bool:
        """True when S_eff <= F * SMYS and p D / (2 t_w) <= F * E * T * SMYS.

        This is NOT an RP 1102 crossing pass: the girth-weld (dS_L) and
        longitudinal-weld (dS_H) fatigue checks are not evaluated. The ratios
        use stresses before conversion to floats. Equality is judged
        to 1e-9 relative, so a pipe at exactly its design pressure passes
        although rounding can make the utilisation read 1.0000000000000002.
        """
        return (within_limit(self.effective_stress, self.allowable_stress)
                and within_limit(self.barlow_hoop_stress, self.hoop_allowable_stress)
                and within_limit(self.effective_utilisation, 1.0)
                and within_limit(self.hoop_utilisation, 1.0))


def crossing_stress_check(
    *, outside_diameter, wall_thickness, pressure, earth_load_stress,
    cyclic_hoop_stress, cyclic_longitudinal_stress, smys, design_factor,
    thermal_stress=0.0, poisson_ratio=0.3, joint_factor=1.0,
    temperature_factor=1.0,
) -> CrossingStressResult:
    """Combine the crossing stresses; check S_eff <= F*SMYS and pD/(2t_w) <= F*E*T*SMYS.

    The fatigue checks are not evaluated here; use ``weld_fatigue_check``.

    Domain: earth_load_stress, cyclic_hoop_stress and
    cyclic_longitudinal_stress >= 0; smys > 0; 0 < design_factor <= 1;
    0 < joint_factor <= 1; 0 < temperature_factor <= 1; 0 <= poisson_ratio < 0.5.
    Thermal stress E_s alpha_T (T2 - T1) can be any finite value
    (positive for a temperature rise). F * SMYS
    and F * E * T * SMYS must be greater than zero as floats, and every result
    finite. Pipe and pressure domains as in ``mean_diameter_hoop_stress``.
    """
    p, s_hi, s_hb = _pipe(pressure, outside_diameter, wall_thickness)
    s_he = _scalar("earth_load_stress", earth_load_stress)
    ds_h = _scalar("cyclic_hoop_stress", cyclic_hoop_stress)
    ds_l = _scalar("cyclic_longitudinal_stress", cyclic_longitudinal_stress)
    thermal = _scalar("thermal_stress", thermal_stress, signed=True)
    yield_strength = validate.positive("smys", smys)
    factor = _factor("design_factor", design_factor)
    joint = _factor("joint_factor", joint_factor)
    temp = _factor("temperature_factor", temperature_factor)
    nu = _scalar("poisson_ratio", poisson_ratio)
    if nu >= Decimal("0.5"):
        raise ValueError("poisson_ratio must be less than 0.5")

    # Compute ratios before conversion. Two unequal subnormal stresses can
    # round to the same float, masking an overload in a stress-only comparison.
    with localcontext(Context(prec=40)):
        allowable = factor * Decimal.from_float(yield_strength)
        hoop_allowable = allowable * joint * temp
        s1 = s_he + ds_h + s_hi
        s2 = ds_l - thermal + nu * (s_he + s_hi)
        s3 = 0 - p
        s_eff = (((s1 - s2)**2 + (s2 - s3)**2 + (s3 - s1)**2) / 2).sqrt()
        return CrossingStressResult(
            hoop_pressure_stress=float(s_hi), barlow_hoop_stress=float(s_hb),
            s1=float(s1), s2=float(s2), s3=float(s3), effective_stress=float(s_eff),
            allowable_stress=float(allowable), hoop_allowable_stress=float(hoop_allowable),
            effective_utilisation=float(s_eff / allowable),
            hoop_utilisation=float(s_hb / hoop_allowable),
        )


@dataclass(frozen=True)
class WeldFatigueResult:
    """Girth- and longitudinal-weld fatigue results.

    ``girth_weld_allowable_stress`` is F * S_FG and
    ``longitudinal_weld_allowable_stress`` is F * S_FL.
    """

    girth_weld_allowable_stress: float
    longitudinal_weld_allowable_stress: float
    girth_weld_utilisation: float
    longitudinal_weld_utilisation: float

    def __post_init__(self) -> None:
        for name, value in vars(self).items():
            if name.endswith("allowable_stress"):
                validate.positive(name, value)
            else:
                validate.non_negative(name, value)

    @property
    def fatigue_checks_pass(self) -> bool:
        """True when dS_L <= F * S_FG and dS_H <= F * S_FL.

        Ratios use stresses before conversion to floats. Equality is judged to
        1e-9 relative, so a stress exactly on its limit passes.
        """
        return (within_limit(self.girth_weld_utilisation, 1.0)
                and within_limit(self.longitudinal_weld_utilisation, 1.0))


def weld_fatigue_check(
    *, cyclic_hoop_stress, cyclic_longitudinal_stress, girth_weld_endurance_limit,
    longitudinal_weld_endurance_limit, design_factor,
) -> WeldFatigueResult:
    """Check dS_L <= F * S_FG (girth weld) and dS_H <= F * S_FL (longitudinal weld).

    The endurance limits S_FG and S_FL are inputs: the standard's table of
    them by grade and seam type is not included.

    Domain: cyclic_hoop_stress and cyclic_longitudinal_stress >= 0; both
    endurance limits > 0; 0 < design_factor <= 1. F * S_FG and F * S_FL
    must be greater than zero as floats, and both utilisations finite.
    """
    ds_h = _scalar("cyclic_hoop_stress", cyclic_hoop_stress)
    ds_l = _scalar("cyclic_longitudinal_stress", cyclic_longitudinal_stress)
    s_fg = Decimal.from_float(validate.positive("girth_weld_endurance_limit",
                                                girth_weld_endurance_limit))
    s_fl = Decimal.from_float(validate.positive("longitudinal_weld_endurance_limit",
                                                longitudinal_weld_endurance_limit))
    factor = _factor("design_factor", design_factor)
    with localcontext(Context(prec=40)):
        girth, longitudinal = factor * s_fg, factor * s_fl
        return WeldFatigueResult(
            girth_weld_allowable_stress=float(girth),
            longitudinal_weld_allowable_stress=float(longitudinal),
            girth_weld_utilisation=float(ds_l / girth),
            longitudinal_weld_utilisation=float(ds_h / longitudinal),
        )
