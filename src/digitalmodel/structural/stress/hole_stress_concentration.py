"""Elastic stress concentration at a circular or elliptical hole in a plate.

Screening engine of the Deckhand MCP tool ``hole_stress_concentration``
(vamseeachanta/aceengineer-website#550).

Method
------
Infinite, isotropic, linear-elastic plate with a traction-free elliptical hole
of semi-axes ``a`` (along x) and ``b`` (along y), loaded by a remote in-plane
uniaxial stress ``S`` whose direction makes the angle ``beta`` with the a-axis.
With the boundary point written in the eccentric angle t as
``(a cos t, b sin t)`` and ``m = (a - b) / (a + b)``, the tangential stress on
the hole edge is

    sigma_t / S = (1 - m^2 + 2 m cos 2 beta - 2 cos 2 (t - beta))
                  / (1 + m^2 - 2 m cos 2 t)

the elliptic-coordinate solution of Inglis (1913) written in the
conformal-mapping form. Its limits are the two published closed forms:

- Inglis (1913), load normal to the a-axis (beta = 90 deg): ``Kt = 1 + 2 a / b``
  at the ends of the a-axis;
- Kirsch (1898), circle (a = b): ``sigma_t / S = 1 - 2 cos 2 (t - beta)``,
  ``Kt = 3`` and ``-1`` on the load axis.

Equation numbers in the two papers are not established here (the papers were not
readable from the build sandbox); the tests check the expression against both
limits and against the equal-biaxial (2a/b) and pure-shear ((a+b)^2/(ab))
superpositions.

The peak is found over one period of t (0 to pi; the stress repeats at the
diametrically opposite point) by a 3600-cell grid and a golden-section
refinement of the best cell. Kt is referred to the remote (gross) stress.

Finite width
------------
``kt`` is always the infinite-plate value. When a plate width W is given for a
circular hole of diameter d (a central hole in a strip under tension along the
strip), the empirical fit attributed to Heywood (1952) is reported beside it:

    Kt,net = 2 + (1 - d/W)^3       (on the net-section stress)
    Kt     = Kt,net / (1 - d/W)    (on the remote, gross stress)

as given by the Hong Kong Polytechnic University AAE Virtual Lab page "Stress
concentration" (section "Why the edge works hardest", item 3 "Finite width",
and "The model and its limits"). That page states agreement within about 2 %
of Howland's classical values up to d/W = 0.7; beyond 0.7 a warning is given.
Heywood's book and Howland's values were not read from the build sandbox, so
the fit is checked only against its own limits (3 for a small hole, 2 on the
net section for a hole filling the strip) and hand evaluations. For an
elliptical hole the finite-width Kt is not established by this module: a
warning is given when the plate is less than five hole widths wide, the
screening limit of the tool specification.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field

__all__ = [
    "HoleStressResult",
    "hole_stress_concentration",
    "tangential_stress_ratio",
    "FINITE_WIDTH_RATIO_LIMIT",
    "HEYWOOD_ACCURACY_LIMIT_D_OVER_W",
    "heywood_finite_width_kt",
]

#: Plate width / hole width across the load below which the infinite-plate
#: assumption is flagged (tool specification, aceengineer-website#550).
FINITE_WIDTH_RATIO_LIMIT = 5.0

_GRID_CELLS = 3600
_GOLDEN_ITERATIONS = 100
_INV_PHI = (math.sqrt(5.0) - 1.0) / 2.0

REFERENCES = (
    "Inglis, C.E. (1913). Stresses in a plate due to the presence of cracks and "
    "sharp corners. Transactions of the Institution of Naval Architects 55, 219-241.",
    "Kirsch, G. (1898). Die Theorie der Elastizitaet und die Beduerfnisse der "
    "Festigkeitslehre. Zeitschrift des Vereines deutscher Ingenieure 42, 797-807.",
)

#: Upper d/W of the stated ~2 % agreement of the Heywood fit with Howland
#: (Hong Kong Polytechnic University AAE Virtual Lab, "Stress concentration").
HEYWOOD_ACCURACY_LIMIT_D_OVER_W = 0.7

HEYWOOD_REFERENCE = (
    "Heywood, R.B. (1952). Designing by Photoelasticity. Finite-width fit "
    "Kt,net = 2 + (1 - d/W)^3, as given by the Hong Kong Polytechnic University "
    "AAE Virtual Lab page 'Stress concentration' (section 'Why the edge works "
    "hardest', item 3), "
    "https://www.polyu.edu.hk/aae/AAEVirtualLab/modules/fatigue-crack-growth/"
    "stress-concentration.html, retrieved 25 Dec 2026."
)


@dataclass(frozen=True)
class HoleStressResult:
    """Stress concentration at the hole edge for a remote uniaxial stress."""

    shape: str
    semi_axis_a_mm: float
    semi_axis_b_mm: float
    load_angle_deg: float
    remote_stress_mpa: float
    kt: float
    kt_min: float
    peak_stress_mpa: float
    max_tensile_stress_mpa: float
    max_compressive_stress_mpa: float
    peak_eccentric_angle_deg: float
    peak_point_mm: tuple[float, float]
    peak_polar_angle_deg: float
    hole_width_across_load_mm: float
    plate_width_mm: float | None
    width_ratio: float | None
    kt_finite_width: float | None = None
    kt_net_finite_width: float | None = None
    peak_stress_finite_width_mpa: float | None = None
    warnings: tuple[str, ...] = field(default_factory=tuple)
    method: str = "Inglis (1913) elliptical hole, infinite plate; Kirsch (1898) circle"
    references: tuple[str, ...] = REFERENCES


def tangential_stress_ratio(t: float, a: float, b: float, beta: float) -> float:
    """Tangential edge stress / remote stress at eccentric angle ``t`` (rad).

    ``beta`` (rad) is the angle from the a-axis to the load direction.
    """
    m = (a - b) / (a + b)
    num = 1.0 - m * m + 2.0 * m * math.cos(2.0 * beta) - 2.0 * math.cos(2.0 * (t - beta))
    den = 1.0 + m * m - 2.0 * m * math.cos(2.0 * t)
    return num / den


def heywood_finite_width_kt(d_over_w: float) -> tuple[float, float]:
    """Heywood (1952) finite-width fit for a central circular hole in a strip.

    Returns ``(kt_gross, kt_net)``: ``kt_net = 2 + (1 - d/W)^3`` on the
    net-section stress and ``kt_gross = kt_net / (1 - d/W)`` on the remote
    stress. ``d_over_w`` must lie in (0, 1).
    """
    q = _finite("d_over_w", d_over_w)
    if not 0.0 < q < 1.0:
        raise ValueError("d_over_w must lie between 0 and 1")
    kt_net = 2.0 + (1.0 - q) ** 3
    return kt_net / (1.0 - q), kt_net


def _extreme(f, sign: float) -> tuple[float, float]:
    """Return (t, f(t)) maximising sign * f over t in [0, pi)."""
    h = math.pi / _GRID_CELLS
    best_i, best_v = 0, sign * f(0.0)
    for i in range(1, _GRID_CELLS):
        v = sign * f(i * h)
        if v > best_v:
            best_i, best_v = i, v
    lo, hi = (best_i - 1) * h, (best_i + 1) * h
    x1 = hi - _INV_PHI * (hi - lo)
    x2 = lo + _INV_PHI * (hi - lo)
    f1, f2 = sign * f(x1), sign * f(x2)
    for _ in range(_GOLDEN_ITERATIONS):
        if f1 >= f2:
            hi, x2, f2 = x2, x1, f1
            x1 = hi - _INV_PHI * (hi - lo)
            f1 = sign * f(x1)
        else:
            lo, x1, f1 = x1, x2, f2
            x2 = lo + _INV_PHI * (hi - lo)
            f2 = sign * f(x2)
    t_ref, v_ref = (x1, f1) if f1 >= f2 else (x2, f2)
    # Keep the grid point when the refinement gains nothing beyond rounding:
    # the symmetric load cases have their extreme exactly on a grid point.
    if v_ref <= best_v + 1e-14 * max(1.0, abs(best_v)):
        t_ref, v_ref = best_i * h, best_v
    return t_ref % math.pi, sign * v_ref


def _finite(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number")
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite")
    return value


def hole_stress_concentration(
    shape: str,
    semi_axis_a_mm: float,
    semi_axis_b_mm: float | None,
    load_angle_deg: float,
    remote_stress_mpa: float,
    plate_width_mm: float | None = None,
) -> HoleStressResult:
    """Kt and peak edge stress of a circular or elliptical hole in a plate.

    Parameters
    ----------
    shape:
        ``"circle"`` or ``"ellipse"``.
    semi_axis_a_mm:
        Semi-axis along x (the radius of a circle), mm.
    semi_axis_b_mm:
        Semi-axis along y, mm; ``None`` for a circle (or equal to ``a``).
    load_angle_deg:
        Angle from the a-axis to the remote load direction, degrees. 90 is load
        normal to the a-axis, the case ``Kt = 1 + 2a/b``.
    remote_stress_mpa:
        Remote uniaxial stress, MPa; tension positive.
    plate_width_mm:
        Optional plate width across the load, mm. For a circle it gives the
        Heywood finite-width Kt beside the infinite-plate ``kt``; for an
        ellipse, a warning when the plate is under five hole widths.
    """
    if shape not in ("circle", "ellipse"):
        raise ValueError("shape must be 'circle' or 'ellipse'")
    a = _finite("semi_axis_a_mm", semi_axis_a_mm)
    if shape == "circle":
        if semi_axis_b_mm is not None and _finite("semi_axis_b_mm", semi_axis_b_mm) != a:
            raise ValueError("a circle takes one radius: semi_axis_b_mm must be omitted or equal to semi_axis_a_mm")
        b = a
    else:
        if semi_axis_b_mm is None:
            raise ValueError("an ellipse needs semi_axis_b_mm")
        b = _finite("semi_axis_b_mm", semi_axis_b_mm)
    if a <= 0.0 or b <= 0.0:
        raise ValueError("semi-axes must be positive")
    beta_deg = _finite("load_angle_deg", load_angle_deg)
    stress = _finite("remote_stress_mpa", remote_stress_mpa)
    beta = math.radians(beta_deg)

    def ratio(t: float) -> float:
        return tangential_stress_ratio(t, a, b, beta)

    t_max, kt = _extreme(ratio, 1.0)
    _, kt_min = _extreme(ratio, -1.0)

    # Extent of the hole across the plate, normal to the load direction.
    hole_width = 2.0 * math.sqrt((a * math.sin(beta)) ** 2 + (b * math.cos(beta)) ** 2)

    warnings: list[str] = []
    width_ratio = None
    width = None
    kt_fw = kt_net_fw = peak_fw = None
    if plate_width_mm is not None:
        width = _finite("plate_width_mm", plate_width_mm)
        if width <= hole_width:
            raise ValueError(
                f"plate_width_mm ({width:g}) must exceed the hole width across the load ({hole_width:g} mm)"
            )
        width_ratio = width / hole_width
        if shape == "circle":
            d_over_w = hole_width / width
            kt_fw, kt_net_fw = heywood_finite_width_kt(d_over_w)
            peak_fw = kt_fw * stress
            if width_ratio < FINITE_WIDTH_RATIO_LIMIT:
                warnings.append(
                    f"Plate width is {width_ratio:.3g} hole widths across the load (under "
                    f"{FINITE_WIDTH_RATIO_LIMIT:g}): kt is the infinite-plate value; the Heywood "
                    "finite-width value is kt_finite_width."
                )
            if d_over_w > HEYWOOD_ACCURACY_LIMIT_D_OVER_W:
                warnings.append(
                    f"d/W is {d_over_w:.3g}, above {HEYWOOD_ACCURACY_LIMIT_D_OVER_W:g}: the Heywood "
                    "finite-width fit's stated agreement with Howland (about 2 %) does not cover it."
                )
        elif width_ratio < FINITE_WIDTH_RATIO_LIMIT:
            warnings.append(
                f"Plate width is {width_ratio:.3g} hole widths across the load (under "
                f"{FINITE_WIDTH_RATIO_LIMIT:g}): the infinite-plate assumption does not hold and "
                "the finite-width increase in Kt for an elliptical hole is not established."
            )

    x, y = a * math.cos(t_max), b * math.sin(t_max)
    s_hi, s_lo = kt * stress, kt_min * stress
    return HoleStressResult(
        shape=shape,
        semi_axis_a_mm=a,
        semi_axis_b_mm=b,
        load_angle_deg=beta_deg,
        remote_stress_mpa=stress,
        kt=kt,
        kt_min=kt_min,
        peak_stress_mpa=s_hi,
        max_tensile_stress_mpa=max(s_hi, s_lo),
        max_compressive_stress_mpa=min(s_hi, s_lo),
        peak_eccentric_angle_deg=math.degrees(t_max),
        peak_point_mm=(x, y),
        peak_polar_angle_deg=math.degrees(math.atan2(y, x)),
        hole_width_across_load_mm=hole_width,
        plate_width_mm=width,
        width_ratio=width_ratio,
        kt_finite_width=kt_fw,
        kt_net_finite_width=kt_net_fw,
        peak_stress_finite_width_mpa=peak_fw,
        warnings=tuple(warnings),
    )
