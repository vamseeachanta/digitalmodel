# ABOUTME: Concrete-mattress restraint and spacing screen for a pipeline or cable on the seabed.
# ABOUTME: Static force balance with Coulomb friction; the user gives every load and factor.
"""Concrete-mattress restraint and largest spacing (screening).

A line on the seabed under a storm load is held first by its own friction; the
part it cannot hold is carried by mattresses placed over it. This screen is a
static force balance with Coulomb friction (aceengineer-website #684):

    line friction        f_l = mu_l * max(W_l - L_l, 0)              [N/m]
    load left on line    q   = max(H_l - f_l, 0)                     [N/m]
    restraint of one     R   = mu_m * max(W_m - L_m, 0) - H_m        [N]
    net line uplift      p   = max(L_l - W_l, 0)                     [N/m]
    largest spacing      s   = R / (SF * q + mu_m * p)               [m]
    utilisation at s_g   u   = s_g / s                               [-]

When the line's lift exceeds its submerged weight, the mattress holds the net
uplift p over the spacing down, also when the line's own friction holds its
horizontal load (q = 0, then s = R / (mu_m p)), and its normal force falls to
N = W_m - L_m - p s; the spacing limit solves mu_m N - H_m = SF q s. With
p = 0 it is R / (SF q), and u = SF q s_g / R. The mattress lifts off at
s = (W_m - L_m) / p, which is the largest spacing when no horizontal load acts
on the line or the mattress and the mattress has no friction. The safety factor is applied to the line's horizontal
load only, as given.

W, H and L are the submerged weight, horizontal load and lift; mu the friction
factor on the seabed; SF the safety factor the user gives. The mattress's own
sliding margin is mu_m (W_m - L_m) / H_m and its uplift margin W_m / L_m.

No code factors or load coefficients are built in: the loads come from the
user, for example from ``current_drag`` or ``morison_pipe_loads``. The check
uses peak loads. Bending of the line between mattresses, pull-out from under
the mattress, edge lift and roll-up, embedment, scour and the storm time
history are not covered.

Units: line loads in N/m, mattress loads in kN, spacing in m.
"""

from __future__ import annotations

from typing import Any

from digitalmodel.common import validate as _v

#: Line types; a cable adds a note on tension and bend radius.
LINE_TYPES = ("pipeline", "cable")

_SCOPE = (
    "static check with peak loads: bending of the line between mattresses, pull-out "
    "from under the mattress, edge lift and roll-up, embedment, scour and the time "
    "history of the storm are not covered"
)


def mattress_restraint_spacing(
    line_horizontal_load_n_per_m: float,
    line_lift_n_per_m: float,
    line_submerged_weight_n_per_m: float,
    line_friction_factor: float,
    mattress_submerged_weight_kn: float,
    mattress_horizontal_load_kn: float,
    mattress_lift_kn: float,
    mattress_friction_factor: float,
    safety_factor: float,
    spacing_m: float | None = None,
    line_type: str = "pipeline",
) -> dict[str, Any]:
    """Restraint of one mattress and the largest spacing of mattress centres.

    Returns the line's own friction and the load it leaves (N/m), the restraint
    of one mattress (kN), the largest centre spacing (m, ``None`` when no
    mattress is needed or a mattress gives no restraint), the utilisation at
    ``spacing_m`` when given, the mattress's own sliding and uplift margins
    (``None`` when its horizontal load or lift is zero), the line's net uplift
    carried by the mattresses (N/m), the mattress normal force at ``spacing_m``
    (kN, ``None`` without a spacing), the spacing at which that uplift lifts a
    mattress off (m, ``None`` without net uplift), a status and warnings.
    """
    h_l = _v.non_negative("line_horizontal_load_n_per_m", line_horizontal_load_n_per_m)
    l_l = _v.non_negative("line_lift_n_per_m", line_lift_n_per_m)
    w_l = _v.positive("line_submerged_weight_n_per_m", line_submerged_weight_n_per_m)
    mu_l = _v.non_negative("line_friction_factor", line_friction_factor)
    w_m = _v.positive("mattress_submerged_weight_kn", mattress_submerged_weight_kn)
    h_m = _v.non_negative("mattress_horizontal_load_kn", mattress_horizontal_load_kn)
    l_m = _v.non_negative("mattress_lift_kn", mattress_lift_kn)
    mu_m = _v.non_negative("mattress_friction_factor", mattress_friction_factor)
    sf = _v.positive("safety_factor", safety_factor)
    s_given = None if spacing_m is None else _v.positive("spacing_m", spacing_m)
    if line_type not in LINE_TYPES:
        raise ValueError(f"line_type must be one of {', '.join(LINE_TYPES)}, got {line_type!r}")

    warnings: list[str] = [_SCOPE]
    if l_l >= w_l:
        warnings.append(
            "line lift is not less than its submerged weight: no friction is left "
            "on the line, and the mattresses carry the whole horizontal load"
        )
    if l_l > w_l:
        warnings.append(
            "the line's net uplift is transferred to the mattresses: it lowers "
            "each mattress's normal force by (L_l - W_l) x spacing"
        )
    if l_m >= w_m:
        warnings.append(
            "mattress lift is not less than its submerged weight: the mattress has "
            "no friction and lifts off"
        )
    if line_type == "cable":
        warnings.append(
            "cable: tension and bend radius are separate checks, not made here"
        )

    line_friction = mu_l * max(w_l - l_l, 0.0)
    q = max(h_l - line_friction, 0.0)
    restraint_kn = mu_m * max(w_m - l_m, 0.0) - h_m
    restraint_n = restraint_kn * 1000.0
    p = max(l_l - w_l, 0.0)
    normal_free_kn = max(w_m - l_m, 0.0)
    uplift_limit = None if p == 0.0 else normal_free_kn * 1000.0 / p

    # Even when the line needs no restraint, the proposed mattress must stay put.
    if q == 0.0 and p == 0.0 and normal_free_kn > 0.0 and restraint_kn >= 0.0:
        max_spacing = None
        utilisation = 0.0 if s_given is not None else None
        status = "pass"
        warnings.append("the line's own friction holds its horizontal load: no mattress is needed")
    elif q == 0.0 and h_m == 0.0 and restraint_n == 0.0 and normal_free_kn > 0.0:
        # No horizontal load on line or mattress and no mattress friction: no
        # sliding demand, so the net line uplift alone limits the spacing.
        max_spacing = uplift_limit
        utilisation = None if s_given is None else s_given / max_spacing
        status = "pass" if utilisation is None or utilisation <= 1.0 else "fail"
    elif restraint_n <= 0.0:
        max_spacing = None
        utilisation = None
        status = "fail"
        warnings.append(
            "the mattress's friction does not exceed its own horizontal load: it "
            "gives no restraint to the line"
        )
    else:
        max_spacing = restraint_n / (sf * q + mu_m * p)
        utilisation = None if s_given is None else s_given / max_spacing
        status = "pass" if utilisation is None or utilisation <= 1.0 else "fail"

    normal_kn = None if s_given is None else w_m - l_m - p * s_given / 1000.0
    if normal_kn is not None and normal_kn <= 0.0:
        status = "fail"
        warnings.append(
            "at the given spacing the transferred line uplift exceeds the mattress's "
            "net weight: the mattress lifts off"
        )

    sliding_margin = None if h_m == 0.0 else mu_m * max(w_m - l_m, 0.0) / h_m
    uplift_margin = None if l_m == 0.0 else w_m / l_m

    return {
        "line_friction_n_per_m": line_friction,
        "unrestrained_line_load_n_per_m": q,
        "mattress_restraint_kn": restraint_kn,
        "transferred_line_uplift_n_per_m": p,
        "mattress_normal_force_kn": normal_kn,
        "uplift_spacing_limit_m": uplift_limit,
        "max_spacing_m": max_spacing,
        "spacing_m": s_given,
        "utilisation": utilisation,
        "mattress_sliding_margin": sliding_margin,
        "mattress_uplift_margin": uplift_margin,
        "status": status,
        "line_type": line_type,
        "method": (
            "Static force balance with Coulomb friction. Line loads in N/m are "
            "q = max(H_l - mu_l max(W_l - L_l, 0), 0) and net uplift p = max(L_l - W_l, 0). "
            "Mattress restraint before transferred uplift is R = mu_m max(W_m - L_m, 0) - H_m "
            "in kN. For positive restraint and positive denominator, "
            "s_max = 1000 R / (SF q + mu_m p) in m. The mattress must remain in contact "
            "and resist its own load even when q and p are zero. "
            "No code factors built in (aceengineer-website #684)."
        ),
        "warnings": warnings,
    }
