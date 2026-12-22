"""Closed-form references for two open-channel OpenFOAM verification cases (#5619).

Pure reference values and the comparison against them; no OpenFOAM is needed.
The cases themselves (interFoam set-up, held water levels, three meshes) are
the remaining part of #5619.

1. Sharp-crested weir, free (aerated) nappe, full-width rectangular weir.
   Discharge per the Rehbock formula in its common simplified form::

       Q = (2/3) * Cd * b * sqrt(2 g) * H**1.5,   Cd = 0.611 + 0.08 * H / P

   H is the head above the crest measured upstream of the drawdown, P the
   crest height above the approach-channel bed and b the weir width. Source:
   Henderson, F.M. (1966), *Open Channel Flow*, Macmillan, chapter 6
   (sharp-crested weirs); Chanson, H. (2004), *The Hydraulics of Open Channel
   Flow*, 2nd ed., Elsevier, chapter 19. Both state the formula for a fully
   ventilated nappe; small heads are affected by surface tension and
   viscosity, which a two-dimensional VOF run also resolves poorly.

2. Hydraulic jump in a horizontal, rectangular, frictionless channel.
   Sequent depth from the momentum balance (Belanger equation)::

       y2 / y1 = (sqrt(1 + 8 Fr1**2) - 1) / 2,   Fr1 = V1 / sqrt(g y1)

   with head loss dE = (y2 - y1)**3 / (4 y1 y2). Source: Chow, V.T. (1959),
   *Open-Channel Hydraulics*, McGraw-Hill, chapter 15; Henderson (1966),
   chapter 3. Bed friction over the jump length makes a measured y2 slightly
   lower than this value.

Boundary conditions (the "check first" item of #5619): standard OpenFOAM
holds an open-channel inflow without third-party code. The ESI tutorial
``multiphase/interFoam/RAS/weirOverflow`` (checked in openfoam2606) uses
``variableHeightFlowRateInletVelocity`` on U and ``variableHeightFlowRate`` on
alpha.water at the inlet, with zeroGradient outflow. That inlet fixes the
discharge and lets the level settle, so the weir check compares the set Q
with Rehbock at the head the run settles to, measured upstream of the
drawdown. The jump case still needs its downstream level held (a time-ramped
tailwater, as #5619 says); that set-up is not part of this module.

Pass limits are inputs: they are set before a run and recorded with the
result, so that a miss is reported and not absorbed by moving the limit.
Figures reported by others (0.1 to 1.6 % on the weir, 0.4 % on the jump, a
practitioner post of December 2026) are targets only, not references.
"""

from __future__ import annotations

import math
from dataclasses import asdict, dataclass
from typing import Sequence

from digitalmodel.verification import grid_convergence

#: Gravity used by the held OpenFOAM free-surface cases (constant/g), m/s2.
G_CASES = 9.81

REHBOCK_CD0 = 0.611
REHBOCK_SLOPE = 0.08


def _positive(**values: float) -> None:
    for name, value in values.items():
        if not (isinstance(value, (int, float)) and math.isfinite(value) and value > 0):
            raise ValueError(f"{name} must be a positive finite number, got {value!r}")


def rehbock_cd(head_m: float, weir_height_m: float) -> float:
    """Rehbock discharge coefficient ``0.611 + 0.08 H/P`` (dimensionless)."""
    _positive(head_m=head_m, weir_height_m=weir_height_m)
    return REHBOCK_CD0 + REHBOCK_SLOPE * head_m / weir_height_m


def rehbock_discharge(
    head_m: float, weir_height_m: float, width_m: float, g: float = G_CASES,
) -> float:
    """Discharge over a sharp-crested full-width weir, m3/s (Rehbock)."""
    _positive(width_m=width_m, g=g)
    cd = rehbock_cd(head_m, weir_height_m)
    return 2.0 / 3.0 * cd * width_m * math.sqrt(2.0 * g) * head_m ** 1.5


@dataclass(frozen=True)
class JumpReference:
    y1_m: float
    v1_m_s: float
    froude_1: float
    y2_m: float
    depth_ratio: float
    head_loss_m: float
    g: float


def belanger_depth_ratio(froude_1: float) -> float:
    """Sequent-depth ratio y2/y1 for upstream Froude number Fr1 > 1."""
    _positive(froude_1=froude_1)
    if froude_1 <= 1.0:
        raise ValueError(f"a hydraulic jump needs supercritical inflow, Fr1 > 1; got {froude_1}")
    return 0.5 * (math.sqrt(1.0 + 8.0 * froude_1 ** 2) - 1.0)


def belanger_jump(y1_m: float, v1_m_s: float, g: float = G_CASES) -> JumpReference:
    """Sequent depth and head loss of a jump from the inflow depth and velocity."""
    _positive(y1_m=y1_m, v1_m_s=v1_m_s, g=g)
    froude = v1_m_s / math.sqrt(g * y1_m)
    ratio = belanger_depth_ratio(froude)
    y2 = ratio * y1_m
    loss = (y2 - y1_m) ** 3 / (4.0 * y1_m * y2)
    return JumpReference(y1_m, v1_m_s, froude, y2, ratio, loss, g)


def compare(
    computed: Sequence[float], reference: Sequence[float], limit: float, *, label: str,
) -> dict:
    """Relative deviation of each computed value from its reference.

    ``limit`` is the pass limit on the largest absolute relative deviation,
    fixed before the run. A missing or non-finite computed value is reported
    as not evaluated and fails the comparison; it is never read as zero.
    """
    _positive(limit=limit)
    if len(computed) != len(reference) or not reference:
        raise ValueError(f"{label}: {len(computed)} computed values for {len(reference)} references")
    rows, worst, missing = [], 0.0, 0
    for value, ref in zip(computed, reference):
        if value is None or not math.isfinite(value):
            rows.append({"computed": None, "reference": ref, "deviation": None,
                         "status": "not evaluated"})
            missing += 1
            continue
        dev = (value - ref) / ref
        worst = max(worst, abs(dev))
        rows.append({"computed": value, "reference": ref, "deviation": dev,
                     "status": "pass" if abs(dev) <= limit else "fail"})
    if missing:
        verdict = "not evaluated"
    else:
        verdict = "pass" if worst <= limit else "fail"
    return {"label": label, "limit": limit, "max_abs_deviation": None if missing else worst,
            "points": rows, "verdict": verdict}


def weir_verification(
    heads_m: Sequence[float], weir_height_m: float, width_m: float,
    discharge_cfd_m3_s: Sequence[float], limit: float, g: float = G_CASES,
) -> dict:
    """Compare computed weir discharges with Rehbock at four or more heads."""
    if len(heads_m) < 4:
        raise ValueError(f"#5619 asks for four or more heads; got {len(heads_m)}")
    reference = [rehbock_discharge(h, weir_height_m, width_m, g) for h in heads_m]
    result = compare(discharge_cfd_m3_s, reference, limit, label="weir discharge (Rehbock)")
    for row, h in zip(result["points"], heads_m):
        row["head_m"] = h
        row["h_over_p"] = h / weir_height_m
    result.update(weir_height_m=weir_height_m, width_m=width_m, g=g)
    return result


def jump_verification(
    y1_m: float, v1_m_s: float, y2_cfd_m: float, limit: float, g: float = G_CASES,
) -> dict:
    """Compare a computed sequent depth with the Belanger value."""
    ref = belanger_jump(y1_m, v1_m_s, g)
    result = compare([y2_cfd_m], [ref.y2_m], limit, label="sequent depth (Belanger)")
    result["reference"] = asdict(ref)
    return result


def mesh_study(cell_sizes_m: Sequence[float], values: Sequence[float]) -> dict:
    """Three-mesh grid convergence index of one result (fine to coarse, any order)."""
    if len(cell_sizes_m) != 3 or len(values) != 3:
        raise ValueError("#5619 asks for three mesh levels per case")
    pairs = sorted(zip(cell_sizes_m, values))
    return grid_convergence([p[0] for p in pairs], [p[1] for p in pairs]).to_dict()
