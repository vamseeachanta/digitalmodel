"""Drilling riser structural damping calculations — damping ratios, Rayleigh model.

Implements structural damping per 50043-PRS-0001-1 (DeepStar test data),
2H-TNE-0050-03 §4.9, and Rayleigh damping theory.
"""

from __future__ import annotations

from digitalmodel.common import validate as _v

import math

# ---------------------------------------------------------------------------
# Structural damping ratios from DeepStar test data (50043-PRS-0001-1)
# ---------------------------------------------------------------------------
DAMPING_RATIOS: dict[str, dict[str, float]] = {
    "steel": {
        "bare": 0.003,  # 0.3% — plain pipe, DeepStar §3
        "buoyant": 0.008,  # 0.8% — with buoyancy modules
        "bolted_connector": 0.010,  # 1.0% — bolted flanged connector
    },
    "titanium": {
        "bare": 0.002,  # 0.2% — titanium stress joint
        "buoyant": 0.006,  # 0.6% — with buoyancy
        "bolted_connector": 0.008,
    },
}


def structural_damping_ratio(
    material: str,
    joint_type: str,
) -> float:
    """Look up structural damping ratio from DeepStar test data.

    Per 50043-PRS-0001-1 and 2H-TNE-0050-03 §4.9.

    Parameters
    ----------
    material : str
        Riser material ("steel" or "titanium").
    joint_type : str
        Joint configuration ("bare", "buoyant", "bolted_connector").

    Returns
    -------
    float
        Structural damping ratio [-] (fraction of critical).

    Raises
    ------
    ValueError
        For a material or joint type that the table does not hold.
    """
    if material not in DAMPING_RATIOS:
        raise ValueError(
            f"material must be one of {sorted(DAMPING_RATIOS)}, got {material!r}"
        )
    joints = DAMPING_RATIOS[material]
    if joint_type not in joints:
        raise ValueError(
            f"joint_type must be one of {sorted(joints)} for {material}, got {joint_type!r}"
        )
    return joints[joint_type]


def rayleigh_damping_coefficients(
    omega_1: float,
    omega_2: float,
    zeta: float,
) -> tuple[float, float]:
    """Calculate Rayleigh damping coefficients alpha and beta.

    C = alpha * M + beta * K

    alpha = 2 * zeta * omega_1 * omega_2 / (omega_1 + omega_2)
    beta  = 2 * zeta / (omega_1 + omega_2)

    Parameters
    ----------
    omega_1 : float
        First target circular frequency [rad/s].
    omega_2 : float
        Second target circular frequency [rad/s].
    zeta : float
        Target damping ratio [-].

    Returns
    -------
    tuple[float, float]
        (alpha, beta) — mass-proportional coefficient alpha [1/s] and
        stiffness-proportional coefficient beta [s].
    """
    omega_1 = _v.positive("omega_1", omega_1)
    omega_2 = _v.positive("omega_2", omega_2)
    zeta = _v.non_negative("zeta", zeta)
    # Divide through by the larger frequency before forming the sum or product.
    low, high = sorted((omega_1, omega_2))
    scale = 2.0 / (1.0 + low / high)
    alpha = zeta * low * scale
    beta = zeta / high * scale
    return _v.finite("alpha", alpha), _v.finite("beta", beta)


def modal_damping_equivalent(
    mass_proportional: float,
    stiffness_proportional: float,
    freq_hz: float,
) -> float:
    """Calculate equivalent modal damping ratio from Rayleigh coefficients.

    zeta_n = alpha / (2 * omega_n) + beta * omega_n / 2

    Parameters
    ----------
    mass_proportional : float
        Alpha coefficient (mass-proportional) [1/s].
    stiffness_proportional : float
        Beta coefficient (stiffness-proportional) [s].
    freq_hz : float
        Natural frequency [Hz].

    Returns
    -------
    float
        Equivalent modal damping ratio [-].
    """
    mass_proportional = _v.non_negative("mass_proportional", mass_proportional)
    stiffness_proportional = _v.non_negative("stiffness_proportional", stiffness_proportional)
    freq_hz = _v.positive("freq_hz", freq_hz)
    # Cancel the factor of two before forming the angular frequency.
    ratio = mass_proportional / (4.0 * math.pi) / freq_hz + stiffness_proportional * freq_hz * math.pi
    return _v.finite("modal damping", ratio)
