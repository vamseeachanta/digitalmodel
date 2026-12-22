# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""IHO S-44 maximum allowable total vertical uncertainty, depths in metres.

Source: IHO S-44, Standards for Hydrographic Surveys, Edition 6.1.0
(October 2022), section 3.2, TVU_max(d) = sqrt(a**2 + (b*d)**2), with the
"a" and "b" parameters of Table 1 (section 7.3, p. 18), 95 % confidence level:
https://iho.int/uploads/user/pubs/standards/s-44/S-44_Edition_6.1.0.pdf

The user selects the order; there is no default order.
"""

from math import hypot, isfinite

#: Table 1 depth-TVU parameters (a in m, b dimensionless), Edition 6.1.0.
S44_EDITION = "IHO S-44 Edition 6.1.0 (October 2022), Table 1"
TVU_PARAMETERS = {
    "order_2": (1.0, 0.023),
    "order_1b": (0.5, 0.013),
    "order_1a": (0.5, 0.013),
    "special": (0.25, 0.0075),
    "exclusive": (0.15, 0.0075),
}


def maximum_tvu(depth_m: float, order: str) -> float:
    """Maximum allowable TVU [m] at a depth for an explicitly selected order."""
    if order not in TVU_PARAMETERS:
        raise ValueError(f"order must be one of {sorted(TVU_PARAMETERS)}, got {order!r}")
    try:
        depth = float(depth_m)
    except (TypeError, ValueError) as exc:
        raise ValueError("depth_m must be finite") from exc
    if not isfinite(depth) or depth < 0:
        raise ValueError("depth_m must be finite and >= 0")
    a, b = TVU_PARAMETERS[order]
    return hypot(a, b * depth)
