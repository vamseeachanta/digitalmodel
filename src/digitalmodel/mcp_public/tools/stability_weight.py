"""stability_weight: digitalmodel absolute_stability_margin (DNV-RP-F109 3.6.2, static)."""

from __future__ import annotations

import math

from digitalmodel.mcp_public.tools._common import RefusedInput, load_spec
from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import (
    absolute_stability_margin,
)

SPEC = load_spec("stability_weight")


def cross_check(args: dict) -> str | None:
    resistance = args.get("passive_resistance_n_per_m", 0)
    basis = args.get("passive_resistance_basis")
    if resistance > 0 and not basis:
        return (
            "positive passive_resistance_n_per_m requires passive_resistance_basis "
            "of initial_penetration or prior_loading"
        )
    if basis and not resistance:
        return "passive_resistance_basis requires positive passive_resistance_n_per_m"
    return None


def compute(args: dict) -> dict:
    lift = args["lift_peak_n_per_m"]
    try:
        m = absolute_stability_margin(
            args["submerged_weight_n_per_m"],
            args["horizontal_peak_n_per_m"],
            lift,
            args["mu_soil"],
            args["gamma_sc"],
            F_R_N_m=args.get("passive_resistance_n_per_m", 0.0),
            passive_resistance_basis=args.get("passive_resistance_basis"),
        )
    except (ValueError, ZeroDivisionError, OverflowError) as exc:
        raise RefusedInput(
            "Weight, load or utilisation falls outside the numeric range of this screen"
        ) from exc
    result = {
        key.replace("_N_m", "_n_per_m"): value for key, value in m._asdict().items()
    }
    numbers = [v for v in result.values() if isinstance(v, float)]
    if not all(math.isfinite(v) for v in numbers) or (
        lift > 0 and result["required_vertical_weight_n_per_m"] == 0
    ):
        raise RefusedInput(
            "Weight, load or utilisation falls outside the numeric range of this screen"
        )
    warnings = []
    if result["lateral_utilisation"] > 1:
        warnings.append("The supplied submerged weight fails the lateral slip check.")
    if result["vertical_utilisation"] > 1:
        warnings.append("The supplied submerged weight fails the uplift check.")
    return {"result": result, "warnings": warnings}
