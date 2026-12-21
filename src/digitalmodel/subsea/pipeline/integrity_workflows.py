"""Thin workflow runners for pipeline integrity registry entries."""
from __future__ import annotations

from dataclasses import asdict

from digitalmodel.common.workflow_inputs import inputs_not_used, refuse_unknown_keys


#: Accepted ``metocean.load_basis`` values for the F109 workflow (#4277 item 42).
#: ``peak_amplitudes``: velocity and acceleration are extreme-cycle amplitudes,
#: so drag(u) + inertia(a) and lift(u) bound the cycle's peak loads.
#: ``instantaneous``: one simultaneous (u, a) sample; no acceptance follows.
LOAD_BASES = ("peak_amplitudes", "instantaneous")


def run_on_bottom_stability(cfg: dict) -> dict:
    """Run the existing DNV-RP-F109 simplified on-bottom stability surface.

    The configuration must state ``safety_factor`` (the case-specific
    gamma; no default is qualified, #4277 item 43) and ``metocean.load_basis``.
    Only ``peak_amplitudes`` yields stability verdicts; an ``instantaneous``
    sample reports utilisations with ``None`` verdicts.
    """
    from digitalmodel.subsea.on_bottom_stability import (
        check_vertical_stability,
        hydrodynamic_loads,
        lateral_stability_check,
        submerged_weight,
    )

    obs = cfg["on_bottom_stability"]
    pipe = obs["pipe"]
    metocean = obs["metocean"]
    hydrodynamic = obs["hydrodynamic"]
    soil = obs["soil"]
    if "safety_factor" not in obs:
        raise ValueError(
            "on_bottom_stability.safety_factor is required; select the "
            "case-specific F109 factor explicitly"
        )
    safety_factor = obs["safety_factor"]
    load_basis = metocean.get("load_basis")
    if load_basis not in LOAD_BASES:
        raise ValueError(
            f"on_bottom_stability.metocean.load_basis must be one of {LOAD_BASES}"
        )
    if load_basis == "peak_amplitudes" and (
        metocean["water_velocity_m_s"] < 0 or metocean["water_acceleration_m_s2"] < 0
    ):
        raise ValueError("peak amplitudes must be nonnegative")
    accepted = load_basis == "peak_amplitudes"

    weight = submerged_weight(
        od_steel_m=pipe["od_steel_m"],
        wt_steel_m=pipe["wt_steel_m"],
        coating_thickness_m=pipe["coating_thickness_m"],
        rho_steel=pipe["rho_steel"],
        rho_coating=pipe["rho_coating"],
        rho_contents=pipe["rho_contents"],
        rho_seawater=pipe["rho_seawater"],
    )
    od_total_m = pipe["od_steel_m"] + 2.0 * pipe["coating_thickness_m"]
    loads = hydrodynamic_loads(
        od_total_m=od_total_m,
        water_velocity_m_s=metocean["water_velocity_m_s"],
        water_acceleration_m_s2=metocean["water_acceleration_m_s2"],
        rho_seawater=pipe["rho_seawater"],
        cd=hydrodynamic["cd"],
        cm=hydrodynamic["cm"],
        cl=hydrodynamic["cl"],
    )
    lateral = lateral_stability_check(
        submerged_weight_n_per_m=weight.ws_n_per_m,
        horizontal_force_n_per_m=loads.total_horizontal_n_per_m,
        lift_force_n_per_m=loads.lift_n_per_m,
        friction_coefficient=soil["friction_coefficient"],
        safety_factor=safety_factor,
    )
    vertical = check_vertical_stability(
        submerged_weight_per_meter_kn=weight.ws_n_per_m / 1000.0,
        lift_load_per_meter_kn=loads.lift_n_per_m / 1000.0,
        safety_factor=safety_factor,
    )

    obs["result"] = {
        "od_total_m": od_total_m,
        "submerged_weight_N_m": weight.ws_n_per_m,
        "buoyancy_N_m": weight.buoyancy_n_per_m,
        "dry_weight_N_m": weight.dry_weight_n_per_m,
        "horizontal_load_N_m": loads.total_horizontal_n_per_m,
        "drag_load_N_m": loads.drag_n_per_m,
        "inertia_load_N_m": loads.inertia_n_per_m,
        "lift_load_N_m": loads.lift_n_per_m,
        "required_submerged_weight_N_m": lateral.required_weight_n_per_m,
        "lateral_utilization": lateral.utilization,
        "vertical_utilization": vertical.utilization,
        "load_basis": load_basis,
        "is_laterally_stable": lateral.is_stable if accepted else None,
        "is_vertically_stable": vertical.is_stable if accepted else None,
        "standard": lateral.standard,
    }
    return cfg


def run_free_span(cfg: dict) -> dict:
    """Run the existing DNV-RP-F105 free-span VIV fatigue facade."""
    from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
    from digitalmodel.subsea.pipeline.free_span.models import (
        BoundaryConditionF105,
        EnvironmentType,
        PipeSpanInput,
    )

    free_span = cfg["free_span"]
    refuse_unknown_keys("free_span", free_span, _FREE_SPAN_KEYS)
    pipe_span = dict(free_span["pipe_span"])
    pipe_span["bc"] = BoundaryConditionF105(pipe_span["bc"])
    pipe_span["environment"] = EnvironmentType(pipe_span["environment"])
    inp = PipeSpanInput(**pipe_span)
    result = FreespanVIVFatigue(
        inp,
        submerged_weight_N_m=free_span.get("submerged_weight_N_m", 850.0),
        alpha=free_span.get("alpha"),
        KC=free_span.get("KC"),
    ).assess()

    free_span["result"] = asdict(result)
    free_span["inputs_not_used"] = inputs_not_used(
        "free_span", free_span, _FREE_SPAN_NOT_USED
    )
    return cfg


_FREE_SPAN_KEYS = {"pipe_span", "submerged_weight_N_m", "alpha", "KC"}
# FreespanVIVFatigue validates the submerged weight but no reported quantity
# depends on it: the allowable span of DNV-RP-F105 (2006) Sec. 2.3 does not
# (#5415). Only the expected scour span, which the result does not hold, uses it.
_FREE_SPAN_NOT_USED = {
    "submerged_weight_N_m": (
        "validated only: no quantity in the result depends on it; the allowable "
        "span screens do not use the submerged weight"
    ),
}


def run_lateral_buckling(cfg: dict) -> dict:
    """Route lateral buckling through the existing pipeline router."""
    from digitalmodel.subsea.pipeline.pipeline import Pipeline

    cfg.setdefault("calculation", {})["name"] = "lateral_buckling"
    not_used = _refuse_and_list_buckling_inputs(cfg, "lateral_buckling")
    cfg = Pipeline().router(cfg)
    if "lateral_buckling" in cfg["pipeline"]:
        cfg["pipeline"]["lateral_buckling"]["inputs_not_used"] = not_used
    return cfg


def run_upheaval_buckling(cfg: dict) -> dict:
    """Route upheaval buckling through the existing pipeline router."""
    from digitalmodel.subsea.pipeline.pipeline import Pipeline

    cfg.setdefault("calculation", {})["name"] = "upheaval_buckling"
    not_used = _refuse_and_list_buckling_inputs(cfg, "upheaval_buckling")
    cfg = Pipeline().router(cfg)
    if "upheaval_buckling" in cfg["pipeline"]:
        cfg["pipeline"]["upheaval_buckling"]["inputs_not_used"] = not_used
    return cfg


# Keys the lateral and upheaval buckling calculations read (#5415). The engine
# merges the module base config first, so these are checked on the merged cfg.
_PIPELINE_KEYS = {
    "lateral_buckling": ("length", "water_depth", "soil", "tension", "route", "crossection"),
    "upheaval_buckling": (
        "length", "required_download", "water_depth", "soil", "tension", "crossection",
    ),
}
_NOT_READ = "not read by the {name} calculation"
_CROSSECTION_NOT_USED = {
    "WeldFactor": _NOT_READ,
    "Manufacturing": _NOT_READ,
}
_UPHEAVAL_NOT_USED = {
    ("tension", "start"): _NOT_READ,
    ("tension", "end"): _NOT_READ,
    ("soil", "displacement_at_full_friction_mobilization"): (
        "enters only the soil-pipe friction model, which no result of the "
        "upheaval buckling calculation reads"
    ),
}


def _refuse_and_list_buckling_inputs(cfg: dict, name: str) -> list[dict[str, str]]:
    """Refuse unknown block keys; list supplied inputs the calculation does not read."""
    refuse_unknown_keys("calculation", cfg.get("calculation"), ("name",))
    refuse_unknown_keys("inputs", cfg.get("inputs"), ("seawater_density",))
    pipeline = cfg.get("pipeline") or {}
    refuse_unknown_keys("pipeline", pipeline, _PIPELINE_KEYS[name])
    reason = _NOT_READ.format(name=name.replace("_", " "))
    not_used = inputs_not_used("inputs", cfg.get("inputs"), {"seawater_density": reason})
    for index, section in enumerate(pipeline.get("crossection") or []):
        where = f"pipeline.crossection[{index}]"
        not_used += inputs_not_used(
            where, section, {key: reason for key in _CROSSECTION_NOT_USED}
        )
        pressure = ((section or {}).get("external_fluid") or {}).get("pressure")
        not_used += inputs_not_used(
            f"{where}.external_fluid.pressure", pressure, {"reference_depth": reason}
        )
    if name == "upheaval_buckling":
        for (block, key), text in _UPHEAVAL_NOT_USED.items():
            not_used += inputs_not_used(
                f"pipeline.{block}", pipeline.get(block), {key: text.format(name="upheaval buckling")}
            )
    return not_used
