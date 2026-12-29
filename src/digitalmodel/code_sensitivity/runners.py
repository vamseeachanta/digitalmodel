"""Runners: each calls one existing code function and names its intermediate steps.

A runner converts the shared inputs to the units of the called function and back.
It applies no factor, limit or default of its own.
"""
from __future__ import annotations


import math
from typing import Any, Callable, Mapping

from digitalmodel.common.limits import within_limit

from .core import (DEFAULT_VALUE, LOAD_FACTOR, MATERIAL_FACTOR, RESISTANCE, RESULT, CodeRun, NotAvailable, Step)

MPA = 1e6

# ---------------------------------------------------------------- pipe wall: containment and collapse

# Detail fields of structural.analysis.wall_thickness that explain a difference, with kind and scale.
_WALL_STEPS: dict[str, tuple[str, str, float, str]] = {
    "p_b": ("characteristic burst resistance", RESISTANCE, 1 / MPA, "MPa"),
    "p_c": ("characteristic collapse resistance", RESISTANCE, 1 / MPA, "MPa"),
    "p_el": ("elastic collapse pressure", RESISTANCE, 1 / MPA, "MPa"),
    "gamma_sc": ("safety class factor", LOAD_FACTOR, 1.0, ""),
    "gamma_inc": ("incidental to design pressure factor", LOAD_FACTOR, 1.0, ""),
    "gamma_s": ("design factor", LOAD_FACTOR, 1.0, ""),
    "f_d": ("design factor", LOAD_FACTOR, 1.0, ""),
    "F": ("design factor", LOAD_FACTOR, 1.0, ""),
    "f_c": ("collapse factor", LOAD_FACTOR, 1.0, ""),
    "gamma_m": ("material resistance factor", MATERIAL_FACTOR, 1.0, ""),
    "alpha_U": ("material strength factor", MATERIAL_FACTOR, 1.0, ""),
    "E_j": ("weld joint factor", MATERIAL_FACTOR, 1.0, ""),
    "e_j": ("weld joint factor", MATERIAL_FACTOR, 1.0, ""),
    "T_factor": ("temperature derating factor", MATERIAL_FACTOR, 1.0, ""),
    "f_0": ("ovality", DEFAULT_VALUE, 1.0, ""),
    "t1": ("wall used", DEFAULT_VALUE, 1000.0, "mm"),
    "t": ("wall used", DEFAULT_VALUE, 1000.0, "mm"),
    "t_min": ("wall used", DEFAULT_VALUE, 1000.0, "mm"),
    "t_eff": ("wall used", DEFAULT_VALUE, 1000.0, "mm"),
    "t_collapse": ("wall used", DEFAULT_VALUE, 1000.0, "mm"),
    "collapse_divisor": ("system collapse divisor", LOAD_FACTOR, 1.0, ""),
    "p_b_design": ("design resistance", RESULT, 1 / MPA, "MPa"),
    "p_c_design": ("design resistance", RESULT, 1 / MPA, "MPa"),
    "p_d": ("design resistance", RESULT, 1 / MPA, "MPa"),
    "sigma_allow": ("allowable hoop stress", RESULT, 1 / MPA, "MPa"),
}

# The containment check of each wall-thickness code, by the name the analyser gives it.
CONTAINMENT_CHECK = {
    "DNV_ST_F101": "pressure_containment", "DNV_ST_F201": "pressure_containment",
    "ISO_13623": "pressure_containment", "PD_8010_2": "hoop_stress",
}


_T1_CODES = {"DNV_ST_F101", "DNV_ST_F201"}


def _code_and_edition(code_name: str) -> tuple[str, int | None]:
    """Split a wall code key such as ``DNV_ST_F101@2005`` into the code and its edition key."""
    name, _, edition = code_name.partition("@")
    return name, (int(edition) if edition else None)


def _wall_analysis(code_name: str, inputs: Mapping[str, Any], internal: bool):
    from digitalmodel.structural.analysis import wall_thickness as wt

    code_name, edition = _code_and_edition(code_name)

    geometry = wt.PipeGeometry(inputs["outside_diameter_m"], inputs["wall_thickness_m"],
                               inputs["corrosion_allowance_m"], inputs["fabrication_tolerance"])
    material = wt.PipeMaterial("as given", inputs["smys_mpa"] * MPA, inputs["smts_mpa"] * MPA,
                               inputs["youngs_modulus_mpa"] * MPA, inputs["poissons_ratio"],
                               wt.FabricationType(inputs["fabrication_type"]))
    loads = wt.DesignLoads(internal_pressure=inputs["internal_pressure_mpa"] * MPA if internal else 0.0,
                           external_pressure=inputs["external_pressure_mpa"] * MPA)
    analyser = wt.WallThicknessAnalyzer(geometry, material, loads, wt.DesignFactors(wt.SafetyClass(inputs["safety_class"])),
                                        wt.DesignCode[code_name], edition, zone=inputs["zone"])
    return analyser.perform_analysis()


def _wall_steps(details: Mapping[str, Any]) -> dict[str, Step]:
    steps: dict[str, Step] = {}
    for key, (label, kind, scale, unit) in _WALL_STEPS.items():
        value = details.get(key)
        if isinstance(value, (int, float)) and not isinstance(value, bool) and label not in steps:
            steps[label] = Step(float(value) * scale, kind, unit)
    return steps


def _unevaluated(result) -> tuple[str, ...]:
    if not result.unevaluated_loads:
        return ()
    return (f"loads not evaluated by this code: {', '.join(map(str, result.unevaluated_loads))}",)


def wall_containment(code_name: str) -> Callable[[Mapping[str, Any]], CodeRun]:
    def run(inputs: Mapping[str, Any]) -> CodeRun:
        if (_code_and_edition(code_name)[0] in _T1_CODES and
                inputs["wall_thickness_m"] * (1 - inputs["fabrication_tolerance"]) <= inputs["corrosion_allowance_m"]):
            raise NotAvailable("fabrication-reduced wall thickness t1 must be positive")
        result = _wall_analysis(code_name, inputs, internal=True)
        check = CONTAINMENT_CHECK.get(_code_and_edition(code_name)[0], "burst")
        utilisation = result.checks[check]
        details = result.details[check]
        steps = _wall_steps(details)
        if check == "hoop_stress":  # PD 8010-2 uses p_d for demand, unlike ISO and ASME.
            steps["applied differential pressure"] = steps.pop("design resistance")
            resistance = 2 * details["sigma_allow"] * details["t_min"] / inputs["outside_diameter_m"]
            steps["design resistance"] = Step(resistance / MPA, RESULT, "MPa")
        return CodeRun(utilisation, within_limit(utilisation, 1.0), steps,
                       f"{result.code_reference}, {check} check", _unevaluated(result))
    return run


def wall_collapse(code_name: str) -> Callable[[Mapping[str, Any]], CodeRun]:
    def run(inputs: Mapping[str, Any]) -> CodeRun:
        result = _wall_analysis(code_name, inputs, internal=False)
        if "collapse" not in result.checks:
            raise NotAvailable(f"the {code_name} strategy has no collapse check")
        utilisation = result.checks["collapse"]
        return CodeRun(utilisation, within_limit(utilisation, 1.0), _wall_steps(result.details["collapse"]),
                       f"{result.code_reference}, collapse check", _unevaluated(result))
    return run


# ---------------------------------------------------------------- pipe wall: propagating buckle and required wall

# Propagation check of each wall-thickness code, by the name the analyser gives it; the riser codes hold none.
PROPAGATION_CHECK = {"DNV_ST_F101": "propagation_buckling", "API_RP_1111": "propagation", "ASME_B31_4": "propagation",
                     "ASME_B31_8": "propagation", "ISO_13623": "propagation", "PD_8010_2": "propagation"}


def wall_propagation(code_name: str) -> Callable[[Mapping[str, Any]], CodeRun]:
    """Utilisation of the propagating buckle check at the external pressure, on the code's own wall."""
    def run(inputs: Mapping[str, Any]) -> CodeRun:
        full = {**inputs, "internal_pressure_mpa": 0.0, "zone": "pipeline"}
        result = _wall_analysis(code_name, full, internal=False)
        check = PROPAGATION_CHECK[_code_and_edition(code_name)[0]]
        details = result.details[check]
        # DNV-ST-F101 and ISO 13623 report the corroded wall; API RP 1111 and ASME B31.4 and B31.8 use the nominal wall.
        wall = details.get("t2", details.get("t", inputs["wall_thickness_m"]))
        steps = {"wall used": Step(wall * 1000.0, DEFAULT_VALUE, "mm"),
                 "propagation pressure": Step(details["p_pr"] / MPA, RESISTANCE, "MPa"),
                 "design resistance": Step(details["p_pr_design"] / MPA, RESULT, "MPa")}
        for key, label in (("f_p", "design factor"), ("gamma_sc", "safety class factor"),
                           ("gamma_m", "material resistance factor")):
            if key in details:
                steps[label] = Step(details[key], MATERIAL_FACTOR if key == "gamma_m" else LOAD_FACTOR)
        utilisation = result.checks[check]
        return CodeRun(utilisation, within_limit(utilisation, 1.0), steps,
                       f"{result.code_reference}, {check} check", _unevaluated(result))
    return run


def _overall_factor(details: Mapping[str, Any]) -> float | None:
    """Factor on the characteristic resistance that the code's own factors give (usage factor)."""
    if "gamma_sc" in details and "gamma_m" in details:
        return 1.0 / (details["gamma_sc"] * details["gamma_m"] * details.get("gamma_inc", 1.0))
    if "gamma_s" in details:
        return 1.0 / details["gamma_s"]
    for key in ("f_d", "F"):
        if key in details:
            return float(details[key])
    return None


def wall_required(code_name: str) -> Callable[[Mapping[str, Any]], CodeRun]:
    """Nominal wall at which the containment check of the code reaches a utilisation of 1, by bisection."""
    def run(inputs: Mapping[str, Any]) -> CodeRun:
        check = CONTAINMENT_CHECK.get(_code_and_edition(code_name)[0], "burst")

        def evaluate(wall_m: float):
            result = _wall_analysis(code_name, {**inputs, "wall_thickness_m": wall_m}, internal=True)
            return result.checks[check], result

        uses_t1 = _code_and_edition(code_name)[0] in _T1_CODES
        tolerance = inputs["fabrication_tolerance"] if uses_t1 else 0.0
        low = (inputs["corrosion_allowance_m"] + 1e-9) / (1.0 - tolerance)
        high = 0.499 * inputs["outside_diameter_m"]
        if low >= high or evaluate(low)[0] < 1.0:
            raise NotAvailable(f"no bracket for unity above the minimum remaining wall under {code_name}")
        if evaluate(high)[0] > 1.0:
            raise NotAvailable(f"no wall below D/2 meets the pressure under {code_name}")
        for _ in range(200):
            mid = 0.5 * (low + high)
            if evaluate(mid)[0] > 1.0:
                low = mid
            else:
                high = mid
            if high - low < 1e-10:
                break
        utilisation, result = evaluate(high)
        factor = _overall_factor(result.details[check])
        steps = {} if factor is None else {"overall resistance factor": Step(factor, LOAD_FACTOR)}
        return CodeRun(high * 1000.0, None, steps, f"{result.code_reference}, {check} check at a utilisation of 1",
                       _unevaluated(result))
    return run


# ---------------------------------------------------------------- S-N fatigue

def sn_curve(prefix: str, class_input: str) -> Callable[[Mapping[str, Any]], CodeRun]:
    """Cycles to failure on the library curve, after the curve's own thickness correction."""
    def run(inputs: Mapping[str, Any]) -> CodeRun:
        import numpy as np

        from digitalmodel.fatigue.damage import thickness_correction
        from digitalmodel.fatigue.sn_library import UnconfirmedSNCurveError, get_library_curve

        curve_id = f"{prefix}:{inputs[class_input]}:{inputs['environment']}"
        try:
            curve = get_library_curve(curve_id)
            curve.require_confirmed()
        except KeyError as exc:
            raise NotAvailable(f"the S-N library holds no curve {curve_id}") from exc
        except UnconfirmedSNCurveError as exc:
            # The library refuses curves whose constants no held source confirms; the other codes still run.
            raise NotAvailable(f"{curve_id} is not confirmed by a held source: {exc}") from exc
        stress = float(thickness_correction(np.array([inputs["stress_range_mpa"]]), inputs["thickness_mm"],
                                            curve.thickness_ref, curve.thickness_exponent)[0])
        cycles = float(curve.cycles(stress))
        verdict = None if inputs["design_cycles"] is None else within_limit(inputs["design_cycles"], cycles)
        steps = {
            "thickness correction factor": Step(stress / inputs["stress_range_mpa"], DEFAULT_VALUE),
            "corrected stress range": Step(stress, RESULT, "MPa"),
            "log10 of curve intercept a1": Step(curve.log_a1, RESISTANCE),
            "first slope m1": Step(curve.m1, RESISTANCE),
        }
        basis = (f"fatigue.sn_library {curve_id}: {curve.standard} ({curve.standard_edition}); reference thickness "
                 f"{curve.thickness_ref:g} mm, exponent {curve.thickness_exponent:g}; {curve.source}").rstrip("; ")
        return CodeRun(cycles, verdict, steps, basis)
    return run


def _library_curve(prefix: str, class_input: str, inputs: Mapping[str, Any]):
    """The confirmed library curve of one code, or NotAvailable with the reason."""
    from digitalmodel.fatigue.sn_library import UnconfirmedSNCurveError, get_library_curve

    curve_id = f"{prefix}:{inputs[class_input]}:{inputs['environment']}"
    try:
        curve = get_library_curve(curve_id)
        curve.require_confirmed()
    except KeyError as exc:
        raise NotAvailable(f"the S-N library holds no curve {curve_id}") from exc
    except UnconfirmedSNCurveError as exc:
        raise NotAvailable(f"{curve_id} is not confirmed by a held source: {exc}") from exc
    return curve_id, curve


def _curve_basis(curve_id: str, curve) -> str:
    return (f"fatigue.sn_library {curve_id}: {curve.standard} ({curve.standard_edition}); reference thickness "
            f"{curve.thickness_ref:g} mm, exponent {curve.thickness_exponent:g}; {curve.source}").rstrip("; ")


def sn_damage(prefix: str, class_input: str) -> Callable[[Mapping[str, Any]], CodeRun]:
    """Miner damage of one block of constant-range cycles: n / N on the thickness-corrected curve."""
    def run(inputs: Mapping[str, Any]) -> CodeRun:
        import numpy as np

        from digitalmodel.fatigue.damage import thickness_correction

        curve_id, curve = _library_curve(prefix, class_input, inputs)
        if inputs["stress_range_mpa"] == 0:
            return CodeRun(0.0, True, {}, _curve_basis(curve_id, curve),
                           ("Zero stress range gives zero damage and no finite fatigue life.",))
        stress = float(thickness_correction(np.array([inputs["stress_range_mpa"]]), inputs["thickness_mm"],
                                            curve.thickness_ref, curve.thickness_exponent)[0])
        allowable = float(curve.cycles(stress))
        damage = inputs["block_cycles"] / allowable
        knee = curve.switch_stress
        switch = curve.slope_change_stress
        below = switch is not None and stress < switch
        steps = {
            "thickness correction factor": Step(stress / inputs["stress_range_mpa"], DEFAULT_VALUE),
            "corrected stress range": Step(stress, RESULT, "MPa"),
            "allowable cycles": Step(allowable, RESULT, "cycles"),
            "slope applied": Step(curve.m2 if below else curve.m1, RESISTANCE),
        }
        if knee is not None:
            steps["knee stress range"] = Step(knee, RESISTANCE, "MPa")
        return CodeRun(damage, within_limit(damage, 1.0), steps, _curve_basis(curve_id, curve),
                       ("damage is the block count over the allowable count on the curve; no fatigue factor",))
    return run


def sn_knee(prefix: str, class_input: str) -> Callable[[Mapping[str, Any]], CodeRun]:
    """Nominal knee stress of the library curve, with the endurance there."""
    def run(inputs: Mapping[str, Any]) -> CodeRun:
        curve_id, curve = _library_curve(prefix, class_input, inputs)
        knee = curve.switch_stress
        if knee is None:
            raise NotAvailable(f"{curve_id} has a single slope and no knee")
        switch = curve.slope_change_stress
        steps = {
            "endurance at the knee": Step(curve.cycles(knee), RESULT, "cycles"),
            "slope change stress range": Step(switch, RESISTANCE, "MPa"),
            "endurance at the slope change": Step(curve.cycles(switch), RESULT, "cycles"),
            "slope above the knee": Step(curve.m1, RESISTANCE),
            "slope below the knee": Step(curve.m2, RESISTANCE),
            "log10 of curve intercept a1": Step(curve.log_a1, RESISTANCE),
        }
        return CodeRun(knee, None, steps, _curve_basis(curve_id, curve))
    return run


# ---------------------------------------------------------------- mooring line strength

def _strength_steps(screen, inputs: Mapping[str, Any], on_capacity: bool) -> dict[str, Step]:
    """Name the returned requirement on its own basis: a breaking strength, or a characteristic capacity."""
    if on_capacity:
        capacity = inputs["characteristic_capacity_kn"]
        return {"required characteristic capacity": Step(screen.required_capacity_kn, RESULT, "kN"),
                "required over characteristic capacity": Step(screen.required_capacity_kn / capacity, RESULT)}
    return {"required breaking strength": Step(screen.required_capacity_kn, RESULT, "kN"),
            "required over minimum breaking strength": Step(screen.required_capacity_kn / inputs["mbs_kn"], RESULT)}


def mooring_api_2sk(inputs: Mapping[str, Any]) -> CodeRun:
    from digitalmodel.subsea.mooring_analysis.models import ConditionType
    from digitalmodel.subsea.mooring_analysis.screening import api_2sk_strength

    screen = api_2sk_strength(max_tension_kn=inputs["mean_tension_kn"] + inputs["dynamic_tension_kn"],
                              mbs_kn=inputs["mbs_kn"], condition=ConditionType(inputs["condition"]),
                              analysis=inputs["analysis"])
    return CodeRun(screen.utilization, screen.passes, _strength_steps(screen, inputs, False), screen.basis)


def _e301_condition(inputs: Mapping[str, Any]) -> str:
    states = {"intact": "ULS", "damaged": "ALS"}
    if inputs["condition"] not in states:
        raise NotAvailable(f"DNV-OS-E301 has no {inputs['condition']} condition in this screen; it checks ULS and ALS")
    return states[inputs["condition"]]


def mooring_e301_2010(inputs: Mapping[str, Any]) -> CodeRun:
    from digitalmodel.subsea.mooring_analysis.screening import dnv_e301_2010_strength

    capacity = inputs["characteristic_capacity_kn"]
    screen = dnv_e301_2010_strength(
        mean_tension_kn=inputs["mean_tension_kn"], dynamic_tension_kn=inputs["dynamic_tension_kn"],
        consequence_class=inputs["consequence_class"], limit_state=_e301_condition(inputs),
        analysis=inputs["analysis"], mbs_kn=None if capacity is not None else inputs["mbs_kn"],
        characteristic_capacity_kn=capacity)
    return CodeRun(screen.utilization, screen.passes, _strength_steps(screen, inputs, capacity is not None), screen.basis)


def mooring_e301_2021(inputs: Mapping[str, Any]) -> CodeRun:
    from digitalmodel.subsea.mooring_analysis.screening import dnv_e301_strength

    capacity = inputs["characteristic_capacity_kn"]
    if capacity is None:
        raise NotAvailable("dnv_e301_strength (July 2021) takes a characteristic capacity and no breaking strength; "
                           "give characteristic_capacity_kn to run it")
    if inputs["analysis"] != "dynamic":
        raise NotAvailable("dnv_e301_strength (July 2021) holds the time-domain factors only")
    pre = inputs.get("pretension_kn")
    if pre is None:
        raise NotAvailable("give pretension_kn separately from mean tension for E301 (2021)")
    environmental = inputs["mean_tension_kn"] + inputs["dynamic_tension_kn"] - pre
    if environmental < 0:
        raise NotAvailable("pretension_kn exceeds peak tension, giving negative environmental tension for E301 (2021)")
    screen = dnv_e301_strength(pretension_kn=pre, environmental_tension_kn=environmental, capacity_kn=capacity,
                               consequence_class=inputs["consequence_class"], limit_state=_e301_condition(inputs))
    return CodeRun(screen.utilization, screen.passes, _strength_steps(screen, inputs, capacity is not None), screen.basis)


# ---------------------------------------------------------------- cathodic protection

def _anode_steps(density: float, capacity: float, utilisation: float) -> dict[str, Step]:
    return {"mean current density": Step(density, DEFAULT_VALUE, "A/m2"),
            "anode capacity": Step(capacity, DEFAULT_VALUE, "Ah/kg"),
            "anode utilisation factor": Step(utilisation, DEFAULT_VALUE)}


def cp_b401(edition: str) -> Callable[[Mapping[str, Any]], CodeRun]:
    def run(inputs: Mapping[str, Any]) -> CodeRun:
        from digitalmodel.cathodic_protection import _kernels as kernel
        from digitalmodel.cathodic_protection import b401_tables as tables

        density = tables.design_current_density(tables.Climate(inputs["climate"]), tables.DepthBand(inputs["depth_band"]),
                                                tables.DesignPhase.MEAN, edition)
        capacity = tables.anode_capacity(tables.AnodeMaterial.ALUMINIUM, tables.AnodeEnvironment.SEAWATER, edition)
        utilisation = tables.utilisation_factor(tables.AnodeShape(inputs["anode_shape"]), edition)
        current = kernel.current_demand(inputs["surface_area_m2"], density.value, inputs["coating_breakdown_factor"])
        mass = kernel.anode_mass(current, inputs["design_life_years"], capacity.value, utilisation.value)
        cites = "; ".join(f"{v.citation.revision} {v.citation.section}" for v in (density, capacity, utilisation))
        return CodeRun(mass, None, _anode_steps(density.value, capacity.value, utilisation.value),
                       f"DNV-RP-B401 edition {edition}: {cites}")
    return run


def cp_iso_15589_2(inputs: Mapping[str, Any]) -> CodeRun:
    from digitalmodel.cathodic_protection import _kernels as kernel
    from digitalmodel.cathodic_protection import iso_15589_2 as iso

    density = iso.IM / 1000.0
    current = kernel.current_demand(inputs["surface_area_m2"], density, inputs["coating_breakdown_factor"])
    mass = iso.anode_mass_requirement(current, inputs["design_life_years"], iso.ANODE_CAPACITY_ALZNI,
                                      iso.ANODE_UTILIZATION_FACTOR)
    return CodeRun(mass, None, _anode_steps(density, iso.ANODE_CAPACITY_ALZNI, iso.ANODE_UTILIZATION_FACTOR),
                   "cathodic_protection.iso_15589_2 module constants IM, ANODE_CAPACITY_ALZNI, ANODE_UTILIZATION_FACTOR",
                   ("Capacity 2500 A-h/kg is ISO 15589-2:2004 Table 4 and utilisation 0.90 is 7.4 (sled anode). "
                    "The mean current density 100 mA/m2 is not the 2004 edition's Fig. 2 value (about 85 mA/m2 "
                    "at 10 degC, upper curve; digitalmodel issue 4276); the row shows what the module computes.",))


def wind_basis(label):
    """Adapt the wind study without adding a second force calculation."""
    def run(inputs):
        from digitalmodel.wind.mooring import comparison
        from .core import LOAD_FACTOR, CodeRun, Step

        row = next(row for row in comparison(**inputs) if row["code"] == label)
        return CodeRun(row["F_N"], None,
                       {key: Step(row[key], LOAD_FACTOR, "-") for key in
                        ("averaging_factor", "code_factor")}, row["source"])
    return run


# ---------------------------------------------------------------- lifting: padeye and lift dynamic factor

_API_SITE = {"onshore": "land", "inshore": "sheltered", "offshore": "offshore"}


def _lift_factors(code: str, inputs: Mapping[str, Any]):
    """Load factors of one code from its own function: (factors, dynamic factor name)."""
    from digitalmodel.lifting_lug import code_checks as cc

    mass = inputs["gross_mass_t"]
    if code == "n001":
        return cc.n001_load_factors(mass, inputs["location"], inputs["skew_load_factor"]), "dynamic"
    legs = inputs["num_slings"]
    return cc.dnv_273_load_factors(
        mass, inputs["operational_class"], legs,
        inputs["skew_load_factor"] if legs > 1 else None,
        inputs["most_loaded_share"], inputs["sling_angle_deg"]), "design"


def _split_factors(code: str, inputs: Mapping[str, Any]) -> tuple[float, float, list]:
    factors, dynamic_name = _lift_factors(code, inputs)
    dynamic = next(f.value for f in factors if f.name == dynamic_name)
    others = math.prod(f.value for f in factors if f.name != dynamic_name)
    return dynamic, others, factors


def _padeye(inputs: Mapping[str, Any]):
    from digitalmodel.lifting_lug.code_checks import Padeye

    return Padeye(plate_thickness_mm=inputs["plate_thickness_mm"], pin_diameter_mm=inputs["pin_diameter_mm"],
                  hole_diameter_mm=inputs["hole_diameter_mm"], outer_radius_mm=inputs["outer_radius_mm"],
                  yield_strength_mpa=inputs["yield_strength_mpa"])


def _padeye_run(code: str, inputs: Mapping[str, Any]) -> CodeRun:
    from digitalmodel.lifting_lug import code_checks as cc

    dynamic, others, factors = _split_factors(code, inputs)
    if code == "n001" and inputs["num_slings"] > 1:
        share, angle = inputs["most_loaded_share"], inputs["sling_angle_deg"]
        if share is None or angle is None:
            raise ValueError("multi-sling padeyes require most_loaded_share and sling_angle_deg")
        others *= share / math.cos(math.radians(angle))
    design_load = inputs["gross_mass_t"] * cc.G_M_S2 * dynamic * others
    padeye = _padeye(inputs)
    if code == "n001":
        checks = cc.n001_checks(padeye, design_load, inputs["padeye_use"])
    else:
        checks = cc.dnv_273_checks(padeye, design_load)
    governing = max(checks, key=lambda c: c["utilization"])
    steps = {"dynamic factor": Step(dynamic, LOAD_FACTOR),
             "other load factors": Step(others, LOAD_FACTOR),
             "design load": Step(design_load, RESULT, "kN"),
             "allowable stress": Step(governing["allowable_mpa"], MATERIAL_FACTOR, "MPa")}
    notes = (f"governing check {governing['name']}",)
    return CodeRun(governing["utilization"], all(c["passes"] for c in checks), steps, governing["clause"], notes)


def lifting_padeye_n001(inputs: Mapping[str, Any]) -> CodeRun:
    return _padeye_run("n001", inputs)


def lifting_padeye_273(inputs: Mapping[str, Any]) -> CodeRun:
    return _padeye_run("273", inputs)


def lift_factor_n001(inputs: Mapping[str, Any]) -> CodeRun:
    dynamic, others, factors = _split_factors("n001", inputs)
    return CodeRun(dynamic, None, {"other load factors": Step(others, LOAD_FACTOR)},
                   next(f.source for f in factors if f.name == "dynamic") + f", {inputs['location']}")


def lift_factor_273(inputs: Mapping[str, Any]) -> CodeRun:
    dynamic, others, factors = _split_factors("273", inputs)
    return CodeRun(dynamic, None, {"other load factors": Step(others, LOAD_FACTOR)},
                   next(f.source for f in factors if f.name == "design"))


def lift_factor_api_2a(inputs: Mapping[str, Any]) -> CodeRun:
    from digitalmodel.lifting_lug.code_checks import _API_2A_WSD_LIFT_EDITIONS, api_rp_2a_wsd_lift_load_factor

    out = api_rp_2a_wsd_lift_load_factor(_API_SITE[inputs["location"]], "lift_point", _API_2A_WSD_LIFT_EDITIONS[0])
    return CodeRun(out["load_factor"], None, {"other load factors": Step(1.0, LOAD_FACTOR)}, out["clause"],
                   ("a minimum factor on the static load that includes the dynamic effect; the check is at "
                    "0.6 x yield in tension, with no one-third increase",))


# ---------------------------------------------------------------- berth mooring: working limit of one line

_BERTH = "digitalmodel.subsea.mooring_analysis.berth_limits"


def _brake_hold_kn(inputs: Mapping[str, Any], fraction) -> float:
    return fraction.value * inputs["ship_design_mbl_kn"]


def _pretension_note(inputs: Mapping[str, Any], low: float | None, high: float | None, says: str) -> str:
    p = inputs["pretension_percent_mbl"]
    if low is None:
        return f"pretension: {says}"
    if p is None:
        return f"pretension: {says}; no pretension given"
    inside = "inside" if low <= p <= high else "outside"
    return f"pretension: {says}; {p:g} % of MBL is {inside} {low:g} to {high:g} %"


def berth_line_meg4(inputs: Mapping[str, Any]) -> CodeRun:
    from digitalmodel.subsea.mooring_analysis.berth_limits import MEG4_EXAMPLE_LIMITS, line_working_limit_kn

    fraction = MEG4_EXAMPLE_LIMITS[f"line_fraction_{inputs['material']}"]
    allowed = line_working_limit_kn(inputs["line_mbl_kn"], fraction)
    brake = MEG4_EXAMPLE_LIMITS["brake_fraction_of_ship_mbl"]
    hold = _brake_hold_kn(inputs, brake)
    notes = [
        f"brake holding load {hold:.1f} kN ({brake.source}); it is {hold / inputs['line_mbl_kn']:.3f} of the line "
        "MBL and must stay below 1.0 so the brake renders before the line parts",
        f"vertical angle: {MEG4_EXAMPLE_LIMITS['vertical_angle_deg'].value:g} deg "
        f"({MEG4_EXAMPLE_LIMITS['vertical_angle_deg'].source})",
        _pretension_note(inputs, None, None, "no percentage of MBL (OCIMF MEG4 (2018), 1.4.3, p. 11 and 1.7.1, p. 19)"),
        "paraphrased values held in berth_limits; the clause for the line limit by material is not confirmed from "
        "the book",
    ]
    if inputs["wet_nylon"]:
        notes.append("the MEG4 values held here carry no wet-strength reduction for nylon: not established")
    return CodeRun(allowed, within_limit(inputs["tension_kn"], allowed),
                   {"line working fraction of MBL": Step(fraction.value, LOAD_FACTOR, "-"),
                    "brake holding load": Step(hold, RESULT, "kN")},
                   fraction.source, tuple(notes))


def berth_line_ufc(inputs: Mapping[str, Any]) -> CodeRun:
    from digitalmodel.subsea.mooring_analysis.berth_limits import UFC_4_159_03_LIMITS as ufc
    from digitalmodel.subsea.mooring_analysis.berth_limits import line_working_limit_kn

    fraction = ufc[f"line_fraction_{inputs['material']}"]
    wet = ufc["wet_nylon_strength_factor"] if inputs["wet_nylon"] else None
    allowed = line_working_limit_kn(inputs["line_mbl_kn"], fraction, wet)
    notes = (
        "quasi-static design with all lines intact on new break strength; with any one member missing the remaining "
        "members keep at least 75 % of the intact factors of safety (3-2.7)",
        "factors of safety unchanged from the superseded 12 March 2020 PDF (3-2.8, Table 3-7, p. 23)",
        "heavy weather moorings: the 2026 UFC refers to UFS 4-159-03 (11-1), which is not on WBDG on 21 Dec 2026; "
        "the 2020 edition gave a factor of safety of 2.5 against breaking (11-4.2, p. 181), so the current value is "
        "not established",
        "no winch brake setting found in a text search of the document",
        "vertical angle: no rule in the 2026 UFC (3-11 refers to UFS 4-159-03); the 2020 edition, Table 3-18, "
        "p. 51, asked to limit the vertical angles of lines from ship to pier and gave no number",
        _pretension_note(inputs, None, None, "no percentage of MBL found for ships at piers in a text search"),
    ) + ((wet.source,) if wet else ())
    steps = {"line working fraction of MBL": Step(fraction.value, LOAD_FACTOR, "-"),
             "wet strength factor": Step(wet.value if wet else 1.0, MATERIAL_FACTOR, "-")}
    return CodeRun(allowed, within_limit(inputs["tension_kn"], allowed), steps, fraction.source, notes)


def berth_line_pianc(inputs: Mapping[str, Any]) -> CodeRun:
    from digitalmodel.subsea.mooring_analysis.berth_limits import PIANC_WG153B_LIMITS
    from digitalmodel.subsea.mooring_analysis.berth_pretension import GUIDANCE

    brake = PIANC_WG153B_LIMITS["brake_fraction_of_ship_mbl"]
    hold = _brake_hold_kn(inputs, brake)
    guide = next(g for g in GUIDANCE if g["source"].startswith("PIANC"))
    low, high = guide["range_percent_mbl"]
    notes = (_pretension_note(inputs, low, high, f"{low:g} to {high:g} % of MBL is typical ({guide['locator']})"),
             "the value is the brake holding load, the tension at which the brake should render, not a working "
             "limit of the line")
    return CodeRun(hold, within_limit(inputs["tension_kn"], hold),
                   {"brake holding load": Step(hold, RESULT, "kN"),
                    "pretension, low end of the typical range": Step(low, DEFAULT_VALUE, "% MBL"),
                    "pretension, high end of the typical range": Step(high, DEFAULT_VALUE, "% MBL")},
                   brake.source, notes)
