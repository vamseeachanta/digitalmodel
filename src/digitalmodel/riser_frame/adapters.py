"""Small adapters: one per riser type, each calling the existing static solver unchanged.

An adapter reads one committed worked-configuration input, applies what the load
case can change (current speed where the solver takes it, the accidental event
where the solver models one), calls the solver and returns one station dict per
station: ``values``, ``reasons`` (one per field not computed), ``checks``
(demand/capacity ratios against limits held in the configuration) and
``required`` (the checks a static pass needs).

Von Mises stress of a steel pipe uses the API RP 2RD terms of
:mod:`digitalmodel.riser.api_2rd_pipe_checks` (mean radial, hoop, mid-wall axial
with the true wall tension), on the exact annulus area and second moment; the
utilisation divides by ``C_f C_a sigma_y`` with ``C_f`` supplied by the caller.
Pressure heads are measured from sea level.
"""
from __future__ import annotations

import math
from dataclasses import replace
import numpy as np
import yaml

from digitalmodel.common import validate
from digitalmodel.riser import api_2rd_pipe_checks as rd
from digitalmodel.riser_frame.load_cases import ROOT, SeaState, design_case_factor_id

CONFIGS = ROOT / "examples" / "workflows" / "riser-worked-configurations"
INCH_M = 0.0254  # exact, NIST SP 811 (2008) Appendix B.8
NOT_WIRED = "adapter not wired at the J0 static tier"
FATIGUE = {
    "drilling": ("wave fatigue: no wave fatigue adapter; " + NOT_WIRED,
                 "VIV fatigue: digitalmodel.viv_screening exists; " + NOT_WIRED),
    "completion_workover": ("wave fatigue: no landing-string or open-water riser wave fatigue module",
                            "VIV fatigue: no landing-string VIV module"),
    "ttr": ("wave fatigue: no TTR wave fatigue module",
            "VIV fatigue: digitalmodel.viv_screening exists; " + NOT_WIRED),
    "scr": ("wave fatigue: digitalmodel.riser_fatigue.touchdown exists; " + NOT_WIRED,
            "VIV fatigue: digitalmodel.viv_screening exists; " + NOT_WIRED),
    "slwr": ("wave fatigue: digitalmodel.riser_fatigue.touchdown exists; " + NOT_WIRED,
             "VIV fatigue: digitalmodel.viv_screening exists; " + NOT_WIRED),
    "flexible": ("wave fatigue: no flexible armour-wire fatigue module",
                 "VIV fatigue: no flexible-pipe VIV adapter"),
    "hybrid_tower_slor": ("wave fatigue: no tower or jumper fatigue module",
                          "VIV fatigue: no tower VIV adapter"),
    "buoyancy_supported": ("wave fatigue: no buoy, tether or SCR fatigue adapter for this configuration",
                           "VIV fatigue: no adapter for this configuration"),
    "umbilical_cable": ("wave fatigue: no cable fatigue module; bending stiffness not established",
                        "VIV fatigue: no cable VIV adapter"),
    "jumper": ("wave fatigue: no flexible jumper fatigue module",
               "VIV fatigue: no jumper VIV adapter"),
}


def config(name: str) -> dict:
    return yaml.safe_load((CONFIGS / name).read_text(encoding="utf-8"))


def _station(name, values, reasons, checks=None, required=(), applied=False, notes=()):
    return {"station": name, "values": values, "reasons": reasons, "checks": checks or {},
            "required": tuple(required), "environment_applied": applied, "notes": tuple(notes)}


def _fatigue(kind: str, reasons: dict) -> dict:
    wave, viv = FATIGUE[kind]
    return {**reasons, "wave_fatigue_damage": wave, "viv_fatigue_damage": viv}


def steel_von_mises(od: float, t: float, effective_tension: float, moment: float, p_i: float, p_o: float) -> float:
    """Largest von Mises stress of the two bending fibres (Pa), API RP 2RD terms."""
    inner = od - 2 * t
    a_o, a_i = math.pi / 4 * od**2, math.pi / 4 * inner**2
    area, second = a_o - a_i, math.pi / 64 * (od**4 - inner**4)
    true = rd.true_wall_tension(effective_tension, p_i, a_i, p_o, a_o)
    radial, hoop = rd.radial_stress(p_i, p_o, od, inner), rd.hoop_stress(p_i, p_o, od, t)
    return max(rd.von_mises_from_principal(rd.axial_stress(true, area, abs(moment), second, od, t, s), hoop, radial)
               for s in (1, -1))


def von_mises_utilisation(vm: float, yield_pa: float | None, ctx: SeaState, factors: dict, values: dict,
                          reasons: dict) -> None:
    """Write the von Mises stress and, when C_f and the yield strength are held, its utilisation."""
    values["von_mises_pa"] = vm
    factor_id = design_case_factor_id(ctx.load_case)
    if yield_pa is None:
        reasons["von_mises_utilisation"] = "yield strength is not held in the worked configuration"
    elif factor_id not in factors:
        reasons["von_mises_utilisation"] = f"factor {factor_id} not supplied; no citation getter holds it"
    else:
        values["von_mises_utilisation"] = vm / rd.basic_allowable_stress(yield_pa, factors[factor_id])


def _current(ctx: SeaState, configured: float) -> tuple[float, bool]:
    return (configured, False) if ctx.current_m_s is None else (ctx.current_m_s, True)


def _accidental(ctx: SeaState) -> bool:
    return ctx.event == "one_component_lost"


def _event_not_modelled(kind: str, ctx: SeaState) -> None:
    if _accidental(ctx):
        raise NotImplementedError(f"accidental event (one component lost) is not modelled by the {kind} solver")


# --- marine drilling riser ------------------------------------------------------------------------
def drilling(ctx: SeaState, factors: dict, name: str = "drilling-1524m.yml") -> list[dict]:
    """Varying-tension beam-column of drilling_riser.riser_response at the largest offset."""
    from digitalmodel.drilling_riser.global_model.spec import tube_section
    from digitalmodel.drilling_riser.riser_response import solve_static_response
    from digitalmodel.drilling_riser.stackup import effective_tension, minimum_slip_ring_tension, top_tension_required

    _event_not_modelled("drilling riser", ctx)
    doc = config(name)
    v = {k: item["value"] for k, item in doc["inputs"].items()}
    pipe = yaml.safe_load((ROOT / doc["section_files"][0]).read_text(encoding="utf-8"))["Outer_Pipe"]["Geometry"]
    od, wall, g, length = pipe["Nominal_OD"] * INCH_M, pipe["Design_WT"] * INCH_M, v["gravity_m_s2"], v["length_m"]
    section = tube_section(od_m=od, wall_m=wall, youngs_modulus_pa=v["youngs_modulus_pa"])
    bore = math.pi / 4 * section["id_m"] ** 2
    ws_kn = section["area_m2"] * (v["steel_density_kg_m3"] - v["seawater_density_kg_m3"]) * g * length / 1000

    def slip_ring(f_wt, f_bt):
        return minimum_slip_ring_tension(ws_kn, v["buoyancy_uplift_n"] / 1000, bore, v["mud_density_kg_m3"] * g / 1000,
                                         length, v["seawater_density_kg_m3"] * g / 1000, v["water_depth_m"],
                                         f_wt=f_wt, f_bt=f_bt)

    top_kn = top_tension_required(slip_ring(v["f_wt"], v["f_bt"]), dynamic_factor=v["base_tension_ratio"])
    apparent = slip_ring(1.0, 1.0)
    top_n, bottom_n = effective_tension(top_kn, apparent, 0) * 1000, effective_tension(top_kn, apparent, 1) * 1000
    speed, applied = _current(ctx, v["current_speed_m_s"])
    load = 0.5 * v["seawater_density_kg_m3"] * v["drag_coefficient"] * od * speed**2
    offset = max(v["offset_fractions"]) * v["water_depth_m"]
    r = solve_static_response(length_m=length, top_offset_m=offset, tension_n=top_n, ei_nm2=section["ei_nm2"],
                              current_load_n_per_m=load, bottom_tension_n=bottom_n)
    notes = (f"offset {offset:g} m ({max(v['offset_fractions']):g} of depth); current {speed:g} m/s uniform",
             *r.notes)
    invalid = (f"linear beam-column beyond its small-angle limit {r.small_angle_limit_deg:g} deg "
               "(drilling_riser.riser_response); the lateral response is not valid") if r.small_angle_exceeded else ""

    def at(z, tension, moment, angle):
        values, reasons = {"tension_n": tension}, {}
        if invalid:
            reasons.update(bending_moment_nm=invalid, von_mises_pa=invalid, von_mises_utilisation=invalid,
                           angle_deg=invalid)
            reasons["clearance_m"] = "no clearance model in the drilling static tier"
            return values, _fatigue("drilling", reasons)
        values["bending_moment_nm"] = moment
        depth = v["water_depth_m"] - z
        vm = steel_von_mises(od, wall, tension, moment, v["mud_density_kg_m3"] * g * depth,
                             v["seawater_density_kg_m3"] * g * depth)
        von_mises_utilisation(vm, None, ctx, factors, values, reasons)
        if angle is None:
            reasons["angle_deg"] = "flex-joint angle is reported at the two ends only"
        else:
            values["angle_deg"] = angle
        reasons["clearance_m"] = "no clearance model in the drilling static tier"
        return values, _fatigue("drilling", reasons)

    peak_z = r.peak_location_m if r.peak_location_m is not None else float(r.z_m[abs(r.bending_moment_nm).argmax()])
    peak_t = float(np.interp(peak_z, r.z_m, r.tension_n))
    rows = [("upper flex joint", length, top_n, abs(float(r.bending_moment_nm[-1])), abs(r.angle_upper_deg)),
            ("lower flex joint", 0.0, bottom_n, abs(float(r.bending_moment_nm[0])), abs(r.angle_lower_deg)),
            ("peak moment", peak_z, peak_t, r.max_bending_moment_nm, None)]
    out = []
    for label, z, tension, moment, angle in rows:
        values, reasons = at(z, tension, moment, angle)
        checks = {}
        if angle is not None and not invalid:
            checks["flex_joint_mean_angle"] = angle / v["flexjoint_mean_limit_deg"]
        out.append(_station(label, values, reasons, checks, ("von_mises",), applied, notes))
    return out


# --- completion/workover: landing string ----------------------------------------------------------
def landing_string(ctx: SeaState, factors: dict, name: str = "landing-string-2000m.yml") -> list[dict]:
    """Axial landing string of drilling_riser.landing_string (no bending)."""
    from digitalmodel.drilling_riser.landing_string import (
        LandingStringCase, Payload, Quantity, StringSection, analyse_landing_string)

    _event_not_modelled("landing string", ctx)
    c = config(name)

    def q(key, unit):
        return Quantity(c[key], unit, c["status"], c["source"])

    section = StringSection("uniform", q("od_m", "m"), q("wall_m", "m"), q("length_m", "m"),
                            q("steel_kg_m3", "kg/m3"), q("modulus_pa", "Pa"))
    case = LandingStringCase((section,), Payload(q("payload_n", "N"), "effective"), q("inside_kg_m3", "kg/m3"),
                             q("outside_kg_m3", "kg/m3"), q("surface_pa", "Pa"), q("overpull_n", "N"),
                             q("gravity_m_s2", "m/s2"))
    s = analyse_landing_string(case).sections[0]
    out = []
    for label, depth, tension in (("hook", 0.0, s.effective_tension_top_n),
                                  ("payload", c["length_m"], s.effective_tension_bottom_n)):
        head = depth * c["gravity_m_s2"]
        values = {"tension_n": tension}
        reasons = {"bending_moment_nm": "axial string screen; bending is not modelled",
                   "angle_deg": "axial string screen; no lateral model",
                   "clearance_m": "no clearance model for the landing string"}
        vm = steel_von_mises(c["od_m"], c["wall_m"], tension, 0.0, c["surface_pa"] + c["inside_kg_m3"] * head,
                             c["outside_kg_m3"] * head)
        von_mises_utilisation(vm, c["yield_pa"], ctx, factors, values, reasons)
        out.append(_station(label, values, _fatigue("completion_workover", reasons), {}, ("von_mises",), False,
                            ("von Mises from tension and pressure only (no bending model)",)))
    return out


# --- top-tensioned riser --------------------------------------------------------------------------
def ttr(ctx: SeaState, factors: dict, name: str = "ttr-1500m.yml") -> list[dict]:
    """Pinned variable-tension casing of subsea.riser.ttr_screening."""
    from digitalmodel.subsea.riser.ttr_screening import STANDARD_GRAVITY, screen_ttr

    _event_not_modelled("TTR", ctx)
    c = config(name)
    args = {k: v for k, v in c.items() if k not in (
        "status", "source", "top_pressure_pa", "yield_pa", "allowable_ratio", "tension_change_n",
        "joint_length_m", "wall_step_m", "trial_factors")}
    r = screen_ttr(**args)
    d, t, length = c["outer_diameter_m"], c["wall_thickness_m"], c["length_m"]
    head = STANDARD_GRAVITY * length
    notes = ("current load per metre taken from the configuration; no drag coefficient is held, so the "
             "load-case current is not applied",)
    out = []
    for label, tension, moment, angle, p_i, p_o in (
            ("top", r.top_tension_n, 0.0, abs(math.degrees(r.response.angle_upper_rad)), c["top_pressure_pa"], 0.0),
            ("wellhead", r.base_tension_n, abs(r.base_moment_nm), abs(math.degrees(r.response.angle_lower_rad)),
             c["top_pressure_pa"] + head * c["contents_density_kg_m3"], head * c["seawater_density_kg_m3"])):
        values = {"tension_n": tension, "bending_moment_nm": moment, "angle_deg": angle}
        reasons = {"clearance_m": "keel-joint and well-bay clearance are not modelled"}
        vm = steel_von_mises(d, t, tension, moment, p_i, p_o)
        von_mises_utilisation(vm, c["yield_pa"], ctx, factors, values, reasons)
        checks = {"tension_factor": r.minimum_tension_factor / r.tension_factor,
                  "geometric_stroke": r.geometric_stroke_m / r.stroke_capacity_m}
        out.append(_station(label, values, _fatigue("ttr", reasons), checks, ("von_mises", "tension_factor"),
                            False, notes))
    peak = r.response.max_bending_moment_nm
    z = r.response.peak_location_m
    values = {"bending_moment_nm": peak}
    reasons = {"tension_n": "tension at the peak-moment station is not reported by the screen",
               "angle_deg": "angle is reported at the two ends only",
               "clearance_m": "keel-joint and well-bay clearance are not modelled",
               "von_mises_pa": "needs the tension at the peak-moment station",
               "von_mises_utilisation": "needs the tension at the peak-moment station"}
    out.append(_station("peak moment", values, _fatigue("ttr", reasons), {}, ("von_mises",), False,
                        (f"peak at z = {z:g} m from the wellhead" if z is not None else "peak sampled at nodes",)))
    return out


# --- steel catenary and steel lazy-wave risers ----------------------------------------------------
def _configuration_screen(kind: str, ctx: SeaState, factors: dict, name: str) -> list[dict]:
    from digitalmodel.riser_configuration_screen.workflow import screen

    _event_not_modelled(kind.upper(), ctx)
    settings = config(name)["riser_configuration_screen"]
    selected = screen(settings)["ranked_candidates"][0]
    # The screen takes no current; the runner gives the extreme and survival cases a gap row, so
    # only the zero-offset (operating) rows are read here.
    rows = [row for row in selected["offset_results"] if row["offset_m"] == 0]
    basis = "zero offset"
    pipe, limits = settings["pipe"], settings["constraints"]
    ei = pipe["youngs_modulus_pa"] * math.pi / 64 * (pipe["outer_diameter_m"]**4
                                                     - (pipe["outer_diameter_m"] - 2 * pipe["wall_thickness_m"])**4)
    top = max(rows, key=lambda row: row["top_tension_n"])
    touch = max(rows, key=lambda row: row["touchdown_curvature_per_m"])
    configuration = {**settings, **selected["configuration"]}
    worst_vm = max(_line_von_mises(pipe, configuration, row) for row in rows)
    notes = (f"{basis}; the screen applies one hang-off pressure pair to the whole line",)
    gap = "the screen reports von Mises only as the line maximum (station 'line maximum')"
    hang = _station("hang-off", {"tension_n": top["top_tension_n"], "angle_deg": top["top_angle_deg"]},
                    _fatigue(kind, {"bending_moment_nm": "the screen reports curvature at touchdown and sag only",
                                    "von_mises_pa": gap, "von_mises_utilisation": gap,
                                    "clearance_m": "no clearance at the hang-off"}),
                    {"top_tension": top["top_tension_n"] / limits["max_top_tension_n"]}, ("top_tension",),
                    False, notes)
    curvature = touch["touchdown_curvature_per_m"]
    tdp = _station("touchdown", {"tension_n": touch["touchdown_effective_tension_n"],
                                 "bending_moment_nm": ei * curvature},
                   _fatigue(kind, {"angle_deg": "touchdown is horizontal by construction of the catenary",
                                   "von_mises_pa": gap, "von_mises_utilisation": gap,
                                   "clearance_m": "seabed clearance is not modelled"}),
                   {"bend_radius": limits["min_bend_radius_m"] * curvature}, ("bend_radius",), False, notes)
    values, reasons = {}, {"tension_n": "line-maximum station carries stress only",
                           "bending_moment_nm": "line-maximum station carries stress only",
                           "angle_deg": "line-maximum station carries stress only"}
    von_mises_utilisation(worst_vm, pipe["yield_strength_pa"], ctx, factors, values, reasons)
    if all(row["hog_clearance_m"] is None for row in rows):
        reasons["clearance_m"] = "a simple catenary has no hog bend"
    else:
        values["clearance_m"] = min(row["hog_clearance_m"] for row in rows if row["hog_clearance_m"] is not None)
    line = _station("line maximum", values, _fatigue(kind, reasons), {}, ("von_mises",), False,
                    notes + ("von Mises: API RP 2RD three-term stress (steel_von_mises) at each sampled point of "
                             "the screen shape, from its tension and curvature w H / T^2",))
    return [hang, tdp, line]


ARC_ROUNDING_M = 1e-6  # m; rounding residue of a screen arc length read as zero


def _line_von_mises(pipe: dict, configuration: dict, row: dict) -> float:
    """Largest API RP 2RD von Mises stress (Pa) over the sampled points of one screen shape.

    Tension and curvature at each point follow
    ``riser_configuration_screen.workflow._utilisation``: vertical force
    ``V - w s`` (plus buoyancy over the buoyed length), effective tension
    ``hypot(H, V(s))``, curvature ``|w_local| H / T^2``. Stress uses
    :func:`steel_von_mises` (radial, hoop and mid-wall axial with the true wall
    tension) at the hang-off pressure pair the screen applies to the whole line.

    Accepted inputs: pipe diameter, modulus, horizontal and top tension real, finite and
    positive; wall in (0, OD/2); pressures finite and nonnegative; weight and buoyancy
    factor finite; each shape arc finite and >= -ARC_ROUNDING_M (a smaller residue is
    zero). Booleans, NaN, None, timedelta, datetime, complex and text are refused.
    """
    od = validate.positive("pipe outer_diameter_m", pipe["outer_diameter_m"])
    t = validate.in_range("pipe wall_thickness_m", pipe["wall_thickness_m"], 0.0, od / 2,
                          low_inclusive=False, high_inclusive=False)
    p_i = validate.non_negative("pipe internal_pressure_pa", pipe["internal_pressure_pa"])
    p_o = validate.non_negative("pipe external_pressure_pa", pipe["external_pressure_pa"])
    ei = validate.positive("pipe youngs_modulus_pa", pipe["youngs_modulus_pa"]) * math.pi / 64 * (
        od**4 - (od - 2 * t)**4)
    horizontal = validate.positive("horizontal_tension_n", row["horizontal_tension_n"])
    top = validate.positive("top_tension_n", row["top_tension_n"])
    weight = validate.finite("submerged_weight_n_m", configuration["submerged_weight_n_m"])
    vertical = math.sqrt(max(0.0, top**2 - horizontal**2))
    start, length = row["buoyed_start_m"], row["buoyed_length_m"]
    factor = validate.finite("buoyancy_factor", configuration["buoyancy_factor"]) if start is not None else 0.0
    worst = 0.0
    for arc, _, _ in row["shape"]:
        # The SCR shape gives the hang-off arc as ``arc - a sinh(x/a)``: zero only to rounding,
        # about -1e-12 m at zero offset. A residue down to ARC_ROUNDING_M is read as zero.
        arc = validate.finite("shape arc length", arc)
        if arc < -ARC_ROUNDING_M:
            raise ValueError(f"shape arc length must be nonnegative, got {arc!r}")
        arc = max(0.0, arc)
        buoyed = 0.0 if start is None else min(length, max(0.0, arc - start))
        tension = math.hypot(horizontal, vertical - weight * arc + weight * factor * buoyed)
        local = weight * (1 - factor) if start is not None and start < arc < start + length else weight
        worst = max(worst, steel_von_mises(od, t, tension, ei * abs(local) * horizontal / tension**2, p_i, p_o))
    return worst


def scr(ctx: SeaState, factors: dict) -> list[dict]:
    return _configuration_screen("scr", ctx, factors, "scr-1500m-10in.yml")


def slwr(ctx: SeaState, factors: dict) -> list[dict]:
    return _configuration_screen("slwr", ctx, factors, "slwr-2000m-10in.yml")


# --- flexible riser -------------------------------------------------------------------------------
def flexible(ctx: SeaState, factors: dict, name: str = "flexible-free.yml") -> list[dict]:
    """Free-hanging flexible riser of subsea.flexible_pipes.static_configuration."""
    from digitalmodel.subsea.flexible_pipes.static_configuration import INPUT_UNITS, free_hanging_configuration

    _event_not_modelled("flexible riser", ctx)
    c = config(name)
    w = c["gravity_m_s2"] * (c["empty_kg_m"] + math.pi / 4 * (
        c["contents_kg_m3"] * c["id_m"]**2 - c["seawater_kg_m3"] * c["od_m"]**2))
    values = dict(water_depth_m=c["depth_m"], submerged_weight_n_m=w, hangoff_angle_deg=c["angle_deg"],
                  grounded_length_m=c["grounded_m"], bending_stiffness_n_m2=c["ei_nm2"],
                  operating_mbr_m=c["operating_mbr_m"], allowable_top_tension_n=c["allowable_n"])
    r = free_hanging_configuration({k: dict(value=v, unit=INPUT_UNITS[k], source=c["source"], status=c["status"])
                                    for k, v in values.items()})
    not_steel = "von Mises of a steel wall does not apply to unbonded flexible pipe; layer stresses not modelled"
    common = {"von_mises_pa": not_steel, "von_mises_utilisation": not_steel}
    top = _station("hang-off", {"tension_n": r["top_tension_n"], "angle_deg": float(c["angle_deg"])},
                   _fatigue("flexible", {**common, "bending_moment_nm": "the static shape gives radius at touchdown only",
                                         "clearance_m": "no clearance at the hang-off"}),
                   {"top_tension": r["top_tension_n"] / c["allowable_n"]}, ("top_tension",), False,
                   ("hang-off angle is the configuration input",))
    radius = r["minimum_bend_radius_m"]
    tdp = _station("touchdown", {"tension_n": r["touchdown_tension_n"], "bending_moment_nm": c["ei_nm2"] / radius},
                   _fatigue("flexible", {**common, "angle_deg": "touchdown is horizontal by construction",
                                         "clearance_m": "seabed clearance is not modelled"}),
                   {"bend_radius": c["operating_mbr_m"] / radius}, ("bend_radius",), False, ())
    return [top, tdp]


# --- hybrid tower and free-standing riser; its jumper ---------------------------------------------
def _tower(name: str):
    from digitalmodel.subsea.riser.free_standing_riser import Limits, Riser

    doc = config(name)
    values = {k: (int(v["value"]) if k in ("riser_count", "compartments") else v["value"])
              for k, v in doc["tower"].items()}
    return Riser(variant=doc["variant"], **values), Limits(**{k: v["value"] for k, v in doc["limits"].items()})


def hybrid_tower(ctx: SeaState, factors: dict, name: str = "hybrid-slor-1500m.yml") -> list[dict]:
    """Pinned buoyant tower of subsea.riser.free_standing_riser; accidental = one can compartment flooded."""
    from digitalmodel.subsea.riser.free_standing_riser import screen

    riser, limits = _tower(name)
    speed, applied = _current(ctx, riser.current_speed_m_s)
    riser = replace(riser, current_speed_m_s=speed)
    flooded = 1 if _accidental(ctx) else 0
    r = screen(riser, flooded)
    angle = r.inclination_deg
    no_section = "tower pipe section is not in the configuration"
    common = {"von_mises_pa": no_section, "von_mises_utilisation": no_section,
              "bending_moment_nm": "rigid pinned tower model; bending is not modelled"}
    notes = (f"current {speed:g} m/s uniform; {flooded} can compartment(s) flooded",)
    tilt = {} if angle is None else {"inclination": angle / limits.maximum_inclination_deg}
    angle_values = {} if angle is None else {"angle_deg": angle}
    angle_reason = {"angle_deg": "no positive restoring tension"} if angle is None else {}
    factor = r.base_tension_factor
    base_ratio = limits.minimum_tension_factor / factor if factor > 0 else 1e9
    out = [
        _station("gooseneck", {"tension_n": r.tension_at(0), **angle_values},
                 _fatigue("hybrid_tower_slor", {**common, **angle_reason,
                                                "clearance_m": "see station 'buoyancy can'"}),
                 tilt, ("inclination",), applied, notes),
        _station("base", {"tension_n": r.tension_at(1), **angle_values},
                 _fatigue("hybrid_tower_slor", {**common, **angle_reason, "clearance_m": "no clearance at the base"}),
                 {**tilt, "base_tension_factor": base_ratio}, ("inclination", "base_tension_factor"), applied, notes),
        _station("buoyancy can", {"clearance_m": r.can_top_depth_m},
                 _fatigue("hybrid_tower_slor", {**common, "tension_n": "net uplift reported at the gooseneck",
                                                "angle_deg": "see stations 'gooseneck' and 'base'"}),
                 {"submergence": limits.minimum_submergence_m / r.can_top_depth_m}, ("submergence",), applied,
                 notes + ("clearance is the can-top depth below the surface",)),
    ]
    return out


def jumper(ctx: SeaState, factors: dict, name: str = "hybrid-slor-1500m.yml") -> list[dict]:
    """Inextensible catenary jumper of subsea.riser.free_standing_riser.jumper_catenary."""
    from digitalmodel.subsea.riser.free_standing_riser import jumper_catenary

    _event_not_modelled("jumper", ctx)
    riser, limits = _tower(name)
    rise = riser.water_depth_m - riser.tower_length_m - riser.hang_off_depth_m
    cat = jumper_catenary(riser.jumper_span_m, rise, riser.jumper_length_m, riser.jumper_weight_n_m)
    h, v = cat.horizontal_n, cat.downward_n
    not_steel = "jumper section is not in the configuration"
    reasons = {"von_mises_pa": not_steel, "von_mises_utilisation": not_steel,
               "bending_moment_nm": "catenary model; bending is not modelled",
               "clearance_m": "seabed clearance is checked by the tower screen"}
    return [_station("tower end", {"tension_n": math.hypot(h, v), "angle_deg": math.degrees(math.atan2(v, h))},
                     _fatigue("jumper", reasons),
                     {"bend_radius": limits.minimum_bend_radius_m / cat.minimum_radius_m}, ("bend_radius",), False,
                     ("jumper of the hybrid tower configuration; angle from horizontal; static, no current",))]


# --- buoyancy-supported riser ---------------------------------------------------------------------
def buoyancy_supported(ctx: SeaState, factors: dict, name: str = "bsr-1500m.yml") -> list[dict]:
    """Planar buoy equilibrium of subsea.riser.buoyancy_supported_riser; accidental = one SCR removed."""
    from digitalmodel.subsea.riser.buoyancy_supported_riser import solve_equilibrium

    c = config(name)
    removed = 1 if _accidental(ctx) else 0
    r = solve_equilibrium(c, removed, 1.0)
    not_section = "pipe section is not in the configuration"
    common = {"von_mises_pa": not_section, "von_mises_utilisation": not_section,
              "bending_moment_nm": "planar force balance; bending is not modelled"}
    notes = (f"{removed} SCR removed; the solver takes no current",)
    tether = {"tension_ratio": c["min_ratio"] / r["tension_ratio"] if r["tension_ratio"] > 0 else 1e9,
              "inclination": r["inclination_deg"] / c["max_angle_deg"]}
    return [
        _station("tether", {"tension_n": r["tension_n"], "angle_deg": r["inclination_deg"]},
                 _fatigue("buoyancy_supported", {**common, "clearance_m": "no clearance in the force balance"}),
                 tether, ("tension_ratio", "inclination"), False, notes),
        _station("SCR at buoy", {"tension_n": r["scr_n"]},
                 _fatigue("buoyancy_supported", {**common, "angle_deg": "departure angle is a configuration input",
                                                 "clearance_m": "no clearance in the force balance"}),
                 {"scr_tension": r["scr_n"] / c["allowable_scr_n"]}, ("scr_tension",), False, notes),
        _station("jumper", {},
                 _fatigue("buoyancy_supported", {**common, "tension_n": "jumper tension is not reported",
                                                 "angle_deg": "jumper angle is not reported",
                                                 "clearance_m": "no clearance in the force balance"}),
                 {"bend_radius": c["min_radius_m"] / r["radius_m"]}, ("bend_radius",), False, notes),
    ]


# --- umbilical and dynamic cable ------------------------------------------------------------------
def umbilical_cable(ctx: SeaState, factors: dict, name: str = "umbilical-cable-200m.yml") -> list[dict]:
    """Free-hanging dynamic cable of subsea.umbilicals.cable_cases."""
    from digitalmodel.subsea.umbilicals.cable_cases import evaluate_case, expand_cases

    _event_not_modelled("cable", ctx)
    c = config(name)
    case = expand_cases(water_depths_m=[c["water_depth_m"]], horizontal_tensions_n=[c["horizontal_tension_n"]],
                        conductors_mm2=[c["conductor_mm2"]])[0]
    r = evaluate_case(case)
    not_steel = "von Mises of a steel wall does not apply to a cable"
    reasons = {"von_mises_pa": not_steel, "von_mises_utilisation": not_steel,
               "bending_moment_nm": "bending stiffness not established for the catalogue sets",
               "clearance_m": "no clearance model for the cable"}
    return [_station("hang-off", {"tension_n": r["top_tension_n"], "angle_deg": r["top_angle_from_vertical_deg"]},
                     _fatigue("umbilical_cable", reasons), {"working_load": r["wll_ratio"]}, ("working_load",), False,
                     ("static free-hanging catenary; working load limit of the catalogue source, not a code value",))]


ADAPTERS = {
    "drilling": drilling, "completion_workover": landing_string, "ttr": ttr, "scr": scr, "slwr": slwr,
    "flexible": flexible, "hybrid_tower_slor": hybrid_tower, "buoyancy_supported": buoyancy_supported,
    "umbilical_cable": umbilical_cable, "jumper": jumper,
}
