"""Adapters: one function per riser tool, mapping a case to a status, metrics and a comparator.

Status vocabulary
  pass / fail       the tool ran and a criterion was applied
  computed          the tool ran; no criterion applies
  escalate          the tool ran and asked for a higher-tier analysis
  missing_input     a required input is not held (the tool was not called with a guess)
  out_of_range      the tool rejected the case, or its input schema cannot represent it
  not_implemented   the tool exists but is quarantined
  exception         an unexpected error

``comparator_error`` is the relative difference from a closed form evaluated with
``math`` only, or from a second method where the record says so.
"""

import io
import math
import os
from functools import lru_cache
from tempfile import TemporaryDirectory

import numpy as np

from digitalmodel.common import validate
from digitalmodel.drilling_riser import heave_response as heave
from digitalmodel.drilling_riser.assembly import check_rig_capability
from digitalmodel.drilling_riser.drift_off import drift_off_screen, load_config
from digitalmodel.drilling_riser.envelope import (
    CurrentProfile, EnvelopeCriteria, RigEnvelopeLimits, RiserSection, SeaState, compute_operating_envelope)
from digitalmodel.drilling_riser.global_model.hand_checks import (
    BeamSegment, tensioned_beam_periods, wkb_string_periods)
from digitalmodel.drilling_riser.global_model import open_water as ow
from digitalmodel.drilling_riser.global_model.spec import LineSection, tube_section
from digitalmodel.drilling_riser.operability import watch_circle_radius_m
from digitalmodel.drilling_riser.operability_screening import screen_operability
from digitalmodel.drilling_riser.riser_response import solve_static_response
from digitalmodel.drilling_riser.stackup import (
    effective_tension, minimum_slip_ring_tension, top_tension_required, wall_thickness_required)
from digitalmodel.drilling_riser.telemetry_inputs import DPState
from digitalmodel.riser_configuration_screen.static import lazy_wave_offsets, scr_offsets
from digitalmodel.riser_configuration_screen.workflow import screen
from digitalmodel.riser_database.loader import RiserDatabase, RiserDatabaseError
from digitalmodel.riser_fatigue.touchdown import (
    RiserSection as FatigueSection, TouchdownFatigueInput, assess_touchdown_fatigue)
from digitalmodel.subsea.catenary_riser.lazy_wave import LazyWaveAnalyzer
from digitalmodel.subsea.catenary_riser.models import (
    BuoyancyModule, LazyWaveConfiguration, RiserConfiguration, get_fluid, get_material)
from digitalmodel.subsea.catenary_riser.workflow import SimpleCatenaryRequest, analyze_simple
from digitalmodel.subsea.mooring_analysis.models import EnvironmentalConditions
from digitalmodel.viv_screening import long_riser
from digitalmodel.viv_screening.workflow import router as viv_router

if __package__:
    from .matrix import FOOT_M, ROOT, study
else:
    from matrix import FOOT_M, ROOT, study

KIP_N = 4448.2216152605  # exact pound-force times 1000, NIST SP 811 (2008) Appendix B.8


class Missing(Exception):
    """A required input is not held in the public tables."""


def result(status, reason="", utilisation=None, comparator_error=None, **metrics):
    return {"status": status, "reason": reason, "utilisation": utilisation,
            "comparator_error": comparator_error, **metrics}


def verdict(utilisation):
    return "pass" if utilisation <= 1.0 else "fail"


def relative(value, reference):
    return abs(value - reference) / max(abs(reference), 1e-30)


def guarded(function, *args):
    """Run one adapter and record why a case could not be run."""
    try:
        return function(*args)
    except Missing as exc:
        return result("missing_input", str(exc))
    except NotImplementedError as exc:
        return result("not_implemented", str(exc).split("\n")[0][:160])
    except (ValueError, RiserDatabaseError) as exc:
        return result("out_of_range", " ".join(str(exc).split())[:200])
    except Exception as exc:  # the failure list is a deliverable of the study
        return result("exception", f"{type(exc).__name__}: {' '.join(str(exc).split())[:180]}")


def constants():
    return {k: v["value"] for k, v in study()["constants"].items()}


@lru_cache(maxsize=1)
def database():
    return RiserDatabase.load()


@lru_cache(maxsize=1)
def _semi_rao():
    import pandas as pd

    row = pd.read_parquet(ROOT / "data/rao_database.parquet").set_index("vessel_name").loc["L02_OC4_semi_sub"]
    omega, heading, amplitude = (np.load(io.BytesIO(row[k])) for k in ("frequencies", "directions", "amplitudes"))
    at = int(np.argmin(abs(heading - 180.0)))
    order = np.argsort(omega)
    return omega[order], amplitude[order, at, 0], amplitude[order, at, 2]


def vessel_rao(host_type, period_s, length_m, draft_m):
    """Return (surge, heave) amplitude per metre of wave amplitude."""
    omega = 2 * math.pi / period_s
    if host_type in ("semi", "semi_submersible"):
        grid, surge, vertical = _semi_rao()
        if not grid[0] <= omega <= grid[-1]:
            raise ValueError(f"wave period {period_s} s is outside the semisubmersible RAO table")
        return float(np.interp(omega, grid, surge)), float(np.interp(omega, grid, vertical))
    if host_type in ("drillship", "fpso"):
        k = omega**2 / constants()["gravity_m_s2"]
        half = k * length_m / 2
        value = abs(math.sin(half) / half) * math.exp(-k * draft_m)
        return value, value
    raise Missing(f"no public motion RAO is held for host type {host_type}")


# ---------------------------------------------------------------- marine drilling riser
def drilling_basis(p):
    """Weights, tensions and loads shared by the drilling-riser tools (SI)."""
    c, joint = constants(), study()["drilling"]["joint"]
    g, rho_w, depth = c["gravity_m_s2"], c["seawater_density_kg_m3"], p["water_depth_m"]
    od, wall = joint["outer_diameter_m"]["value"], joint["wall_thickness_m"]["value"]
    tube = tube_section(od_m=od, wall_m=wall, youngs_modulus_pa=c["youngs_modulus_pa"])
    bore = math.pi / 4 * tube["id_m"] ** 2
    weight = joint["mass_in_air_kg_m"]["value"] * (1 - rho_w / c["steel_density_kg_m3"]) * g * depth / 1000
    uplift = p["buoyancy_fraction"] * weight
    fluid = bore * (p["mud_density_kg_m3"] - rho_w) * g * depth / 1000
    minimum = minimum_slip_ring_tension(weight, uplift, bore, p["mud_density_kg_m3"] * g / 1000, depth,
                                        rho_w * g / 1000, depth)
    top = top_tension_required(minimum, study()["drilling"]["top_tension_factor"]["value"])
    apparent = weight - uplift + fluid
    foam_od = joint["buoyancy_od_m"]["value"] if p["buoyancy_fraction"] else od
    speed = p["current_m_s"] / (1.0 if p["current_model"] == "uniform" else math.sqrt(3))
    displaced = math.pi / 4 * od**2
    if p["buoyancy_fraction"]:
        displaced = math.pi / 4 * foam_od**2
    foam_mass = max(0.0, displaced * rho_w - math.pi / 4 * od**2 * rho_w - uplift * 1000 / g / depth)
    mass = (joint["mass_in_air_kg_m"]["value"] + bore * p["mud_density_kg_m3"] + foam_mass
            + c["added_mass_coefficient"] * rho_w * displaced)
    return {"od": od, "wall": wall, "tube": tube, "bore": bore, "weight_kn": weight, "uplift_kn": uplift,
            "minimum_kn": minimum, "top_kn": top, "apparent_kn": apparent, "foam_od": foam_od, "speed": speed,
            "mass": mass, "mean_kn": top - apparent / 2, "bottom_kn": effective_tension(top, apparent, 1.0)}


def stackup(p):
    b, c, joint = drilling_basis(p), constants(), study()["drilling"]["joint"]
    g, depth = c["gravity_m_s2"], p["water_depth_m"]
    hand = 1.25 * (1.05 * b["weight_kn"] - 0.96 * b["uplift_kn"]
                   + b["bore"] * (p["mud_density_kg_m3"] - 1025.0) * g * depth / 1000)
    pressure = (p["mud_density_kg_m3"] - c["seawater_density_kg_m3"]) * g * depth / 1e6
    required = wall_thickness_required(b["od"] * 1000, pressure, joint["smys_pa"]["value"] / 1e6)
    utilisation = required / (b["wall"] * 1000)
    return result(verdict(utilisation), "Barlow wall for the mud overbalance at the mudline", utilisation,
                  relative(b["top_kn"], hand), min_slip_ring_tension_kn=b["minimum_kn"],
                  top_tension_kn=b["top_kn"], bottom_tension_kn=b["bottom_kn"])


def _one_failed_rating_n(row):
    """Hand rating with one unit failed (N), following the row's capacity basis (#4866)."""
    n, capacity = row.n_tensioners, row.tensioner_capacity_kips
    if row.tensioner_capacity_basis == "per_unit":
        return (n - 1) * capacity * KIP_N
    if row.tensioner_capacity_basis == "system":
        return capacity * (n - 1) / n * KIP_N
    raise Missing(f"rig row {row.rig_ref!r} tensioner capacity basis is "
                  f"{row.tensioner_capacity_basis or 'not stated'}")


def tensioner_capability(p):
    b, spec = drilling_basis(p), study()["drilling"]
    row = database().rig(spec["tensioner_class"][p["host_type"]]["rig_ref"])
    check = check_rig_capability(b["top_kn"], row, n_fail=spec["tensioners_failed"]["value"])
    if check.utilization is None:
        raise Missing(check.reason)
    hand = b["top_kn"] * 1000 / _one_failed_rating_n(row)
    return result(verdict(check.utilization), f"class row {row.rig_ref}, one unit failed", check.utilization,
                  relative(check.utilization, hand), system_capacity_kn=check.capacity_kn)


def string_angles_rad(offset, load, low, high, length, ei):
    """End slopes of the string with linearly varying tension, with pinned-end layers (#4860).

    ``T y' = C - w z``, ``C = [X + w (L/q - Tb ln(Tt/Tb)/q^2)] q / ln(Tt/Tb)``; each
    end adds the bending-layer term ``-/+ y''/k`` with ``k = sqrt(T/EI)`` at that end.
    Returns ``(lower string slope, lower slope with layer, upper slope with layer)``.
    """
    q = (high - low) / length
    log = math.log(high / low)
    c = (offset + load * (length / q - low * log / q**2)) * q / log

    def curvature(z, t):
        return -(q * (c - load * z) + load * t) / t**2

    lower = c / low + curvature(0.0, low) / math.sqrt(low / ei)
    upper = (c - load * length) / high - curvature(length, high) / math.sqrt(high / ei)
    return c / low, lower, upper


def static_response(p):
    b, c = drilling_basis(p), constants()
    depth, ei = p["water_depth_m"], b["tube"]["ei_nm2"]
    low, high = b["bottom_kn"] * 1000, b["top_kn"] * 1000
    offset = watch_circle_radius_m(p["offset_pct"], depth)
    load = 0.5 * c["seawater_density_kg_m3"] * c["drag_coefficient"] * b["foam_od"] * b["speed"] ** 2
    # Tension varies from the lower flex joint (top less the apparent weight) to the top (#4860).
    r = solve_static_response(length_m=depth, top_offset_m=offset, tension_n=high, ei_nm2=ei,
                              current_load_n_per_m=load, bottom_tension_n=low)
    # Revision 2 value for the verdict comparison: constant mid-length tension.
    constant = solve_static_response(length_m=depth, top_offset_m=offset, tension_n=b["mean_kn"] * 1000,
                                     ei_nm2=ei, current_load_n_per_m=load, constant_tension=True)
    string, hand, _ = string_angles_rad(offset, load, low, high, depth, ei)
    angle = max(abs(r.angle_lower_deg), abs(r.angle_upper_deg))
    limit = study()["drilling"]["flexjoint_mean_limit_deg"]["value"]
    return result(verdict(angle / limit), "static flex-joint angle against the mean limit, tension varying along "
                  "the riser; comparator is the string formula with end layers", angle / limit,
                  relative(r.angle_lower_rad, hand), lower_angle_deg=r.angle_lower_deg,
                  upper_angle_deg=r.angle_upper_deg, lower_angle_varying_tension_deg=math.degrees(math.atan(string)),
                  lower_angle_constant_tension_deg=constant.angle_lower_deg,
                  small_angle_exceeded=r.small_angle_exceeded,
                  max_bending_moment_knm=r.max_bending_moment_nm / 1000)


def _ship_size(p):
    default = study()["motion"]["default_draft_m"]
    size = p["particulars"]
    return size["loa_m"], size["draft_m"] or default


def _stroke_available(p):
    row = database().rig(study()["drilling"]["tensioner_class"][p["host_type"]]["stroke_ref"])
    return (row.tj_stroke_ft or row.tensioner_stroke_ft) * FOOT_M


def stroke(p):
    _, vertical = vessel_rao(p["host_type"], p["tp_s"], *_ship_size(p))
    multiplier = study()["motion"]["wave_height_multiplier"]["value"]
    tide = study()["drilling"]["tide_m"]["value"]
    wave = heave.wave_heave(heave.WaveHeaveInput(p["hs_m"], vertical, multiplier))
    setdown = (p["offset_pct"] / 100 * p["water_depth_m"]) ** 2 / (2 * p["water_depth_m"])
    budget = heave.stroke_budget(heave.StrokeBudgetInput(
        tide_upstroke_m=tide, wave_upstroke_m=wave.amplitude_m, offset_downstroke_m=setdown,
        wave_downstroke_m=wave.amplitude_m, current_downstroke_m=0.0, surge_downstroke_m=0.0, tide_downstroke_m=tide))
    hand = p["hs_m"] * multiplier * vertical + setdown + 2 * tide
    available = _stroke_available(p)
    return result(verdict(budget.total_stroke_m / available), "total stroke against the class stroke",
                  budget.total_stroke_m / available, relative(budget.total_stroke_m, hand),
                  total_stroke_m=budget.total_stroke_m, available_stroke_m=available, heave_rao_m_per_m=vertical)


def _criteria():
    d = study()["drilling"]
    return EnvelopeCriteria(d["flexjoint_mean_limit_deg"]["value"], d["flexjoint_max_limit_deg"]["value"],
                            d["von_mises_design_factor"]["value"])


def _section(b):
    return RiserSection(b["od"], b["wall"], constants()["youngs_modulus_pa"],
                        study()["drilling"]["joint"]["smys_pa"]["value"])


def operating_envelope(p):
    b, size = drilling_basis(p), p["particulars"]
    _, vertical = vessel_rao(p["host_type"], p["tp_s"], *_ship_size(p))
    grid = study()["drilling"]["envelope_offsets_pct"]
    offsets = [grid["start"] + i * grid["step"] for i in range(round((grid["stop"] - grid["start"]) / grid["step"]) + 1)]
    pool = [v for v in (size["moonpool_length_m"], size["moonpool_width_m"]) if v]
    r = compute_operating_envelope(
        section=_section(b), water_depth_m=p["water_depth_m"], length_m=p["water_depth_m"],
        tension_n=b["top_kn"] * 1000, bottom_tension_n=b["bottom_kn"] * 1000, criteria=_criteria(),
        offsets_pct=offsets, current_speeds_mps=[b["speed"]],
        seastates=[SeaState(p["hs_m"], p["tp_s"])], rao_heave_m_per_m=vertical,
        rig_limits=RigEnvelopeLimits(tj_stroke_m=_stroke_available(p), moonpool_half_min_m=min(pool) / 2 if pool else None))
    at = offsets.index(p["offset_pct"])
    values = {k: float(v[at, 0, 0]) for k, v in r.per_limit_utilisation.items() if np.isfinite(v[at, 0, 0])}
    governing = max(values, key=values.get)
    load = CurrentProfile(b["speed"]).drag_load_n_per_m(b["od"])  # the tool has no foam diameter
    depth = p["water_depth_m"]
    _, lower, upper = string_angles_rad(watch_circle_radius_m(p["offset_pct"], depth), load, b["bottom_kn"] * 1000,
                                        b["top_kn"] * 1000, depth, b["tube"]["ei_nm2"])
    hand = math.degrees(max(abs(lower), abs(upper))) / 2.0
    mask = r.allowable_mask[:, 0, 0]
    return result(verdict(values[governing]), f"governing limit: {governing}", values[governing],
                  relative(values["flexjoint_angle"], hand), governing_limit=governing,
                  max_operable_offset_pct=float(max((o for o, ok in zip(offsets, mask) if ok), default=-1.0)),
                  von_mises_utilisation=values["von_mises"], flexjoint_utilisation=values["flexjoint_angle"],
                  moonpool_utilisation=values.get("moonpool"),
                  small_angle_exceeded=bool(r.small_angle_exceeded[at, 0]))


def operability_atlas(p):
    import yaml

    b = drilling_basis(p)
    configs = yaml.safe_load((ROOT / "src/digitalmodel/drilling_riser/operability_configs.yml").read_text())["stackups"]
    match = [k for k, v in configs.items() if v["water_depth_m"] == p["water_depth_m"]]
    if not match:
        raise ValueError("no atlas configuration at this water depth (atlas holds 1500 m and 2000 m)")
    s = screen_operability(f"{match[0]}__drilling", p["offset_pct"], b["speed"])
    atlas_mn = configs[match[0]]["tension_n"] / 1e6
    note = f"atlas tension {atlas_mn:g} MN, wall 25.4 mm; case mean tension {b['mean_kn'] / 1000:.1f} MN"
    status = {"OPERABLE": "pass", "INOPERABLE": "fail"}.get(s.light, "escalate")
    return result(status, note if status != "escalate" else f"atlas escalates near or beyond its range; {note}",
                  s.governing_utilisation, atlas_tension_ratio=atlas_mn * 1000 / b["mean_kn"])


def drift_off(p):
    b, size = drilling_basis(p), p["particulars"]
    absent = [k for k in ("loa_m", "beam_m", "draft_m", "displacement_t") if not size[k]]
    if absent:
        raise Missing("rig table has no " + ", ".join(absent))
    spec, config = study()["drilling"], load_config()
    ratio = spec["effective_mass_ratio"]
    config = {**config, "m_eff_low_kg": ratio["low"] * size["displacement_t"] * 1000,
              "m_eff_high_kg": ratio["high"] * size["displacement_t"] * 1000,
              "vessel": {"length_m": size["loa_m"], "beam_m": size["beam_m"], "draft_m": size["draft_m"],
                         "displacement_t": size["displacement_t"], "windage_area_m2": spec["windage_area_m2"]["value"]}}
    sea = EnvironmentalConditions(wave_hs=p["hs_m"], wave_tp=p["tp_s"], wave_direction=0.0, current_speed=b["speed"],
                                  current_direction=0.0, wind_speed=p["wind_m_s"], wind_direction=0.0)
    r = drift_off_screen(DPState(), sea, section=_section(b), water_depth_m=p["water_depth_m"],
                         length_m=p["water_depth_m"], tension_n=b["top_kn"] * 1000,
                         bottom_tension_n=b["bottom_kn"] * 1000, criteria=_criteria(), config=config)
    # Full reflection of a long-crested irregular sea: rho g Hs^2 / 16 per metre of beam.
    wave = 1025 * 9.81 * p["hs_m"] ** 2 / 16 * size["beam_m"]
    force = (wave + 0.5 * 1025 * size["loa_m"] * size["draft_m"] * b["speed"] ** 2
             + 0.5 * 1.225 * 4000 * p["wind_m_s"] ** 2)
    hand = math.sqrt(2 * r.r_watch_m * config["m_eff_low_kg"] / force)
    status = {"escalate": "fail", "drift_off": "pass", "station_held": "pass"}[r.status]
    return result(status, "time to the angle-limited circle against the 60 s disconnect sequence",
                  config["t_eds_s"] / r.time_to_limit_s if r.time_to_limit_s else None,
                  relative(r.time_to_limit_s, hand) if hand else None, watch_circle_m=r.r_watch_m,
                  time_to_limit_s=r.time_to_limit_s, environmental_force_kn=r.f_env_n / 1000)


def modal_periods(p):
    b, n = drilling_basis(p), 240
    le = p["water_depth_m"] / n
    top, drop = b["top_kn"] * 1000, b["apparent_kn"] * 1000 / n
    beam = [BeamSegment(le, b["tube"]["ei_nm2"], top - i * drop, top - (i + 1) * drop, b["mass"]) for i in range(n)]
    finite, string = tensioned_beam_periods(beam, 5), wkb_string_periods(beam, 5)
    # A 5 % agreement between two methods is the assumed tolerance of issue 3944.
    error = relative(finite[0], string[0])
    return result("computed", "comparator is the WKB string estimate, not a closed form", None, error,
                  period_1_s=finite[0], period_5_s=finite[4], period_5_error=relative(finite[4], string[4]))


def run_viv(beam, speed, minimum_speed, mass_ratio):
    """Call the VIV router with enough modes to clear its modal-coverage rule."""
    v = study()["production"]["viv"]
    inertia = math.pi / 64 * (beam["outer_diameter_m"] ** 4 - beam["inner_diameter_m"] ** 4)
    stiffness = beam["youngs_modulus_Pa"] * inertia

    def frequency(mode):
        k = mode * math.pi / beam["length_m"]
        return math.sqrt((stiffness * k**4 + beam["effective_tension_N"] * k**2) / beam["mass_per_length_kg_m"]) / 2 / math.pi

    diameter = beam.get("hydrodynamic_diameter_m", beam["outer_diameter_m"])
    target, modes = speed / diameter, 1
    while frequency(modes) <= target and modes < v["max_modes"]:
        modes += 1
    modes = max(10, modes + 1)
    speeds = [{"depth_m": 0.0, "speed_m_s": speed}, {"depth_m": beam["length_m"], "speed_m_s": minimum_speed}]
    settings = {
        "design_life_years": 25.0, "dff": 10.0, "n_modes": modes, "structure": {**beam, "boundary": "pinned_pinned"},
        "environment": {"kinematic_viscosity_m2_s": v["kinematic_viscosity_m2_s"]["value"], "mass_ratio": mass_ratio,
                        "damping_ratio": v["damping_ratio"]["value"], "current": {"profile": speeds},
                        "exposure_fraction": v["exposure_fraction"]["value"]},
        "sn_curve": {k: v["sn_curve"][k] for k in ("curve", "environment")}}
    # Long-riser path (#4868) for risers longer than 100 hydrodynamic diameters.
    long_block = v["long_riser"]
    if beam["length_m"] / diameter > long_riser.MIN_LENGTH_OVER_DIAMETER:
        settings["long_riser"] = {"power_in_fraction": long_block["power_in_fraction"]["value"],
                                  "sensitivity_fractions": long_block["sensitivity_fractions"]["value"]}
    with TemporaryDirectory(dir="/dev/shm" if os.path.isdir("/dev/shm") else None) as folder:
        out = viv_router({"basename": "viv_screening",
                          "viv_screening": {**settings, "output_dir": folder}})["viv_screening"]
    # Independent count: cross-flow 4 to 8 and in-line 1 to 3.5 reduced-velocity bands.
    # These are not the router's bands. The router uses cross-flow 3 to 16 (DNV-RP-C205,
    # October 2010, Sec. 9.1.7) and in-line 1.0 to 4.5 with K_S <= 1.8 (Sec. 9.6.3.2,
    # #5718), so the reported difference includes the band mismatch. Aligning the count
    # needs a regenerated data/riser_fleet_study/results.parquet.
    reduced = [(minimum_speed / frequency(n) / diameter, speed / frequency(n) / diameter)
               for n in range(1, modes + 1)]
    hand = sum((lo <= 8 and hi >= 4) or (lo <= 3.5 and hi >= 1) for lo, hi in reduced)
    status = {"escalate": "escalate", "pass": "pass", "fail": "fail"}[out["screening_status"]]
    rules = ",".join(t.split(":")[0] for t in (out["escalation"]["reason"] or "").split("; ") if t[:1] == "T")
    lr = out.get("long_riser_result") or {}
    sensitivity = {f"long_riser_verdict_{round(100 * s['power_in_fraction'])}pct": s["verdict"]
                   for s in lr.get("sensitivity", [])}
    return result(status, f"rules {rules}" if rules else "", None, float(abs(out["lock_in_count"] - hand)),
                  modes_checked=modes, lock_in_modes=out["lock_in_count"], first_period_s=1 / frequency(1),
                  long_riser_verdict=lr.get("verdict"), long_riser_dominant_mode=lr.get("dominant_mode"),
                  long_riser_damage_share=lr.get("damage_share_of_allowable"), **sensitivity)


def viv_drilling(p):
    b = drilling_basis(p)
    return run_viv({"length_m": p["water_depth_m"], "outer_diameter_m": b["od"], "inner_diameter_m": b["tube"]["id_m"],
                    "hydrodynamic_diameter_m": b["foam_od"],
                    "youngs_modulus_Pa": constants()["youngs_modulus_pa"], "mass_per_length_kg_m": b["mass"],
                    "effective_tension_N": b["mean_kn"] * 1000}, p["current_m_s"],
                   p["current_m_s"] if p["current_model"] == "uniform" else 0.0,
                   b["mass"] / (1025 * math.pi * b["foam_od"] ** 2 / 4))


def rig_lookup(p):
    if not any(r.wed_rig_name for r in database().rigs):
        raise Missing("rig_riser_interface holds generic classes only; no row is joined to a named rig")
    raise NotImplementedError("named-rig rows now exist: join them in matrix.py before this lookup can run")


def drilling_fatigue(p):
    raise Missing("no stress-range histogram: the drilling-riser tools are static")


def moored_out(p):
    raise Missing("rig table has no water-depth rating")


DRILLING_TOOLS = {
    "drilling_riser.stackup": stackup, "drilling_riser.tensioner_capability": tensioner_capability,
    "drilling_riser.static_response": static_response, "drilling_riser.stroke": stroke,
    "drilling_riser.operating_envelope": operating_envelope, "drilling_riser.operability_atlas": operability_atlas,
    "drilling_riser.drift_off": drift_off, "drilling_riser.modal_periods": modal_periods,
    "viv_screening": viv_drilling, "riser_database.rig_lookup": rig_lookup, "riser_fatigue": drilling_fatigue,
}


def run_drilling(p):
    tools = DRILLING_TOOLS if p["water_depth_m"] else dict.fromkeys(DRILLING_TOOLS, moored_out)
    return {name: guarded(tool, p) for name, tool in tools.items()}


# ---------------------------------------------------------------- production risers
def line_properties(p):
    """Submerged weight, total mass and stiffness of the selected riser pipe."""
    c, spec = constants(), study()["production"]
    g, rho_w, rho_c = c["gravity_m_s2"], c["seawater_density_kg_m3"], spec["contents_kg_m3"][p["contents"]]
    if p["pipe"] == "flex-10in":
        f = spec["flexible"]
        od, idm, steel, ei = f["outer_diameter_m"], f["inner_diameter_m"], f["mass_kg_m"], f["ei_nm2"]
    else:
        pipe = spec["pipes"][p["pipe"]]
        tube = tube_section(od_m=pipe["outer_diameter_m"], wall_m=pipe["wall_thickness_m"],
                            youngs_modulus_pa=c["youngs_modulus_pa"])
        od, idm, ei = pipe["outer_diameter_m"], tube["id_m"], tube["ei_nm2"]
        steel = tube["area_m2"] * c["steel_density_kg_m3"]
    dry, displaced = steel + math.pi / 4 * idm**2 * rho_c, math.pi / 4 * od**2 * rho_w
    return {"od": od, "id": idm, "ei": ei, "weight": (dry - displaced) * g,
            "mass": dry + c["added_mass_coefficient"] * displaced, "displaced": displaced}


def _offsets(p):
    x = round(p["offset_pct"] / 100 * p["water_depth_m"], 6)
    return [-x, 0.0, x, {"x_m": 0.0, "y_m": x}]


def screen_settings(p, line):
    c, spec = constants(), study()["production"]
    pipe = spec["pipes"][p["pipe"]]
    smys, depth = spec["yield_strength_pa"]["value"], p["water_depth_m"]
    area = math.pi / 4 * (line["od"] ** 2 - line["id"] ** 2)
    return {"riser_type": p["riser_type"], "water_depth_m": depth, "submerged_weight_n_m": line["weight"],
            "grounded_length_m": spec["grounded_fraction"]["value"] * depth, "offsets_m": _offsets(p),
            "axes": {k: [float(x) for x in v] for k, v in spec[f"{p['riser_type'].lower()}_axes"].items()},
            "pipe": {**pipe, "youngs_modulus_pa": c["youngs_modulus_pa"], "yield_strength_pa": smys,
                     "internal_pressure_pa": spec["internal_pressure_pa"]["value"],
                     "external_pressure_pa": spec["external_pressure_pa"]["value"]},
            "constraints": {"max_top_tension_n": 0.6 * smys * area, "min_bend_radius_m": line["od"] / 0.004,
                            "min_hog_clearance_m": spec["min_hog_clearance_fraction"]["value"] * depth,
                            "max_static_utilisation": spec["max_static_utilisation"]["value"]}}


def equilibrium_error(line, row, factor):
    """Vertical equilibrium and hang-off resultant, recomputed from lengths only."""
    vertical = line["weight"] * (row["suspended_length_m"] - factor * row["buoyed_length_m"])
    return relative(row["top_tension_n"], math.hypot(row["horizontal_tension_n"], vertical))


def configuration(p, line, keep):
    outcome = screen(screen_settings(p, line))
    rows = [r for r in outcome["ranked_candidates"] if r["offset_results"]]
    if not rows:
        raise ValueError("no grid point closes: " + outcome["ranked_candidates"][0]["constraints"]["shape_closure"]["reason"])
    feasible = [r for r in rows if r["feasible"]]
    best = feasible[0] if feasible else min(rows, key=lambda r: max(x["static_von_mises_utilisation"] for x in r["offset_results"]))
    keep["settings"] = {**screen_settings(p, line), **best["configuration"]}
    near, mean = best["offset_results"][0], best["offset_results"][1]
    keep["near"], keep["mean"] = near, mean
    limit = study()["production"]["max_static_utilisation"]["value"]
    utilisation = max(r["static_von_mises_utilisation"] for r in best["offset_results"]) / limit
    violated = sorted(k for k, v in best["constraints"].items() if v["status"] == "violation")
    factor = best["configuration"].get("buoyancy_factor", 0.0)
    stress = constants()["youngs_modulus_pa"] * line["od"] / 2 * near["touchdown_curvature_per_m"]
    return result("pass" if feasible else "fail", "" if feasible else "no feasible grid point; best violates " + ", ".join(violated),
                  utilisation, equilibrium_error(line, mean, factor), grid_points=outcome["grid_size"],
                  grid_points_closed=len(rows), grid_points_feasible=len(feasible),
                  hangoff_angle_deg=best["configuration"]["hangoff_angle_deg"], buoyancy_factor=factor or None,
                  top_tension_kn=max(r["top_tension_n"] for r in best["offset_results"]) / 1000,
                  touchdown_bending_utilisation=stress / study()["production"]["yield_strength_pa"]["value"],
                  suspended_length_m=mean["suspended_length_m"])


def flexible_screen(p, line, keep):
    """The catenary kernels of the configuration screen, with tension and bend-radius limits."""
    flex, spec, depth = study()["production"]["flexible"], study()["production"], p["water_depth_m"]
    best, errors = None, []
    data = {"water_depth_m": depth, "submerged_weight_n_m": line["weight"],
            "grounded_length_m": spec["grounded_fraction"]["value"] * depth}
    if p["riser_type"] == "FLEX-lazy-wave":
        axes = spec["slwr_axes"]
        grid = [{**data, "hangoff_angle_deg": float(a), "buoyancy_factor": b, "sag_fraction": s, "hog_fraction": h}
                for a in axes["hangoff_angle_deg"] for b in axes["buoyancy_factor"] for s in axes["sag_fraction"]
                for h in axes["hog_fraction"] if h > s]
    else:
        grid = [{**data, "hangoff_angle_deg": float(a)} for a in flex["hangoff_angle_deg"]]
    for settings in grid:
        try:
            rows = (lazy_wave_offsets if "sag_fraction" in settings else scr_offsets)(settings, _offsets(p))
        except ValueError as exc:
            errors.append(str(exc))
            continue
        tension = max(r["top_tension_n"] for r in rows) / flex["allowable_tension_n"]
        radius = min(min(v for v in (1 / r["touchdown_curvature_per_m"], r["sag_radius_m"], r["hog_radius_m"]) if v)
                     for r in rows)
        utilisation = max(tension, flex["min_bend_radius_m"] / radius)
        if best is None or utilisation < best[0]:
            best = utilisation, tension, radius, settings, rows
    if best is None:
        raise ValueError("no grid point closes: " + errors[0])
    utilisation, tension, radius, settings, rows = best
    keep.update(settings=settings, near=rows[0], mean=rows[1])
    return result(verdict(utilisation), "line-type allowable tension and minimum bend radius", utilisation,
                  equilibrium_error(line, rows[1], settings.get("buoyancy_factor", 0.0)), grid_points=len(grid),
                  grid_points_closed=len(grid) - len(errors), hangoff_angle_deg=settings["hangoff_angle_deg"],
                  top_tension_kn=max(r["top_tension_n"] for r in rows) / 1000, min_bend_radius_m=radius,
                  suspended_length_m=rows[1]["suspended_length_m"])


def simple_catenary(p, line, keep):
    """subsea.catenary_riser at the configuration found by the screen; ratio of tension to weight compared."""
    if "mean" not in keep:
        raise Missing("no closed static configuration")
    if p["pipe"] == "flex-10in":
        get_material("flexible")
    pipe, row = study()["production"]["pipes"][p["pipe"]], keep["mean"]
    length = row["suspended_length_m"] + row["grounded_length_m"]
    if p["riser_type"] == "SLWR":
        riser = RiserConfiguration("SLWR", pipe["outer_diameter_m"], pipe["wall_thickness_m"], length,
                                   get_material("x65"), get_fluid(p["contents"]), water_depth=p["water_depth_m"])
        module = BuoyancyModule("buoyancy", row["buoyed_length_m"], 3 * pipe["outer_diameter_m"], 500.0, 0.0)
        LazyWaveAnalyzer().analyze(LazyWaveConfiguration(riser, [module]))
    r = analyze_simple(SimpleCatenaryRequest(pipe["outer_diameter_m"], pipe["wall_thickness_m"], length,
                                             p["water_depth_m"], row["horizontal_span_m"],
                                             internal_fluid=p["contents"])).result
    error = relative(r.top_tension / r.effective_weight, row["top_tension_n"] / line["weight"])
    return result("computed", "comparator is the configuration-screen kernel", None, error,
                  top_tension_kn=r.top_tension / 1000, suspended_length_m=r.arc_length)


def touchdown_fatigue(p, line, keep):
    """Screen a production case, line properties and closed static solution.

    All three inputs are dictionaries. A flex-10in case lacks fatigue data.
    Steel SCR and SLWR cases need a study pipe, host and positive finite
    period (s), long-term wave height (m), return period (yr), OD (m) and
    static settings in SI units with the hangoff angle in degrees. The
    Weibull return period must span more than one wave.
    """
    if not all(isinstance(arg, dict) for arg in (p, line, keep)):
        raise ValueError("case, line and static solution must be dictionaries")
    pipe = p.get("pipe")
    if not isinstance(pipe, str):
        raise ValueError("pipe must be a study pipe name")
    if pipe == "flex-10in":
        raise Missing("data/flexible_pipe provides neither S-N data nor layer stress factors")
    if "mean" not in keep:
        raise Missing("no closed static configuration")
    if pipe not in study()["production"]["pipes"] or p.get("riser_type") not in ("SCR", "SLWR"):
        raise ValueError("expected a study pipe for SCR or SLWR")
    if not isinstance(p.get("host_type"), str) or not p["host_type"].strip():
        raise ValueError("host_type must be a nonblank name")
    sea, settings = p.get("long_term"), keep.get("settings")
    if not all(isinstance(arg, dict) for arg in (sea, keep["mean"], settings)):
        raise ValueError("long_term, mean and settings must be dictionaries")
    fields = ("water_depth_m", "submerged_weight_n_m", "grounded_length_m", "hangoff_angle_deg")
    if p["riser_type"] == "SLWR":
        fields += ("buoyancy_factor", "sag_fraction", "hog_fraction")
    try:
        od = validate.positive("od", line.get("od"))
        period = validate.positive("tp_s", p.get("tp_s"))
        height = validate.positive("hs_m", sea.get("hs_m"))
        years = validate.positive("return_period_yr", sea.get("return_period_yr"))
        settings = {name: validate.positive(name, settings.get(name)) for name in fields}
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    spec, motion = study()["production"]["fatigue"], study()["motion"]
    surge, vertical = vessel_rao(p["host_type"], period, motion["default_fpso_length_m"], motion["default_draft_m"])
    material = database().material(spec["material_ref"])
    waves, shape = spec["waves_per_year"]["value"], spec["weibull_shape"]["value"]
    bins = spec["bins"]
    highest = motion["wave_height_multiplier"]["value"] * height
    if waves * years <= 1:
        raise ValueError("return_period_yr must cover more than one wave")
    scale = highest / math.log(waves * years) ** (1 / shape)
    edges = [highest * i / bins for i in range(bins + 1)]
    heights = [(a + b) / 2 for a, b in zip(edges, edges[1:])]
    cycles = [waves * (math.exp(-((a / scale) ** shape)) - math.exp(-((b / scale) ** shape)))
              for a, b in zip(edges, edges[1:])]
    motions = [math.hypot(surge, vertical) * h / 2 for h in heights]
    solver = lazy_wave_offsets if p["riser_type"] == "SLWR" else scr_offsets
    rows = solver(settings, [s * m for m in motions for s in (-1, 1)])
    bend = constants()["youngs_modulus_pa"] * od / 2 / 1e6
    ranges = [bend * abs(a["touchdown_curvature_per_m"] - b["touchdown_curvature_per_m"]) for a, b in zip(rows[::2], rows[1::2])]
    wall = study()["production"]["pipes"][pipe]["wall_thickness_m"] * 1000
    scf, dff, life = spec["scf"]["value"], spec["dff"]["value"], spec["design_life_years"]["value"]
    r = assess_touchdown_fatigue(TouchdownFatigueInput(
        FatigueSection(od * 1000, wall), ranges, cycles, sn_class=material.sn_curve_name,
        environment=material.environment, scf=scf, design_life_years=life, dff=dff, histogram_period_years=1.0,
        sn_basis="riser_database row riser_touchdown_default",
        histogram_basis={"period_years": 1.0, "evidence": "assumed Weibull wave heights, 5e6 waves per year"}))
    # DNV-RP-C203 (2011) class F1 in seawater with cathodic protection, as held in fatigue/c203_sn_tables.py.
    hand = 0.0
    for s, n in zip(ranges, cycles):
        s *= scf * max(1.0, wall / 25.0) ** 0.25
        if s > 0:
            hand += n * max(s**3 / 10**11.299 if 10**11.299 / s**3 < 1e6 else 0.0,
                            s**5 / 10**14.832 if 10**11.299 / s**3 >= 1e6 else 0.0)
    return result(verdict(r.usage_factor), "assumed quasi-static loading; not a fatigue life", r.usage_factor,
                  relative(r.annual_damage, hand), damage_life_years=r.fatigue_life_years,
                  largest_stress_range_mpa=max(ranges))


def viv_production(p, line, keep):
    if "mean" not in keep:
        raise Missing("no closed static configuration")
    row = keep["mean"]
    inertia = math.pi / 64 * (line["od"] ** 4 - line["id"] ** 4)
    tension = (row["top_tension_n"] + row["horizontal_tension_n"]) / 2
    return run_viv({"length_m": row["suspended_length_m"], "outer_diameter_m": line["od"], "inner_diameter_m": line["id"],
                    "youngs_modulus_Pa": line["ei"] / inertia, "mass_per_length_kg_m": line["mass"],
                    "effective_tension_N": tension}, p["current_m_s"], 0.0, line["mass"] / line["displaced"])


def config_lookup(p):
    """Nearest catalogue row of the same riser type within 10 % of the water depth."""
    kinds = {"SCR": ("scr", "catenary"), "SLWR": ("slwr", "lazy_wave"), "FLEX-free-hanging": ("flexible", "catenary"),
             "FLEX-lazy-wave": ("flexible", "lazy_wave"), "CWO": ("completion", "workover")}[p["riser_type"]]
    rows = [r for r in database().configs if r.riser_type.lower() in kinds and r.water_depth_m]
    near = [r for r in rows if abs(r.water_depth_m - p["water_depth_m"]) <= 0.1 * p["water_depth_m"]]
    if not near:
        raise Missing("config_catalog has no reference row of this riser type within 10 % of the depth")
    return result("computed", near[0].config_id)


PRODUCTION_TOOLS = ("riser_configuration_screen", "flexible_catenary_kernels", "subsea.catenary_riser", "riser_fatigue",
                    "viv_screening", "riser_database.config_lookup")


def run_production(p):
    flexible = p["riser_type"].startswith("FLEX")
    names = [t for t in PRODUCTION_TOOLS if flexible or t != "flexible_catenary_kernels"]
    if not p["water_depth_m"]:
        return {n: result("missing_input", "sanctioned-projects table has no water depth for this host")
                for n in PRODUCTION_TOOLS}
    line, keep, out = line_properties(p), {}, {}
    if flexible:
        # The public screen accepts SCR and SLWR only; its own rejection is recorded.
        steel = {**p, "riser_type": "SCR", "pipe": "10in"}
        out[names[0]] = guarded(lambda: screen({**screen_settings(steel, line), "riser_type": "flexible"}))
        out["flexible_catenary_kernels"] = guarded(flexible_screen, p, line, keep)
    else:
        out[names[0]] = guarded(configuration, p, line, keep)
    out["subsea.catenary_riser"] = guarded(simple_catenary, p, line, keep)
    out["riser_fatigue"] = guarded(touchdown_fatigue, p, line, keep)
    out["viv_screening"] = guarded(viv_production, p, line, keep)
    out["riser_database.config_lookup"] = guarded(config_lookup, p)
    return out


# ---------------------------------------------------------------- completion/workover riser
def workover_spec(p):
    """Generic open-water stack of the repository test fixture, joint length set by the water depth."""
    inch, rho_w = 0.0254, 1025.0

    def tube(name, length, od_in, wall_in, extra=0.0):
        t = tube_section(od_m=od_in * inch, wall_m=wall_in * inch, youngs_modulus_pa=207e9)
        return LineSection(name=name, length_m=length, segment_length_m=1.0, mass_per_m_kg=7850.0 * t["area_m2"] + extra,
                           displaced_volume_per_m_m3=t["area_m2"] + math.pi / 4 * t["id_m"] ** 2, bore_id_m=t["id_m"],
                           ei_nm2=t["ei_nm2"], ea_n=t["ea_n"], drag_diameter_m=od_in * inch, cd_normal=1.0, ca_normal=1.0)

    def body(name, length, mass_t, wet_t):
        return LineSection(name=name, length_m=length, segment_length_m=0.5, mass_per_m_kg=mass_t * 1000 / length,
                           displaced_volume_per_m_m3=(mass_t - wet_t) * 1000 / rho_w / length, ei_nm2=2.0e9, ea_n=3.0e10,
                           drag_diameter_m=2.5, cd_normal=1.0, ca_normal=1.0)

    ods = [11.5 - (i + 0.5) * 2.875 / 4 for i in range(4)]
    joint = [tube(f"Stress joint {i + 1}", 1.5, od, (od - 7.5) / 2) for i, od in enumerate(ods)]
    stack = [body("LRP", 3.0, 30.0, 22.0), body("Tree", 4.0, 50.0, 43.0)]
    length = p["water_depth_m"] + 20.0 - 6.0 - 6.0 - 3.0 - 7.0
    riser = [tube("Tension joint (below rotary)", 6.0, 11.5, 2.0), tube("Riser joint", length, 8.625, 0.557, 5.0),
             *joint, body("EDP", 3.0, 30.0, 22.0)]

    def spec(tension, rated=None, release=False):
        return ow.OpenWaterRiserSpec(
            name="generic-open-water-riser", environment={"water_depth_m": p["water_depth_m"], "water_density_kg_m3": rho_w},
            contents={"density_kg_m3": 1200.0, "pressure_ref_z_m": 24.0}, tension_frame={"mass_kg": 30000.0, "z_m": 24.0},
            tensioners={"total_vertical_tension_n": tension, "rated_total_n": rated}, rotary_z_m=20.0,
            upper=[tube("Upper tension joint", 4.0, 11.5, 2.0)], riser=riser, stack=stack,
            wellhead_datum_z_m=-p["water_depth_m"], edp_release={"anti_recoil_tension_n": tension} if release else None)

    trial = 1e7
    weight = trial - ow.tension_references(spec(trial))["stack_bottom_n"]
    return spec, weight


def run_workover(p):
    spec, weight = workover_spec(p)
    tension = p["top_tension_ratio"] * weight

    def chain():
        r = ow.tension_references(spec(tension))
        return result("pass" if min(r["stress_joint_base_n"], r["edp_bottom_n"]) > 0 else "fail",
                      "effective tension positive at the stress joint and EDP", None,
                      relative(r["stack_bottom_n"], tension - weight), top_tension_kn=tension / 1000,
                      edp_tension_kn=r["edp_bottom_n"] / 1000)

    def rating():
        row = database().rig(study()["drilling"]["tensioner_class"][p["host_type"]]["rig_ref"])
        rated = _one_failed_rating_n(row)
        return result("pass", f"class row {row.rig_ref}, one unit failed",
                      spec(tension, rated).tensioners.total_vertical_tension_n / rated)

    def periods():
        size = study()["completion_workover"]["max_element_m"]
        s = spec(tension)
        values = ow.reference_periods(s, 5, max_element_m=size)
        beam, rotary = ow.beam_model(s, max_element_m=size)
        return result("computed", "comparator is the WKB string estimate below the rotary", None,
                      relative(values[0], wkb_string_periods(beam[rotary:], 1)[0]), period_1_s=values[0], period_5_s=values[4])

    def release():
        r = ow.release_reference(spec(tension, release=True))
        amplitude, rise = r["net_force_n"] / r["k_w_n_m"], _stroke_available(p)
        seconds = math.acos(1 - rise / amplitude) / r["omega_rad_s"]
        return result("computed", "time for the released string to rise by the class stroke, tension held", None,
                      relative(r["z"](seconds), rise), release_net_force_kn=r["net_force_n"] / 1000,
                      time_to_stroke_s=seconds)

    return {"drilling_riser.open_water_tension": guarded(chain), "drilling_riser.open_water_rating": guarded(rating),
            "drilling_riser.open_water_periods": guarded(periods), "drilling_riser.open_water_release": guarded(release),
            "riser_database.config_lookup": guarded(config_lookup, p)}


RUNNERS = {"drilling": run_drilling, "production": run_production, "workover": run_workover}
