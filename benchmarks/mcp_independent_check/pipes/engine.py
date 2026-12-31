"""Run the pipe-tool cases through the digitalmodel functions that each tool ports.

Each adapter converts the public MCP arguments (units in the field names) to
the units of the digitalmodel function and returns the outputs under the tool's
field names, so that ``check.compare`` can judge them against the same
independent expected values. A ``ValueError`` or ``TypeError`` raised inside the
digitalmodel package counts as a refusal (``response`` = ``refused``); the same
exception raised by an adapter here is an ``adapter_error`` and fails a refusal
case. Fields that a function does not return are left out; ``check.py`` lists
them as not returned and requires at least one judged field per case.
"""

from __future__ import annotations

import math
from numbers import Real
from pathlib import Path

import digitalmodel
from digitalmodel.hydrostatics.fluid_column import pa_to_psi
from digitalmodel.hydrostatics.fluid_column import seabed_pressure as dm_seabed_pressure
from digitalmodel.marine_ops.installation import jtube_pull_in as jt
from digitalmodel.process_piping import b31_wall_thickness as b31
from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import (
    submerged_weight_per_meter,
)
from digitalmodel.subsea.on_bottom_stability.simplified import hydrodynamic_loads
from digitalmodel.subsea.pipeline import pipeline_pressure as pp
from digitalmodel.subsea.pipeline.api_rp_1111_installation import slay_bending_check
from digitalmodel.subsea.pipeline.pipeline_pressure_dnv import dnv_collapse_pressure
from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import (
    api_burst_pressure,
    api_internal_pressure_check,
)
from digitalmodel.subsea.pipeline.thermal_expansion import free_thermal_expansion

# Ported function(s) of each tool, from the tool's portedFrom list.
PORTED = {
    "pipe_burst": "pipeline_pressure_workflow.api_burst_pressure, api_internal_pressure_check",
    "pipe_collapse": "pipeline_pressure.api_collapse_pressure, api_external_collapse_check",
    "pipe_combined_loading": "pipeline_pressure.api_combined_loading_internal_check",
    "pipe_pressure_containment_dnv": "pipeline_pressure.dnv_burst_resistance, dnv_maop",
    "pipe_wall_thickness": "process_piping.b31_wall_thickness.compare_b31_wall_thickness",
    "pipe_bending_external_pressure": "pipeline_pressure.api_combined_loading_external_check",
    "ovality_collapse": "pipeline_pressure_dnv.dnv_collapse_pressure",
    "propagating_buckle": "pipeline_pressure.api_propagating_buckle_pressure, "
    "api_transition_water_depth, api_arrestor_limit",
    "submerged_pipe_weight": "on_bottom_stability.dnv_rp_f109.submerged_weight_per_meter",
    "slay_strain": "pipeline.api_rp_1111_installation.slay_bending_check",
    "thermal_growth": "pipeline.thermal_expansion.free_thermal_expansion",
    "jtube_pull_in": "marine_ops.installation.jtube_pull_in.jtube_pull_in, check_bending",
    "morison_pipe_loads": "on_bottom_stability.simplified.hydrodynamic_loads",
    "seabed_pressure": "hydrostatics.fluid_column.seabed_pressure",
}


def verdict(ok):
    if not isinstance(ok, bool):
        raise TypeError("a check verdict must be boolean")
    return "PASS" if ok else "FAIL"


def material(a):
    return pp.PipeMaterial(
        name="case", SMYS=a["smys_mpa"], SMTS=a.get("smts_mpa", a["smys_mpa"])
    )


def _burst(a):
    d, t = a["outside_diameter_m"], a["wall_thickness_m"]
    out = dict(burst_pressure_mpa=api_burst_pressure(d, t, material(a)))
    given = [
        k in a
        for k in ("burst_design_factor", "net_internal_pressure_mpa", "pressure_type")
    ]
    if any(given):
        # A partial set goes to the function as it is; the function decides whether to refuse.
        basis = (
            a["pressure_type"].replace("_pressure", "")
            if "pressure_type" in a
            else None
        )
        r = api_internal_pressure_check(
            a.get("net_internal_pressure_mpa", 0.0),
            0.0,
            d,
            t,
            material(a),
            df_burst=a.get("burst_design_factor"),
            pressure_basis=basis,
        )
        out.update(
            allowable_pressure_mpa=r["p_allowable"],
            utilisation=r["utilization"],
            pass_fail=verdict(r["pass"]),
            test_pressure_limit_mpa=r["p_test_allowable"],
            design_pressure_limit_mpa=r["p_design_allowable"],
            incidental_pressure_limit_mpa=r["p_incidental_allowable"],
        )
    return out


def _collapse(a):
    d, t, s = a["outside_diameter_m"], a["wall_thickness_m"], a["smys_mpa"]
    e, nu = a["youngs_modulus_mpa"], a["poisson_ratio"]
    out = dict(
        collapse_pressure_mpa=pp.api_collapse_pressure(d, t, s, e, nu),
        elastic_collapse_pressure_mpa=pp.api_elastic_collapse_pressure(d, t, e, nu),
    )
    if "manufacturing" in a:
        r = pp.api_external_collapse_check(
            a["water_depth_m"], d, t, s, manufacturing=a["manufacturing"].lower()
        )
        out.update(
            water_pressure_mpa=r["p_water"],
            allowable_pressure_mpa=r["p_allowable"],
            utilisation=r["utilization"],
            pass_fail=verdict(r["pass"]),
        )
    return out


PHI = dict(operational=0.90, extreme=0.96, hydrotest=0.96)


def _combined(a):
    r = pp.api_combined_loading_internal_check(
        a["internal_pressure_mpa"],
        a["external_pressure_mpa"],
        a["effective_tension_kn"] * 1000,
        0.0,
        a["outside_diameter_m"],
        a["wall_thickness_m"],
        material(a),
        phi=PHI[a["load_condition"]],
    )
    return dict(
        utilisation=r["utilization"],
        burst_pressure_mpa=r["p_b"],
        yield_tension_kn=r["T_y"] / 1000,
        pass_fail=verdict(r["pass"]),
    )


def _containment(a):
    kw = dict(
        t_fab_neg=a.get("fabrication_tolerance_pct", 0.0),
        t_corr=a.get("corrosion_allowance_m", 0.0),
        temp_derating=a.get("temperature_derating_mpa", 0.0),
    )
    d, t = a["outside_diameter_m"], a["wall_thickness_m"]
    pb = pp.dnv_burst_resistance(d, t, material(a), **kw)
    maop = pp.dnv_maop(d, t, material(a), a["safety_class"], **kw)
    return dict(burst_resistance_mpa=pb, maop_mpa=maop)


def _walls(a):
    mpa = 1e6
    blocks = {}
    if "b31_1" in a:
        c = a["b31_1"]
        blocks["b31_1"] = b31.PowerPiping(
            c["allowable_stress_mpa"] * mpa,
            c["joint_efficiency"],
            c["weld_strength_factor"],
            c["y"],
        )
    if "b31_3" in a:
        c = a["b31_3"]
        blocks["b31_3"] = b31.ProcessPiping(
            c["allowable_stress_mpa"] * mpa,
            c["quality_factor"],
            c["weld_strength_factor"],
            c["y"],
        )
    if "b31_4" in a:
        blocks["b31_4"] = b31.LiquidPipeline(
            a["b31_4"]["design_factor"], a["b31_4"]["joint_factor"]
        )
    if "b31_8" in a:
        c = a["b31_8"]
        blocks["b31_8"] = b31.GasPipeline(
            c["design_factor"], c["joint_factor"], c["temperature_derating_factor"]
        )
    case = b31.B31WallCase(
        pressure_pa=a["design_pressure_mpa"] * mpa,
        outside_diameter_m=a["outside_diameter_mm"] / 1000,
        corrosion_allowance_m=a["corrosion_allowance_mm"] / 1000,
        mill_tolerance_fraction=a["mill_undertolerance_fraction"],
        smys_pa=a["smys_mpa"] * mpa if "smys_mpa" in a else None,
        smts_pa=a["smts_mpa"] * mpa if "smts_mpa" in a else None,
        **blocks,
    )
    r = b31.compare_b31_wall_thickness(case)
    return dict(
        governing_code=r.governing_code,
        governing_nominal_thickness_mm=r.governing_nominal_thickness_m * 1000,
        thinnest_nominal_thickness_mm=r.thinnest_nominal_thickness_m * 1000,
    )


def _bending(a):
    d, t = a["outside_diameter_m"], a["wall_thickness_m"]
    cond = {"installation": "installation", "in_place": "in-place"}[a["load_condition"]]
    r = pp.api_combined_loading_external_check(
        a["bending_strain_percent"] / 100,
        a["external_pressure_mpa"],
        a["internal_pressure_mpa"],
        d,
        t,
        a["smys_mpa"],
        ovality=a["ovality_percent"] / 100,
        condition=cond,
        manufacturing=a["manufacturing"],
    )
    return dict(
        utilisation=r["utilization"],
        collapse_pressure_mpa=r["p_c"],
        pure_bending_buckling_strain_percent=100 * r["epsilon_b"],
        ovality_reduction_factor=pp.api_ovality_reduction_factor(
            a["ovality_percent"] / 100
        ),
        pass_fail=verdict(r["pass"]),
    )


def _ovality(a):
    mat = pp.PipeMaterial(name="case", SMYS=a["smys_mpa"], SMTS=a["smys_mpa"])
    d, t = a["outside_diameter_m"], a["wall_thickness_m"]
    return dict(
        collapse_pressure_mpa=dnv_collapse_pressure(
            d,
            t,
            mat,
            a["ovality_fraction"],
            a["youngs_modulus_mpa"],
            a["poisson_ratio"],
        )
    )


def _propagation(a):
    d, t, s = a["outside_diameter_m"], a["wall_thickness_m"], a["smys_mpa"]
    rho = a.get("seawater_density_kg_m3", 1025.0)
    ppb = pp.api_propagating_buckle_pressure(d, t, s)
    arr = pp.api_arrestor_limit(d, t, s, rho_sw=rho)
    out = dict(
        propagating_buckle_pressure_mpa=ppb,
        transition_water_depth_m=pp.api_transition_water_depth(d, t, s, rho_sw=rho),
        arrestor_pressure_limit_mpa=arr["pressure"],
        arrestor_water_depth_limit_m=arr["water_depth"],
    )
    if "water_depth_m" in a:
        out["external_pressure_mpa"] = pp.api_water_pressure(
            a["water_depth_m"], rho_sw=rho
        )
    return out


def _weight(a):
    return dict(
        submerged_weight_n_per_m=submerged_weight_per_meter(
            a["outside_diameter_m"],
            a["wall_thickness_m"],
            a["steel_density_kg_m3"],
            a["coating_density_kg_m3"],
            a["coating_thickness_m"],
            a["contents_density_kg_m3"],
            a["water_density_kg_m3"],
        )
    )


def _slay(a):
    keys = dict(
        wall_thickness_m="t",
        smys_mpa="SMYS",
        sagbend_water_depth_m="sagbend_depth",
        overbend_water_depth_m="overbend_depth",
        manufacturing="manufacturing",
        strain_amplification_factor="strain_amplification",
        bending_safety_factor="bending_safety_factor",
    )
    kw = {v: a[k] for k, v in keys.items() if k in a}
    if "ovality_percent" in a:
        kw["ovality"] = a["ovality_percent"] / 100
    d = a["outside_diameter_m"]
    r = slay_bending_check(d, a["sagbend_radius_m"], a["overbend_radius_m"], **kw)
    out = dict(sagbend_strain=r["sagbend_strain"], overbend_strain=r["overbend_strain"])
    if r["pass"] is not None:
        out["pass_fail"] = verdict(r["pass"])
        for region in ("sagbend", "overbend"):
            out[f"{region}_allowable_strain"] = r[f"{region}_allowable_strain"]
            out[f"{region}_utilisation"] = r[f"{region}_utilization"]
    return out


def _growth(a):
    g = free_thermal_expansion(
        a["length_m"], a["expansion_coefficient_per_c"], a["temperature_change_c"]
    )
    return dict(free_growth_m=g, free_growth_mm=1000 * g)


def _jtube(a):
    path = []
    for s in a["path"]:
        if s["kind"] == "straight":
            path.append(jt.Straight(s["length_m"], math.radians(s["inclination_deg"])))
        else:
            path.append(
                jt.Arc(
                    s["radius_m"],
                    math.radians(s["start_inclination_deg"]),
                    math.radians(s["end_inclination_deg"]),
                )
            )
    line = []
    for s in a["line"]:
        product = None
        if "outer_diameter_m" in s:
            product = jt.Product(
                s["outer_diameter_m"],
                s["inner_diameter_m"],
                s["bending_stiffness_kn_m2"],
            )
        line.append(
            jt.LineSection(
                s["name"], s["length_m"], s["submerged_weight_kn_m"], product
            )
        )
    r = jt.jtube_pull_in(
        path,
        line,
        friction=jt.Declared(a["friction_coefficient"], "case"),
        back_tension_kn=jt.Declared(a["back_tension_kn"], "case"),
        radial_clearance_m=jt.Declared(a["radial_clearance_m"], "case"),
    )
    out = dict(
        top_tension_kn=r["top_tension_kn"],
        rise_m=r["rise_m"],
        peak_bending_stress_mpa=r["peak_bending_stress_mpa"],
    )
    if "allowable_bending_stress_mpa" in a:
        b = jt.check_bending(r, jt.Declared(a["allowable_bending_stress_mpa"], "case"))
        out.update(
            bending_utilisation=b["utilisation"],
            bending_pass_fail="PASS" if b["status"] == "within_allowable" else "FAIL",
        )
    return out


def _morison(a):
    r = hydrodynamic_loads(
        a["coated_diameter_m"],
        a["water_velocity_m_s"],
        a["water_acceleration_m_s2"],
        a["water_density_kg_m3"],
        a["cd"],
        a["cm"],
        a["cl"],
    )
    return dict(
        drag_n_per_m=r.drag_n_per_m,
        inertia_n_per_m=r.inertia_n_per_m,
        total_horizontal_n_per_m=r.total_horizontal_n_per_m,
        lift_n_per_m=r.lift_n_per_m,
    )


def _seabed(a):
    p = float(
        dm_seabed_pressure(
            a["density_kg_m3"],
            a["height_m"],
            surface_pressure=a["surface_pressure_pa"],
            gravity=a["gravity_m_s2"],
        )
    )
    rise = p - a["surface_pressure_pa"]
    return dict(
        seabed_pressure_pa=p,
        seabed_pressure_mpa=p / 1e6,
        seabed_pressure_bar=p / 1e5,
        seabed_pressure_psi=float(pa_to_psi(p)),
        column_pressure_rise_pa=rise,
    )


ADAPTERS = {
    "pipe_burst": _burst,
    "pipe_collapse": _collapse,
    "pipe_combined_loading": _combined,
    "pipe_pressure_containment_dnv": _containment,
    "pipe_wall_thickness": _walls,
    "pipe_bending_external_pressure": _bending,
    "ovality_collapse": _ovality,
    "propagating_buckle": _propagation,
    "submerged_pipe_weight": _weight,
    "slay_strain": _slay,
    "thermal_growth": _growth,
    "jtube_pull_in": _jtube,
    "morison_pipe_loads": _morison,
    "seabed_pressure": _seabed,
}


PACKAGE = Path(digitalmodel.__file__).resolve().parent
ADAPTER_FILE = Path(__file__).resolve()


def raised_in_package(exc):
    """True when the deepest frame of digitalmodel or of this file is in digitalmodel.

    Frames of NumPy or the standard library are skipped, so a NumPy error inside a
    digitalmodel function counts as the function's own, while one raised by an
    adapter line here does not.
    """
    owner = None
    tb = exc.__traceback__
    while tb is not None:
        path = Path(tb.tb_frame.f_code.co_filename).resolve()
        if path == ADAPTER_FILE:
            owner = "adapter"
        elif PACKAGE in path.parents:
            owner = "package"
        tb = tb.tb_next
    return owner == "package"


def _check_arguments(args):
    """Catch bad input that a conversion could silently turn into a number."""
    for key, value in args.items():
        if key in {"path", "line"}:
            for section in value:
                _check_arguments(section)
        elif key in {"b31_1", "b31_3", "b31_4", "b31_8"}:
            _check_arguments(value)
        elif key in {
            "pressure_type",
            "manufacturing",
            "safety_class",
            "load_condition",
            "name",
            "kind",
        } or key.endswith("_basis"):
            if not isinstance(value, str) or not value.strip():
                raise ValueError(f"{key} must be nonempty text")
        elif (
            isinstance(value, bool)
            or not isinstance(value, Real)
            or not math.isfinite(value)
        ):
            raise ValueError(f"{key} must be a finite number")
        elif key in {"external_pressure_mpa", "design_pressure_mpa"} and value < 0:
            raise ValueError(f"{key} must be nonnegative")


def run(case):
    """Return dict(response="result", result=...) or dict(response=..., error=...)."""
    try:
        result = ADAPTERS[case["tool"]](case["args"])
        # Run the function first so these checks cannot earn a refusal for it.
        _check_arguments(case["args"])
        for key, value in result.items():
            if isinstance(value, Real) and not math.isfinite(value):
                raise ValueError(f"non-finite result for {key}")
        return dict(response="result", result=result)
    except (ValueError, TypeError, OverflowError) as exc:
        refused = isinstance(exc, (ValueError, TypeError)) and raised_in_package(exc)
        kind = "refused" if refused else "adapter_error"
        return dict(response=kind, error=f"{type(exc).__name__}: {exc}")
