"""Screen uniform longitudinal compression at measured lower-bound thicknesses."""
import math

from digitalmodel.structural.structural_analysis.buckling import PlateBucklingAnalyzer
from digitalmodel.structural.structural_analysis.models import MaterialProperties, PlateGeometry
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelBucklingAnalyzer,
    StiffenedPanelGeometry,
    StiffenerGeometry,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.structural.plate_capacity.classical_elastic_buckling import (
    rectangular_plate_elastic_buckling_stress,
)

from .screen import governing_status, not_evaluated, number, source


def _material(material_data):
    if not isinstance(material_data, dict):
        raise ValueError("material must be a mapping")
    values = {key: number(material_data, key, positive=True) for key in (
        "yield_strength", "ultimate_strength", "youngs_modulus", "density")}
    nu = number(material_data, "poissons_ratio")
    if nu >= .5 or values["ultimate_strength"] < values["yield_strength"]:
        raise ValueError("material requires 0 <= Poisson ratio < .5 and ultimate >= yield")
    return MaterialProperties(**values, poissons_ratio=nu)


def _panel(block, local, geometry, material, stress, gamma):
    """The uniform-loss wrapper holds the stiffener fixed, so check both
    sections directly to include separately gauged webs and flanges.
    """
    spec = block["stiffener"]
    if not isinstance(spec, dict) or spec.get("section_type") not in ("flatbar", "tee"):
        raise ValueError("stiffener section_type must be flatbar or tee")
    if geometry.length < geometry.width:
        return not_evaluated("Panel span must be at least the stiffener spacing")
    tee = spec["section_type"] == "tee"
    height = number(spec, "web_height_mm", positive=True)
    width = number(spec, "flange_width_mm", positive=True) if tee else 0.
    if not tee and ("flange_element_id" in spec or "flange_width_mm" in spec):
        raise ValueError("flatbar cannot have a flange")
    keys = [block["element_id"], spec.get("web_element_id")]
    if tee:
        keys.append(spec.get("flange_element_id"))
    if any(not isinstance(k, str) or k not in local for k in keys) or len(set(keys)) != len(keys):
        raise ValueError("plate, web and flange require distinct known element IDs")
    if any(local[k]["lower_bound_mm"] == 0 for k in keys):
        return {"status": "RENEW", "reason": "Panel contains a fully consumed member"}
    if any(local[k]["lower_bound_mm"] > local[k]["as_built_mm"] for k in keys):
        return not_evaluated("Measured panel member exceeds nominal thickness")
    analyzer = StiffenedPanelBucklingAnalyzer(material)

    def evaluate(field):
        stiffener = StiffenerGeometry(
            web_height=height, web_thickness=local[keys[1]][field],
            flange_width=width, flange_thickness=local[keys[2]][field] if tee else 0.,
            spacing=geometry.width, section_type=spec["section_type"],
        )
        panel = StiffenedPanelGeometry(geometry.length, local[keys[0]][field], stiffener)
        return analyzer.check_panel(panel, sigma_x=stress, gamma_m=gamma)

    nominal = evaluate("as_built_mm")
    current = evaluate("lower_bound_mm")
    column = current.details["column_result"]
    if not column.passes and "reason" in column.details and column.details["N_Sd"] >= column.details["N_E"]:
        return {"status": "RENEW", "governing_mode": "column", "utilization": None,
                "reason": column.details["reason"]}
    modes = {"plate_utilization": float(current.plate_utilization),
             "column_utilization": float(current.column_utilization),
             "torsional_utilization": float(current.stiffener_utilization)}
    if not all(math.isfinite(u) for u in (*modes.values(), nominal.utilization)):
        raise ValueError("panel buckling utilization is non-finite")
    return {"status": "ACCEPT" if current.passes else "RENEW", **modes,
            "governing_mode": current.governing_mode, "utilization": float(current.utilization),
            "capacity_retained_fraction": (float(nominal.utilization / current.utilization)
                                           if current.utilization else None),
            "remaining_thickness_mm": local[keys[0]]["lower_bound_mm"],
            "web_element_id": keys[1], "web_thickness_mm": local[keys[1]]["lower_bound_mm"],
            "flange_element_id": keys[2] if tee else None,
            "flange_thickness_mm": local[keys[2]]["lower_bound_mm"] if tee else 0.,
            "section_area_mm2": current.details["section"]["area_total"],
            "basis": "StiffenedPanelBucklingAnalyzer, plate field, column and tripping",
            "limitation": "Column mode is DNV-RP-C201 (2010) Sec. 7.7.1 for a continuous "
                          "stiffener with the Sec. 7.3 effective width. Torsional restraint at "
                          "frames. Uniform compression only, without lateral pressure."}


def plate_screen(block, local):
    """Retain the plate solver's elastic branch, including half yield."""
    if not isinstance(block, dict):
        raise ValueError("buckling case must be a mapping")
    source(block)
    key = block.get("element_id")
    if not isinstance(key, str) or key not in local:
        raise ValueError("buckling element_id must identify a measured element")
    sx = number(block, "sigma_x_mpa")
    sy = number(block, "sigma_y_mpa")
    tau = number(block, "tau_mpa")
    if "lateral_pressure" in block and number(block, "lateral_pressure") != 0:
        return not_evaluated("Lateral pressure is outside the uniform compression screen")
    if sy != 0:
        return not_evaluated("Existing plate solver does not evaluate transverse compression")
    if tau != 0:
        return not_evaluated("Shear capacity and interaction lack primary citations and independent benchmarks")
    material = _material(block.get("material"))
    built = local[key]["as_built_mm"]
    current = local[key]["lower_bound_mm"]
    if current > built:
        return not_evaluated("Measured thickness exceeds nominal. Metal-loss solver is inapplicable")
    if current == 0:
        return {"status": "RENEW", "reason": "Plate is fully consumed"}
    geometry = PlateGeometry(number(block, "length_mm", positive=True),
                             number(block, "width_mm", positive=True), built)
    def critical(thickness):
        return rectangular_plate_elastic_buckling_stress(
            youngs_modulus=material.youngs_modulus, poisson_ratio=material.poissons_ratio,
            thickness=thickness, length=geometry.length, width=geometry.width)

    elastic = (PlateBucklingAnalyzer(material).elastic_buckling_stress(geometry)
               if "stiffener" in block else critical(built))
    if elastic > .5 * material.yield_strength:
        return not_evaluated("Nominal or measured inelastic capacity lacks primary citations and independent benchmarks")
    gamma = number(block, "gamma_m", positive=True)
    if gamma < 1:
        raise ValueError("gamma_m must be at least one")
    if "stiffener" in block:
        return _panel(block, local, geometry, material, sx, gamma)
    remaining = critical(current)
    utilization = sx * gamma / remaining
    if not math.isfinite(utilization):
        raise ValueError("buckling utilization is non-finite")
    return {"status": "ACCEPT" if within_limit(utilization, 1.) else "RENEW",
            "utilization": utilization,
            "remaining_thickness_mm": current,
            "capacity_retained_fraction": remaining / elastic,
            "basis": "NACA TN 3781 equations (1), (20), elastic compression only",
            "limitation": "Uniform simply-supported plate only. Combined shear, inelastic capacity, "
                          "stiffener wastage and transverse compression not evaluated"}


def buckling_screen(block, local):
    """Keep the single-case result shape and combine multiple load cases.

    Accepted domain: None, one case mapping or a nonempty list of them. Each
    case's numbers pass ``number`` (common.validate): sigma_x_mpa >= 0 and,
    when given, gamma_m >= 1; booleans, NaN, None, masked, time and complex
    values and text are refused. The echoed values are those checked floats.
    """
    if block is None:
        return not_evaluated("Plate geometry, material, loads and capacity basis required")
    cases = block if isinstance(block, list) else [block]
    if not cases:
        raise ValueError("buckling cases cannot be empty")
    results = []
    for case in cases:
        result = plate_screen(case, local)
        results.append({"element_id": case["element_id"], "source": case["source"],
                        # Echo the checked floats: number() accepts a 0-d array or a Decimal.
                        "sigma_x_mpa": number(case, "sigma_x_mpa"),
                        "gamma_m": (None if case.get("gamma_m") is None
                                    else number(case, "gamma_m", positive=True)),
                        "code_qualified": False, **result})
    if isinstance(block, dict):
        return results[0]
    return {"status": governing_status([r["status"] for r in results]), "cases": results}
