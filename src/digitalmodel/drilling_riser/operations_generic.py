"""Build the generic riser, vessel and criteria from ``operations_generic.yml``."""

from __future__ import annotations

import math
from dataclasses import replace
from pathlib import Path
from typing import Optional

import yaml

from digitalmodel.drilling_riser.operations_envelope import (
    Conductor,
    CurrentProfileShape,
    JointType,
    MinimumTension,
    OperatingCriteria,
    RiserModel,
    RiserString,
    _foam_mass,
    minimum_tension,
)
from digitalmodel.drilling_riser.operations_events import DriftVessel, HungRiser, Weather

CONFIG_PATH = Path(__file__).with_name("operations_generic.yml")


def load_generic(path: Path = CONFIG_PATH) -> dict:
    return yaml.safe_load(Path(path).read_text(encoding="utf-8"))


def generic_joints(cfg: dict) -> tuple[JointType, JointType]:
    """Bare and buoyant joint."""
    j = cfg["joint"]
    bare = JointType(
        name="bare",
        outer_diameter_m=j["outer_diameter_m"],
        wall_thickness_m=j["wall_thickness_m"],
        dry_mass_kg_m=j["dry_mass_kg_m"],
        drag_diameter_m=j["bare_drag_diameter_m"],
        drag_coefficient=j["drag_coefficient"],
        auxiliary_bore_area_m2=j["auxiliary_bore_area_m2"],
        smys_pa=j["smys_pa"],
    )
    foam = replace(
        bare,
        name="buoyant",
        drag_diameter_m=j["foam_drag_diameter_m"],
        foam_lift_fraction=j["foam_lift_fraction"],
    )
    return bare, foam


def generic_string(cfg: dict, water_depth_m: float) -> RiserString:
    bare, foam = generic_joints(cfg)
    length = (
        water_depth_m - cfg["lower_flex_joint_height_m"] + cfg["upper_flex_joint_height_m"]
    )
    middle = length - cfg["slick_top_m"] - cfg["slick_bottom_m"]
    stiffness = cfg["flex_joint_stiffness_nm_per_deg"]
    return RiserString(
        joints=((bare, cfg["slick_bottom_m"]), (foam, middle), (bare, cfg["slick_top_m"])),
        water_depth_m=water_depth_m,
        lower_flex_joint_height_m=cfg["lower_flex_joint_height_m"],
        drill_floor_height_m=cfg["drill_floor_height_m"],
        lower_flex_joint_stiffness_nm_rad=math.degrees(stiffness["lower"]),
        upper_flex_joint_stiffness_nm_rad=math.degrees(stiffness["upper"]),
        seawater_density_kg_m3=cfg["seawater_density_kg_m3"],
    )


def generic_minimum_tension(cfg: dict, string: RiserString) -> MinimumTension:
    t = cfg["tensioners"]
    return minimum_tension(
        string,
        cfg["mud_density_kg_m3"],
        tensioners=t["count"],
        failed=t["failed"],
        reduction_factor=t["reduction_factor"],
    )


def generic_operating_tension(cfg: dict, string: RiserString) -> float:
    """Vertical top tension: the larger of the minimum and the bottom-tension target."""
    budget = generic_minimum_tension(cfg, string)
    probe = RiserModel(
        string,
        generic_current(cfg, "background"),
        top_tension_n=1.0e9,
        mud_density_kg_m3=cfg["mud_density_kg_m3"],
    )
    weight = 1.0e9 - float(probe.effective_tension_n[0])
    return max(budget.vertical_minimum_n, weight + cfg["bottom_tension_target_n"])


def generic_current(cfg: dict, name: str) -> CurrentProfileShape:
    p = cfg["current_profiles"][name]
    return CurrentProfileShape(name, tuple(p["depths_m"]), tuple(p["ratios"]))


def generic_conductor(cfg: dict) -> Conductor:
    return Conductor(**cfg["conductor"])


def generic_model(
    cfg: dict,
    water_depth_m: float,
    profile: str,
    *,
    top_tension_n: Optional[float] = None,
) -> RiserModel:
    string = generic_string(cfg, water_depth_m)
    return RiserModel(
        string,
        generic_current(cfg, profile),
        top_tension_n=generic_operating_tension(cfg, string) if top_tension_n is None else top_tension_n,
        mud_density_kg_m3=cfg["mud_density_kg_m3"],
        conductor=generic_conductor(cfg),
    )


def generic_criteria(cfg: dict) -> dict[str, OperatingCriteria]:
    return {name: OperatingCriteria(name=name, **row) for name, row in cfg["criteria"].items()}


def generic_hung_riser(cfg: dict, water_depth_m: float) -> HungRiser:
    """Seawater-filled riser hanging at the rig with the LMRP on its lower end."""
    string = generic_string(cfg, water_depth_m)
    bare, foam = generic_joints(cfg)
    rho_w = cfg["seawater_density_kg_m3"]
    mass = weight = 0.0
    for joint, length in string.joints:
        submerged = joint.steel_weight_in_water_n_m(rho_w)
        mass += (joint.dry_mass_kg_m + _foam_mass(joint, rho_w)) * length
        weight += submerged * (1.0 - joint.foam_lift_fraction) * length
    h = cfg["hang_off"]
    return HungRiser(
        length_m=string.length_m,
        axial_stiffness_n=bare.youngs_modulus_pa * bare.steel_area_m2,
        moving_mass_kg_m=mass / string.length_m,
        weight_in_water_n_m=weight / string.length_m,
        end_mass_kg=h["package_mass_kg"],
        end_weight_n=h["package_weight_in_water_n"],
        damping_ratio=h["damping_ratio"],
    )


def generic_vessel(cfg: dict, heading: str) -> DriftVessel:
    return DriftVessel(displacement_kg=cfg["vessel"]["displacement_kg"], **cfg["vessel"][heading])


def scenario_weather(row: dict) -> Weather:
    return Weather(row["wind_m_s"], row["current_m_s"], row["hs_m"])
