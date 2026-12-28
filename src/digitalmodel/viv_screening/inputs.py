"""Fail-closed parsing without physics or verdict defaults in package data."""

import math
from numbers import Integral

import numpy as np

from digitalmodel.orcaflex.viv_screening import BeamProperties, VIVScreeningInput
from digitalmodel.viv_screening import in_line_f105, long_riser


def _mapping(source: dict, name: str) -> dict:
    value = source.get(name)
    if not isinstance(value, dict):
        raise ValueError(f"viv_screening {name} must be a mapping")
    return value


def _number(
    source: dict, name: str, minimum: float = 0.0, allow_equal: bool = False
) -> float:
    value = source.get(name)
    if value is None:
        raise ValueError(f"viv_screening {name} is required")
    try:
        if isinstance(value, (bool, np.bool_)):
            raise ValueError
        value = float(value)
    except (ValueError, TypeError, OverflowError) as exc:
        raise ValueError(f"viv_screening {name} must be numeric") from exc
    if not math.isfinite(value):
        raise ValueError(f"viv_screening {name} must be finite")
    if value < minimum or (value == minimum and not allow_equal):
        relation = "at least" if allow_equal else "greater than"
        raise ValueError(f"viv_screening {name} must be {relation} {minimum}")
    return value


def _positive_float(source: dict, name: str) -> float:
    return _number(source, name)


def _current_envelope(environment: dict) -> tuple[float, float]:
    current = _mapping(environment, "current")
    scalar, profile = "speed_m_s" in current, "profile" in current
    if scalar == profile:
        raise ValueError("viv_screening current requires either speed_m_s or profile")
    if scalar:
        speeds = [_number(current, "speed_m_s", allow_equal=True)]
    else:
        entries = current["profile"]
        if not isinstance(entries, list) or not entries:
            raise ValueError("viv_screening current profile must be a nonempty list")
        speeds = []
        for entry in entries:
            if not isinstance(entry, dict):
                raise ValueError(
                    "viv_screening current profile entries must be mappings"
                )
            _number(entry, "depth_m", allow_equal=True)
            speeds.append(_number(entry, "speed_m_s", allow_equal=True))
    if max(speeds) == 0:
        raise ValueError("viv_screening current speeds cannot all be zero")
    return min(speeds), max(speeds)


def _beam(settings: dict) -> BeamProperties:
    structure = _mapping(settings, "structure")
    values = {
        "length": _positive_float(structure, "length_m"),
        "outer_diameter": _positive_float(structure, "outer_diameter_m"),
        "inner_diameter": _number(structure, "inner_diameter_m", allow_equal=True),
        "youngs_modulus": _positive_float(structure, "youngs_modulus_Pa"),
        "mass_per_length": _positive_float(structure, "mass_per_length_kg_m"),
        "effective_tension": _number(
            structure, "effective_tension_N", allow_equal=True
        ),
        "boundary": structure.get("boundary"),
    }
    if values["inner_diameter"] >= values["outer_diameter"]:
        raise ValueError(
            "viv_screening inner_diameter_m must be below outer_diameter_m"
        )
    if values["boundary"] is None:
        raise ValueError("viv_screening boundary is required")
    try:
        return BeamProperties(**values)
    except ValueError as exc:
        raise ValueError(f"viv_screening structure: {exc}") from exc


def _hydrodynamic_diameter(settings: dict, beam: BeamProperties) -> float:
    """Diameter for reduced velocity, Reynolds number and A/D.

    ``structure.hydrodynamic_diameter_m`` (for example a buoyancy module)
    defaults to the pipe outer diameter; the pipe alone sets the stiffness.
    """
    structure = _mapping(settings, "structure")
    if structure.get("hydrodynamic_diameter_m") is None:
        return beam.outer_diameter
    diameter = _positive_float(structure, "hydrodynamic_diameter_m")
    if diameter < beam.outer_diameter:
        raise ValueError(
            "viv_screening hydrodynamic_diameter_m must be at least outer_diameter_m"
        )
    return diameter


def parse_in_line(settings: dict, viv: VIVScreeningInput):
    """In-line response model, or None when the case does not declare one.

    The safety class and span type set the DNV-RP-F105 factors, so neither has
    a default. Without the block an in-line lock-in stays unassessed (T6).
    """
    if settings.get("in_line") is None:
        return None
    block = _mapping(settings, "in_line")
    allowed = {"safety_class", "span_type", "turbulence_intensity", "flow_angle_deg"}
    if unknown := sorted(map(str, set(block) - allowed)):
        raise ValueError(f"viv_screening in_line has unknown keys: {unknown}")
    turbulence = angle = None
    if block.get("turbulence_intensity") is not None:
        turbulence = _number(block, "turbulence_intensity", allow_equal=True)
        if turbulence > 1:
            raise ValueError("viv_screening turbulence_intensity must be at most 1")
    if block.get("flow_angle_deg") is not None:
        angle = _number(block, "flow_angle_deg", allow_equal=True)
        if angle > 90:
            raise ValueError("viv_screening flow_angle_deg must be at most 90")
    try:
        model = in_line_f105.build(
            block.get("safety_class"), block.get("span_type"),
            viv.mass_ratio, viv.damping_ratio, turbulence, angle,
        )
    except (ValueError, TypeError) as exc:
        raise ValueError(f"viv_screening in_line: {exc}") from exc
    if settings["dff"] < 1 / model.eta:
        raise ValueError(
            f"viv_screening dff {settings['dff']:g} is below 1/eta = {1 / model.eta:g} "
            f"for safety class {model.safety_class} (DNV-RP-F105 Table 2-2)"
        )
    return model


def parse_inputs(cfg: dict) -> tuple[dict, BeamProperties, VIVScreeningInput]:
    settings = _mapping(cfg, "viv_screening").copy()
    # Optional outputs of an earlier run may no longer apply.
    for key in ("long_riser_result", "in_line_response", "cf_damage_rate_per_year", "il_damage_rate_per_year"):
        settings.pop(key, None)
    settings["design_life_years"] = _positive_float(settings, "design_life_years")
    settings["dff"] = _number(settings, "dff", minimum=1.0, allow_equal=True)
    count = settings.get("n_modes", 10)
    # A NumPy integer is a valid count (#6234, #7121); a bool or float is not.
    if isinstance(count, bool) or not isinstance(count, Integral) or count < 1:
        raise ValueError("viv_screening n_modes must be a positive integer")
    settings["n_modes"] = int(count)
    beam = _beam(settings)
    diameter = _hydrodynamic_diameter(settings, beam)
    environment = _mapping(settings, "environment")
    if "lock_in_vr_range" in settings or "lock_in_vr_range" in environment:
        raise ValueError("viv_screening lock_in_vr_range override is unsupported")
    low, high = _current_envelope(environment)
    if settings.get("long_riser") is not None:
        _, speeds = long_riser._speeds(long_riser.current_profile(environment), beam.length)
        low, high = float(min(speeds)), float(max(speeds))
        if high == 0:
            raise ValueError("viv_screening current speeds cannot all be zero on the riser")
    settings["current_envelope_m_s"] = {"minimum": low, "maximum": high}
    exposure = _positive_float(environment, "exposure_fraction")
    if exposure > 1:
        raise ValueError("viv_screening exposure_fraction must be in (0, 1]")
    settings["exposure_fraction"] = exposure
    settings["unit_modal_stress_MPa"] = (
        _positive_float(settings, "unit_modal_stress_MPa")
        if settings.get("unit_modal_stress_MPa") is not None
        else None
    )
    # No assumed S-N detail or corrosion-protection state (#3283 V10): the
    # detail category and environment change fatigue life several-fold.
    curve = _mapping(settings, "sn_curve")
    selection = {}
    for key in ("curve", "environment"):
        value = curve.get(key)
        if not isinstance(value, str) or not value.strip():
            raise ValueError(f"viv_screening sn_curve.{key} is required")
        selection[key] = value
    settings["sn_curve"] = selection
    viv = VIVScreeningInput(
        outer_diameter=diameter,
        current_speed=high,
        kinematic_viscosity=_positive_float(environment, "kinematic_viscosity_m2_s"),
        mass_ratio=_positive_float(environment, "mass_ratio"),
        damping_ratio=_number(environment, "damping_ratio", allow_equal=True),
    )
    return settings, beam, viv
