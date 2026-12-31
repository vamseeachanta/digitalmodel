# ABOUTME: Pile axial capacity calculations per API RP 2GEO.
# ABOUTME: Implements alpha method (clay), beta method (sand), end bearing, total capacity.
"""Pile axial capacity, API RP 2GEO main text method.

Standard: API RP 2GEO / ISO 19901-4, 1st edition, April 2011 (Addendum 1,
October 2014). The clause numbers were read from page proof 1 (January 2011)
and are assumed, not checked against the published edition. The values were
verified against API RP 2A-WSD, 21st edition (December 2000) with Supplement 3
(October 2007), Sec. 6.4.1 to 6.4.3 (Eq. 6.4.2-2, Eq. 6.4.2-3 and Table
6.4.3-1), which give the same values
(``citations/edition_evidence.yaml``, ``api-rp-2a-wsd-2000-pile-soil``).

Implements:
- skin_friction_clay: alpha method for cohesive soils (Sec. 8.1.3, Eq. 17 and 18)
- end_bearing_clay: 9 Su for cohesive soils (Sec. 8.1.3, Eq. 20)
- sand_design_parameters: beta, limiting f, Nq and limiting q (Sec. 8.1.4, Table 1)
- skin_friction_sand: beta sigma_v', limited (Sec. 8.1.4, Eq. 21)
- end_bearing_sand: Nq sigma_v', limited (Sec. 8.1.4, Eq. 22)
- axial_capacity: total compressive capacity (Sec. 8.1.2, Eq. 16)
"""
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, field
import math
import numbers
from typing import Any

import numpy as np

from digitalmodel.common import validate as check


STANDARD = "API RP 2GEO"
DEFAULT_NC = 9.0

# Typical input ranges from the project's method archive. They are not limits of API RP 2GEO.
_RANGE_PILE_DIAMETER_M = (0.3, 3.0)
_RANGE_PILE_LENGTH_M = (10.0, 100.0)
_RANGE_SU_KPA = (10.0, 200.0)
_RANGE_SIGMA_V_KPA = (10.0, 500.0)


def validate_pile_inputs(
    pile_diameter_m: float | None = None,
    pile_length_m: float | None = None,
    su_kpa: float | None = None,
    sigma_v_kpa: float | None = None,
) -> None:
    """Validate pile inputs against typical ranges (project screening values, not a clause).

    Args:
        pile_diameter_m: Outer pile diameter (m). Valid range [0.3, 3.0].
        pile_length_m: Embedded pile length (m). Valid range [10, 100].
        su_kpa: Undrained shear strength (kPa). Valid range [10, 200].
        sigma_v_kpa: Effective overburden pressure (kPa). Valid range [10, 500].

    Raises:
        ValueError: If any provided value is outside its valid range.
    """
    if pile_diameter_m is not None:
        pile_diameter_m = _finite("pile_diameter_m", pile_diameter_m)
        lo, hi = _RANGE_PILE_DIAMETER_M
        if not (lo <= pile_diameter_m <= hi):
            raise ValueError(
                f"pile_diameter_m={pile_diameter_m} out of the typical range [{lo}, {hi}] m"
            )
    if pile_length_m is not None:
        pile_length_m = _finite("pile_length_m", pile_length_m)
        lo, hi = _RANGE_PILE_LENGTH_M
        if not (lo <= pile_length_m <= hi):
            raise ValueError(
                f"pile_length_m={pile_length_m} out of the typical range [{lo}, {hi}] m"
            )
    if su_kpa is not None:
        su_kpa = _finite("su_kpa", su_kpa)
        lo, hi = _RANGE_SU_KPA
        if not (lo <= su_kpa <= hi):
            raise ValueError(
                f"su_kpa={su_kpa} out of the typical range [{lo}, {hi}] kPa"
            )
    if sigma_v_kpa is not None:
        sigma_v_kpa = _finite("sigma_v_kpa", sigma_v_kpa)
        lo, hi = _RANGE_SIGMA_V_KPA
        if not (lo <= sigma_v_kpa <= hi):
            raise ValueError(
                f"sigma_v_kpa={sigma_v_kpa} out of the typical range [{lo}, {hi}] kPa"
            )


@dataclass
class SkinFrictionClayResult:
    """Result of alpha-method skin friction calculation."""

    unit_friction_kpa: float
    alpha: float
    standard: str = STANDARD


def _finite(name: str, value: float, *, positive: bool = True) -> float:
    """Finite real scalar, positive by default or nonnegative when requested."""
    # Keep the layer API's exclusion of Decimal. The shared validator also
    # checks NumPy dtypes, including timedelta64, before converting to float.
    if not isinstance(value, numbers.Real):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    try:
        value = check.finite(name, value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be a finite number, got {value!r}") from exc
    if value < 0 or (positive and value == 0):
        raise ValueError(f"{name} must be {'positive' if positive else 'nonnegative'}, got {value!r}")
    return float(value)


@dataclass(frozen=True)
class SandDesignParameters:
    """Main text method parameters for one cohesionless soil.

    ``source`` names where the four values come from: Table 1, or the site data
    that justify other values (Table 1, note).
    """

    beta: float
    limiting_friction_kpa: float
    nq: float
    limiting_bearing_kpa: float
    source: str

    def __post_init__(self) -> None:
        for name in ("beta", "limiting_friction_kpa", "nq", "limiting_bearing_kpa"):
            _finite(name, getattr(self, name))
        if not isinstance(self.source, str) or not self.source.strip():
            raise ValueError("source must name where the sand parameters come from")


SAND_TABLE_SOURCE = "API RP 2GEO (2011) Sec. 8.1.4, Table 1"

# (relative density, soil) -> beta, limiting f (kPa), Nq, limiting q (kPa).
SAND_TABLE_1 = {
    ("medium dense", "sand-silt"): (0.29, 67.0, 12.0, 3000.0),
    ("medium dense", "sand"): (0.37, 81.0, 20.0, 5000.0),
    ("dense", "sand-silt"): (0.37, 81.0, 20.0, 5000.0),
    ("dense", "sand"): (0.46, 96.0, 40.0, 10000.0),
    ("very dense", "sand-silt"): (0.46, 96.0, 40.0, 10000.0),
    ("very dense", "sand"): (0.56, 115.0, 50.0, 12000.0),
}


def sand_design_parameters(relative_density: str, soil: str = "sand") -> SandDesignParameters:
    """Sand parameters by density class, API RP 2GEO Sec. 8.1.4, Table 1.

    Values are for open-ended pipe piles driven unplugged in siliceous soil. The
    25 % higher beta that the clause permits for full displacement piles is not
    applied.

    Args:
        relative_density: "medium dense" (35 to 65 %), "dense" (65 to 85 %) or
            "very dense" (85 to 100 %).
        soil: "sand" or "sand-silt".

    Raises:
        ValueError: For any other soil. The table gives no values for very loose
            and loose soils or for silt, and recommends CPT-based methods there.
    """
    key = (str(relative_density).strip().lower(), str(soil).strip().lower())
    if key not in SAND_TABLE_1:
        raise ValueError(
            f"{SAND_TABLE_SOURCE} has no values for relative_density={relative_density!r}, "
            f"soil={soil!r}. It covers {sorted(SAND_TABLE_1)}. For loose sand and silt it "
            "recommends CPT-based methods; supply SandDesignParameters with their source"
        )
    return SandDesignParameters(*SAND_TABLE_1[key], source=f"{SAND_TABLE_SOURCE}, {key[0]} {key[1]}")


@dataclass
class SkinFrictionSandResult:
    """Result of beta-method skin friction calculation."""

    unit_friction_kpa: float
    beta: float
    limited: bool = False
    standard: str = STANDARD


@dataclass
class EndBearingResult:
    """Result of end bearing calculation."""

    unit_bearing_kpa: float
    limited: bool = False
    standard: str = STANDARD


@dataclass
class AxialCapacityResult:
    """Total axial pile capacity breakdown.

    ``tip_condition`` is "plugged" or "unplugged" where the wall thickness was
    given and the Sec. 8.1.2 comparison made, else the statement of the caller
    (see :func:`tip_resistance`). For an unplugged pile ``end_bearing_kn`` is the
    annulus bearing plus the internal friction.
    """

    total_capacity_kn: float
    skin_friction_kn: float
    end_bearing_kn: float
    standard: str = STANDARD
    tip_condition: str = "not stated"
    sand_sources: list[str] = field(default_factory=list)


def skin_friction_clay(
    undrained_shear_strength_kpa: float,
    effective_overburden_kpa: float,
    validate: bool = False,
    *,
    alpha: float | None = None,
) -> SkinFrictionClayResult:
    """Alpha method for unit skin friction in clay per API RP 2GEO Sec. 8.1.3.

    Alpha = 0.5 * (Su/sigma_v')^(-0.5)  for Su/sigma_v' <= 1.0
    Alpha = 0.5 * (Su/sigma_v')^(-0.25) for Su/sigma_v' > 1.0
    Alpha is capped at 1.0.

    Args:
        undrained_shear_strength_kpa: Undrained shear strength Su (kPa).
        effective_overburden_kpa: Effective vertical overburden stress (kPa).
        validate: If True, raise ValueError if inputs are outside the typical ranges.
        alpha: Optional adhesion factor, a finite real in (0, 1]. When given,
            f = alpha * Su and Eq. 17/18 are not used (for example alpha = 1,
            adhesion equal to cohesion, in textbook examples); the result's
            ``standard`` then says so. None (default) uses Eq. 17/18.

    Returns:
        SkinFrictionClayResult with unit friction and alpha factor.

    Raises:
        ValueError: If Su is not finite and >= 0, if sigma_v' is not finite
            and > 0, if alpha is given and is not a finite real in (0, 1],
            or if validate=True and inputs are out of typical range.
            Su = 0 returns f = 0 only with validate=False; the project's
            screen starts at 10 kPa.
    """
    su = _finite("undrained_shear_strength_kpa", undrained_shear_strength_kpa, positive=False)
    sigma_v = _finite("effective_overburden_kpa", effective_overburden_kpa)
    if validate:
        validate_pile_inputs(su_kpa=su, sigma_v_kpa=sigma_v)
    if alpha is not None:
        alpha = _finite("alpha", alpha)
        if alpha > 1.0:
            raise ValueError(f"alpha must be at most 1.0, got {alpha!r}")
        return SkinFrictionClayResult(unit_friction_kpa=alpha * su, alpha=alpha,
                                      standard="user-supplied alpha (not API RP 2GEO Eq. 17/18)")
    if su == 0.0:
        # f = alpha su gives f = 0 at su = 0. Alpha = 1.0 is the limiting
        # convention (alpha -> cap as psi -> 0), not a value the standard states.
        return SkinFrictionClayResult(unit_friction_kpa=0.0, alpha=1.0)
    psi = su / sigma_v
    if psi <= 0.25:
        # 0.5 psi^-0.5 >= 1 here, so the cap governs. This also covers a
        # subnormal Su whose ratio underflows to 0.0 (#9586).
        alpha = 1.0
    elif psi <= 1.0:
        alpha = 0.5 * psi ** (-0.5)
    elif math.isfinite(psi):
        alpha = 0.5 * psi ** (-0.25)
    else:
        # Su/sigma_v' overflowed; the same value without forming the ratio.
        alpha = 0.5 * sigma_v ** 0.25 / su ** 0.25
    alpha = min(alpha, 1.0)

    unit_friction = alpha * su
    return SkinFrictionClayResult(
        unit_friction_kpa=unit_friction,
        alpha=alpha,
    )


def skin_friction_sand(
    effective_overburden_kpa: float,
    parameters: SandDesignParameters,
) -> SkinFrictionSandResult:
    """Unit shaft friction in sand, f = min(beta sigma_v', f_lim).

    API RP 2GEO Sec. 8.1.4, Eq. 21 and the limiting values of Table 1.

    Args:
        effective_overburden_kpa: Effective vertical overburden stress (kPa).
        parameters: From :func:`sand_design_parameters`, or the caller's own
            values with their source.
    """
    sigma_v = _finite("effective_overburden_kpa", effective_overburden_kpa, positive=False)
    if not isinstance(parameters, SandDesignParameters):
        raise ValueError("parameters must be SandDesignParameters")
    unlimited = parameters.beta * sigma_v
    limit = parameters.limiting_friction_kpa
    return SkinFrictionSandResult(
        unit_friction_kpa=min(unlimited, limit),
        beta=parameters.beta,
        limited=unlimited > limit,
    )


def end_bearing_clay(
    undrained_shear_strength_kpa: float,
    nc: float = DEFAULT_NC,
) -> EndBearingResult:
    """Unit end bearing in clay per API RP 2GEO Sec. 8.1.3.

    q = Nc * Su, where Nc is typically 9.

    Args:
        undrained_shear_strength_kpa: Undrained shear strength at pile tip (kPa).
        nc: Bearing capacity factor (default 9.0).

    Returns:
        EndBearingResult with unit bearing pressure.
    """
    # Multiply checked floats so fixed-width NumPy integers cannot wrap (#5987).
    factor = _finite("nc", nc)
    su = _finite("undrained_shear_strength_kpa", undrained_shear_strength_kpa, positive=False)
    bearing = factor * su
    if not math.isfinite(bearing):
        raise ValueError("unit_bearing_kpa overflowed for the supplied nc and undrained_shear_strength_kpa")
    return EndBearingResult(unit_bearing_kpa=bearing)


def end_bearing_sand(
    effective_overburden_kpa: float,
    parameters: SandDesignParameters,
) -> EndBearingResult:
    """Unit end bearing in sand, q = min(Nq sigma_v', q_lim).

    API RP 2GEO Sec. 8.1.4, Eq. 22 and the limiting values of Table 1.

    Args:
        effective_overburden_kpa: Effective vertical stress at pile tip (kPa).
        parameters: As for :func:`skin_friction_sand`.
    """
    sigma_v = _finite("effective_overburden_kpa", effective_overburden_kpa, positive=False)
    if not isinstance(parameters, SandDesignParameters):
        raise ValueError("parameters must be SandDesignParameters")
    unlimited = parameters.nq * sigma_v
    limit = parameters.limiting_bearing_kpa
    return EndBearingResult(unit_bearing_kpa=min(unlimited, limit), limited=unlimited > limit)


TIP_CONDITIONS = ("closed", "plugged", "open_lower_bound")


def tip_resistance(
    unit_bearing_kpa: float,
    pile_diameter_m: float,
    shaft_friction_kn: float,
    wall_thickness_m: float | None = None,
    tip_condition: str | None = None,
) -> tuple[float, str]:
    """Tip resistance (kN) in compression and its basis, API RP 2GEO Sec. 8.1.2.

    Open-ended pile: the lesser of q on the full end area (plugged) and q on the
    wall annulus plus internal friction (unplugged). The internal unit friction
    equals the outer one (Sec. 8.1.3 and 8.1.4).

    Give exactly one of:
        wall_thickness_m: the comparison is made.
        tip_condition "closed": closed-ended pile, q on the full end area.
        tip_condition "plugged": the caller has shown that the pile plugs.
        tip_condition "open_lower_bound": open-ended, wall not known. Returns the
            lesser of the plugged value and the outer shaft friction. The
            unplugged value is concave in the wall thickness, from the shaft
            friction at zero wall to the plugged value for a solid pile, so no
            wall gives less.

    Raises:
        ValueError: If neither or both are given, or for an unusable value.
    """
    if (wall_thickness_m is None) == (tip_condition is None):
        raise ValueError(
            "give wall_thickness_m for an open-ended pile, or tip_condition, one of "
            f"{TIP_CONDITIONS}. An open-ended pile is not taken as plugged by default "
            "(API RP 2GEO Sec. 8.1.2)"
        )
    # #7103: D = -1 m gave a positive tip (the square hides the sign); a NaN shaft
    # made the unplugged comparison false and silently returned the plugged value.
    unit_bearing_kpa = _finite("unit_bearing_kpa", unit_bearing_kpa, positive=False)
    pile_diameter_m = _finite("pile_diameter_m", pile_diameter_m)
    shaft_friction_kn = _finite("shaft_friction_kn", shaft_friction_kn, positive=False)
    plugged = unit_bearing_kpa * math.pi * (pile_diameter_m / 2.0) ** 2
    if tip_condition is not None:
        if tip_condition not in TIP_CONDITIONS:
            raise ValueError(f"tip_condition must be one of {TIP_CONDITIONS}, got {tip_condition!r}")
        if tip_condition == "open_lower_bound":
            return min(plugged, shaft_friction_kn), "open-ended, wall not given: lower bound for any wall"
        return plugged, f"{tip_condition} (stated by the caller)"
    if 2 * _finite("wall_thickness_m", wall_thickness_m) >= pile_diameter_m:
        raise ValueError("wall_thickness_m must be less than half the pile diameter")
    inner_ratio = 1.0 - 2.0 * wall_thickness_m / pile_diameter_m
    unplugged = plugged * (1.0 - inner_ratio**2) + shaft_friction_kn * inner_ratio
    if unplugged < plugged:
        return unplugged, "unplugged"
    return plugged, "plugged"


def _layer_sand_parameters(layer: dict[str, Any]) -> SandDesignParameters:
    old = [key for key in ("phi_deg", "k0", "nq") if key in layer]
    if old:
        raise ValueError(
            f"sand layer keys {old} are no longer used: they gave beta and q without the "
            "limiting values of API RP 2GEO Table 1. Give relative_density (and soil), or "
            "sand_parameters with beta, limiting_friction_kpa, nq, limiting_bearing_kpa and source"
        )
    supplied = layer.get("sand_parameters")
    if (supplied is None) == ("relative_density" not in layer):
        raise ValueError("a sand layer needs either relative_density or sand_parameters")
    if supplied is None:
        return sand_design_parameters(layer["relative_density"], layer.get("soil", "sand"))
    if isinstance(supplied, SandDesignParameters):
        return supplied
    if not isinstance(supplied, Mapping):
        raise ValueError(
            f"sand_parameters must be a SandDesignParameters or a mapping, got {type(supplied).__name__}")
    fields = ("beta", "limiting_friction_kpa", "nq", "limiting_bearing_kpa", "source")
    missing = [key for key in fields if key not in supplied]
    extra = [key for key in supplied if key not in fields]
    if missing or extra:
        raise ValueError(f"sand_parameters needs exactly {list(fields)}; missing {missing}, unknown {extra}")
    return SandDesignParameters(**supplied)


def _layer_error(index: int, layer: Mapping[str, Any], exc: ValueError) -> ValueError:
    return ValueError(f"layer {index} ({layer['type']}): {exc}")


def _check_layer_keys(layers: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Refuse a layer that is not usable, naming the 1-based layer (#7103 F8).

    Every layer needs type ("clay" or "sand"), thickness_m and sigma_v_kpa; a
    clay layer also needs su_kpa, and a sand layer exactly one of
    relative_density and sand_parameters, checked by ``_layer_sand_parameters``.
    thickness_m must be > 0, su_kpa >= 0, and sigma_v_kpa > 0 in clay or >= 0
    in sand, each a finite real number; a Decimal, a string or an int beyond
    the float range is refused naming the layer (#9586). Returns copies of
    the layers with those values as floats.
    """
    checked = []
    for index, layer in enumerate(layers, start=1):
        if not isinstance(layer, Mapping):
            raise ValueError(f"layer {index} must be a mapping, got {type(layer).__name__}")
        for key in ("type", "thickness_m"):
            if key not in layer:
                raise ValueError(f"layer {index} has no {key}")
        layer_type = layer["type"]
        if not isinstance(layer_type, str) or layer_type not in ("clay", "sand"):
            raise ValueError(f"layer {index} type must be 'clay' or 'sand', got {layer_type!r}")
        needed = ("thickness_m", "sigma_v_kpa", "su_kpa") if layer_type == "clay" else (
            "thickness_m", "sigma_v_kpa")
        for key in needed:
            if key not in layer:
                raise ValueError(f"layer {index} ({layer_type}) has no {key}")
        positive = {"thickness_m": True, "sigma_v_kpa": layer_type == "clay", "su_kpa": False}
        values = dict(layer)
        for key in needed:
            try:
                values[key] = _finite(key, layer[key], positive=positive[key])
            except ValueError as exc:
                raise _layer_error(index, layer, exc) from None
        if layer_type == "sand":
            try:
                _layer_sand_parameters(layer)
            except (TypeError, ValueError) as exc:
                raise ValueError(f"layer {index} (sand): {exc}") from None
        checked.append(values)
    return checked


def axial_capacity(
    pile_diameter_m: float,
    pile_length_m: float,
    layers: list[dict[str, Any]],
    validate: bool = False,
    wall_thickness_m: float | None = None,
    tip_condition: str | None = None,
) -> AxialCapacityResult:
    """Total axial compressive pile capacity per API RP 2GEO Sec. 8.1.2, Eq. 16.

    Q = Qf + Qp = sum(f_i * As_i) + q * Ap

    Diameter, length and thicknesses are positive finite real scalars.
    Layers form a nonempty list. Stress and strength are nonnegative
    finite reals, with strictly positive effective stress in clay.

    Each layer dict must contain:
        type: "clay" or "sand"
        thickness_m: layer thickness (m); the layers must add up to pile_length_m
        sigma_v_kpa: effective vertical stress (kPa) representative of the layer
    For clay: su_kpa
    For sand: relative_density, with soil ("sand" by default or "sand-silt"); or
        sand_parameters (beta, limiting_friction_kpa, nq, limiting_bearing_kpa,
        source)
    The last layer also gives the end bearing, so its sigma_v_kpa and su_kpa
    should be the tip values. Use thin layers: friction is constant in a layer.

    The end bearing needs wall_thickness_m or tip_condition, see
    :func:`tip_resistance`. Neither has a default.

    Args:
        pile_diameter_m: Outer diameter of pile (m).
        pile_length_m: Embedded length of pile (m).
        layers: List of soil layer dicts.
        validate: If True, raise ValueError if pile dimensions are outside the typical ranges.
        wall_thickness_m: Wall thickness at the tip of an open-ended pile (m).
        tip_condition: "closed", "plugged" or "open_lower_bound", instead of the wall.

    Returns:
        AxialCapacityResult with total, skin friction, and end bearing.

    Accepted input domain (checked with ``digitalmodel.common.validate``):
        pile_diameter_m, pile_length_m: real, finite and > 0.
        layers: a non-empty list or tuple of mappings, each as above, with
            thickness_m > 0, su_kpa >= 0, and sigma_v_kpa > 0 (clay) or >= 0
            (sand), each real and finite.
        validate: a bool.
        wall_thickness_m: None, or real, finite and > 0.
        tip_condition: None, or one of ``TIP_CONDITIONS``.
    Python and NumPy integers and floats are accepted; booleans, NumPy
    booleans, masked entries, NaN, infinity, None, time values, complex
    values and text are refused.

    Raises:
        TypeError: If pile_diameter_m, pile_length_m or wall_thickness_m is not
                    a real scalar, validate is not a bool, or tip_condition is
                    not text.
        ValueError: If neither wall_thickness_m nor tip_condition is given, or both;
                    if layers is empty, not a list or tuple, or does not add up to the
                    pile length; if a layer is not a mapping, lacks a key it needs, has
                    an unknown type, a value outside the domain above, or (sand) not
                    exactly one usable relative_density or sand_parameters (each
                    message names the 1-based layer); if a pile dimension is outside
                    its domain; or validate=True and inputs are outside the typical ranges.
    """
    pile_diameter_m = check.positive("pile_diameter_m", pile_diameter_m)
    pile_length_m = check.positive("pile_length_m", pile_length_m)
    if not isinstance(validate, (bool, np.bool_)):
        raise TypeError(f"validate must be a bool, got {validate!r}")
    if wall_thickness_m is not None:
        wall_thickness_m = check.positive("wall_thickness_m", wall_thickness_m)
    if tip_condition is not None and not isinstance(tip_condition, str):
        raise TypeError(f"tip_condition must be one of {TIP_CONDITIONS}, got {tip_condition!r}")
    if not isinstance(layers, Sequence) or isinstance(layers, (str, bytes, bytearray)):
        raise ValueError(f"layers must be a list or tuple of layer mappings, got {type(layers).__name__}")
    if not layers:
        raise ValueError("layers must not be empty")
    layers = _check_layer_keys(layers)
    total_thickness = math.fsum(layer["thickness_m"] for layer in layers)
    if not math.isclose(total_thickness, pile_length_m, rel_tol=1e-6):
        raise ValueError(
            f"layer thicknesses add up to {total_thickness:g} m, not pile_length_m = {pile_length_m:g} m"
        )

    if validate:
        validate_pile_inputs(
            pile_diameter_m=pile_diameter_m,
            pile_length_m=pile_length_m,
        )

    perimeter = math.pi * pile_diameter_m

    total_skin_friction_kn = 0.0

    sand_sources: list[str] = []
    sand_parameters: dict[int, SandDesignParameters] = {}

    for index, layer in enumerate(layers, start=1):
        thickness = layer["thickness_m"]
        layer_type = layer["type"]

        if layer_type == "clay":
            sf = skin_friction_clay(
                undrained_shear_strength_kpa=layer["su_kpa"],
                effective_overburden_kpa=layer["sigma_v_kpa"],
            )
            unit_friction = sf.unit_friction_kpa
        elif layer_type == "sand":
            try:
                parameters = _layer_sand_parameters(layer)
            except ValueError as exc:
                raise _layer_error(index, layer, exc) from None
            sand_parameters[index] = parameters
            if parameters.source not in sand_sources:
                sand_sources.append(parameters.source)
            sf = skin_friction_sand(layer["sigma_v_kpa"], parameters)
            unit_friction = sf.unit_friction_kpa
        else:
            raise ValueError(f"Unknown layer type: {layer_type}")

        layer_skin_kn = unit_friction * perimeter * thickness
        total_skin_friction_kn += layer_skin_kn

    # End bearing from the last (tip) layer
    tip_layer = layers[-1]
    if tip_layer["type"] == "clay":
        eb = end_bearing_clay(
            undrained_shear_strength_kpa=tip_layer["su_kpa"],
        )
    else:
        eb = end_bearing_sand(tip_layer["sigma_v_kpa"], sand_parameters[len(layers)])
    end_bearing_kn, tip_basis = tip_resistance(
        eb.unit_bearing_kpa, pile_diameter_m, total_skin_friction_kn, wall_thickness_m, tip_condition
    )

    return AxialCapacityResult(
        total_capacity_kn=total_skin_friction_kn + end_bearing_kn,
        skin_friction_kn=total_skin_friction_kn,
        end_bearing_kn=end_bearing_kn,
        tip_condition=tip_basis,
        sand_sources=sand_sources,
    )
