"""Pump suction screen (NPSHa and margin) and total dynamic head (TDH).

SI units. Steady energy balance from the suction liquid surface to the pump
suction datum (impeller eye centreline):

    NPSHa = (p_surface - p_vapour) / (rho g) + z_surface - h_loss

p_surface and p_vapour are ABSOLUTE pressures, z_surface is the liquid
surface height above the pump datum (negative for a suction lift) and h_loss
is the friction plus minor loss of the suction line at the duty flow, for
example from water_pipelines.rising_main.darcy_weisbach_head_loss. The
velocity head at the liquid surface is taken as zero (large vessel or sump).

NPSHr is the pump maker's value at the duty flow. The margin required on it is
a user input with its basis (for example a contract or a Hydraulic Institute
recommendation for the application); no default margin is applied. Not
covered: dissolved-gas release, transient suction pressure, NPSHr correction
for liquids other than cold water, and inducer or suction-specific-speed
checks.

A result that overflows a float (an infinite or undefined head) raises
ValueError; it is never returned (#7112, F11).
"""

from dataclasses import dataclass
from fractions import Fraction
from math import isfinite

from ._basis import _isfinite, as_python, is_real, nonnegative, positive

GRAVITY_M_S2 = 9.80665


@dataclass(frozen=True)
class SuctionNPSH:
    pressure_head_m: float
    vapour_head_m: float
    static_head_m: float
    loss_head_m: float
    npsha_m: float
    npshr_m: float
    margin_m: float
    margin_ratio: float
    required_ratio: float
    required_ratio_basis: str
    acceptable: bool
    notes: tuple[str, ...]


def npsh_available(
    *,
    surface_pressure_pa_abs: float,
    vapour_pressure_pa_abs: float,
    density_kg_m3: float,
    surface_height_m: float,
    suction_loss_m: float,
) -> float:
    """NPSHa in metres of liquid; see the module docstring for the balance."""
    positive(
        surface_pressure_pa_abs=surface_pressure_pa_abs,
        vapour_pressure_pa_abs=vapour_pressure_pa_abs,
        density_kg_m3=density_kg_m3,
    )
    nonnegative(suction_loss_m=suction_loss_m)
    _finite(surface_height_m=surface_height_m)
    surface_pressure_pa_abs, vapour_pressure_pa_abs, density_kg_m3 = (
        as_python(surface_pressure_pa_abs),
        as_python(vapour_pressure_pa_abs),
        as_python(density_kg_m3),
    )
    surface_height_m, suction_loss_m = as_python(surface_height_m), as_python(suction_loss_m)
    if vapour_pressure_pa_abs > surface_pressure_pa_abs:
        raise ValueError(
            "vapour_pressure_pa_abs exceeds surface_pressure_pa_abs: "
            "the liquid boils at the surface"
        )
    rho_g = density_kg_m3 * GRAVITY_M_S2
    _no_overflow(rho_g=rho_g)
    # Subtract before rounding. Above 2**53 even a two-unit difference
    # can double if the individual readings are converted to float first.
    pressure = Fraction(surface_pressure_pa_abs) - Fraction(vapour_pressure_pa_abs)
    static = Fraction(surface_height_m) - Fraction(suction_loss_m)
    try:
        npsha = float(pressure) / rho_g + float(static)
    except OverflowError:
        raise ValueError("npsha_m overflowed a float") from None
    _no_overflow(npsha_m=npsha, pressure_head_m=float(surface_pressure_pa_abs) / rho_g)
    return npsha


def check_suction(
    *,
    surface_pressure_pa_abs: float,
    vapour_pressure_pa_abs: float,
    density_kg_m3: float,
    surface_height_m: float,
    suction_loss_m: float,
    npshr_m: float,
    required_ratio: float,
    required_ratio_basis: str,
) -> SuctionNPSH:
    """NPSHa against NPSHr x required_ratio; each head term reported apart.

    required_ratio >= 1 and its basis are required. Acceptable only when
    NPSHa >= required_ratio x NPSHr, compared exactly on the float values (no
    rounding of the ratio or the product can pass a head below the limit).
    margin_ratio is for reporting only. A negative NPSHa is reported, not hidden.
    """
    positive(npshr_m=npshr_m, required_ratio=required_ratio)
    if required_ratio < 1:
        raise ValueError("required_ratio must be at least 1 (NPSHa/NPSHr)")
    if not isinstance(required_ratio_basis, str) or not required_ratio_basis.strip():
        raise ValueError("required_ratio_basis must state the source of the margin")
    # Python numbers before Fraction: a NumPy integer numerator overflows
    # int64 in the exact comparison, and a NumPy float32 is refused by it.
    npshr_m, required_ratio = as_python(npshr_m), as_python(required_ratio)
    surface_height_m, suction_loss_m = as_python(surface_height_m), as_python(suction_loss_m)
    npsha = npsh_available(
        surface_pressure_pa_abs=surface_pressure_pa_abs,
        vapour_pressure_pa_abs=vapour_pressure_pa_abs,
        density_kg_m3=density_kg_m3,
        surface_height_m=surface_height_m,
        suction_loss_m=suction_loss_m,
    )
    rho_g = as_python(density_kg_m3) * GRAVITY_M_S2
    ratio = npsha / npshr_m
    margin = npsha - npshr_m
    _no_overflow(margin_ratio=ratio, margin_m=margin)
    notes = ["NPSHr taken at the duty flow from the pump maker; not checked here."]
    if npsha <= 0:
        notes.append("NPSHa is not positive: the pump cannot be fed at this duty.")
    return SuctionNPSH(
        pressure_head_m=as_python(surface_pressure_pa_abs) / rho_g,
        vapour_head_m=as_python(vapour_pressure_pa_abs) / rho_g,
        static_head_m=surface_height_m,
        loss_head_m=suction_loss_m,
        npsha_m=npsha,
        npshr_m=npshr_m,
        margin_m=margin,
        margin_ratio=ratio,
        required_ratio=required_ratio,
        required_ratio_basis=required_ratio_basis,
        acceptable=Fraction(npsha) >= Fraction(required_ratio) * Fraction(npshr_m),
        notes=tuple(notes),
    )


def _finite(**values: float) -> None:
    """Finite real scalars; an integer too large for a float is a ValueError (F11)."""
    for name, value in values.items():
        if not is_real(value) or not _isfinite(name, value):
            raise ValueError(f"{name} must be a finite number")


def _no_overflow(**values: float) -> None:
    """Refuse a computed head that overflowed a float (inf or nan), F11."""
    for name, value in values.items():
        if not isfinite(value):
            raise ValueError(f"{name} overflowed a float ({value!r}); check the inputs")


@dataclass(frozen=True)
class PumpHead:
    pressure_head_m: float
    static_head_m: float
    velocity_head_m: float
    loss_head_m: float
    tdh_m: float
    notes: tuple[str, ...]


def total_dynamic_head(
    *,
    source_pressure_pa: float,
    destination_pressure_pa: float,
    density_kg_m3: float,
    source_elevation_m: float,
    destination_elevation_m: float,
    suction_loss_m: float,
    discharge_loss_m: float,
    source_velocity_m_s: float = 0.0,
    destination_velocity_m_s: float = 0.0,
) -> PumpHead:
    """Pump total dynamic head (TDH) in metres of liquid, steady energy balance.

        TDH = (p_dest - p_src) / (rho g) + (z_dest - z_src)
              + (v_dest^2 - v_src^2) / (2 g) + h_suction + h_discharge

    Taken from the source liquid surface to the destination point. Both
    pressures are on the same basis (both absolute or both gauge). Elevations
    share one datum. Losses are the friction plus minor losses at the duty flow,
    for example from water_pipelines.rising_main.darcy_weisbach_head_loss.
    Velocities default to zero (large vessels). A negative TDH is reported:
    the flow then runs by gravity and pressure without a pump.
    """
    _finite(
        source_pressure_pa=source_pressure_pa,
        destination_pressure_pa=destination_pressure_pa,
        source_elevation_m=source_elevation_m,
        destination_elevation_m=destination_elevation_m,
    )
    positive(density_kg_m3=density_kg_m3)
    nonnegative(
        suction_loss_m=suction_loss_m,
        discharge_loss_m=discharge_loss_m,
        source_velocity_m_s=source_velocity_m_s,
        destination_velocity_m_s=destination_velocity_m_s,
    )
    rho_g = float(density_kg_m3) * GRAVITY_M_S2
    pressure = (float(destination_pressure_pa) - float(source_pressure_pa)) / rho_g
    static = float(destination_elevation_m) - float(source_elevation_m)
    v_dest = float(destination_velocity_m_s)
    v_src = float(source_velocity_m_s)
    # v * v gives inf on overflow; float ** 2 raises OverflowError (F11).
    velocity = (v_dest * v_dest - v_src * v_src) / (2.0 * GRAVITY_M_S2)
    loss = float(suction_loss_m) + float(discharge_loss_m)
    tdh = pressure + static + velocity + loss
    _no_overflow(
        pressure_head_m=pressure,
        static_head_m=static,
        velocity_head_m=velocity,
        loss_head_m=loss,
        tdh_m=tdh,
    )
    notes = ["Pressures must share one basis (both absolute or both gauge)."]
    if tdh <= 0:
        notes.append("TDH is not positive: the flow runs by gravity and pressure alone.")
    return PumpHead(
        pressure_head_m=pressure,
        static_head_m=static,
        velocity_head_m=velocity,
        loss_head_m=loss,
        tdh_m=tdh,
        notes=tuple(notes),
    )
