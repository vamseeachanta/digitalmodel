# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Water-injection hydraulic and shaft power from an explicit pump duty.

For steady incompressible flow, pressure work is force times displacement,
or pressure rise times displaced volume: dE = delta_p * dV. Thus hydraulic
power is delta_p * Q. Since Pa = N/m2, Pa * m3/s = N*m/s = W.
The SI prefix kilo gives 1000 W per kW. Pump efficiency is hydraulic power
divided by shaft power, so shaft power is hydraulic power / efficiency.

References opened on 2026-10-26:
    DOE, Improving Pumping System Performance, Second Edition,
    Section 1, "System Operating Costs" (fluid power and pump efficiency):
    https://www.energy.gov/sites/prod/files/2014/05/f16/pump.pdf
    NIST, Metric (SI) Prefixes (kilo = 1000):
    https://www.nist.gov/pml/owm/metric-si-prefixes

Only pressure work is included; changes in kinetic and potential energy
are neglected. The caller supplies the required pump pressure rise and
pump efficiency at the duty point. Motor and drive losses are excluded.
"""

from dataclasses import dataclass
from math import isfinite

from digitalmodel.common.validate import in_range, non_negative, positive


@dataclass(frozen=True)
class WaterInjectionPumpPower:
    """Hydraulic output and mechanical shaft input, both in kW."""

    hydraulic_power_kw: float
    shaft_power_kw: float


def water_injection_pump_power(
    flow_m3_s: float,
    pressure_rise_pa: float,
    efficiency: float,
) -> WaterInjectionPumpPower:
    """Calculate pump hydraulic and shaft power without equipment selection.

    Args:
        flow_m3_s: Finite volumetric water flow in m3/s, nonnegative.
        pressure_rise_pa: Finite pump discharge minus suction pressure in Pa,
            strictly positive.
        efficiency: Finite hydraulic-to-shaft power ratio, in (0, 1].
            Required explicitly; excludes motor and drive efficiency.

    Returns:
        Hydraulic power and required shaft power in kW. Both are zero when
        flow is zero; pressure rise and efficiency must still be valid.

    Raises:
        TypeError: An input is not a real number: a boolean, text or None
            (shared validators in ``digitalmodel.common.validate``).
        ValueError: An input is nonfinite or outside its permitted range, or
            the hydraulic or shaft power overflows a float.
    """
    flow_m3_s = non_negative("flow_m3_s", flow_m3_s)
    pressure_rise_pa = positive("pressure_rise_pa", pressure_rise_pa)
    efficiency = in_range("efficiency", efficiency, 0, 1, low_inclusive=False)

    # NIST SI prefix kilo: 1000 W per kW (reference above). Adding 0.0 turns
    # the -0.0 of a negative-zero flow into 0.0 (#7104 F2).
    hydraulic_power_kw = pressure_rise_pa * flow_m3_s / 1000.0 + 0.0
    shaft_power_kw = hydraulic_power_kw / efficiency
    if not (isfinite(hydraulic_power_kw) and isfinite(shaft_power_kw)):
        # Finite inputs can overflow, e.g. 1e300 m3/s at 1e300 Pa (#7104 F1).
        raise ValueError(
            "hydraulic or shaft power overflows a float: "
            f"{hydraulic_power_kw!r} kW, {shaft_power_kw!r} kW"
        )
    return WaterInjectionPumpPower(
        hydraulic_power_kw=hydraulic_power_kw,
        shaft_power_kw=shaft_power_kw,
    )
