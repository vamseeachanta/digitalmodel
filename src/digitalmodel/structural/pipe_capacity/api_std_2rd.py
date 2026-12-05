"""Inverse sizing for the API STD 2RD collapse pressure allowance."""

import math


def resolve_pressure_value(value):
    if value is None:
        raise ValueError("A pressure value is required")
    if isinstance(value, bool):
        raise ValueError("A Boolean pressure is invalid")
    if isinstance(value, dict):
        if value.get("fluid_density") is None or value.get("fluid_column") is None:
            raise ValueError("Column pressure requires both fluid_density and fluid_column")
        pressure = float(value["fluid_density"]) * float(value["fluid_column"]) * 12.0
    else:
        pressure = float(value)
    if not math.isfinite(pressure):
        raise ValueError("The resolved pressure must be finite")
    return pressure


class APIStd2RDCollapseInverse:
    def evaluate_collapse_minimum_thickness_API_STD_2RD(
        self, pipe_flag, specification_code, load_condition_index
    ):
        """Bisect the forward allowance to within 1e-10 relative pressure from above."""
        demand = resolve_pressure_value(
            self.cfg["Design"][load_condition_index]["ExternalPressure"][pipe_flag]
        )
        diameter = self.cfg[pipe_flag]["Geometry"]["Nominal_OD"]
        if not math.isfinite(diameter) or diameter <= 0:
            raise ValueError("Collapse sizing requires a finite, positive OD")
        if demand < 0:
            raise ValueError("External collapse pressure must be nonnegative")

        def allowable(wall):
            try:
                pressure = self.evaluate_collapse_pressure_API_STD_2RD(
                    pipe_flag, specification_code, load_condition_index, wall
                )
            except ArithmeticError as exc:
                raise ValueError("Cannot evaluate the collapse allowance") from exc
            if not math.isfinite(pressure) or pressure < 0:
                raise ValueError("Invalid collapse pressure allowance")
            return pressure

        upper = diameter / 2
        upper_pressure = allowable(upper)
        if upper_pressure <= 0 or demand > upper_pressure:
            raise ValueError("Collapse demand is outside the positive capacity at OD/2")
        if demand == 0:
            return 0.0

        # One OD ulp provides a positive lower trial wall for the forward equation.
        lower = math.ulp(diameter)
        lower_pressure = allowable(lower)
        if demand < lower_pressure:
            raise ValueError("Collapse demand is below the numerical wall bracket")
        if demand == lower_pressure:
            return lower
        while not math.isclose(upper_pressure, demand, rel_tol=1e-10):
            middle = lower + (upper - lower) / 2
            if middle == lower or middle == upper:
                raise ValueError("Collapse inverse could not meet the pressure tolerance")
            pressure = allowable(middle)
            if pressure >= demand:
                upper, upper_pressure = middle, pressure
            else:
                lower = middle
        return upper
