"""Inverse sizing for the API STD 2RD collapse pressure allowance."""

import math
from numbers import Real


def resolve_pressure_value(value):
    if value is None:
        raise ValueError("A pressure value is required")
    if isinstance(value, bool):
        raise ValueError("A Boolean pressure is invalid")
    if isinstance(value, dict):
        if value.get("fluid_density") is None or value.get("fluid_column") is None:
            raise ValueError("Column pressure requires both fluid_density and fluid_column")
        fields = (value["fluid_density"], value["fluid_column"])
        if any(isinstance(field, bool) for field in fields):
            raise ValueError("Boolean fluid-column fields are invalid")
        try:
            density, column = map(float, fields)
        except (TypeError, ValueError, OverflowError) as exc:
            raise ValueError("Fluid-column fields must be numeric") from exc
        if not all(math.isfinite(field) for field in (density, column)):
            raise ValueError("Fluid-column fields must be finite")
        pressure = density * column * 12.0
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
        def finite_number(value):
            return (isinstance(value, Real) and not isinstance(value, bool)
                    and math.isfinite(value))

        if not finite_number(diameter) or diameter <= 0:
            raise ValueError("Collapse sizing requires a finite, positive numeric OD")
        pipe_material = self.cfg[pipe_flag]["Material"]
        material = self.cfg["Material"][pipe_material["Material"]]
        strength = pipe_material["SMYS"]
        modulus = material["E"]
        poisson = material["Poissionsratio"]
        load_condition = self.cfg["Design"][load_condition_index]["Load Condition"][pipe_flag]
        factor = self.cfg["DesignFactors"][specification_code][load_condition]["Fd"]
        for name, value in (("SMYS", strength), ("E", modulus), ("Fd", factor)):
            if not finite_number(value) or value <= 0:
                raise ValueError(f"Collapse sizing requires finite, positive numeric {name}")
        # Positive bulk and shear moduli for stable isotropic elasticity.
        if not finite_number(poisson) or not -1 < poisson < 0.5:
            raise ValueError("Collapse sizing requires -1 < Poisson ratio < 0.5")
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
