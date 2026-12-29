"""Inverse sizing for API STD 2RD collapse and burst pressure allowances."""

import math
from numbers import Real
from operator import index

from digitalmodel.common.validate import finite, non_negative, positive

from digitalmodel.common import validate


def is_finite_real(value):
    """Return whether a non-Boolean real is finite in the calculation precision."""
    if isinstance(value, bool) or not isinstance(value, Real):
        return False
    try:
        return math.isfinite(value)
    except OverflowError:
        return False


def resolve_pressure_value(value):
    """Return a pressure in psi from a plain value or a fluid column.

    Accepted domain: a finite real scalar (Python or NumPy, any sign; the
    API STD 2RD collapse sizing and the API RP 1111 propagation sizing refuse
    a negative external pressure, the DNV-OS-F101 routes do not), or a dict
    whose ``fluid_density`` (psi/in) and ``fluid_column`` (ft) are finite,
    nonnegative reals, giving ``fluid_density * fluid_column * 12``.
    Booleans, NumPy Booleans, numeric strings, complex, datetime, timedelta,
    masked and non-finite values raise ValueError (checked with
    ``digitalmodel.common.validate``, whose TypeError is re-raised as ValueError
    to keep the callers' documented contract).
    """
    if value is None:
        raise ValueError("A pressure value is required")
    if isinstance(value, dict):
        if value.get("fluid_density") is None or value.get("fluid_column") is None:
            raise ValueError("Column pressure requires both fluid_density and fluid_column")
        try:
            density = validate.non_negative("pressure fluid_density", value["fluid_density"])
            column = validate.non_negative("pressure fluid_column", value["fluid_column"])
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        pressure = density * column * 12.0
    else:
        try:
            pressure = validate.real("pressure", value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
    if not math.isfinite(pressure):
        raise ValueError("The resolved pressure must be finite")
    return pressure


class APIStd2RDCollapseInverse:
    def _validate_collapse_wall(self, pipe_flag, thickness):
        diameter = self.cfg[pipe_flag]["Geometry"]["Nominal_OD"]
        if not is_finite_real(diameter) or diameter <= 0:
            raise ValueError("Collapse allowance requires a finite, positive OD")
        if not is_finite_real(thickness) or not 0 <= thickness <= diameter / 2:
            raise ValueError("Collapse allowance requires a finite wall between zero and OD/2")

    def _validate_collapse_inputs(self, pipe_flag, specification_code, load_condition_index):
        """Validate the geometry and isotropic elastic domain before sizing."""
        pipe = self.cfg[pipe_flag]
        material = self.cfg["Material"][pipe["Material"]["Material"]]
        load_condition = self.cfg["Design"][load_condition_index]["Load Condition"][pipe_flag]
        values = {
            "OD": pipe["Geometry"]["Nominal_OD"],
            "yield strength": pipe["Material"]["SMYS"],
            "elastic modulus": material["E"],
            "design factor": self.cfg["DesignFactors"][specification_code][load_condition]["Fd"],
            "Poisson ratio": material["Poissionsratio"],
        }
        for name, value in values.items():
            if not is_finite_real(value):
                raise ValueError(f"Collapse sizing requires a finite real {name}")
            if name != "Poisson ratio" and value <= 0:
                raise ValueError(f"Collapse sizing requires a positive {name}")
        # For E > 0, G = E / (2(1 + nu)) > 0 and K = E / (3(1 - 2nu)) > 0.
        if not -1 < values["Poisson ratio"] < 0.5:
            raise ValueError("Collapse sizing requires -1 < Poisson ratio < 0.5")
        return values["OD"]

    def evaluate_collapse_minimum_thickness_API_STD_2RD(
        self, pipe_flag, specification_code, load_condition_index
    ):
        """Bisect the forward allowance to within 1e-10 relative pressure from above."""
        demand = resolve_pressure_value(
            self.cfg["Design"][load_condition_index]["ExternalPressure"][pipe_flag]
        )
        diameter = self._validate_collapse_inputs(
            pipe_flag, specification_code, load_condition_index
        )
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


class APIStd2RDInverse(APIStd2RDCollapseInverse):
    """Shared structural sizing. The custom engine overrides the choice of k."""

    def api_std_2rd_k(self, pipe_flag, specification_code, load_condition):
        """Read the positive API 5L factor for nonblank pipe, code and load keys."""
        if any(not isinstance(key, str) or not key.strip()
               for key in (pipe_flag, specification_code, load_condition)):
            raise ValueError("pipe, code and load condition must be nonempty strings")
        factors = self.cfg["DesignFactors"][specification_code][load_condition]
        return positive("k", factors["k"]["API 5L"])

    def evaluate_burst_minimum_thickness_API_STD_2RD(
        self, pipe_flag, specification_code, load_condition_index
    ):
        """Size burst for a configured pipe and code at a nonnegative integer index.

        Both signed pressures must be finite real scalars in the strength units.
        OD, SMYS, SMUS, Fd and k must be finite and positive. External overpressure
        creates no burst demand. Collapse is a separate load condition.
        """
        if not isinstance(pipe_flag, str) or pipe_flag not in ("Outer_Pipe", "Inner_Pipe"):
            raise ValueError("pipe_flag must be Outer_Pipe or Inner_Pipe")
        if not isinstance(specification_code, str) or specification_code not in self.cfg["DesignFactors"]:
            raise ValueError("specification_code must name a configured code")
        non_negative("load_condition_index", load_condition_index)
        design = self.cfg["Design"][index(load_condition_index)]
        try:
            internal = finite("InternalPressure", design["InternalPressure"][pipe_flag])
            external = finite("ExternalPressure", design["ExternalPressure"][pipe_flag])
        except KeyError as exc:
            raise ValueError(f"missing pressure input {exc} for {pipe_flag}") from exc
        pipe = self.cfg[pipe_flag]
        od = positive("Nominal_OD", pipe["Geometry"]["Nominal_OD"])
        smys = positive("SMYS", pipe["Material"]["SMYS"])
        smus = positive("SMUS", pipe["Material"]["SMUS"])
        condition = design["Load Condition"][pipe_flag]
        k = self.api_std_2rd_k(pipe_flag, specification_code, condition)
        fd = positive("Fd", self.cfg["DesignFactors"][specification_code][condition]["Fd"])
        strength = positive("factored strength", fd * k * (smys + smus))
        if internal <= external:
            return 0.0
        net = finite("differential pressure", internal - external)
        return -0.5 * od * math.expm1(-net / strength)
