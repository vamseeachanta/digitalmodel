"""ASME B31.4 and B31.8 pressure and restrained pipe checks, consistent units."""

import math

from digitalmodel.structural.pipe_capacity.api_std_2rd import is_finite_real
from digitalmodel.structural.pipe_capacity.burst_regime import (
    barlow_burst_pressure, barlow_required_wall,
)


def _allowable(data):
    for key in ("D", "t", "S", "F", "WeldFactor", "T", "Pi", "Po"):
        if not is_finite_real(data[key]):
            raise ValueError(f"{key} must be a finite real number")
    if not 0 < data["t"] < data["D"] / 2 or data["S"] <= 0:
        raise ValueError("require 0 < t < D/2 and positive S")
    for key in ("F", "WeldFactor", "T"):
        if not 0 < data[key] <= 1:
            raise ValueError(f"{key} must be in (0, 1]")
    return data["S"] * data["F"] * data["WeldFactor"] * data["T"]


def _pressure(data, wall_key):
    allowable = _allowable(data)
    data.update({
        "MaximumDesignPressure": barlow_burst_pressure(
            data["D"], allowable, 30, data["t"], data["Po"]
        ),
        wall_key: barlow_required_wall(data["D"], allowable, 30, data["Pi"] - data["Po"]),
    })
    return data


def _restrained(data, equivalent):
    if data["Condition"] != "Restrained":
        return None
    limit = _allowable(data)
    for key in ("Stress_Axial", "Stress_Moment", "Stress_Torsion"):
        if data.get(key, 0) != 0:
            raise ValueError(f"nonzero {key} is unsupported")
    for key in ("E", "Alpha", "T1", "T2", "Poissionsratio"):
        if not is_finite_real(data[key]):
            raise ValueError(f"{key} must be a finite real number")
    nu = data["Poissionsratio"]
    if not 0 < nu < .5 or data["E"] <= 0:
        raise ValueError("require 0 < Poissionsratio < 0.5 and positive E")
    thermal = -data["E"] * data["Alpha"] * (data["T1"] - data["T2"])
    if abs(thermal) >= limit:
        raise ValueError("thermal stress exhausts the unpressurised stress allowance")
    if equivalent:
        # Plane stress: H² - H L + L² = limit² with L = nu H + thermal.
        a = 1 - nu + nu**2
        b = (2 * nu - 1) * thermal
        c = thermal**2 - limit**2
        hoop = (math.sqrt(b*b - 4*a*c) - b) / (2*a)
        longitudinal = nu * hoop + thermal
        vm = math.sqrt(hoop**2 - hoop * longitudinal + longitudinal**2)
        if not math.isclose(vm, limit, rel_tol=1e-12):
            raise ValueError("equivalent stress root does not recover the limit")
        mode, key = "Equivalent", "Stress_Equivalent"
    else:
        hoop = (limit - thermal) / nu
        mode, key = "Longitudinal", "Stress_Logitudinal"
    wall = barlow_required_wall(data["D"], hoop, 30, data["Pi"] - data["Po"])
    data.update({
        f"MinimumWallThickness_{mode}": wall, key: limit, "Stress_Hoop": hoop,
        "Stress_Elongation": thermal, "Stress_Axial": 0, "Stress_Moment": 0,
    })
    return data


def ASMEB314InternalPressure(data):
    return _pressure(data, "MinimumWallThickness_Pressure")


def ASMEB318InternalPressure(data):
    return _pressure(data, "MinimumWallThickness")


def ASMEB314LogitudinalStress(data):
    return _restrained(data, equivalent=False)


def ASMEB318LogitudinalStress(data):
    return _restrained(data, equivalent=False)


def ASMEB314EquivalentStress(data):
    return _restrained(data, equivalent=True)


def ASMEB318EquivalentStress(data):
    return _restrained(data, equivalent=True)
