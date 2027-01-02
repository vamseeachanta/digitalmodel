"""ASME B31.4 and B31.8 pressure and restrained pipe checks, consistent units.

Accepted domain: real, finite D, t, S, Pi, Po (no Booleans, NaN, None or text);
0 < t < D/2; S > 0; Pi >= 0 and Po >= 0 (gauge); F, WeldFactor and T in (0, 1].
Pressure and required wall use the outside diameter D at every D/t, as the
published formulas P = (2 S t / D) F E T of 49 CFR 192.105 and
P = (2 S t / D) E F of 49 CFR 195.106 do. The B31.8 Sec. 841.1.1 and
B31.4 Sec. 403.2.1 equivalence is assumed: the licensed clauses were not checked.
The hoop stress of the restrained check, S_H = P D / (2 t), uses D as well.

Both CFR sections define P as the gauge design pressure. These checks therefore
give no credit for external pressure Po: the design pressure limit is
2 S t / D x F E T and the required wall is Pi D / (2 S F E T). Po is validated
and kept in the data but not used. No differential-pressure (Pi - Po)
assessment is made here; such a check would need its own basis, for example
the external-pressure terms of API RP 1111 or DNV-ST-F101, which these
functions do not claim.
"""

import math

from digitalmodel.common import validate


def _allowable(data):
    for key in ("D", "t", "S", "Pi", "Po"):
        validate.finite(key, data[key])
    validate.positive("S", data["S"])
    validate.non_negative("Pi", data["Pi"])
    validate.non_negative("Po", data["Po"])
    validate.in_range("t", data["t"], 0, data["D"] / 2, low_inclusive=False,
                      high_inclusive=False)
    for key in ("F", "WeldFactor", "T"):
        validate.in_range(key, data[key], 0, 1, low_inclusive=False)
    return data["S"] * data["F"] * data["WeldFactor"] * data["T"]


def _required_wall(diameter, stress_hoop, pressure):
    """t = Pi D / (2 S) with gauge design pressure Pi; zero when Pi is zero."""
    if pressure <= 0:
        return 0.0
    wall = pressure * diameter / (2 * stress_hoop)
    if wall >= diameter / 2:
        raise ValueError("design pressure needs a wall of at least D/2: no pipe meets it")
    return wall


def _pressure(data, wall_key):
    allowable = _allowable(data)
    data.update({
        "MaximumDesignPressure": 2 * data["t"] * allowable / data["D"],
        wall_key: _required_wall(data["D"], allowable, data["Pi"]),
    })
    return data


def _restrained(data, equivalent):
    if data["Condition"] != "Restrained":
        return None
    limit = _allowable(data)
    for key in ("Stress_Axial", "Stress_Moment", "Stress_Torsion"):
        if data.get(key, 0) != 0:
            raise ValueError(f"nonzero {key} is unsupported")
    for key in ("Alpha", "T1", "T2"):
        validate.finite(key, data[key])
    validate.positive("E", data["E"])
    nu = validate.in_range("Poissionsratio", data["Poissionsratio"], 0, .5,
                           low_inclusive=False, high_inclusive=False)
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
    wall = _required_wall(data["D"], hoop, data["Pi"])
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
