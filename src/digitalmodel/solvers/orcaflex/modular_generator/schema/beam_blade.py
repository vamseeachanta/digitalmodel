"""Typed beam-model turbine blade for OrcaFlex 12.0 (digitalmodel #4820).

OrcaFlex 12.0 replaced the old blade sections with beam elements along a curved
reference axis. The structural elements, the aerodynamic calculation points and
the property tables each have their own stations. Units: m, te, kN, degrees.

Data names come from the turbine data list of the OrcFxAPI 12.0 package. Option
texts follow the OrcaFlex 12.0 help and have not been loaded with a licence.
"""

from __future__ import annotations

from typing import Any, Literal

from pydantic import BaseModel, ConfigDict, Field, model_validator

# Field name -> OrcaFlex column, in the order of the OrcaFlex data list.
PROFILE_COLUMNS: dict[str, str] = {
    "station": "Station",
    "aerodynamic_twist": "AerodynamicTwist",
    "chord": "Chord",
    "thickness": "Thickness",
    "aerodynamic_centre_x": "AerodynamicCentreX",
    "aerodynamic_centre_y": "AerodynamicCentreY",
    "reference_axis_offset_x": "ReferenceAxisOffsetX",
    "reference_axis_offset_y": "ReferenceAxisOffsetY",
    "mass_per_unit_length": "MassPerUnitLength",
    "radius_of_gyration_z": "RadiusOfGyrationZ",
    "radius_of_gyration_ratio": "RadiusOfGyrationRatio",
    "com_offset_x": "COMOffsetX",
    "com_offset_y": "COMOffsetY",
    "inertia_twist": "InertiaTwist",
    "ei_x": "EIx",
    "ei_y": "EIy",
    "ea": "EA",
    "gj": "GJ",
    "kx_ga": "kxGA",
    "ky_ga": "kyGA",
    "neutral_axis_offset_x": "NeutralAxisOffsetX",
    "neutral_axis_offset_y": "NeutralAxisOffsetY",
    "shear_centre_offset_x": "ShearCentreOffsetX",
    "shear_centre_offset_y": "ShearCentreOffsetY",
    "structural_twist": "StructuralTwist",
    "shear_twist": "ShearTwist",
}
_SHEAR = ("kx_ga", "ky_ga", "shear_twist")
_POSITIVE = ("chord", "thickness", "mass_per_unit_length", "radius_of_gyration_z",
             "radius_of_gyration_ratio", "ei_x", "ei_y", "ea", "gj", "kx_ga", "ky_ga")


class _Strict(BaseModel):
    model_config = ConfigDict(extra="forbid", allow_inf_nan=False)


class ReferenceAxis(_Strict):
    """Curved blade axis in the blade root frame (pre-bend upwind is negative x)."""

    x: list[float] = Field(..., min_length=2)
    y: list[float] = Field(..., min_length=2)
    z: list[float] = Field(..., min_length=2)
    twist: list[float] | None = Field(default=None, description="deg; zero if omitted")

    @model_validator(mode="after")
    def _check(self) -> "ReferenceAxis":
        if self.twist is None:
            self.twist = [0.0] * len(self.z)
        if len({len(c) for c in (self.x, self.y, self.z, self.twist)}) != 1:
            raise ValueError("reference axis columns must have the same length")
        if (self.x[0], self.y[0], self.z[0]) != (0, 0, 0):
            raise ValueError("the reference axis must start at 0, 0, 0")
        if any(b <= a for a, b in zip(self.z, self.z[1:])):
            raise ValueError("reference axis z must increase strictly")
        return self


class BladeProfile(_Strict):
    """Blade properties by station, one list per column.

    Offsets are lengths from the reference axis, in the reference axis frame
    (the "Reference axis" datum). ``reference_axis_offset_*`` places the axis in
    the aerofoil, from the leading edge. Thickness and aerodynamic centre are
    percentages of chord. x points to the suction side, so ``ei_x`` is edgewise
    and ``ei_y`` is flapwise when the structural twist is small.
    """

    station: list[float] = Field(..., min_length=2, description="m, measured as span")
    aerodynamic_twist: list[float]
    chord: list[float]
    thickness: list[float]
    aerodynamic_centre_x: list[float]
    aerodynamic_centre_y: list[float]
    reference_axis_offset_x: list[float]
    reference_axis_offset_y: list[float]
    mass_per_unit_length: list[float]
    radius_of_gyration_z: list[float]
    radius_of_gyration_ratio: list[float]
    com_offset_x: list[float]
    com_offset_y: list[float]
    inertia_twist: list[float]
    ei_x: list[float]
    ei_y: list[float]
    ea: list[float]
    gj: list[float]
    kx_ga: list[float] | None = None
    ky_ga: list[float] | None = None
    neutral_axis_offset_x: list[float]
    neutral_axis_offset_y: list[float]
    shear_centre_offset_x: list[float]
    shear_centre_offset_y: list[float]
    structural_twist: list[float]
    shear_twist: list[float] | None = None

    @model_validator(mode="after")
    def _check(self) -> "BladeProfile":
        count = len(self.station)
        for name in PROFILE_COLUMNS:
            column = getattr(self, name)
            if column is None:
                continue
            if len(column) != count:
                raise ValueError(f"profile {name} has {len(column)} rows, station has {count}")
            if name in _POSITIVE and min(column) <= 0:
                raise ValueError(f"profile {name} must be greater than zero")
        if self.station[0] != 0 or any(
                b <= a for a, b in zip(self.station, self.station[1:])):
            raise ValueError("profile stations must start at 0 and increase")
        return self


class BladeWingTypeRow(_Strict):
    """Wing type at a station."""

    station: float = Field(..., ge=0)
    wing_type: str


class BeamBlade(_Strict):
    """Beam-model blade data of a turbine."""

    element_count: int = Field(default=8, ge=1, le=1000)
    aero_calculations_per_element: int = Field(default=5, ge=1, le=1000)
    shape_function: Literal["Euler-Bernoulli", "Timoshenko"] = "Timoshenko"
    frame_convention: Literal["Root x-z plane", "Parallel transport"] = "Root x-z plane"
    dof_type: Literal["Free", "Fixed"] = "Free"
    dofs_solved_in: Literal["Rotating frame", "Inertial frame"] = "Rotating frame"
    rayleigh_damping: str | None = None
    reference_axis: ReferenceAxis
    profile: BladeProfile
    wing_types: list[BladeWingTypeRow] = Field(..., min_length=1)
    wing_types_blended_by: Literal["Arc length", "Thickness"] = "Thickness"

    @model_validator(mode="after")
    def _check(self) -> "BeamBlade":
        tip = self.reference_axis.z[-1]
        if abs(self.profile.station[-1] - tip) > 1e-6 * tip:
            raise ValueError(f"the last profile station must be the blade tip, {tip} m")
        given = [getattr(self.profile, name) is not None for name in _SHEAR]
        if self.shape_function == "Timoshenko" and not all(given):
            raise ValueError("Timoshenko elements need kx_ga, ky_ga and shear_twist")
        stations = [row.station for row in self.wing_types]
        if any(b <= a for a, b in zip(stations, stations[1:])):
            raise ValueError("wing type stations must increase")
        if stations[-1] > tip * (1 + 1e-9):
            raise ValueError("a wing type station lies beyond the blade tip")
        if self.wing_types_blended_by == "Thickness":
            self._check_thickness(stations)
        return self

    def _check_thickness(self, stations: list[float]) -> None:
        """OrcaFlex needs thickness to change one way between wing type rows."""
        span, thickness = self.profile.station, self.profile.thickness
        for low, high in zip(stations, stations[1:]):
            inside = [t for s, t in zip(span, thickness) if low < s < high]
            values = [_interpolate(low, span, thickness), *inside,
                      _interpolate(high, span, thickness)]
            steps = [b - a for a, b in zip(values, values[1:])]
            if values[0] == values[-1] or (min(steps) < 0 < max(steps)):
                raise ValueError(
                    f"thickness must change one way between the wing types at {low} m "
                    f"and {high} m; blend by arc length instead")

    def apply(self, merged: dict[str, Any], owner: str) -> dict[str, Any]:
        """Return the turbine's data with the blade written in load order.

        OrcaFlex refuses data that is still hidden, so each choice comes before
        the data it makes available.
        """
        native = self.native_properties()
        ours = {n.strip() for key in native for n in key.split(",")}
        clash = sorted(k for k in merged if ours & {n.strip() for n in k.split(",")}
                       or k.startswith(("BladeSection", "BladeProfile", "BladeDOFType")))
        if clash:
            raise ValueError(f"turbine '{owner}': beam_blade already sets {', '.join(clash)}")
        return {**merged, **native}

    def native_properties(self) -> dict[str, Any]:
        """OrcaFlex 12.0 names and values."""
        axis, profile = self.reference_axis, self.profile
        timoshenko = self.shape_function == "Timoshenko"
        columns = [name for name in PROFILE_COLUMNS
                   if getattr(profile, name) is not None and (timoshenko or name not in _SHEAR)]
        native: dict[str, Any] = {"DOFType": self.dof_type}
        if self.dof_type == "Free":
            native["RayleighDampingCoefficients"] = self.rayleigh_damping or "(no damping)"
            native["DOFsSolvedIn"] = self.dofs_solved_in
            native["ShapeFunctionType"] = self.shape_function
        native["ReferenceAxisFrameConvention"] = self.frame_convention
        native["ReferenceAxisX, ReferenceAxisY, ReferenceAxisZ, ReferenceAxisTwist"] = [
            list(row) for row in zip(axis.x, axis.y, axis.z, axis.twist)]
        native["Elements"] = "Uniform"
        native["ElementCount"] = self.element_count
        native["AeroCalculations"] = "Per element"
        native["AeroCalculationsPerElement"] = self.aero_calculations_per_element
        native["BladeProfileSpecifiedBy"] = "Span"
        native["BladeProfileDatum"] = "Reference axis"
        native[", ".join(f"BladeProfile{PROFILE_COLUMNS[c]}" for c in columns)] = [
            list(row) for row in zip(*(getattr(profile, c) for c in columns))]
        native["BladeWingTypeSpecifiedBy"] = "Span"
        native["BladeWingTypeBlendedBy"] = self.wing_types_blended_by
        native["BladeWingTypeStation, BladeWingType"] = [
            [row.station, row.wing_type] for row in self.wing_types]
        return native


def _interpolate(x: float, xs: list[float], ys: list[float]) -> float:
    for (x0, y0), (x1, y1) in zip(zip(xs, ys), zip(xs[1:], ys[1:])):
        if x <= x1:
            return y0 + (y1 - y0) * (x - x0) / (x1 - x0)
    return ys[-1]
