# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Static free-standing riser screen in SI, with positive depth and downward weight.

A vertical, pin-connected can transfers its net uplift at the gooseneck.
The jumper and uniform tower drag act towards the host. Loads and depths
use the upright geometry. Inclination is a one-way rigid-body estimate,
without updating the jumper endpoints or projecting drag onto the tilted axis.
"""

from dataclasses import dataclass
import math
from typing import Literal


def _number(name: str, value: float, *, allow_zero: bool = False) -> None:
    if (isinstance(value, bool) or not isinstance(value, (int, float))
            or not math.isfinite(value) or value < 0 or (value == 0 and not allow_zero)):
        sign = "nonnegative" if allow_zero else "positive"
        raise ValueError(f"{name} must be finite and {sign}")


@dataclass(frozen=True)
class Riser:
    """One equivalent tower. Only submerged line weight is per riser.

    The drag diameter and jumper describe the entire assembly. The gooseneck
    is at the can underside. Equal compartments share the cylinder volume.
    """

    variant: Literal["slor", "bundle"]
    riser_count: int
    water_depth_m: float
    tower_length_m: float
    line_weight_n_m: float
    drag_diameter_m: float
    drag_coefficient: float
    current_speed_m_s: float
    water_density_kg_m3: float
    gravity_m_s2: float
    can_diameter_m: float
    can_height_m: float
    can_mass_kg: float
    compartments: int
    hang_off_depth_m: float
    jumper_span_m: float
    jumper_length_m: float
    jumper_weight_n_m: float

    def __post_init__(self) -> None:
        for name, value in vars(self).items():
            if name != "variant":
                _number(name, value, allow_zero=name in {
                    "current_speed_m_s", "hang_off_depth_m", "can_mass_kg", "drag_coefficient"
                })
        if type(self.compartments) is not int or type(self.riser_count) is not int:
            raise ValueError("compartments and riser_count must be integers")
        if self.variant not in ("slor", "bundle") or (self.variant == "slor") != (self.riser_count == 1):
            raise ValueError("slor requires one riser and bundle requires at least two")
        if self.water_depth_m - self.tower_length_m < self.can_height_m:
            raise ValueError("full displacement requires a submerged can")

    def net_uplift_n(self, flooded_compartments: int) -> float:
        """Archimedes thrust less structural and entrained seawater weights."""
        if type(flooded_compartments) is not int or not 0 <= flooded_compartments <= self.compartments:
            raise ValueError("flooded_compartments must be an integer from zero to compartments")
        volume = math.pi * (self.can_diameter_m / 2) ** 2 * self.can_height_m
        displaced_mass = self.water_density_kg_m3 * volume
        ballast = displaced_mass * flooded_compartments / self.compartments
        return (displaced_mass - self.can_mass_kg - ballast) * self.gravity_m_s2


@dataclass(frozen=True)
class Catenary:
    """Inextensible cable with x measured from the can towards the host."""

    a_m: float
    vertex_x_m: float
    weight_n_m: float

    def elevation_m(self, x_m: float) -> float:
        """Height relative to the gooseneck, positive up."""
        # Difference of coshes in product form to retain small height changes.
        half = x_m / (2 * self.a_m)
        return 2 * self.a_m * math.sinh(half) * math.sinh(half - self.vertex_x_m / self.a_m)

    @property
    def horizontal_n(self) -> float:
        return self.weight_n_m * self.a_m

    @property
    def downward_n(self) -> float:
        """Signed can-end load. An uphill tangent pulls the can upwards."""
        return self.horizontal_n * math.sinh(self.vertex_x_m / self.a_m)

    @property
    def minimum_radius_m(self) -> float:
        # R = a cosh²((x-x0)/a). With a higher host, x0 can lie left of the can.
        return self.a_m * math.cosh(min(0.0, self.vertex_x_m) / self.a_m) ** 2


def jumper_catenary(span_m: float, rise_m: float, length_m: float, weight_n_m: float) -> Catenary:
    """Fit the closed-form catenary to the span X, rise Z and suspended length S.

    With q = X/(2a) and b = (X/2 - x0)/a, integrating the arc and height
    gives (S, Z) = 2a sinh(q) (cosh(b), sinh(b)). Bisect the monotone
    sinh(q)/q to recover the single unknown scale. No line discretisation.
    """
    _number("span_m", span_m)
    _number("rise_m", rise_m, allow_zero=True)
    _number("length_m", length_m)
    _number("weight_n_m", weight_n_m)
    if length_m <= math.hypot(span_m, rise_m):
        raise ValueError("jumper length must exceed the chord")
    ratio = math.sqrt((length_m - rise_m) * (length_m + rise_m)) / span_m
    if ratio <= 1 or not math.isfinite(ratio):
        raise ValueError("jumper slack is outside numerical resolution")
    low, high = 0.0, 1.0
    while math.sinh(high) / high < ratio:
        high *= 2
    for _ in range(64):
        q = (low + high) / 2
        if math.sinh(q) / q < ratio:
            low = q
        else:
            high = q
    a = span_m / (2 * q)
    return Catenary(a, span_m / 2 - a * math.atanh(rise_m / length_m), weight_n_m)


@dataclass(frozen=True)
class StaticResult:
    net_uplift_n: float
    submerged_weight_n: float
    jumper_horizontal_n: float
    jumper_downward_n: float
    drag_n: float
    minimum_radius_m: float
    can_top_depth_m: float

    def tension_at(self, fraction_down: float) -> float:
        """Vertical effective tension from the gooseneck (0) to the base (1)."""
        if not 0 <= fraction_down <= 1:
            raise ValueError("fraction_down must be between zero and one")
        return self.net_uplift_n - self.jumper_downward_n - self.submerged_weight_n * fraction_down

    @property
    def base_tension_factor(self) -> float:
        return self.tension_at(1) / self.submerged_weight_n

    @property
    def inclination_deg(self) -> float | None:
        """Balance moments about the pinned base, with angle from vertical.

        At distance s the arms of horizontal and vertical forces are s cos α
        and s sin α. Uniform drag D and submerged weight W act at L/2.
        Thus (H + D/2)L cos α = (T_top - W/2)L sin α. The restoring
        coefficient divided by L is the mid-height effective tension.
        """
        restoring = self.tension_at(0.5)
        if restoring <= 0:
            return None
        return math.degrees(math.atan2(self.jumper_horizontal_n + self.drag_n / 2, restoring))


def screen(riser: Riser, flooded_compartments: int) -> StaticResult:
    """Evaluate one ballast state. Retain negative tensions for the strict base check."""
    depth = riser.water_depth_m - riser.tower_length_m
    jumper = jumper_catenary(
        riser.jumper_span_m, depth - riser.hang_off_depth_m,
        riser.jumper_length_m, riser.jumper_weight_n_m,
    )
    if jumper.elevation_m(max(0.0, jumper.vertex_x_m)) <= -riser.tower_length_m:
        raise ValueError("free-hanging jumper must clear the seabed")
    pressure = riser.water_density_kg_m3 * riser.current_speed_m_s**2 / 2
    return StaticResult(
        net_uplift_n=riser.net_uplift_n(flooded_compartments),
        submerged_weight_n=riser.line_weight_n_m * riser.riser_count * riser.tower_length_m,
        jumper_horizontal_n=jumper.horizontal_n,
        jumper_downward_n=jumper.downward_n,
        drag_n=pressure * riser.drag_coefficient * riser.drag_diameter_m * riser.tower_length_m,
        minimum_radius_m=jumper.minimum_radius_m,
        can_top_depth_m=depth - riser.can_height_m,
    )


@dataclass(frozen=True)
class Limits:
    """Caller-supplied screening limits for each ballast state."""

    minimum_tension_factor: float
    maximum_inclination_deg: float
    minimum_bend_radius_m: float
    minimum_submergence_m: float

    def __post_init__(self) -> None:
        for name, value in vars(self).items():
            _number(name, value, allow_zero=name != "minimum_bend_radius_m")

    def evaluate(self, result: StaticResult) -> dict[str, bool | None]:
        """None denotes the absence of a positive restoring moment coefficient."""
        angle = result.inclination_deg
        return {
            "base_tension_n": result.tension_at(1) > 0,
            "base_tension_factor": result.base_tension_factor >= self.minimum_tension_factor,
            "inclination_deg": None if angle is None else angle <= self.maximum_inclination_deg,
            "minimum_radius_m": result.minimum_radius_m >= self.minimum_bend_radius_m,
            "can_top_depth_m": result.can_top_depth_m >= self.minimum_submergence_m,
        }
