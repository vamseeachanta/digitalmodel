"""S-lay touchdown to three independent in-service screens, in SI.

The retained fractions are scenario inputs. Neither unloading nor permanent
set is solved here. See docs/domains/installation/as-laid.md for hand checks.
"""

from dataclasses import asdict, dataclass, replace
from math import pi

from digitalmodel.common import validate
from digitalmodel.installation.pipelay.ils.closed_form import LayLine, lay_line
from digitalmodel.subsea.pipeline.free_span import (
    FreespanVIVFatigue,
    PipeSpanInput,
    SpanVIVResult,
)
from digitalmodel.subsea.pipeline.global_buckling import (
    ModeSusceptibility,
    PipeSection,
    SoilResistance,
    effective_driving_force,
    screen_modes,
)
from digitalmodel.subsea.pipeline.upheaval_buckling import UpheavalBuckling


@dataclass(frozen=True)
class AsLaidState:
    """Loaded catenary and assumed residuals. Tension and curvature magnitude are nonnegative."""

    line: LayLine
    residual_tension_N: float
    residual_curvature_per_m: float


def touchdown_state(
    *,
    tip_tension_N: float,
    stinger_radius_m: float,
    water_depth_m: float,
    lay_weight_N_m: float,
    tension_retained: float,
    curvature_retained: float,
) -> AsLaidState:
    """Natural catenary tangent to a circular stinger starting horizontal at sea level.

    T is tension at lift-off. For angle phi, H = T cos(phi) = T - w h
    and the drop to lift-off is R (1 - cos(phi)) = R w h / T. Adding the
    suspended height h gives water depth. The frictionless arc adds w times
    the drop to T at the firing line, the tension convention of lay_line.

    Each input is a real finite scalar; the four lengths and loads are
    positive and both fractions are in [0, 1]. A lay whose catenary values
    overflow or round to zero, or that the root finder cannot bracket,
    raises ValueError naming the four lay inputs.
    """
    tension = validate.positive("tip_tension_N", tip_tension_N)
    radius = validate.positive("stinger_radius_m", stinger_radius_m)
    depth = validate.positive("water_depth_m", water_depth_m)
    weight = validate.positive("lay_weight_N_m", lay_weight_N_m)
    ft = validate.in_range("tension_retained", tension_retained, 0, 1)
    fk = validate.in_range("curvature_retained", curvature_retained, 0, 1)
    lay = "lay from tip_tension_N, stinger_radius_m, water_depth_m and lay_weight_N_m"
    height = validate.positive(
        f"suspended height of the {lay}", depth / (1 + radius * weight / tension)
    )
    if tension <= weight * height:
        raise ValueError("tip_tension_N must exceed the suspended column weight")
    try:
        line = lay_line(
            tension_n=tension + weight * (depth - height),
            top_height_m=depth,
            submerged_weight_n_per_m=weight,
            stinger_radius_m=radius,
        )
    except ValueError as exc:
        raise ValueError(f"no catenary solution for the {lay}: {exc}") from exc
    for field, value in asdict(line).items():
        validate.positive(f"{field} of the {lay}", value)
    curvature = validate.finite(
        f"residual curvature of the {lay}", fk / line.catenary_parameter_m
    )
    return AsLaidState(line, ft * line.horizontal_tension_n, curvature)


@dataclass(frozen=True)
class InServiceScreen:
    """Governing lateral mode (None without compression), crest and span scenarios."""

    effective_axial_force_N: float  # tension positive
    lateral: ModeSusceptibility | None
    crest_uplift_N_m: float
    download_margin_N_m: float | None
    sag_m: float
    span: SpanVIVResult


def screen_as_laid(
    state: AsLaidState,
    *,
    span: PipeSpanInput,
    soil: SoilResistance,
    operating_weight_N_m: float,
    cover_weight_N_m: float,
    thermal_expansion_per_K: float,
    temperature_rise_K: float,
    pressure_rise_pa: float,
    poisson_ratio: float,
) -> InServiceScreen:
    """Apply one fully restrained force to three alternative route conditions.

    The straight Hobbs model has no vertical curvature input. For upheaval,
    reverse the sagbend to an adverse crest and compare P*kappa with weight
    plus cover. This local normal balance omits bending and soil mobilisation.
    For a separate span, take a parabola with the retained midspan curvature.
    Static curvature affects frequency through sag, never the cyclic stress range directly.
    """
    if span.sag_m != 0 or span.effective_axial_force_N != 0:
        raise ValueError(
            "leave sag_m and effective_axial_force_N at zero for the as-laid transfer"
        )
    tension = validate.non_negative("residual_tension_N", state.residual_tension_N)
    curvature = validate.non_negative(
        "residual_curvature_per_m", state.residual_curvature_per_m
    )
    cover = validate.non_negative("cover_weight_N_m", cover_weight_N_m)
    pipe = PipeSection.from_dimensions(
        e_modulus_pa=span.e_modulus_pa,
        od_m=span.od_m,
        wt_m=span.wt_m,
        submerged_weight_N_m=operating_weight_N_m,
        thermal_expansion_per_K=thermal_expansion_per_K,
    )
    # The helper clips net tension. Subtract the residual once, after computing
    # the nonnegative thermal and pressure terms, to keep the sign for F105.
    gross = effective_driving_force(
        pipe,
        temperature_rise_K=temperature_rise_K,
        internal_pressure_pa=pressure_rise_pa,
        internal_area_m2=pi * (span.od_m / 2 - span.wt_m) ** 2,
        poisson_ratio=poisson_ratio,
    )
    force = validate.finite("effective_axial_force_N", tension - gross)
    compression = max(0.0, -force)
    lateral = screen_modes(pipe, soil, compression)[0] if compression else None

    uplift = validate.non_negative("crest_uplift_N_m", compression * curvature)
    available = validate.positive(
        "available_download_N_m", operating_weight_N_m + cover
    )
    # The legacy comparison requires a positive demand or None.
    _, margin, _ = UpheavalBuckling().get_cover_check(available, uplift or None)

    sag = curvature * span.span_length_m**2 / 8
    loaded_span = replace(span, effective_axial_force_N=force, sag_m=sag)
    fatigue = FreespanVIVFatigue(
        loaded_span, submerged_weight_N_m=operating_weight_N_m
    ).assess()
    return InServiceScreen(force, lateral, uplift, margin, sag, fatigue)
