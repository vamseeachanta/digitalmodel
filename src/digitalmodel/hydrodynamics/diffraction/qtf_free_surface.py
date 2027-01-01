"""Starting values for the free surface zones of a full QTF calculation.

The potential load of a full QTF run needs the surface forcing integrated over
the free surface: panels near the body, a quadrature zone further out and an
asymptotic series beyond the outer circle. The OrcaWave help suggests a recipe
for a first experimental model (OrcaWave help, "Data: QTFs", guidance for
specifying QTF data; converted copy in
``docs/domains/orcawave/reference/data-qtfs.md``)::

    R_IC = R_SB + 10 d                       inner circle
    R_OC = R_SB + min(h, L_max)              outer circle
    annuli          = (R_OC - R_IC) / (2 L_min)
    radius step     = (R_OC - R_IC) / annuli
    radial nodes    = 12
    azimuthal nodes = 12 pi R_IC / (2^s L_min)
    segments        = 12 pi R_OC / (2^s L_min)
    expansion order = 24

``R_SB`` is the radius of the smallest vertical cylinder about the global
origin that holds every body, ``d`` the panel size, ``h`` the water depth and
``s`` the number of global symmetry planes. ``L_min`` and ``L_max`` are the
shortest and longest wavelengths over first-order and second-order waves.

These values start a convergence study; they do not replace one. The steps are
in ``docs/domains/orcawave/qtf-convergence-procedure.md``.
"""

from __future__ import annotations

import math
from collections.abc import Iterable
from dataclasses import dataclass
from typing import Literal

from .input_schemas import FreeSurfaceQuadratureSpec, FreeSurfaceZoneSpec
from .long_wave_limits import wavenumber

FrequencyTypes = Literal["sum", "difference", "both"]

PANELS_TO_INNER_CIRCLE = 10
RADIAL_NODES = 12
NODES_PER_WAVELENGTH = 6
EXPANSION_ORDER = 24


@dataclass(frozen=True)
class WavelengthRange:
    """Shortest and longest wavelength (m) over first- and second-order waves."""

    shortest: float
    longest: float


def second_order_frequencies(
    frequencies_rad_s: Iterable[float],
    frequency_types: FrequencyTypes,
    *,
    min_frequency: float = 0.0,
    max_frequency: float = math.inf,
) -> list[float]:
    """Return the positive sum and difference frequencies of a run (rad/s).

    Pairs outside ``min_frequency`` to ``max_frequency`` are left out, as the
    QTF period range of the run does. The zero difference (mean drift) has no
    wave and is left out too.

    Raises ValueError for limits that are not ``0 <= min <= max``, and for
    limits that leave out every second-order frequency of the run.
    """
    if frequency_types not in ("sum", "difference", "both"):
        raise ValueError(f"unknown frequency_types {frequency_types!r}")
    if not (0.0 <= min_frequency <= max_frequency and math.isfinite(min_frequency)):
        raise ValueError(
            "frequency limits must satisfy 0 <= min_frequency <= max_frequency, "
            f"got {min_frequency!r} and {max_frequency!r}"
        )
    values = sorted(set(frequencies_rad_s))
    if not all(math.isfinite(w) and w > 0.0 for w in values):
        raise ValueError(f"each wave frequency must be finite and positive: {values}")
    pairs = [(a, b) for i, a in enumerate(values) for b in values[i:]]
    result: set[float] = set()
    if frequency_types in ("sum", "both"):
        result.update(a + b for a, b in pairs)
    if frequency_types in ("difference", "both"):
        result.update(b - a for a, b in pairs if b > a)
    # Include sums/differences rounded one representable step past a limit.
    lower = math.nextafter(min_frequency, -math.inf)
    upper = math.nextafter(max_frequency, math.inf)
    kept = sorted(w for w in result if lower <= w <= upper)
    if result and not kept:
        raise ValueError(
            f"no second-order frequency lies from {min_frequency} to "
            f"{max_frequency} rad/s; the run has {min(result):.4g} to "
            f"{max(result):.4g} rad/s"
        )
    return kept


def wavelength_range(
    frequencies_rad_s: Iterable[float],
    water_depth: float,
    frequency_types: FrequencyTypes,
    *,
    gravity: float = 9.80665,
    min_frequency: float = 0.0,
    max_frequency: float = math.inf,
) -> WavelengthRange:
    """Return the wavelength range from the linear dispersion relation."""
    first = list(frequencies_rad_s)
    if not first:
        raise ValueError("at least one wave frequency is needed")
    waves = first + second_order_frequencies(
        first, frequency_types,
        min_frequency=min_frequency, max_frequency=max_frequency,
    )
    lengths = [2.0 * math.pi / wavenumber(w, water_depth, gravity) for w in waves]
    return WavelengthRange(shortest=min(lengths), longest=max(lengths))


def suggested_free_surface_zone(
    *,
    body_radius: float,
    panel_size: float,
    water_depth: float,
    frequencies_rad_s: Iterable[float],
    frequency_types: FrequencyTypes = "sum",
    symmetry_planes: int = 0,
    gravity: float = 9.80665,
    min_frequency: float = 0.0,
    max_frequency: float = math.inf,
) -> FreeSurfaceZoneSpec:
    """Return the help recipe as a ``FreeSurfaceZoneSpec``.

    Counts are rounded up. When the suggested outer circle lies inside the
    inner circle (shallow water, or coarse panels) no quadrature zone fits, so
    the outer circle is the edge of the panelled zone.

    Args:
        body_radius: Radius about the global origin that holds all bodies (m).
        panel_size: Panel size of the body mesh (m).
        water_depth: Water depth (m); ``math.inf`` for deep water.
        frequencies_rad_s: First-order wave frequencies of the run.
        frequency_types: Second-order frequencies of the run.
        symmetry_planes: Global symmetry planes of the mesh: 0, 1 or 2.
        gravity: Gravitational acceleration (m/s2).
        min_frequency: Lowest second-order frequency of the run (rad/s).
        max_frequency: Highest second-order frequency of the run (rad/s).
    """
    for name, value in (("body_radius", body_radius), ("panel_size", panel_size)):
        if not (math.isfinite(value) and value > 0.0):
            raise ValueError(f"{name} must be finite and positive, got {value!r}")
    if symmetry_planes not in (0, 1, 2):
        raise ValueError(f"symmetry_planes must be 0, 1 or 2, got {symmetry_planes!r}")

    waves = wavelength_range(
        frequencies_rad_s, water_depth, frequency_types, gravity=gravity,
        min_frequency=min_frequency, max_frequency=max_frequency,
    )
    inner = body_radius + PANELS_TO_INNER_CIRCLE * panel_size
    outer = body_radius + min(water_depth, waves.longest)

    def nodes_around(radius: float) -> int:
        circumference = 2.0 * math.pi * radius / 2**symmetry_planes
        # 12 pi R / L is six nodes per wavelength around the circle.
        return math.ceil(NODES_PER_WAVELENGTH * circumference / waves.shortest)

    quadrature = None
    if outer > inner:
        annuli = math.ceil((outer - inner) / (2.0 * waves.shortest))
        quadrature = FreeSurfaceQuadratureSpec(
            number_of_annuli=annuli,
            radius_step=(outer - inner) / annuli,
            radial_nodes=RADIAL_NODES,
            azimuthal_nodes=nodes_around(inner),
        )
    return FreeSurfaceZoneSpec(
        type="auto",
        panel_size=panel_size,
        inner_radius=inner,
        quadrature=quadrature,
        outer_circle_segments=nodes_around(max(outer, inner)),
        expansion_order=EXPANSION_ORDER,
    )
