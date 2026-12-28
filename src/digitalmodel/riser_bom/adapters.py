# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Adapt analytical lazy-wave configurations or solved lengths to BOM quantities."""

from __future__ import annotations

from dataclasses import fields, replace
from decimal import Decimal, localcontext
from fractions import Fraction
from math import isclose, isfinite
from typing import TYPE_CHECKING, Protocol

from digitalmodel.citations import Citation

from .costing import Configuration, arithmetic_precision, number

if TYPE_CHECKING:
    from digitalmodel.marine_ops.marine_analysis.catenary.lazy_wave import (
        LazyWaveConfiguration,
    )


class LazyWaveLength(Protocol):
    """Length interface of the analytical LazyWaveResults object."""

    total_arc_length: float


def _precise_length(wave: LazyWaveConfiguration) -> Decimal:
    """Resolve a joint boundary from decimal geometry, before float rounding."""
    from sympy import Rational, pi, sin, sqrt

    angle = Rational(str(wave.hangoff_angle)) * pi / 180
    sag = Rational(str(wave.sag_bend_elevation))
    hog = Rational(str(wave.hog_bend_above_seabed))
    drop = Rational(str(wave.vertical_distance)) - sag
    radius = drop * sin(angle) / (1 - sin(angle))
    # On each side of the hog, the two spans divide in proportion
    # to their radii. Their lengths therefore add as one catenary.
    ratio = Rational(str(wave.weight_without_buoyancy)) / -Rational(str(wave.weight_with_buoyancy))
    combined = radius * (1 + ratio)
    length = sqrt(drop * (2 * radius + drop))
    length += sum(sqrt(d * (2 * combined + d)) for d in (hog - sag, hog))
    return Decimal(str(length.evalf(60)))


def configuration_from_lazy_wave(
    result: LazyWaveLength | LazyWaveConfiguration,
    *,
    grounded_length_m: object,
    joint_length_m: object,
    coated_length_m: object,
    buoyancy_module_count: object,
    ancillary_count: object,
    installation_days: object,
    citation: Citation,
) -> Configuration:
    """Map lazy-wave geometry plus supplied grounded length to an installed BOM.

    A LazyWaveConfiguration is solved with the existing analytical calculation;
    solved length inputs are used directly, without importing the marine package.
    Module count, coating scope and installation duration remain required inputs;
    static geometry alone cannot establish them. The citation shall identify the
    quantity schedule supporting these supplied inputs and the solved length.

    Configuration hog bends shall lie strictly below mean sea level. Heights in
    metres use the solver's hang-off-to-seabed span plus hang-off depth below MSL.
    This check does not qualify structural behavior, dynamic clearance or a hog
    at or above hang-off. Solved lengths carry no geometry checks here.
    """
    wave = None
    if not hasattr(result, "total_arc_length"):
        import numpy as np

        from digitalmodel.marine_ops.marine_analysis.catenary.lazy_wave import (
            LazyWaveConfiguration,
            LazyWaveSolver,
        )

        if not isinstance(result, LazyWaveConfiguration):
            raise TypeError(
                "result must provide total_arc_length or be a LazyWaveConfiguration"
            )
        for field in fields(result):
            if isinstance(getattr(result, field.name), (bool, np.bool_)):
                raise ValueError(f"{field.name} cannot be boolean")
        depth = number(result.vertical_distance, "vertical_distance", positive=True)
        hangoff = number(result.hangoff_below_msl, "hangoff_below_msl")
        hog = number(
            result.hog_bend_above_seabed, "hog_bend_above_seabed", positive=True
        )
        if any(
            not isfinite(float(value)) or (value != 0 and float(value) == 0)
            for value in (depth, hangoff, hog)
        ):
            raise ValueError(
                "vertical_distance, hangoff_below_msl and hog_bend_above_seabed "
                "must be representable as finite solver inputs"
            )
        # Compare the shortest decimal forms of supplied values without rounding.
        if Fraction(hog) >= Fraction(depth) + Fraction(hangoff):
            raise ValueError(
                "hog_bend_above_seabed must be less than vertical_distance + "
                "hangoff_below_msl (mean sea level)"
            )
        wave = replace(result)
        result = LazyWaveSolver().solve(wave)
    suspended = number(result.total_arc_length, "total_arc_length", positive=True)
    grounded = number(grounded_length_m, "grounded_length_m")
    if wave is not None:
        joint = number(joint_length_m, "joint_length_m", positive=True)
        count = (Fraction(suspended) + Fraction(grounded)) / Fraction(joint)
        if isclose(count, round(count), rel_tol=1e-12):
            suspended = _precise_length(wave)
    with localcontext() as context:
        context.prec = arithmetic_precision([suspended, grounded])
        installed = suspended + grounded
    return Configuration(
        riser_length_m=installed,
        joint_length_m=joint_length_m,
        coated_length_m=coated_length_m,
        buoyancy_module_count=buoyancy_module_count,
        ancillary_count=ancillary_count,
        installation_days=installation_days,
        citation=citation,
    )
