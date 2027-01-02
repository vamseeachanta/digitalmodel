# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Turret and CALM mooring layouts as solver-neutral case specs (#7303).

Both layouts reuse the leg builds of ``mooring_rope_cases`` (``rope_segment``
and ``chain_segment``, ordered from the anchor to the fairlead) and write the
same case spec as ``composite_spread_case``, so ``mooring_rope_cases.to_orcaflex``
bridges them to the modular generator unchanged.

Legs may be grouped in clusters: ``n_clusters`` cluster centres at
``first_cluster_azimuth_deg + 360 k / n_clusters`` and ``legs_per_cluster``
legs per cluster, spaced ``cluster_spacing_deg`` apart and centred on the
cluster azimuth. One leg per cluster gives a symmetric layout.

``turret_case`` places the leg centre at ``turret_x_m`` on the host x axis
(positive forward in host axes); anchor and fairlead radii are measured from
the turret centre. The host is held at the origin with zero heading. Turret
bearing rotation and host weathervaning are not modelled: the fairleads are
fixed to the host.

``calm_case`` places the leg centre at the origin of a CALM buoy host. The
buoy is written as an OrcaFlex vessel named by the caller; its hydrostatic and
hydrodynamic data, the hawser and the offloading tanker are not established in
this slice and are not written.

Every layout number (radii, turret position, fairlead level, azimuths and
spacing) is a caller input; none is defaulted here. Values in the tests and in
the worked matrix are generic examples, not design values from a source.
Checks: clusters must not overlap (the angular width of a cluster,
``(legs_per_cluster - 1) x cluster_spacing_deg``, must be below the cluster
pitch ``360 / n_clusters``); the rest are those of the spread writer (fairlead
above the seabed and inside the anchor radius, leg longer than the straight
anchor-to-fairlead distance). Catenary shape and pretension are not checked.
"""

from __future__ import annotations

import itertools
from typing import Any

import numpy as np

from digitalmodel.common import validate
from digitalmodel.data_systems import mooring_rope_cases as rope
from digitalmodel.parametrics.case_spec import _case_id

__all__ = ["cluster_azimuths", "turret_case", "calm_case", "expand_layout_matrix",
           "to_orcaflex"]

to_orcaflex = rope.to_orcaflex


def _count(name: str, value: Any) -> int:
    validate.positive(name, value)
    if not isinstance(value, (int, np.integer)):
        raise ValueError(f"{name} must be a positive integer, got {value!r}")
    return int(value)


def cluster_azimuths(*, n_clusters: int, legs_per_cluster: int,
                     first_cluster_azimuth_deg: float,
                     cluster_spacing_deg: float = 0.0) -> list[float]:
    """Leg azimuths (deg, in [0, 360)) of a clustered radial layout.

    Cluster k is centred at ``first_cluster_azimuth_deg + 360 k / n_clusters``;
    its legs are ``cluster_spacing_deg`` apart and centred on that azimuth.
    ``cluster_spacing_deg`` must be positive when a cluster has more than one
    leg, and the cluster width must be below the cluster pitch.
    """
    n_c = _count("n_clusters", n_clusters)
    m = _count("legs_per_cluster", legs_per_cluster)
    az0 = validate.finite("first_cluster_azimuth_deg", first_cluster_azimuth_deg)
    spacing = validate.non_negative("cluster_spacing_deg", cluster_spacing_deg)
    if m > 1 and spacing == 0.0:
        raise ValueError("cluster_spacing_deg must be positive for more than one leg "
                         "per cluster")
    pitch = 360.0 / n_c
    width = (m - 1) * spacing
    if n_c > 1 and width >= pitch:
        raise ValueError(f"cluster width {width:g} deg is not below the cluster pitch "
                         f"{pitch:g} deg: clusters overlap")
    if n_c == 1 and width >= 360.0:
        raise ValueError(f"cluster width {width:g} deg is not below 360 deg")
    out = []
    for k in range(n_c):
        centre = az0 + pitch * k
        for j in range(m):
            az = (centre + (j - (m - 1) / 2.0) * spacing) % 360.0
            out.append(0.0 if az == 360.0 else az + 0.0)
    return out


def _layout_case(kind: str, segments: list[dict[str, Any]], *, water_depth_m: float,
                 n_clusters: int, legs_per_cluster: int, first_cluster_azimuth_deg: float,
                 cluster_spacing_deg: float, anchor_radius_m: float,
                 fairlead_radius_m: float, fairlead_z_m: float, host_name: str,
                 centre_xy_m: tuple[float, float], leg_name: str | None,
                 case_id: str | None, extra: dict[str, Any]) -> dict[str, Any]:
    segments = list(segments)
    if not segments:
        raise ValueError("a leg needs at least one segment")
    for segment in segments:
        if not isinstance(segment, dict):
            raise TypeError("segments must be rope_segment or chain_segment dicts")
        if segment["segment_type"] == "chain":
            for field in ("nominal_diameter_mm", "breaking_load_kn", "axial_stiffness_kn",
                          "mass_in_air_kg_per_m"):
                validate.positive(field, segment["properties"].get(field))
    if case_id is not None and (not isinstance(case_id, str) or not case_id.strip()):
        raise ValueError(f"case_id must be non-empty text, got {case_id!r}")
    azimuths = cluster_azimuths(n_clusters=n_clusters, legs_per_cluster=legs_per_cluster,
                                first_cluster_azimuth_deg=first_cluster_azimuth_deg,
                                cluster_spacing_deg=cluster_spacing_deg)
    n_c, m = int(n_clusters), int(legs_per_cluster)
    depth = validate.positive("water_depth_m", water_depth_m)
    name = leg_name or "_".join(rope._segment_label(seg) for seg in segments)
    statement = {"turret": f"generic {kind} layout, {n_c} x {m} legs about a turret at "
                           f"x = {centre_xy_m[0]:g} m",
                 "calm": f"generic {kind.upper()} buoy layout, {n_c} x {m} legs"}[kind]
    component = {"layout": kind, "cluster": None,
                 "materials": [seg["material"] for seg in segments],
                 "families": [seg["properties"]["family"] for seg in segments],
                 "leg_length_m": sum(seg["length_m"] for seg in segments),
                 "mass_notes": [seg["mass_note"] for seg in segments], **extra}
    case = rope._spread(
        segments, water_depth_m=depth, n_legs=len(azimuths), first_azimuth_deg=0.0,
        anchor_radius_m=anchor_radius_m, fairlead_radius_m=fairlead_radius_m,
        fairlead_z_m=fairlead_z_m, vessel_name=host_name,
        case_id=case_id or f"{kind}{n_c}x{m}-{name}-wd{depth:g}", check_length=True,
        component=component, azimuths_deg=azimuths, centre_xy_m=centre_xy_m,
        layout_statement=statement)
    for i, comp in enumerate(case["components"]):
        comp["cluster"] = i // m + 1
    return case


def turret_case(segments: list[dict[str, Any]], *, water_depth_m: float, turret_x_m: float,
                n_clusters: int, legs_per_cluster: int, first_cluster_azimuth_deg: float,
                anchor_radius_m: float, fairlead_radius_m: float, fairlead_z_m: float,
                cluster_spacing_deg: float = 0.0, vessel_name: str = "Host",
                leg_name: str | None = None, case_id: str | None = None) -> dict[str, Any]:
    """Write a turret mooring: clustered radial legs about a turret on the host x axis.

    ``turret_x_m`` is the turret centre in host axes (finite; a value of zero
    puts it at the host origin). ``fairlead_radius_m`` is the fairlead (chain
    table) radius about the turret centre and ``anchor_radius_m`` the anchor
    radius about the same centre. Other arguments are as in ``cluster_azimuths``
    and ``mooring_rope_cases.composite_spread_case``.
    """
    x_t = validate.finite("turret_x_m", turret_x_m)
    return _layout_case("turret", segments, water_depth_m=water_depth_m,
                        n_clusters=n_clusters, legs_per_cluster=legs_per_cluster,
                        first_cluster_azimuth_deg=first_cluster_azimuth_deg,
                        cluster_spacing_deg=cluster_spacing_deg,
                        anchor_radius_m=anchor_radius_m, fairlead_radius_m=fairlead_radius_m,
                        fairlead_z_m=fairlead_z_m, host_name=vessel_name,
                        centre_xy_m=(x_t, 0.0), leg_name=leg_name, case_id=case_id,
                        extra={"turret_position_m": [x_t, 0.0],
                               "turret_rotation": "not modelled: fairleads fixed to the host"})


def calm_case(segments: list[dict[str, Any]], *, water_depth_m: float, n_clusters: int,
              legs_per_cluster: int, first_cluster_azimuth_deg: float,
              anchor_radius_m: float, fairlead_radius_m: float, fairlead_z_m: float,
              cluster_spacing_deg: float = 0.0, buoy_name: str = "CALM buoy",
              leg_name: str | None = None, case_id: str | None = None) -> dict[str, Any]:
    """Write a CALM buoy mooring: radial legs about the buoy centre.

    ``fairlead_radius_m`` is the fairlead radius on the buoy skirt and
    ``fairlead_z_m`` its level in buoy axes. The buoy is the host of the case
    spec (an OrcaFlex vessel); buoy hydrostatics and hydrodynamics, the hawser
    and the tanker are recorded as not established.
    """
    return _layout_case("calm", segments, water_depth_m=water_depth_m,
                        n_clusters=n_clusters, legs_per_cluster=legs_per_cluster,
                        first_cluster_azimuth_deg=first_cluster_azimuth_deg,
                        cluster_spacing_deg=cluster_spacing_deg,
                        anchor_radius_m=anchor_radius_m, fairlead_radius_m=fairlead_radius_m,
                        fairlead_z_m=fairlead_z_m, host_name=buoy_name,
                        centre_xy_m=(0.0, 0.0), leg_name=leg_name, case_id=case_id,
                        extra={"buoy_model": ("not established: buoy hydrostatics, "
                                              "hydrodynamics, hawser and tanker are "
                                              "not written")})


_LAYOUTS = {"turret": turret_case, "calm": calm_case}


def expand_layout_matrix(layout: str, *, legs: dict[str, list[dict[str, Any]]],
                         water_depths_m: list[float],
                         sea_states: list[dict[str, Any]] | None = None,
                         **arguments: Any) -> list[dict[str, Any]]:
    """Every combination of water depth, leg build and sea state, in that order.

    ``layout`` is ``"turret"`` or ``"calm"``; ``arguments`` are the layout
    arguments of that function. Sea states follow
    ``mooring_rope_cases.expand_composite_matrix`` (None gives static cases).
    """
    if layout not in _LAYOUTS:
        raise ValueError(f"layout must be one of {sorted(_LAYOUTS)}, got {layout!r}")
    if not isinstance(legs, dict) or not legs or not water_depths_m:
        raise ValueError("legs and water_depths_m must not be empty")
    if any(not isinstance(name, str) or not name.strip() for name in legs):
        raise ValueError("leg names must be nonempty text")
    waves = [rope._composite_wave(w) if w is not None else None
             for w in rope._waves(sea_states)]
    cases = []
    for depth, name, wave in itertools.product(water_depths_m, legs, waves):
        case = _LAYOUTS[layout](legs[name], water_depth_m=depth, leg_name=name, **arguments)
        rope._with_wave(case, wave)
        if wave is not None:
            case["case_id"] = _case_id(case["case_id"], wave)
        cases.append(case)
    if len({c["case_id"] for c in cases}) != len(cases):
        raise ValueError("repeated inputs give duplicate cases")
    return cases
