"""NREL 5 MW / OC3-Hywind spar spec for the OrcaFlex generator.

Uses the builder of the IEA 15 MW and OC4 cases (``iea15_orcaflex_spec.build_spec``)
with the OC3 names, mass properties and mooring geometry. Sources are listed in
``docs/domains/orcaflex/wind/fowt-oc3-hywind/``: ``basis.yml`` (environment and
mooring line properties), ``system.yml`` (mass properties, centre of buoyancy,
fairleads and anchors; written by ``scripts/fowt/extract_oc3_system_data.py``)
and ``generator_data.yml`` (WAMIT and HydroDyn values; written by
``scripts/fowt/extract_oc3_generator_data.py``). All are read from OpenFAST/r-test
case 5MW_OC3Spar_DLL_WTurb_WavesIrr at commit dd5feaaa. Jonkman (2010,
NREL/TP-500-47535, section 5) distinguishes line stiffness from the yaw spring.

HydroDyn ``AddBLin`` is diagonal and is written as the hull's other linear
damping. HydroDyn ``AddCLin`` holds one entry, the yaw spring that stands in for
the delta connection of the lines; the hull spec has no added-stiffness field,
so the spring is not modelled and its value is stated in the source note.
HydroDyn member strip-theory drag is written as diagonal other quadratic
damping (``member_quadratic_damping``); the source note states its departures.
"""

from __future__ import annotations

import copy
import math
from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common import validate
from digitalmodel.floating_wind.iea15_orcaflex_spec import ROOT, _finite, build_spec

FOLDER = ROOT / "docs" / "domains" / "orcaflex" / "wind" / "fowt-oc3-hywind"
YAW = 5

OC3_DESIGN: dict[str, Any] = {
    "hull_name": "OC3-Hywind",
    "line_type_name": "Line equivalent 90mm",
    # MAP LINE DICTIONARY (line 4): Ca 0.6, Cdn -1.0, Cdt 0.05. MAP is a
    # quasi-static line model, so these did not act in the source case. Cdn
    # -1.0 is not a physical coefficient: normal drag is not established and
    # is written as 0. Axial added mass is not given and is written as 0.
    "mooring_coefficients": {"normal_drag": 0.0, "axial_drag": 0.05,
                             "normal_added_mass": 0.6, "axial_added_mass": 0.0},
    "description": "NREL 5 MW reference turbine on the OC3-Hywind spar; rigid floating "
                   "wind model",
    "source_note": (
        "basis.yml, system.yml and generator_data.yml (OpenFAST r-test at {commit}, case "
        "5MW_OC3Spar_DLL_WTurb_WavesIrr). Hull mass properties are whole-system values "
        "(rigid representation) aggregated from the ElastoDyn platform, tower, nacelle "
        "and rotor inputs; mooring "
        "line mass is excluded. Finite-period radiation uses assumed symmetry for both A and B "
        "(22 = 11, 44 = 55, 24 = -15). The generator separately mirrors the upper triangle. Mooring "
        "coefficients are the MAP line dictionary values Ca 0.6 and Cdt 0.05, which a "
        "quasi-static MAP case does not apply; normal drag is not established (MAP Cdn "
        "-1.0) and is written as 0; axial added mass is not given and is written as 0; "
        "statics are unaffected, dynamics are. The MAP input models one homogeneous line per azimuth; the delta "
        "connection is not modelled. HydroDyn AddBLin is written as other linear damping. "
        "The additional HydroDyn AddCLin yaw spring, {yaw_spring:.6g} N m/rad, is not "
        "modelled because the hull spec has no added-stiffness field. The three mooring "
        "lines still provide yaw stiffness. Without the spring, the model underestimates "
        "yaw stiffness and does not reproduce the reference yaw period "
        "(NREL/TP-500-47535, section 5). Spar.3 is extracted at 100 periods and seven "
        "headings. This builder omits first-order wave loads. "
        "HydroDyn member strip-theory drag (SimplCd on the vertical members below still "
        "water) is written as diagonal other quadratic damping about the hull origin at "
        "still water level: surge and sway 0.5 rho Cd integral of D dz, roll and pitch "
        "0.5 rho Cd integral of D |z|^3 dz, heave and yaw 0 (SimplAxCd 0, no tangential "
        "drag). Departure: it acts on the hull velocity alone, so drag from wave and "
        "current kinematics and the surge-pitch coupling of the drag are not represented. "
        "No minimum breaking load is given in the model files."
    ),
}


def load_sources(folder: Path = FOLDER) -> tuple[dict, dict]:
    """Return ``(basis, data)`` in the layout ``build_spec`` reads.

    ``basis`` is ``basis.yml`` with the ``system.yml`` blocks merged in: the
    ``system`` block, ``published.center_of_buoyancy``, ``mooring.fairleads``,
    ``mooring.anchors`` and ``geometry.hull_length``. A breaking load recorded
    as not established becomes ``None``.
    """
    basis = yaml.safe_load((folder / "basis.yml").read_text(encoding="utf-8"))
    system = yaml.safe_load((folder / "system.yml").read_text(encoding="utf-8"))
    data = yaml.safe_load((folder / "generator_data.yml").read_text(encoding="utf-8"))
    merged = copy.deepcopy(basis)
    merged["system"] = system["system"]
    merged["published"]["center_of_buoyancy"] = system["center_of_buoyancy"]
    merged["mooring"]["fairleads"] = system["fairleads"]
    merged["mooring"]["anchors"] = system["anchors"]
    merged["geometry"] = {"hull_length": system["hull_length"]}
    # basis.yml records the breaking load as not established (value null);
    # the builder takes None for an unpublished value.
    if merged["mooring"]["minimum_breaking_load"]["value"] is None:
        merged["mooring"]["minimum_breaking_load"] = None
    return merged, data


def _hydro_value(data: dict, field: str) -> Any:
    try:
        return data["hydrodynamics"][field]["value"]
    except (KeyError, TypeError) as exc:
        raise ValueError(f"missing hydrodynamics value for {field}") from exc


def _linear_terms(data: dict) -> tuple[list[float], float]:
    """Diagonal AddBLin (kN units) and the AddCLin yaw spring (N m/rad).

    Refuses off-diagonal damping and any stiffness entry other than yaw, which
    the spec could not carry.
    """
    damping = _hydro_value(data, "additional_linear_damping")
    stiffness = _hydro_value(data, "additional_linear_stiffness")
    for name, matrix in (("AddBLin", damping), ("AddCLin", stiffness)):
        if not isinstance(matrix, (list, tuple)) or len(matrix) != 6 or any(
            not isinstance(row, (list, tuple)) or len(row) != 6 for row in matrix
        ):
            raise ValueError(f"{name} must be a 6 by 6 matrix")
    diagonal = []
    for i in range(6):
        for j in range(6):
            b = _finite(damping[i][j], f"AddBLin[{i + 1},{j + 1}]", lower=0.0 if i == j else None)
            c = _finite(stiffness[i][j], f"AddCLin[{i + 1},{j + 1}]")
            if i != j and b != 0.0:
                raise ValueError("off-diagonal AddBLin cannot be written as other damping")
            if (i, j) != (YAW, YAW) and c != 0.0:
                raise ValueError("AddCLin entries other than yaw are not handled")
            if i == j:
                if b and b / 1000.0 == 0.0:
                    raise ValueError(f"AddBLin[{i + 1},{j + 1}] underflows in kN units")
                diagonal.append(b / 1000.0)
    return diagonal, float(stiffness[YAW][YAW])


def _column_integrals(z1: float, d1: float, z2: float, d2: float) -> tuple[float, float]:
    """``integral D dz`` and ``integral D |z|^3 dz`` below ``z = 0`` for a member
    whose diameter varies linearly from ``d1`` at ``z1`` to ``d2`` at ``z2``."""
    if z2 < z1:
        z1, d1, z2, d2 = z2, d2, z1, d1
    top = min(z2, 0.0)
    if top <= z1:
        return 0.0, 0.0
    slope = (d2 - d1) / (z2 - z1)
    d_top = d1 + slope * (top - z1)
    # s = -z, D(s) = a + b s; integral (a + b s) s^n ds over [-top, -z1]
    b = -slope
    a = d_top - b * (-top)
    lo, hi = -top, -z1

    def moment(n: int) -> float:
        return a * (hi ** (n + 1) - lo ** (n + 1)) / (n + 1) + b * (hi ** (n + 2) - lo ** (n + 2)) / (n + 2)

    return moment(0), moment(3)


def _member_rows(data: dict, field: str, width: int):
    rows = _hydro_value(data, field)
    if not isinstance(rows, (list, tuple)) or not rows:
        raise ValueError(f"{field} must contain member data")
    seen = set()
    for row in rows:
        if not isinstance(row, (list, tuple)) or len(row) < width:
            raise ValueError(f"incomplete row in {field}")
        ids = row[:5] if field == "members" else row[:1]
        if any(type(i) is not int or i <= 0 for i in ids) or row[0] in seen:
            raise ValueError(f"invalid or duplicate identifier in {field}")
        seen.add(row[0])
        yield row


def vertical_member_segments(
    data: dict,
    water_density_te_m3: float,
    *,
    axial_drag: str = "refuse",
    marine_growth_depths: int | None = None,
) -> tuple[float, list[tuple[float, float, float, float]]]:
    """``(0.5 rho Cd, [(z1, d1, z2, d2), ...])`` for the HydroDyn members.

    The checks of :func:`member_quadratic_damping`: each member is vertical on
    the hull axis, with a positive diameter at each joint; ``axial_drag`` and
    ``marine_growth_depths`` are read as described there. ``k`` is in
    te/m^3, so ``k D v^2`` with D in m and v in m/s is kN per metre.
    """
    if axial_drag not in ("refuse", "omit", "include"):
        raise ValueError(
            f"axial_drag must be 'refuse', 'omit' or 'include', got {axial_drag!r}")
    rho = _finite(water_density_te_m3, "water_density_te_m3", lower=0.0, strict=True)
    if marine_growth_depths is not None and (
        type(marine_growth_depths) is not int or marine_growth_depths < 0
    ):
        raise ValueError("marine_growth_depths must be a non-negative integer or None")
    coeff = _hydro_value(data, "member_simple_coefficients")
    if not isinstance(coeff, dict):
        raise ValueError("member_simple_coefficients must be a mapping")
    try:
        axial = validate.non_negative("SimplAxCd", coeff.get("SimplAxCd"))
    except TypeError as exc:  # callers of this module catch ValueError
        raise ValueError(str(exc)) from exc
    growth = _finite(coeff.get("SimplCdMG"), "SimplCdMG", lower=0.0)
    if (axial and axial_drag == "refuse") or (growth and marine_growth_depths != 0):
        raise ValueError("axial or marine-growth member drag is not handled")
    cd = _finite(coeff.get("SimplCd"), "SimplCd", lower=0.0)
    joints = {}
    for row in _member_rows(data, "member_joints", 4):
        joints[row[0]] = tuple(_finite(c, f"member joint {row[0]} {axis}")
                               for axis, c in zip("xyz", row[1:4]))
    props = {row[0]: _finite(row[1], f"member property set {row[0]} diameter", lower=0.0, strict=True)
             for row in _member_rows(data, "member_property_sets", 2)}
    segments = []
    for row in _member_rows(data, "members", 5):
        try:
            (x1, y1, z1), (x2, y2, z2) = joints[row[1]], joints[row[2]]
            d1, d2 = props[row[3]], props[row[4]]
        except KeyError as exc:
            raise ValueError(f"member {row[0]} references an unknown joint or property set") from exc
        if z1 == z2:
            raise ValueError(f"member {row[0]} has zero vertical span")
        if (x1, y1, x2, y2) != (0.0, 0.0, 0.0, 0.0):
            raise ValueError(f"member {row[0]} is not on the vertical hull axis; not handled")
        segments.append((z1, d1, z2, d2))
    k = 0.5 * rho * cd
    if cd > 0 and k == 0:
        raise ValueError("member damping underflow")
    return k, segments


def member_quadratic_damping(
    data: dict,
    water_density_te_m3: float,
    *,
    axial_drag: str = "refuse",
    marine_growth_depths: int | None = None,
) -> list[float]:
    """Diagonal quadratic damping (kN/(m/s)^2, kN.m/(rad/s)^2) from the HydroDyn members.

    OpenFAST v4.1.0, Morison.f90 lines 3940 and 4300, with radius D/2.
    Strip-theory drag ``0.5 rho Cd D |v| v`` per unit length on each submerged
    vertical member, with the hull moving in calm water about its origin at
    still water level: surge and sway ``0.5 rho Cd int D dz``, roll and pitch
    ``0.5 rho Cd int D |z|^3 dz``. Heave and yaw are 0. Refuses inclined or
    off-axis members, and by default non-zero axial drag and marine-growth drag,
    which this form does not carry.

    ``axial_drag="omit"`` accepts a non-zero ``SimplAxCd`` and leaves it out
    (heave stays 0); the caller states that departure. ``axial_drag="include"``
    writes heave from :func:`member_axial_quadratic_damping`. ``marine_growth_depths=0``
    states that the source HydroDyn file lists no marine-growth depths
    (``NMGDepths 0``), so the ``SimplCdMG`` coefficient is unused.
    Water density and diameters must be positive, SimplCd non-negative,
    and these values and all joint coordinates finite.

    The relative-velocity load with the surge-pitch coupling that this
    diagonal form leaves out is
    :func:`digitalmodel.floating_wind.member_relative_drag.member_relative_drag_load`.
    """
    k, segments = vertical_member_segments(
        data, water_density_te_m3, axial_drag=axial_drag,
        marine_growth_depths=marine_growth_depths)
    area = inertia = 0.0
    for z1, d1, z2, d2 in segments:
        try:
            da, di = _column_integrals(z1, d1, z2, d2)
        except OverflowError as exc:
            raise ValueError("member damping integral overflow") from exc
        area += da
        inertia += di
    surge, pitch = k * area, k * inertia
    if not all(math.isfinite(b) and b >= 0 for b in (surge, pitch)):
        raise ValueError("member damping must be finite and non-negative")
    if k > 0 and area > 0 and (surge == 0 or pitch == 0):
        raise ValueError("member damping underflow")
    heave = 0.0
    if axial_drag == "include":
        heave = member_axial_quadratic_damping(
            data, water_density_te_m3, marine_growth_depths=marine_growth_depths)
    return [surge, surge, heave, pitch, pitch, 0.0]


def member_axial_quadratic_damping(
    data: dict,
    water_density_te_m3: float,
    *,
    marine_growth_depths: int | None = None,
) -> float:
    """Heave quadratic damping (kN/(m/s)^2) from the HydroDyn member axial drag.

    OpenFAST v4.1.0, Morison.f90 lines 3941 and 4301: the axial part of the
    distributed drag is ``0.5 AxCd rho pi R |dR/dl| |w| w`` per unit length,
    ``w`` the relative velocity along the member. It acts only where the
    radius changes. For the vertical on-axis members of
    :func:`vertical_member_segments`, with ``R = D/2`` linear in ``z``,
    ``int R |dR/dz| dz = |R_top^2 - R_bottom^2| / 2`` below still water
    (``z = 0``), so ``B33 = SimplAxCd rho pi sum |D_top^2 - D_bottom^2| / 16``.
    The hull moves in heave in calm water; roll, pitch and yaw moments of this
    term are 0 for members on the hull axis.

    Not read: end-plate drag at the joints (joint ``AxCd`` of the HydroDyn
    axial coefficient table, not held in ``generator_data.yml``) and
    marine-growth coefficients (``marine_growth_depths`` has the meaning of
    :func:`member_quadratic_damping`). Accepted: ``water_density_te_m3`` real,
    finite, > 0; ``SimplAxCd`` real, finite, >= 0 (NumPy numbers accepted;
    booleans, None, text and complex values refused); member geometry as
    :func:`vertical_member_segments`.
    """
    _, segments = vertical_member_segments(
        data, water_density_te_m3, axial_drag="omit",
        marine_growth_depths=marine_growth_depths)
    # Both inputs were checked by vertical_member_segments (ValueError on refusal).
    rho = validate.positive("water_density_te_m3", water_density_te_m3)
    axcd = validate.non_negative(
        "SimplAxCd", _hydro_value(data, "member_simple_coefficients")["SimplAxCd"])
    total = 0.0
    for z1, d1, z2, d2 in segments:
        if z2 < z1:
            z1, d1, z2, d2 = z2, d2, z1, d1
        top = min(z2, 0.0)
        if top <= z1:
            continue
        d_top = d1 + (d2 - d1) * (top - z1) / (z2 - z1)
        total += abs(d_top * d_top - d1 * d1)
    heave = axcd * rho * math.pi * total / 16.0
    if not math.isfinite(heave):
        raise ValueError("member axial damping overflow")
    return heave


def build_oc3_spec(basis: dict, data: dict, **kwargs) -> dict:
    mooring = basis["mooring"]
    count = mooring["line_count"]["value"]
    for endpoints in ("fairleads", "anchors"):
        if count != 3 or len(mooring[endpoints]["value"]) != count:
            raise ValueError(f"OC3 requires three lines and three {endpoints}")
    damping, yaw_spring = _linear_terms(data)
    design = dict(OC3_DESIGN, hull_length=basis["geometry"]["hull_length"]["value"])
    design["source_note"] = design["source_note"].replace(
        "{yaw_spring:.6g}", f"{yaw_spring:.6g}")
    kwargs.setdefault("name", "oc3_hywind_lc0_statics")
    spec = build_spec(basis, data, design=design, **kwargs)
    spec["fowt"]["hull"]["other_linear_damping"] = damping
    hull = spec["fowt"]["hull"]
    drag = member_quadratic_damping(data, spec["environment"]["water"]["density"])
    hull["other_quadratic_damping"] = [a + b for a, b in zip(hull["other_quadratic_damping"], drag)]
    return spec
