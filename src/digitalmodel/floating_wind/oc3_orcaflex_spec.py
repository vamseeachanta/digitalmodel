"""NREL 5 MW / OC3-Hywind spar spec for the OrcaFlex generator.

Uses the builder of the IEA 15 MW and OC4 cases (``iea15_orcaflex_spec.build_spec``)
with the OC3 names, mass properties and mooring geometry. Sources are listed in
``docs/domains/orcaflex/wind/fowt-oc3-hywind/``: ``basis.yml`` (environment and
mooring line properties), ``system.yml`` (mass properties, centre of buoyancy,
fairleads and anchors; written by ``scripts/fowt/extract_oc3_system_data.py``)
and ``generator_data.yml`` (WAMIT and HydroDyn values; written by
``scripts/fowt/extract_oc3_generator_data.py``). All are read from OpenFAST/r-test
case 5MW_OC3Spar_DLL_WTurb_WavesIrr at commit dd5feaaa; the definition report
(Jonkman 2010, NREL/TP-500-47535) was not read.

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

from digitalmodel.floating_wind.iea15_orcaflex_spec import ROOT, build_spec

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
        "5MW_OC3Spar_DLL_WTurb_WavesIrr; the definition report NREL/TP-500-47535 was not "
        "read). Hull mass properties are whole-system values (rigid representation) "
        "aggregated from the ElastoDyn platform, tower, nacelle and rotor inputs; mooring "
        "line mass is excluded. Radiation matrices are held as in the source; the generator "
        "emits the upper triangle mirrored (WAMIT importer symmetry policy). Mooring "
        "coefficients are the MAP line dictionary values Ca 0.6 and Cdt 0.05, which a "
        "quasi-static MAP case does not apply; normal drag is not established (MAP Cdn "
        "-1.0) and is written as 0; axial added mass is not given and is written as 0; "
        "statics are unaffected, dynamics are. The MAP input models one homogeneous line per azimuth; the delta "
        "connection is not modelled. HydroDyn AddBLin is written as other linear damping. "
        "Departure: the HydroDyn AddCLin yaw spring, {yaw_spring:.6g} N m/rad, is not "
        "modelled (the hull spec has no added-stiffness field), so yaw stiffness and the "
        "yaw period are not represented. Wave excitation (Spar.3) is not extracted. "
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


def _finite(value: Any, name: str, *, lower: float | None = None, strict: bool = False) -> float:
    """Return ``value`` as a float; refuse booleans, non-numbers and non-finite values,
    and values below ``lower`` (or equal to it when ``strict``)."""
    bound = "" if lower is None else f" {'>' if strict else '>='} {lower:g}"
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number{bound}; got {value!r}")
    if lower is not None and (value <= lower if strict else value < lower):
        raise ValueError(f"{name} must be a finite number{bound}; got {value!r}")
    return float(value)


def _linear_terms(data: dict) -> tuple[list[float], float]:
    """Diagonal AddBLin (kN units) and the AddCLin yaw spring (N m/rad).

    Refuses off-diagonal damping and any stiffness entry other than yaw, which
    the spec could not carry.
    """
    hydro = data["hydrodynamics"]
    damping = hydro["additional_linear_damping"]["value"]
    stiffness = hydro["additional_linear_stiffness"]["value"]
    for i in range(6):
        for j in range(6):
            if i != j and damping[i][j] != 0.0:
                raise ValueError("off-diagonal AddBLin cannot be written as other damping")
            if (i, j) != (YAW, YAW) and stiffness[i][j] != 0.0:
                raise ValueError("AddCLin entries other than yaw are not handled")
    diagonal = [_finite(damping[i][i], f"AddBLin[{i + 1},{i + 1}]", lower=0.0) for i in range(6)]
    yaw_spring = _finite(stiffness[YAW][YAW], f"AddCLin[{YAW + 1},{YAW + 1}]")
    return [b / 1000.0 for b in diagonal], yaw_spring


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


def member_quadratic_damping(data: dict, water_density_te_m3: float) -> list[float]:
    """Diagonal quadratic damping (kN/(m/s)^2, kN.m/(rad/s)^2) from the HydroDyn members.

    Strip-theory drag ``0.5 rho Cd D |v| v`` per unit length on each submerged
    vertical member, with the hull moving in calm water about its origin at
    still water level: surge and sway ``0.5 rho Cd int D dz``, roll and pitch
    ``0.5 rho Cd int D |z|^3 dz``. Heave and yaw are 0. Refuses inclined or
    off-axis members, non-zero axial drag and marine-growth drag, which this
    form does not carry. Refuses a water density that is not a finite number > 0,
    a ``SimplCd`` that is not a finite number >= 0, a member diameter that is not
    a finite number > 0 and a joint coordinate that is not finite.
    """
    rho = _finite(water_density_te_m3, "water_density_te_m3", lower=0.0, strict=True)
    hydro = data["hydrodynamics"]
    coeff = hydro["member_simple_coefficients"]["value"]
    if coeff["SimplAxCd"] != 0.0 or coeff["SimplCdMG"] != 0.0:
        raise ValueError("axial or marine-growth member drag is not handled")
    cd = _finite(coeff["SimplCd"], "SimplCd", lower=0.0)
    joints = {}
    for row in hydro["member_joints"]["value"]:
        xyz = row[1:4]
        if any(isinstance(c, bool) or not isinstance(c, (int, float)) or not math.isfinite(c)
               for c in xyz):
            raise ValueError(f"member joint {row[0]} coordinates must be finite numbers; got {xyz!r}")
        joints[row[0]] = xyz
    props = {row[0]: _finite(row[1], f"member property set {row[0]} diameter", lower=0.0, strict=True)
             for row in hydro["member_property_sets"]["value"]}
    area = inertia = 0.0
    for row in hydro["members"]["value"]:
        (x1, y1, z1), (x2, y2, z2) = joints[row[1]], joints[row[2]]
        if (x1, y1, x2, y2) != (0.0, 0.0, 0.0, 0.0):
            raise ValueError(f"member {row[0]} is not on the vertical hull axis; not handled")
        da, di = _column_integrals(z1, props[row[3]], z2, props[row[4]])
        area += da
        inertia += di
    k = 0.5 * rho * cd
    return [k * area, k * area, 0.0, k * inertia, k * inertia, 0.0]


def build_oc3_spec(basis: dict, data: dict, **kwargs) -> dict:
    damping, yaw_spring = _linear_terms(data)
    design = dict(OC3_DESIGN, hull_length=basis["geometry"]["hull_length"]["value"])
    design["source_note"] = design["source_note"].replace(
        "{yaw_spring:.6g}", f"{yaw_spring:.6g}")
    kwargs.setdefault("name", "oc3_hywind_lc0_statics")
    spec = build_spec(basis, data, design=design, **kwargs)
    spec["fowt"]["hull"]["other_linear_damping"] = damping
    spec["fowt"]["hull"]["other_quadratic_damping"] = member_quadratic_damping(
        data, spec["environment"]["water"]["density"])
    return spec
