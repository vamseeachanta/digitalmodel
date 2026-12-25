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
"""

from __future__ import annotations

import copy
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
        "yaw period are not represented. Wave excitation (Spar.3) and member strip-theory "
        "drag are not extracted. No minimum breaking load is given in the model files."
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
    return [damping[i][i] / 1000.0 for i in range(6)], stiffness[YAW][YAW]


def build_oc3_spec(basis: dict, data: dict, **kwargs) -> dict:
    damping, yaw_spring = _linear_terms(data)
    design = dict(OC3_DESIGN, hull_length=basis["geometry"]["hull_length"]["value"])
    design["source_note"] = design["source_note"].replace(
        "{yaw_spring:.6g}", f"{yaw_spring:.6g}")
    kwargs.setdefault("name", "oc3_hywind_lc0_statics")
    spec = build_spec(basis, data, design=design, **kwargs)
    spec["fowt"]["hull"]["other_linear_damping"] = damping
    return spec
