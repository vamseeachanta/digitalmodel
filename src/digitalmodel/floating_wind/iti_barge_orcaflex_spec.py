"""NREL 5 MW / ITI Energy barge spec for the OrcaFlex generator.

Uses the builder of the IEA 15 MW, OC4 and OC3 cases
(``iea15_orcaflex_spec.build_spec``) with the barge names, mass properties and
mooring geometry. Sources are listed in
``docs/domains/orcaflex/wind/fowt-iti-barge/``: ``basis.yml`` (environment and
mooring line properties), ``system.yml`` (mass properties, centre of buoyancy,
fairleads and anchors; written by
``scripts/fowt/extract_iti_barge_system_data.py``) and ``generator_data.yml``
(WAMIT and HydroDyn values; written by
``scripts/fowt/extract_wamit_platform_generator_data.py``). All are read from
OpenFAST/r-test case 5MW_ITIBarge_DLL_WTurb_WavesIrr at commit dd5feaaa; the
definition report was not read.

HydroDyn ``AddBLin``, ``AddBQuad`` and ``AddCLin`` are all zero in the source;
the hull quadratic damping is AddBQuad plus the member drag below. The
HydroDyn member (one 45.1352 m cylinder from z = -4 m to 0, PropPot TRUE)
carries Morison drag in the source case with SimplCd 1.0 and SimplAxCd 1.0.
The transverse drag is written as diagonal other quadratic damping
(``oc3_orcaflex_spec.member_quadratic_damping``, no marine-growth depths:
NMGDepths 0 on line 116 of the HydroDyn file), heave from the axial drag
(``member_axial_quadratic_damping``: 0 for a cylinder of one diameter).
"""

from __future__ import annotations

from pathlib import Path
from typing import Any

from digitalmodel.floating_wind.iea15_orcaflex_spec import ROOT, build_spec
from digitalmodel.floating_wind.oc3_orcaflex_spec import _linear_terms, member_quadratic_damping
from digitalmodel.floating_wind.oc3_orcaflex_spec import load_sources as _load_sources

FOLDER = ROOT / "docs" / "domains" / "orcaflex" / "wind" / "fowt-iti-barge"

ITI_BARGE_DESIGN: dict[str, Any] = {
    "hull_name": "ITI Energy barge",
    "line_type_name": "Line equivalent 81mm",
    # MAP LINE DICTIONARY (line 4): Ca 0, Cdn 0, Cdt 0. MAP is a quasi-static
    # line model, so no line hydrodynamics act in the source case.
    "mooring_coefficients": {"normal_drag": 0.0, "axial_drag": 0.0,
                             "normal_added_mass": 0.0, "axial_added_mass": 0.0},
    "description": "NREL 5 MW reference turbine on the ITI Energy barge; rigid floating "
                   "wind model",
    "source_note": (
        "basis.yml, system.yml and generator_data.yml (OpenFAST r-test at {commit}, case "
        "5MW_ITIBarge_DLL_WTurb_WavesIrr; the definition report was not read). Hull mass "
        "properties are whole-system values (rigid representation) aggregated from the "
        "ElastoDyn platform, tower, nacelle and rotor inputs; mooring line mass is excluded. "
        "Finite-period radiation assumes symmetry for both A and B (22 = 11, 44 = 55, "
        "24 = -15). At 125.664 s this gives nondimensional B44 = 0.1771003 from B55, "
        "7.80% below the Barge.1 value of 0.1920742. The generator separately mirrors "
        "the upper triangle. Displaced volume is PtfmVol0 6000 m^3; "
        "the centre of buoyancy (z = -2 m) is the centroid of the HydroDyn member cylinder, "
        "whose volume is 6400 m^3; the reason for the 6400 against 6000 m^3 difference is not"
        " established. Mooring: eight homogeneous MAP lines (lines 1 and 2 and their repeats "
        "at 90, 180 and 270 degree); the MAP line dictionary gives Ca, Cdn and Cdt 0, which "
        "are written as 0, so line hydrodynamics are absent; statics are unaffected, dynamics"
        " are. HydroDyn AddBLin, AddBQuad and AddCLin are zero in the source and are written "
        "as zero, AddBQuad added to the member drag. HydroDyn member strip-theory drag "
        "(SimplCd 1.0 on the PropPot member cylinder below still water; NMGDepths 0, so the "
        "marine-growth coefficients are unused) is written as diagonal other quadratic "
        "damping about the hull origin at still water level. Departures: it acts on the hull "
        "velocity alone, so drag from wave and current kinematics and the surge-pitch "
        "coupling of the drag are not represented. The member axial drag (SimplAxCd 1.0) "
        "acts only where the member diameter changes (OpenFAST v4.1.0 Morison.f90 line "
        "3941) and is written as heave quadratic damping; the member cylinder has one "
        "diameter, so it is 0, and the joint AxCd is 0 (HydroDyn file line 66). Wave"
        " excitation (Barge.3) is held in generator_data.yml but not written by the builder. "
        "No minimum breaking load is given in the model files."
    ),
}


def load_sources(folder: Path = FOLDER) -> tuple[dict, dict]:
    """Return ``(basis, data)`` in the layout ``build_spec`` reads (as the OC3 loader)."""
    return _load_sources(folder)


def build_iti_barge_spec(basis: dict, data: dict, **kwargs) -> dict:
    """ProjectInputSpec dictionary of the barge; refuses non-zero AddCLin.

    The OC3 check of ``AddBLin`` (diagonal only) and ``AddCLin`` applies; any
    non-zero ``AddCLin`` entry is refused here because the hull spec has no
    added-stiffness field.
    """
    damping, spring = _linear_terms(data)
    if spring != 0.0:
        raise ValueError("non-zero AddCLin cannot be written; the hull spec has no "
                         "added-stiffness field")
    design = dict(ITI_BARGE_DESIGN, hull_length=basis["geometry"]["hull_length"]["value"])
    kwargs.setdefault("name", "iti_barge_lc0_statics")
    spec = build_spec(basis, data, design=design, **kwargs)
    spec["fowt"]["hull"]["other_linear_damping"] = damping
    # HydroDyn NMGDepths 0 (line 116): the marine-growth coefficients are unused.
    hull = spec["fowt"]["hull"]
    drag = member_quadratic_damping(data, spec["environment"]["water"]["density"],
                                    axial_drag="include", marine_growth_depths=0)
    hull["other_quadratic_damping"] = [a + b for a, b in zip(hull["other_quadratic_damping"], drag)]
    return spec
