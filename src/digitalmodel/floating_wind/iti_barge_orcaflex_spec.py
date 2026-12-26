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

HydroDyn ``AddBLin``, ``AddBQuad`` and ``AddCLin`` are all zero in the source
and are written as zero. The HydroDyn member (one 45.1352 m cylinder from
z = -4 m to 0, PropPot TRUE) carries Morison drag in the source case with
SimplCd 1.0 and SimplAxCd 1.0; that drag is not modelled here and the source
note says so.
"""

from __future__ import annotations

from pathlib import Path
from typing import Any

from digitalmodel.floating_wind.iea15_orcaflex_spec import ROOT, build_spec
from digitalmodel.floating_wind.oc3_orcaflex_spec import _linear_terms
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
        "Radiation matrices are held as in the source; the generator emits the upper "
        "triangle mirrored (WAMIT importer symmetry policy). Displaced volume is PtfmVol0 "
        "6000 m^3; the centre of buoyancy (z = -2 m) is the centroid of the HydroDyn member "
        "cylinder, whose volume is 6400 m^3; the reason for the 6400 against 6000 m^3 "
        "difference is not established. Mooring: eight homogeneous MAP lines (lines 1 and 2 "
        "and their repeats at 90, 180 and 270 degree); the MAP line dictionary gives Ca, Cdn "
        "and Cdt 0, which are written as 0, so line hydrodynamics are absent; statics are "
        "unaffected, dynamics are. HydroDyn AddBLin, AddBQuad and AddCLin are zero in the "
        "source and are written as zero. Departure: the HydroDyn member drag (SimplCd 1.0, "
        "SimplAxCd 1.0 on the PropPot member) is not modelled, so viscous damping of the "
        "hull is absent from this spec. Wave excitation (Barge.3) is held in "
        "generator_data.yml but not written by the builder. No minimum breaking load is "
        "given in the model files."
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
    return spec
