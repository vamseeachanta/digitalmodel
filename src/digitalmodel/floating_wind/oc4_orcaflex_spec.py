"""NREL 5 MW / OC4-DeepCwind semi-submersible spec for the OrcaFlex generator.

Uses the same builder as the IEA 15 MW case with the OC4 names and mooring
coefficients. Sources are listed in
``docs/domains/orcaflex/wind/fowt-oc4/basis.yml`` and ``generator_data.yml``.
"""

from __future__ import annotations

from pathlib import Path
from typing import Any

import yaml

from digitalmodel.floating_wind.iea15_orcaflex_spec import ROOT, build_spec

FOLDER = ROOT / "docs" / "domains" / "orcaflex" / "wind" / "fowt-oc4"
# Derived steady rotor performance and hub geometry of the NREL 5 MW turbine,
# written by scripts/fowt/derive_nrel5mw_rotor_performance.py (#7307).
ROTOR_FILE = ROOT / "docs" / "domains" / "orcaflex" / "wind" / "nrel5mw-rotor" / "rotor_performance.yml"

OC4_DESIGN: dict[str, Any] = {
    "hull_name": "OC4-DeepCwind",
    "line_type_name": "Chain equivalent 76.6mm",
    # Normal Cd 1.1 and Ca 1.0 from Robertson et al. (2014) Table 5-1. Axial
    # drag and axial added mass are not published; they are set to zero.
    "mooring_coefficients": {"normal_drag": 1.1, "axial_drag": 0.0,
                             "normal_added_mass": 1.0, "axial_added_mass": 0.0},
    "description": "NREL 5 MW reference turbine on the OC4-DeepCwind "
                   "semi-submersible; rigid floating wind model",
    "source_note": (
        "basis.yml and generator_data.yml (OpenFAST r-test at {commit}; Robertson et al. "
        "2014 NREL/TP-5000-60601). Hull mass properties are whole-system values (rigid "
        "representation) aggregated from the report's platform with ballast and the "
        "ElastoDyn tower, nacelle and rotor. WAMIT 22, 44, 24 completed by three-fold "
        "symmetry. Radiation matrices are held as in the source; the generator emits the "
        "upper triangle mirrored (WAMIT importer symmetry policy). Mooring axial drag and axial added mass are not published and are set "
        "to zero; no minimum breaking load is published. Departures from Table 5-1: the "
        "seabed drag coefficient 1.0 is not modelled (seabed lateral friction 0) and the 2 % "
        "stiffness-proportional structural damping is not modelled (no line damping); "
        "natural periods are unaffected, decay damping is. Line-type Poisson ratio 0.5 is "
        "an assumption, not a published value."
    ),
}


def load_sources(folder: Path = FOLDER) -> tuple[dict, dict]:
    basis = yaml.safe_load((folder / "basis.yml").read_text(encoding="utf-8"))
    data = yaml.safe_load((folder / "generator_data.yml").read_text(encoding="utf-8"))
    return basis, data


def load_rotor_performance(path: Path = ROTOR_FILE) -> dict:
    """``turbine`` and ``rotor_performance`` blocks for the NREL 5 MW rotor.

    The table is derived, not published; its ``comparator`` block says so.
    """
    rotor = yaml.safe_load(path.read_text(encoding="utf-8"))
    return {"turbine": rotor["turbine"], "rotor_performance": rotor["rotor_performance"]}


def build_oc4_spec(basis: dict, data: dict, **kwargs) -> dict:
    design = dict(OC4_DESIGN, hull_length=basis["geometry"]["hull_length"]["value"])
    kwargs.setdefault("name", "oc4_deepcwind_lc0_statics")
    return build_spec(basis, data, design=design, **kwargs)
