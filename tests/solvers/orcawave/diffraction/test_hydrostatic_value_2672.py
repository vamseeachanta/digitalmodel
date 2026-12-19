# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Solver-free hydrostatic value check for the OrcaWave converter (issue 2672).

A rectangular box of length L, beam B and draught T has waterplane area
Awp = L*B, displaced volume V = L*B*T and centre of buoyancy T/2 below the
waterline. Linear heave stiffness is C33 = rho*g*Awp. The converter does not
compute C33; it carries Awp and the mass into the OrcaFlex vessel type, where
the stiffness is formed. This check confirms the carried values reproduce the
box's hand-calculated hydrostatics. No solver is started.

The converter's own seawater density convention (1.025 t/m^3, the divisor in
``DisplacedVolume``) is used so the check tests consistency with the adapter,
not a choice of density. g is standard gravity, 9.80665 m/s^2 (exact by
definition, 3rd CGPM 1901).
"""

import importlib.util
import sys
from pathlib import Path

import pytest

SCRIPT = (Path(__file__).resolve().parents[4]
          / "src/digitalmodel/solvers/orcawave/diffraction/scripts/convert_to_orcaflex.py")


def _converter_module():
    spec = importlib.util.spec_from_file_location("hydrostatic_2672_converter", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


RHO_T_PER_M3 = 1.025
G = 9.80665
L, B, T = 40.0, 10.0, 4.0
AWP = L * B                      # 400 m^2
VOLUME = L * B * T               # 1600 m^3
MASS_T = RHO_T_PER_M3 * VOLUME   # 1640 t
C33_KN_PER_M = RHO_T_PER_M3 * G * AWP  # 4020.7265 kN/m
GM = 1.75                        # synthetic input, carried unchanged


def _write_box(csv_dir):
    csv_dir.mkdir()
    (csv_dir / "frequencies.csv").write_text("frequency\n0.5\n", encoding="utf-8")
    (csv_dir / "directions.csv").write_text("direction\n0\n", encoding="utf-8")
    (csv_dir / "added_mass_33.csv").write_text("value\n123.0\n", encoding="utf-8")
    properties = {
        "displacement": MASS_T,
        "cog_x": 0.0, "cog_y": 0.0, "cog_z": 1.0,
        "cob_x": 0.0, "cob_y": 0.0, "cob_z": -T / 2,
        "waterplane_area": AWP,
        "metacentric_height": GM,
    }
    (csv_dir / "vessel_properties.csv").write_text(
        "property,value\n" + "".join(f"{k},{v!r}\n" for k, v in properties.items()),
        encoding="utf-8",
    )


def test_box_hydrostatics_survive_conversion(tmp_path):
    assert C33_KN_PER_M == pytest.approx(4020.7265, rel=1e-12)
    module = _converter_module()
    _write_box(tmp_path / "csv_outputs")
    converter = module.OrcaFlexConverter(str(tmp_path), str(tmp_path / "out"))
    vessel = converter.load_orcawave_results()
    vessel_type = converter.convert_to_orcaflex(vessel)["VesselType"]

    assert vessel_type["WaterplaneArea"] == pytest.approx(AWP, rel=1e-12)
    assert RHO_T_PER_M3 * G * vessel_type["WaterplaneArea"] == pytest.approx(
        C33_KN_PER_M, rel=1e-12)
    assert vessel_type["Mass"] == pytest.approx(MASS_T, rel=1e-12)
    assert vessel_type["DisplacedVolume"] == pytest.approx(VOLUME, rel=1e-12)
    assert vessel_type["CentreOfBuoyancy"] == pytest.approx([0.0, 0.0, -T / 2])
    assert vessel_type["GMt"] == pytest.approx(GM, rel=1e-12)
