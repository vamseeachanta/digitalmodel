# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Worked example 1: pressure vessel design basis (hand formulae + APDL text).

    uv run python examples/ansys/worked-calculations/pressure_vessel_design/run.py [--out DIR]

All numbers are synthetic and illustrative. The allowable stress and joint
efficiency are explicit assumed inputs, not code values. No solver is run.
"""

from __future__ import annotations

import argparse
from pathlib import Path

from digitalmodel.ansys.pressure_vessel import (
    ASMEThicknessCalc,
    DesignConditions,
    PressureVesselGenerator,
    VesselGeometry,
)

HERE = Path(__file__).resolve().parent

# --- assumed inputs (synthetic, illustrative) ---------------------------------
ID_MM = 1500.0
DESIGN_PRESSURE_MPA = 10.0
ALLOWABLE_MPA = 138.0  # ASSUMED allowable stress at design temperature
JOINT_EFFICIENCY = 1.0  # ASSUMED full radiography
CORROSION_MM = 3.0
SHELL_WALL_MM = 60.0  # chosen wall
NOZZLES = {  # name: (outer diameter mm, wall mm) - illustrative pipe sizes
    "N1_6in": (168.3, 10.97),
    "N2_16in": (406.4, 21.4),
}


def build(out: Path) -> None:
    calc = ASMEThicknessCalc()
    radius = ID_MM / 2.0
    common = dict(
        allowable_stress_mpa=ALLOWABLE_MPA,
        joint_efficiency=JOINT_EFFICIENCY,
        corrosion_allowance_mm=CORROSION_MM,
    )
    shell = calc.ug27_cylindrical_shell(DESIGN_PRESSURE_MPA, radius, **common)
    head = calc.ug32_ellipsoidal_head(DESIGN_PRESSURE_MPA, ID_MM, **common)
    mawp = calc.calculate_mawp(SHELL_WALL_MM, radius, **common)
    p_test = calc.calculate_hydrotest_pressure(DESIGN_PRESSURE_MPA)

    lines = [
        "Pressure vessel design basis (synthetic, illustrative inputs)",
        "",
        "Inputs",
        f"  inner diameter            {ID_MM:.1f} mm",
        f"  design pressure           {DESIGN_PRESSURE_MPA:.2f} MPa",
        f"  allowable stress (assumed) {ALLOWABLE_MPA:.1f} MPa",
        f"  joint efficiency (assumed) {JOINT_EFFICIENCY:.2f}",
        f"  corrosion allowance       {CORROSION_MM:.1f} mm",
        f"  chosen shell wall         {SHELL_WALL_MM:.1f} mm",
        "",
        "Results",
        f"  shell t required          {shell['t_required_mm']:.3f} mm",
        f"  shell t with allowance    {shell['t_with_ca_mm']:.3f} mm",
        f"  shell wall adequate       {SHELL_WALL_MM >= shell['t_with_ca_mm']}",
        f"  2:1 head t required       {head['t_required_mm']:.3f} mm",
        f"  2:1 head t with allowance {head['t_with_ca_mm']:.3f} mm",
        f"  head wall adequate        {SHELL_WALL_MM >= head['t_with_ca_mm']}",
        f"  MAWP of chosen wall       {mawp:.4f} MPa",
        f"  hydrotest pressure        {p_test:.2f} MPa",
        "",
        "Nozzle reinforcement (simplified area replacement, no pad)",
    ]
    for name, (od, wall) in NOZZLES.items():
        r = calc.check_nozzle_reinforcement(
            radius, SHELL_WALL_MM, od, wall, DESIGN_PRESSURE_MPA, **common
        )
        lines += [
            f"  {name}: OD {od:.1f} mm, wall {wall:.2f} mm",
            f"    area required   {r['area_required_mm2']:.1f} mm2",
            f"    area available  {r['area_available_mm2']:.1f} mm2",
            f"    adequate        {r['is_adequate']}",
        ]
        deficit = r["area_required_mm2"] - r["area_available_mm2"]
        if deficit > 0:
            bore = od - 2.0 * wall
            lines.append(f"    pad thickness needed  {deficit / bore:.1f} mm (deficit / bore)")

    geom = VesselGeometry(
        inner_diameter_mm=ID_MM,
        shell_length_mm=5000.0,
        wall_thickness_mm=SHELL_WALL_MM,
        corrosion_allowance_mm=CORROSION_MM,
    )
    cond = DesignConditions(
        design_pressure_mpa=DESIGN_PRESSURE_MPA,
        allowable_stress_mpa=ALLOWABLE_MPA,
        joint_efficiency=JOINT_EFFICIENCY,
    )
    gen = PressureVesselGenerator()
    out.mkdir(parents=True, exist_ok=True)
    decks = {
        "pv_design.inp": gen.generate_pv_apdl(geom, cond),
        "pv_hydrotest.inp": gen.generate_pv_apdl(
            geom, cond, include_thermal=False, include_hydrotest=True
        ),
    }
    for name, text in decks.items():
        (out / name).write_text(text + "\n", encoding="utf-8", newline="\n")
    (out / "design_summary.txt").write_text(
        "\n".join(lines) + "\n", encoding="utf-8", newline="\n"
    )


def main(argv: list[str] | None = None) -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, default=HERE / "output")
    build(parser.parse_args(argv).out)


if __name__ == "__main__":
    main()
