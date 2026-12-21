# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Worked example 3: wall thickness sweep, MAWP against thickness.

    uv run python examples/ansys/worked-calculations/thickness_sweep/run.py [--out DIR]

Sweeps 20 to 80 mm in 10 mm steps. Allowable stress and joint efficiency are
assumed, synthetic inputs. Writes a CSV and one APDL deck per thickness. No
solver is run and no chart is written.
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

ID_MM = 1500.0
ALLOWABLE_MPA = 138.0  # ASSUMED
JOINT_EFFICIENCY = 1.0  # ASSUMED
CORROSION_MM = 3.0
THICKNESSES_MM = range(20, 81, 10)


def build(out: Path) -> None:
    calc = ASMEThicknessCalc()
    gen = PressureVesselGenerator()
    (out / "decks").mkdir(parents=True, exist_ok=True)
    rows = ["wall_mm,corroded_wall_mm,mawp_mpa,mawp_bar"]
    for t in THICKNESSES_MM:
        mawp = calc.calculate_mawp(
            float(t), ID_MM / 2.0, ALLOWABLE_MPA, JOINT_EFFICIENCY, CORROSION_MM
        )
        rows.append(f"{t},{t - CORROSION_MM:.1f},{mawp:.4f},{mawp * 10:.2f}")
        geom = VesselGeometry(
            inner_diameter_mm=ID_MM, wall_thickness_mm=float(t),
            corrosion_allowance_mm=CORROSION_MM,
        )
        cond = DesignConditions(
            design_pressure_mpa=round(mawp, 4),
            allowable_stress_mpa=ALLOWABLE_MPA,
            joint_efficiency=JOINT_EFFICIENCY,
        )
        (out / "decks" / f"pv_t{t}.inp").write_text(
            gen.generate_pv_apdl(geom, cond) + "\n", encoding="utf-8", newline="\n"
        )
    (out / "mawp_vs_thickness.csv").write_text(
        "\n".join(rows) + "\n", encoding="utf-8", newline="\n"
    )


def main(argv: list[str] | None = None) -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, default=HERE / "output")
    build(parser.parse_args(argv).out)


if __name__ == "__main__":
    main()
