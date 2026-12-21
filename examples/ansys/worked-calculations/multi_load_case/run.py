# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Worked example 2: multi load case batch study (decks + closed-form stresses).

    uv run python examples/ansys/worked-calculations/multi_load_case/run.py [--out DIR]

Reads load_cases.yml, writes one APDL deck per case and a comparison table of
closed-form membrane stresses. No solver is run, so there are NO FEA results.
All numbers are synthetic and illustrative.
"""

from __future__ import annotations

import argparse
from pathlib import Path

from digitalmodel.ansys.batch_runner import BatchLoadConfig, BatchRunner
from digitalmodel.ansys.pressure_vessel import (
    DesignConditions,
    PressureVesselGenerator,
    VesselGeometry,
)

HERE = Path(__file__).resolve().parent

ID_MM = 1500.0
WALL_MM = 60.0
CORROSION_MM = 3.0
DESIGN_PRESSURE_MPA = 10.0
ALLOWABLE_MPA = 138.0  # ASSUMED allowable stress; hydrotest deck uses yield / 1.5
YIELD_MPA = 260.0  # assumed


def closed_form(pressure: float) -> tuple[float, float, float]:
    """Return (Lame hoop at bore, closed-end axial, UG-27 form stress) in MPa."""
    ri = ID_MM / 2.0
    ro = ri + WALL_MM
    hoop = pressure * (ro**2 + ri**2) / (ro**2 - ri**2)
    axial = pressure * ri**2 / (ro**2 - ri**2)
    t_corr = WALL_MM - CORROSION_MM
    ug27 = pressure * (ri + 0.6 * t_corr) / t_corr
    return hoop, axial, ug27


def build(out: Path) -> None:
    cases = BatchRunner.parse_load_cases_yaml(
        (HERE / "load_cases.yml").read_text(encoding="utf-8")
    )
    geom = VesselGeometry(
        inner_diameter_mm=ID_MM, wall_thickness_mm=WALL_MM,
        corrosion_allowance_mm=CORROSION_MM,
    )
    gen = PressureVesselGenerator()
    runner = BatchRunner()
    out.mkdir(parents=True, exist_ok=True)

    rows = [
        "| Case | P (MPa) | T (C) | Allowable (MPa) | Lame hoop (MPa) "
        "| Closed-end axial (MPa) | UG-27 form (MPa) | UG-27 form / allowable |",
        "|---|---|---|---|---|---|---|---|",
    ]
    manifest = []
    for lc in cases:
        pressure = lc.loads["pressure_mpa"]
        is_test = bool(lc.loads["hydrotest"])
        cond = DesignConditions(
            design_pressure_mpa=pressure,
            operating_temperature_c=lc.loads["temperature_c"],
            allowable_stress_mpa=ALLOWABLE_MPA,
            yield_strength_mpa=YIELD_MPA,
        )
        deck = gen.generate_pv_apdl(
            geom, cond, include_thermal=not is_test, include_hydrotest=is_test
        )
        config = BatchLoadConfig(
            project_name="pv", base_model=deck, load_cases=[lc], output_dir="cases"
        )
        (path, content), = runner.generate_batch_scripts_from_load_cases(config)
        target = out / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(content + "\n", encoding="utf-8", newline="\n")
        manifest.append(path)

        applied = 1.3 * pressure if is_test else pressure
        allowable = YIELD_MPA / 1.5 if is_test else ALLOWABLE_MPA
        hoop, axial, ug27 = closed_form(applied)
        rows.append(
            f"| {lc.name} | {applied:.2f} | {lc.loads['temperature_c']:.0f} "
            f"| {allowable:.1f} | {hoop:.2f} | {axial:.2f} | {ug27:.2f} "
            f"| {ug27 / allowable:.3f} |"
        )

    text = "\n".join(
        [
            "Closed-form comparison (hand formulae only, NO FEA results exist)",
            "",
            *rows,
            "",
            "Decks written:",
            *[f"- {p}" for p in manifest],
        ]
    )
    (out / "comparison.md").write_text(text + "\n", encoding="utf-8", newline="\n")


def main(argv: list[str] | None = None) -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--out", type=Path, default=HERE / "output")
    build(parser.parse_args(argv).out)


if __name__ == "__main__":
    main()
