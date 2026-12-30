"""Write a CSV of roll damping components at a prescribed amplitude and period.

Run python -m digitalmodel.hydrodynamics.roll_damping_run case.yaml [--out table.csv].
See examples/hydrodynamics/roll_damping/*_components.yaml for the SI inputs.
"""

from __future__ import annotations

import argparse
import csv
import math
from pathlib import Path
from typing import Literal

from pydantic import BaseModel, ConfigDict, PositiveFloat
from ruamel.yaml import YAML, YAMLError

from digitalmodel.citations.schema import CitationResolutionError
from digitalmodel.hydrodynamics import roll_damping_components as rc
from digitalmodel.hydrodynamics.diffraction.roll_damping import critical_damping


class _Inputs(BaseModel):
    model_config = ConfigDict(extra="forbid", strict=True, allow_inf_nan=False)


class _Station(_Inputs):
    x: float
    beam: float
    draft: float
    sigma: float
    bilge_radius: float | None = None


class RollDampingCase(_Inputs):
    """SI inputs for one uncoupled roll mode, including solver B44 and A44."""

    hull_type: Literal["barge", "ship"]
    length: float
    beam: float
    draft: float
    kg: float
    block_coefficient: float
    midship_coefficient: float
    sections: list[_Station] | None = None
    bilge_keel_breadth: float = 0
    bilge_keel_length: float = 0
    bilge_radius: float | None = None
    speed: float = 0
    rho: float
    nu: float
    wave_damping: float
    roll_amplitude_deg: PositiveFloat
    roll_period_s: PositiveFloat
    stiffness: float
    inertia: float
    added_inertia: float

    def components(
        self, citation_root: Path = rc.BASIS_ROOT
    ) -> rc.RollDampingComponents:
        """Evaluate Chakrabarti (2001), eq. 5, p. 918 at omega = 2π/T."""
        if (self.hull_type == "ship") != (self.sections is not None):
            raise ValueError("sections are required for ships and excluded for barges")
        stations = None
        if self.sections is not None:
            stations = [rc.HullSection(**s.model_dump()) for s in self.sections]
        return rc.hull_roll_damping(
            rho=self.rho,
            nu=self.nu,
            speed=self.speed,
            length=self.length,
            beam=self.beam,
            draft=self.draft,
            kg=self.kg,
            block_coefficient=self.block_coefficient,
            midship_coefficient=self.midship_coefficient,
            sections=stations,
            bilge_radius=self.bilge_radius,
            bilge_keel_breadth=self.bilge_keel_breadth,
            bilge_keel_length=self.bilge_keel_length,
            amplitude=math.radians(self.roll_amplitude_deg),
            omega=math.tau / self.roll_period_s,
            wave_damping=self.wave_damping,
            citation_root=citation_root,
        )


def run(
    source: Path, output: Path, *, citation_root: Path = rc.BASIS_ROOT
) -> rc.RollDampingComponents:
    """Read one YAML and write six terms and their total in SI and % critical.

    Chakrabarti (2001), eqs. 5 and 46, pp. 918, 926. The critical basis
    2 sqrt(C44 (I44 + A44)) follows Kim et al. (2015), eq. 9, p. 462.
    The signed pressure term can oppose the normal force.
    """
    if source.resolve() == output.resolve() or (output.exists() and output.samefile(source)):
        raise ValueError("input and output paths must differ")
    try:
        data = YAML(typ="safe").load(source.read_text(encoding="utf-8"))
    except YAMLError as exc:
        raise ValueError(f"invalid YAML in {source}: {exc}") from exc
    case = RollDampingCase.model_validate(data)
    critical = critical_damping(case.stiffness, case.inertia, case.added_inertia)
    parts = case.components(citation_root)
    with output.open("w", encoding="utf-8", newline="") as stream:
        writer = csv.writer(stream, lineterminator="\n")
        writer.writerow(
            [
                "component",
                "damping_Nm_s_per_rad",
                "percent_critical",
                "critical_Nm_s_per_rad",
                "hull_type",
                "roll_amplitude_deg",
                "roll_period_s",
                "speed_m_s",
                "flags",
            ]
        )
        for name, value in parts.as_dict(split_bilge_keel=True).items():
            writer.writerow(
                [
                    name,
                    value,
                    100 * value / critical,
                    critical,
                    case.hull_type,
                    case.roll_amplitude_deg,
                    case.roll_period_s,
                    case.speed,
                    "|".join(parts.flags),
                ]
            )
    return parts


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("input", type=Path, help="SI case YAML")
    parser.add_argument(
        "--out", type=Path, help="CSV path (defaults to input stem + .csv)"
    )
    parser.add_argument("--citation-root", type=Path, default=rc.BASIS_ROOT)
    args = parser.parse_args(argv)
    output = args.out or args.input.with_suffix(".csv")
    try:
        run(args.input, output, citation_root=args.citation_root)
    except (ValueError, OSError, CitationResolutionError) as exc:
        parser.error(str(exc))
    print(f"Wrote {output}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
