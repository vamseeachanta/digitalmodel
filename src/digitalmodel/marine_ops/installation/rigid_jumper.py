"""Extract, generate and compare the public rigid jumper installation cases."""

from __future__ import annotations

import argparse
import json
import math
from collections.abc import Iterable, Iterator
from copy import deepcopy
from itertools import product
from pathlib import Path

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.extractor import MonolithicExtractor
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.yaml_utils import read_compound_table

from .rigid_jumper_inputs import (
    DEFAULT_INPUT,
    PHASES,
    ROUTES,
    bind_inputs,
    extract_inputs,
    read_inputs,
    source_path,
    write_inputs,
)


class JumperReference(MonolithicExtractor):
    """Edit the selected native case before extracting typed and raw properties."""

    def __init__(self, route: str, phase: str, inputs: Path = DEFAULT_INPUT):
        super().__init__(source_path(route, phase))
        bind_inputs(self._raw, route, phase, inputs=read_inputs(inputs))
        self.route = route
        self.phase = phase

    def cases(
        self, depths: Iterable[float] | None = None, hs: Iterable[float] | None = None,
    ) -> Iterator[tuple[str, ProjectInputSpec]]:
        """Vary the seabed and spectral height, retaining the suspended assembly."""
        env = self._raw["Environment"]
        wave, = env["WaveTrains"]
        if hs is not None and self.phase != "SZ":
            raise ValueError("Hs requires the SZ JONSWAP case. DZ_AHCoff uses regular H.")
        depths = list(depths) if depths is not None else [env["SeabedOriginDepth"]]
        height_key = "WaveHs" if self.phase == "SZ" else "WaveHeight"
        heights = list(hs) if hs is not None else [wave[height_key]]
        for axis in (depths, heights):
            if (not axis or len(axis) != len(set(axis))
                    or not all(math.isfinite(x) and x > 0 for x in axis)):
                raise ValueError("Sweep values must be distinct, finite and positive")

        # Sling starting guesses in the exports can extend below the seabed.
        # Only screen the payload here. Equilibrium requires the statics run.
        lines = {line["Name"]: line for line in self._raw["Lines"]}
        lowest = math.inf
        for name in ("JumperLine", "Connector1", "Connector2"):
            _, columns, rows = read_compound_table(lines[name], {"StartingShapeZ"})
            index = columns.index("StartingShapeZ")
            lowest = min(lowest, min(row[index] for row in rows))
        if min(depths) <= -lowest:
            raise ValueError("Seabed intersects the suspended starting shape")

        data = self.extract()
        for depth, height in product(depths, heights):
            environment = deepcopy(data["environment"])
            raw = environment["raw_properties"]
            environment["water"]["depth"] = raw["SeabedOriginDepth"] = depth
            environment["waves"]["trains"][0]["height"] = height
            raw["WaveTrains"][0][height_key] = height
            label = "hs" if self.phase == "SZ" else "h"
            name = f"{self.route}/{self.phase}/depth_{float(depth)}_{label}_{float(height)}"
            yield name, ProjectInputSpec.model_validate({**data, "environment": environment})


def starting_guess_lines(reference: JumperReference) -> set[str]:
    """Name the rigging lines whose native node tables are starting guesses (#6574).

    Their ends sit on the crane, the master link, the spreader bar or the
    jumper, and the crane wire table is a stretched equilibrium shape, so the
    #2514 offline screen cannot certify them. Native statics settles them.
    JumperLine, the payload, is not named and stays under the screen.
    """
    return {line["Name"] for line in reference._raw["Lines"]
            if line.get("StaticsStep1") == "User specified" and line["Name"] != "JumperLine"}


def generate(
    reference: JumperReference, output: Path,
    depths: Iterable[float] | None = None, hs: Iterable[float] | None = None,
) -> list[Path]:
    masters = []
    guesses = starting_guess_lines(reference)
    for name, spec in reference.cases(depths, hs):
        directory = output / name
        ModularModelGenerator.from_spec(spec).generate(directory, starting_guess_lines=guesses)
        masters.append(directory / "master.yml")
    return masters


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    extract = commands.add_parser("extract", help="Write all four cases as YAML or Excel")
    extract.add_argument("output", type=Path)
    sweep = commands.add_parser("generate", help="Generate a reference or a depth × Hs sweep")
    validate = commands.add_parser("validate", help="Compare a baseline master with its source")
    for command in (sweep, validate):
        command.add_argument("route", choices=ROUTES)
        command.add_argument("phase", choices=PHASES)
    sweep.add_argument("output", type=Path)
    sweep.add_argument("--inputs", type=Path, default=DEFAULT_INPUT)
    sweep.add_argument("--depths", nargs="+", type=float, metavar="M")
    sweep.add_argument("--hs", nargs="+", type=float, metavar="M")
    validate.add_argument("master", type=Path)
    validate.add_argument("--loads-only", action="store_true",
                          help="Check vertical force balance only, without OrcaFlex")
    args = parser.parse_args()
    if args.command == "extract":
        write_inputs(args.output, extract_inputs())
    elif args.command == "generate":
        reference = JumperReference(args.route, args.phase, args.inputs)
        for master in generate(reference, args.output, args.depths, args.hs):
            print(master)
    else:
        from .rigid_jumper_statics import compare_statics

        result = compare_statics(source_path(args.route, args.phase), args.master,
                                 loads_only=args.loads_only)
        print(json.dumps(result, indent=2, allow_nan=False))


if __name__ == "__main__":
    main()
