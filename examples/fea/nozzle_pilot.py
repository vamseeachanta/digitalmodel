"""Generate the synthetic nozzle pilot with python -m examples.fea.nozzle_pilot DIR."""

import csv
import json
from argparse import ArgumentParser
from pathlib import Path

from matplotlib.figure import Figure

from digitalmodel.fea.mesh_machine.catalog import COLLECTION_MANIFEST
from digitalmodel.fea.mesh_machine.curves import PILOT_SECTION, pilot_curve


def write_pilot(directory: Path) -> None:
    curve = pilot_curve()
    points = [curve.at(factor) for factor in (0, 1, 2)]
    report = {
        "curve": curve.model_dump(),
        "section": {
            **PILOT_SECTION.model_dump(),
            "nominal_id_mm": PILOT_SECTION.nominal.nominal_id_mm,
            "design_wall_mm": PILOT_SECTION.design_wall_mm,
            "design_id_mm": "not established",
        },
        "points": [point.model_dump() for point in points],
        "collection_manifest": [
            {**entry.model_dump(), "dimension_status": entry.dimension_status}
            for entry in COLLECTION_MANIFEST
        ],
        "qualification_gaps": curve.qualification_gaps,
    }
    directory.mkdir(parents=True, exist_ok=True)
    (directory / "pilot.json").write_text(
        json.dumps(report, indent=2, allow_nan=False) + "\n", encoding="utf-8"
    )
    with (directory / "pilot.csv").open("w", newline="", encoding="utf-8") as stream:
        writer = csv.writer(stream)
        writer.writerow(
            [
                "kind",
                "valid_range",
                "lambda",
                "sigma_x_mpa",
                "mises_mpa",
                "limit_mpa",
                "utilization",
                "margin_mpa",
                "location",
                "classification",
                "design_status",
                "uncertainty",
                "source",
            ]
        )
        for point in points:
            writer.writerow(
                [
                    curve.kind,
                    curve.valid_range,
                    point.load_factor,
                    point.stress_mpa[0],
                    point.mises_mpa,
                    curve.limit.mpa,
                    point.utilization,
                    point.margin_mpa,
                    curve.location,
                    curve.classification,
                    curve.design_status,
                    curve.uncertainty,
                    curve.limit.provenance,
                ]
            )

    figure = Figure(figsize=(7, 4), layout="constrained")
    axes = figure.subplots()
    axes.plot([p.load_factor for p in points], [p.utilization for p in points], "o-")
    axes.axhline(
        1,
        linestyle="--",
        color="gray",
        label=f"Illustrative limit {curve.limit.mpa:g} MPa",
    )
    axes.set(
        xlabel="Load factor λ",
        ylabel="Utilization U",
        xlim=(0, 2),
        ylim=(0, 1.1),
        title="Synthetic section · design qualification not established",
    )
    axes.legend(loc="upper left")
    figure.savefig(directory / "pilot.svg")


if __name__ == "__main__":
    parser = ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    write_pilot(parser.parse_args().directory)
