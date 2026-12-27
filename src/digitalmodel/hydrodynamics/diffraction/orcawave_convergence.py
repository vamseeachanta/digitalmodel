"""Prepare licensed-host packages and compare exported case results offline."""

from collections import defaultdict
from dataclasses import asdict
import json
from pathlib import Path

import numpy as np
import yaml

from .convergence_compare import compare_grid_variants, compare_mesh_variants
from .convergence_study_schema import ConvergenceStudy, expand_study
from .input_schemas import (
    DiffractionSpec,
    FrequencySpec,
    MeshFormatType,
    WaveHeadingSpec,
)
from .output_schemas import DiffractionResults, RAOSet, require_water_depth
from .spec_converter import SpecConverter


def prepare_study(study_path: Path, spec_path: Path, output: Path, *, max_cases: int):
    """Dry-run conversion only. Labels never become paths."""
    study = ConvergenceStudy.from_yaml(study_path.read_text(encoding="utf-8"))
    cases = expand_study(study, max_cases=max_cases)
    base = DiffractionSpec.from_yaml(spec_path)
    if len(base.get_bodies()) != 1:
        raise ValueError("mesh studies require a single body")
    output.mkdir(parents=True, exist_ok=False)
    records = []
    for index, case in enumerate(cases, 1):
        spec = base.model_copy(deep=True)
        geometry = spec.get_bodies()[0].vessel.geometry
        geometry.mesh_file = str((study_path.parent / case.mesh_file).resolve())
        geometry.mesh_format = MeshFormatType.AUTO
        spec.frequencies = FrequencySpec(values=list(case.frequencies))
        spec.wave_headings = WaveHeadingSpec(values=list(case.headings))
        converter = SpecConverter(spec_path, spec=spec)
        folder = output / f"case-{index:04d}"
        deck = converter.convert("orcawave", output_dir=folder)
        # OrcaWave writes periods in sorted order and can round them. Retain
        # the deck coordinates to distinguish that export from a different grid.
        periods = yaml.safe_load(deck.read_text(encoding="utf-8"))["PeriodOrFrequency"]
        if min(periods) <= 0 or len(set(periods)) != len(case.frequencies):
            raise ValueError(
                f"{folder.name} period conversion collapsed the frequency grid"
            )
        samples = len(case.frequencies) * len(case.headings)
        warnings = list(converter.quality_warnings)
        warnings.append(
            f"{samples} frequency-heading samples. Check runtime and memory before solving."
        )
        if (
            "qtf" in spec.solver_options.solve_type
            or spec.solver_options.qtf_calculation
            or spec.analysis_type.value == "full_qtf"
        ):
            warnings.append(
                "QTF frequency pairs can grow quadratically with grid size."
            )
        records.append(
            {
                **asdict(case),
                "directory": folder.name,
                "deck": deck.name,
                "periods": periods,
                "warnings": warnings,
            }
        )
    manifest = {
        "study": study.model_dump(mode="json"),
        "cases": records,
        "vessel": base.get_bodies()[0].vessel.name,
        "water_depth": base.environment.water_depth,
        "status": "DRY_RUN",
    }
    (output / "study.json").write_text(json.dumps(manifest, indent=2), encoding="utf-8")
    return manifest


def compare_study(output: Path):
    """Read exported results in case order and vary just one axis per comparison."""
    manifest = json.loads((output / "study.json").read_text(encoding="utf-8"))
    study = ConvergenceStudy.model_validate(manifest["study"])
    cases = expand_study(study, max_cases=len(manifest["cases"]))
    groups = defaultdict(list)
    forces, warnings = {}, {}
    axes = ("mesh", "frequency", "heading")
    for index, (case, record) in enumerate(
        zip(cases, manifest["cases"], strict=True), 1
    ):
        directory = f"case-{index:04d}"
        if record["directory"] != directory:
            raise ValueError("unexpected case order")
        path = output / directory / "results.json"
        raw = json.loads(path.read_text(encoding="utf-8"))
        result = DiffractionResults.from_dict(raw)
        freq = result.raos.surge.frequencies.values
        periods = sorted(round(2 * np.pi / w, 4) for w in case.frequencies)
        if record["periods"] != periods:
            raise ValueError(f"{directory} periods differ from planned grid")
        deck_freq = 2 * np.pi / np.asarray(periods)
        if (
            result.vessel_name != manifest["vessel"]
            or require_water_depth(result.water_depth)
            != require_water_depth(manifest["water_depth"])
            or not any(
                np.array_equal(freq, grid)
                for grid in (case.frequencies, deck_freq, deck_freq[::-1])
            )
            or not np.array_equal(result.raos.surge.headings.values, case.headings)
        ):
            raise ValueError(f"{directory} result differs from planned vessel or grid")
        if raw.get("excitation") is not None:
            forces[directory] = RAOSet.from_dict(raw["excitation"])
        messages = raw.get("warnings", [])
        if not isinstance(messages, list) or not all(
            isinstance(w, str) for w in messages
        ):
            raise ValueError(f"{directory} warnings must be a list of strings")
        warnings[directory] = record["warnings"] + messages
        labels = (case.mesh_label, case.frequency_label, case.heading_label)
        for i, axis in enumerate(axes):
            fixed = tuple((a, v) for a, v in zip(axes, labels) if a != axis)
            groups[axis, fixed].append((labels[i], directory, result))

    comparisons = []
    for (axis, fixed), entries in groups.items():
        if len(entries) == 1 and axis != "mesh":
            continue
        variants = [(label, result) for label, _, result in entries]
        excitation = {label: forces.get(key) for label, key, _ in entries}
        if axis == "mesh":
            report = compare_mesh_variants(
                variants, study.criteria, excitations=excitation
            )
        else:
            report = compare_grid_variants(
                variants, study.criteria, excitations=excitation, axis=axis
            )
        changes = []
        for (_, prior, _), (_, current, _) in zip(entries, entries[1:]):
            changes.append(
                {
                    "pair": [prior, current],
                    "added": sorted(set(warnings[current]) - set(warnings[prior])),
                    "cleared": sorted(set(warnings[prior]) - set(warnings[current])),
                }
            )
        comparisons.append(
            {
                "axis": axis,
                "fixed": dict(fixed),
                **report.to_dict(),
                "warning_changes": changes,
            }
        )
    return {"comparisons": comparisons, "warnings": warnings}
