#!/usr/bin/env python3
"""Write the box barge CalculiX and MYSTRAN decks and the slice 1 reference from one YAML case.

For each of the still, hogging and sagging cases and each mesh (n_x,n_y,n_z)
the script writes ``<case>_<nx>x<ny>x<nz>.inp`` (CalculiX) and, for a model
without offset members, ``.bdf`` (MYSTRAN; it refuses CBAR offsets). For a
model with offsets it deletes any ``.bdf`` of the same name left from an
earlier run, so a reused directory holds no mismatched pair. It also
writes ``<case>_slice1.json``: the slice 1 shear and moment peaks with their
positions and the midship deflection with E from the case and I from the
shell model's hull girder section. No solver is run (#9477, slice 2).

Example:
    python scripts/reusable/write_box_barge_decks.py barge.yaml --out decks \
        --mesh 20,4,2 --mesh 40,8,4 --mesh 80,16,6
"""

import argparse
import json
import sys
from pathlib import Path

# Run directly from the checkout as well as under pytest.
sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "src"))

from digitalmodel.naval_architecture.box_barge_case import CASES, load_box_barge_case
from digitalmodel.naval_architecture.box_barge_shell_model import (
    build_box_barge_shell_model,
    write_box_barge_bdf,
    write_box_barge_inp,
)
from digitalmodel.naval_architecture.hull_girder_deflection import hull_girder_deflection


def _mesh(text: str) -> tuple[int, int, int]:
    parts = text.split(",")
    if len(parts) != 3:
        raise argparse.ArgumentTypeError("mesh is n_x,n_y,n_z")
    return tuple(int(p) for p in parts)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("case_yaml", type=Path)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--mesh", type=_mesh, action="append", required=True,
                        help="n_x,n_y,n_z; repeat for each mesh")
    parser.add_argument("--pieces-per-strip", type=int, default=20)
    args = parser.parse_args(argv)

    case = load_box_barge_case(args.case_yaml)
    args.out.mkdir(parents=True, exist_ok=True)
    for name in CASES:
        shell = case.shell_input(name, args.pieces_per_strip)
        inertia = None
        for n_x, n_y, n_z in args.mesh:
            model = build_box_barge_shell_model(shell, n_x, n_y, n_z)
            inertia = model.section["inertia_m4"]
            stem = args.out / f"{name}_{n_x}x{n_y}x{n_z}"
            write_box_barge_inp(model, stem.with_suffix(".inp"))
            if not any(model.beam_offsets.values()):
                write_box_barge_bdf(model, stem.with_suffix(".bdf"))
            else:
                # An older concentric deck of the same name would pair with
                # this offset CalculiX deck in a reused directory.
                stem.with_suffix(".bdf").unlink(missing_ok=True)
        sw = case.wave_bending(name)
        bend = hull_girder_deflection(
            sw, youngs_modulus_pa=shell.youngs_modulus_pa, second_moment_m4=inertia)
        reference = {
            "case": name,
            "max_hogging_t_m": sw.max_hogging_t_m,
            "x_max_hogging_m": sw.x_max_hogging_m,
            "max_sagging_t_m": sw.max_sagging_t_m,
            "x_max_sagging_m": sw.x_max_sagging_m,
            "max_shear_t": sw.max_shear_t,
            "x_max_shear_m": sw.x_max_shear_m,
            "second_moment_m4": inertia,
            "midship_deflection_m": bend.midship_deflection_m,
            "source": "box_barge_wave_bending and hull_girder_deflection (slice 1)",
        }
        (args.out / f"{name}_slice1.json").write_text(
            json.dumps(reference, indent=2) + "\n", encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
