#!/usr/bin/env python3
r"""Render explicit load cases with the repository's offline input writers.

One row per case, as a CSV with headers or a YAML list of mappings. Supply
case_id and the union of the columns below. Units are part of each name.
All selected writers must succeed for a row to be published.

  --orcaflex MODEL   wave_height_m, wave_period_s, wave_heading_deg
                     SI Airy YAML or directory of numbered YAML sections
  --orcawave SPEC    wave_period_s, wave_heading_deg
                     single-vessel diffraction spec and adjacent GDF in m
  --openfoam TANK    wave_height_m, wave_period_s
                     2D StokesII tank, propagation along +x (heading 0)
                     Full inlet wave must clear the bed and tank top
                     using the OpenFOAM v2412 wavelength calculation.
  --calculix PATCH   load_n (total downward footprint load)
                     DeckPatch without pedestal in mm, N, MPa, explicit per_bay

Use propagation headings in degrees from +x, counterclockwise, [0, 360).
Unquoted YAML numbers in the matrix are read from their text, as in CSV
(0100000 is 100000, 12:30:00 refuses). In model YAML, tokens PyYAML tags
as numbers must be plain decimals. Text such as 08 can still parse as 8
in decimal fields.
See examples/load_case_matrix for the tank and patch fields. No solver runs.
Exit 1 for refused rows, 2 for input, count or publication errors. Use a
fresh destination for changed inputs. Identical reruns leave files untouched.

Example (from the project environment):
  python scripts/reusable/load_case_matrix.py examples/load_case_matrix/cases.csv \
    --orcaflex tests/solvers/orcaflex/modular_generator/goldens/typed/riser_top_tensioned \
    --orcawave examples/hydrodynamics/diffraction/full_qtf_cylinder/spec.yml \
    --openfoam examples/load_case_matrix/tank.yml \
    --calculix examples/load_case_matrix/patch.yml --expect 2 --out decks
"""

from __future__ import annotations

import argparse
import csv
import hashlib
import io
import json
import math
import re
import sys
from collections import Counter
from pathlib import Path
from tempfile import TemporaryDirectory

if __name__ == "__main__":
    sys.dont_write_bytecode = True
    sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "src"))

from digitalmodel.infrastructure.input_provenance import (
    bounded_leaves,
    load_bounded_yaml,
)


def require(ok, message):
    if not ok:
        raise ValueError(message)


def read_bytes(path):
    require(
        path.is_file() and not path.is_symlink(), f"expected regular file: {path.name}"
    )
    require(path.stat().st_size <= 8_000_000, f"input too large: {path.name}")
    return path.read_bytes()


DECIMAL = r"[+-]?(?:[0-9]+\.?[0-9]*|\.[0-9]+)(?:[Ee][+-]?[0-9]+)?"
# Plain decimal without a padded integer part, which YAML 1.1 reads as octal.
PLAIN_DECIMAL = r"[+-]?(?:(?:0|[1-9][0-9]*)(?:\.[0-9]*)?|\.[0-9]+)(?:[Ee][+-]?[0-9]+)?"
YAML_NUMBER = {"tag:yaml.org,2002:int", "tag:yaml.org,2002:float"}


def yaml_tokens(node, value, keep):
    """Undo YAML 1.1 implicit octal, sexagesimal, hex and underscore numbers.

    keep=True returns each unquoted numeric token as its source text, so the
    caller parses it like a CSV cell. keep=False refuses any such token that
    is not a plain decimal, so a padded or clock-style number cannot change.
    """
    import yaml

    if isinstance(node, yaml.MappingNode):
        for key, item in node.value:
            value[key.value] = yaml_tokens(item, value[key.value], keep)
    elif isinstance(node, yaml.SequenceNode):
        value[:] = [yaml_tokens(n, v, keep) for n, v in zip(node.value, value)]
    elif node.style is None and node.tag in YAML_NUMBER:
        if keep:
            return node.value
        require(
            re.fullmatch(PLAIN_DECIMAL, node.value),
            f"ambiguous YAML number {node.value!r}: write a plain decimal or quote it",
        )
    return value


def parse_yaml(raw, keep_numbers=False):
    import yaml

    value = load_bounded_yaml(
        raw, max_bytes=8_000_000, max_nodes=250_000, max_depth=40, max_aliases=0
    )
    # Bounds, tags, aliases and keys are checked above; compose the same text.
    node = yaml.compose(raw.decode("utf-8"), Loader=yaml.SafeLoader)
    return yaml_tokens(node, value, keep_numbers) if node is not None else value


def mapping(value, name):
    require(isinstance(value, dict), f"{name} must be a mapping")
    return value


def read_rows(path):
    raw = read_bytes(path)
    if path.suffix.lower() == ".csv":
        reader = csv.DictReader(
            io.StringIO(raw.decode("utf-8-sig"), newline=""), strict=True
        )
        names = reader.fieldnames
        require(
            names and all(names) and len(set(names)) == len(names),
            "CSV requires unique, nonempty column names",
        )
        rows = list(reader)
    else:
        require(
            path.suffix.lower() in {".yaml", ".yml"}, "expected .csv, .yaml or .yml"
        )
        rows = parse_yaml(raw, keep_numbers=True)
    require(isinstance(rows, list) and rows, "expected a nonempty list of cases")
    return rows


def number(value, key):
    """Return a finite float from decimal text or a plain int or float.

    Accepted domain: a str matching DECIMAL (CSV cells and unquoted YAML
    numeric tokens), or a Python int or float. bool, None, NumPy scalars,
    datetime, timedelta, complex and other text refuse. wave_heading_deg lies
    in [0, 360); every other key is finite and positive.
    """
    from digitalmodel.common import validate

    if isinstance(value, str):
        require(re.fullmatch(DECIMAL, value), f"{key} needs a decimal number")
        value = float(value)
    require(type(value) in (int, float), f"{key} must be a decimal number")
    try:
        if key == "wave_heading_deg":
            return validate.in_range(key, value, 0, 360, high_inclusive=False)
        return validate.positive(key, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def orcaflex(base, loads, out):
    # Generalize the fixed WaveDirection/WavePeriod loop in generate_wave_yaml_cases.py.
    # Keep the model's stage durations and all non-wave data.
    from digitalmodel.solvers.orcaflex.yaml_utils import OrcaFlexLoader, orcaflex_dump
    import yaml

    model = {}
    require(not base.is_symlink(), "expected regular model or directory")
    paths = [base]
    if base.is_dir():
        paths = sorted(
            p for p in base.iterdir() if re.fullmatch(r"[0-9].*\.ya?ml", p.name)
        )
    for path in paths:
        raw = read_bytes(path)
        section = mapping(parse_yaml(raw), path.name)
        require(not model.keys() & section.keys(), "duplicate OrcaFlex section")
        # Preserve native blank script fields separately from numeric defaults.
        model.update(yaml.load(raw, Loader=OrcaFlexLoader))
    require(
        mapping(model.get("General"), "General").get("UnitsSystem") == "SI",
        "OrcaFlex requires General.UnitsSystem: SI",
    )
    # No external dependency is copied for a standalone OrcaFlex deck.
    for keys, value in bounded_leaves(model, max_nodes=250_000, max_depth=40).items():
        if value and any(
            isinstance(k, str)
            and k.lower().endswith(
                (
                    "basefile",
                    "includefile",
                    "datafile",
                    "scriptfile",
                    "filename",
                    "restartingfrom",
                    "script",
                )
            )
            for k in keys
        ):
            raise ValueError(f"expected a standalone OrcaFlex model, found {keys}")
    require(
        any(
            isinstance(model.get(key), list)
            and model[key]
            and all(isinstance(obj, dict) and obj.get("Name") for obj in model[key])
            for key in (
                "Lines",
                "Vessels",
                "6DBuoys",
                "3DBuoys",
                "Shapes",
                "Constraints",
            )
        ),
        "expected a model with structural objects",
    )
    env = mapping(model.get("Environment"), "Environment")
    depth = env.get("SeabedOriginDepth", env.get("WaterDepth"))
    number(depth, "OrcaFlex water depth (m)")
    trains = env.get("WaveTrains", [env])
    require(isinstance(trains, list) and len(trains) == 1, "expected one wave train")
    wave = mapping(trains[0], "wave train")
    require(wave.get("WaveType") == "Airy", "expected an Airy wave train")
    wave.update(
        WaveHeight=loads["wave_height_m"],
        WavePeriod=loads["wave_period_s"],
        WaveDirection=loads["wave_heading_deg"],
    )
    deck = out / "model.yml"
    orcaflex_dump(model, deck)
    return deck


def orcawave(base, loads, out):
    from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
    from digitalmodel.hydrodynamics.diffraction.mesh_packaging import (
        iter_mesh_references,
    )
    from digitalmodel.hydrodynamics.diffraction.orcawave_backend import OrcaWaveBackend

    data = mapping(parse_yaml(read_bytes(base)), "diffraction spec")
    vessel = mapping(data.get("vessel"), "vessel")
    require(is_id(vessel.get("name")), "unsafe vessel name")
    geometry = mapping(vessel.get("geometry"), "geometry")
    require(
        geometry.get("length_units") == "m" and geometry.get("mesh_format") == "gdf",
        "OrcaWave requires a GDF in m",
    )
    require(
        {"water_depth", "water_density", "gravity"}
        <= mapping(data.get("environment"), "environment").keys(),
        "supply depth, density and gravity",
    )
    data["frequencies"] = {"input_type": "period", "values": [loads["wave_period_s"]]}
    data["wave_headings"] = {"values": [loads["wave_heading_deg"]]}
    spec = DiffractionSpec.model_validate(data)
    refs = list(iter_mesh_references(spec))
    require(len(refs) == 1, "expected one mesh without external auxiliary files")
    name = refs[0].mesh_file
    require(
        re.fullmatch(r"[A-Za-z0-9_-]+\.gdf", name, re.I),
        "expected adjacent GDF filename",
    )
    (out / name).write_bytes(read_bytes(base.parent / name))
    spec._source_dir = out
    return OrcaWaveBackend(high_precision=True).generate_single(spec, out)


def openfoam(base, loads, out):
    """Write a tank from a YAML file path and a load mapping to a directory path.

    Height (m), period (s), tank dimensions (m), times (s) and gauge positions
    (m) are positive finite decimals with at most six significant digits.
    Gauges lie within the tank length. Cell counts are positive YAML integers.
    Loads use number()'s decimal text or plain Python int/float domain, with
    optional zero heading (degrees) and an independent positive load (N).
    """
    from digitalmodel.common import validate
    from digitalmodel.solvers.openfoam.validation.wave_tank import (
        GRAVITY,
        WaveTankConfig,
        build_wave_tank_case,
    )

    require(
        isinstance(base, Path) and isinstance(out, Path),
        "expected tank and output paths",
    )
    loads = mapping(loads, "loads")
    wave_fields = {"wave_height_m", "wave_period_s"}
    require(
        wave_fields <= loads.keys() <= wave_fields | {"wave_heading_deg", "load_n"},
        "wrong tank load fields or units",
    )
    loads = {key: number(value, key) for key, value in loads.items()}
    require(loads.get("wave_heading_deg", 0) == 0, "2D tank requires heading 0")
    data = mapping(parse_yaml(read_bytes(base)), "tank")
    fields = {
        "depth_m",
        "tank_length_m",
        "tank_height_m",
        "end_time_s",
        "write_interval_s",
    }
    require(
        data.keys() == fields | {"nx", "nz", "gauges_x_m"}, "wrong tank fields or units"
    )
    for key in sorted(fields):
        data[key] = number(data[key], key)
    for key in ("nx", "nz"):
        require(type(data[key]) is int, f"{key} must be a positive integer")
        validate.positive(key, data[key])
    gauges = data["gauges_x_m"]
    require(isinstance(gauges, list) and gauges, "expected gauges_x_m list")
    gauges = [number(x, "gauge position") for x in gauges]
    require(max(gauges) <= data["tank_length_m"], "gauges must lie inside tank")
    # The repository tank writer serializes these fields with {:.6g}.
    for value in (
        loads["wave_height_m"],
        loads["wave_period_s"],
        *gauges,
        *(data[k] for k in sorted(fields)),
    ):
        require(
            float(format(value, ".6g")) == value,
            "tank requires at most six significant digits",
        )
    height, period = loads["wave_height_m"], loads["wave_period_s"]
    depth, top = data["depth_m"], data["tank_height_m"]
    # OpenFOAM v2412 StokesIWaveModel.C:74-88 fixes the iteration count.
    # The converged dispersion root used for absorption can differ materially.
    deep = validate.positive(
        "deep-water wavelength", GRAVITY * period * period / math.tau
    )
    wavelength = deep
    for _ in range(100):
        wavelength = deep * math.tanh(math.tau * depth / wavelength)
    k = math.tau / wavelength
    sigma = math.tanh(k * depth)
    # StokesIIWaveModel.C:68-73,109-137. With c = cos(phase), the level is
    # depth + A*c + B*(2*c^2 - 1). Its maximum is at 1 and minimum at the
    # vertex clipped to [-1, 1]. The ramp scales both harmonics together.
    a = height / 2
    b = validate.positive(
        "StokesII second harmonic",
        k * height * height * (3 - sigma**2) / (16 * sigma**3),
    )
    c = max(-1.0, -a / (4 * b))
    trough = depth + a * c + b * (2 * c**2 - 1)
    crest = depth + a + b
    require(
        0 < trough and crest < top,
        "OpenFOAM v2412 StokesII wave does not fit inside tank "
        f"(trough={trough:.10g} m, crest={crest:.10g} m, limits 0 and {top:g} m)",
    )
    config = WaveTankConfig(
        name=out.name,
        wave_height=height,
        wave_period=period,
        depth=depth,
        tank_length=data["tank_length_m"],
        tank_height=top,
        nx=data["nx"],
        nz=data["nz"],
        end_time=data["end_time_s"],
        write_interval=data["write_interval_s"],
        gauges_x=tuple(gauges),
    )
    build_wave_tank_case(config, out.parent)
    # waveModel.C:322-342 otherwise infers depth from the mesh's wetted
    # faces, which can differ from the depth used for the clearance check.
    properties = out / "constant/waveProperties"
    text = properties.read_text(encoding="utf-8")
    require("waterDepthRef" not in text, "unexpected tank reference depth")
    text, count = re.subn(
        r"(?m)^((?:inlet|outlet)\s*\{)", rf"\1\n    waterDepthRef   {depth:.6g};", text
    )
    require(count == 2, "expected inlet and outlet in waveProperties")
    properties.write_text(text, encoding="utf-8")
    required = {
        "0/U",
        "0/p_rgh",
        "0/alpha.water",
        "constant/waveProperties",
        "constant/transportProperties",
        "constant/turbulenceProperties",
        "constant/g",
        "system/blockMeshDict",
        "system/controlDict",
        "system/fvSchemes",
        "system/fvSolution",
        "system/setFieldsDict",
    }
    require(all((out / name).is_file() for name in required), "incomplete tank inputs")
    return out / "system/controlDict"


def calculix(base, loads, out):
    from digitalmodel.structural.fe.deck_patch import (
        DeckPatch,
        build_mesh,
        write_calculix,
    )

    data = mapping(parse_yaml(read_bytes(base)), "patch")
    require(
        data.pop("units", None) == ["mm", "N", "MPa"],
        "patch units must be [mm, N, MPa]",
    )
    per_bay = data.pop("per_bay", None)
    require(type(per_bay) is int and per_bay > 0, "per_bay must be a positive integer")
    require(
        "pedestal" not in data and "pedestal_load" not in data,
        "expected a patch without a pedestal",
    )
    patch = DeckPatch(**data, load_n=loads["load_n"])
    # Bound mesh allocation before build_mesh constructs coordinate arrays.
    size = patch.bay_spacing / per_bay
    nx = math.ceil(patch.length / size) + len(patch.girder_x) + 2
    ny = patch.n_bays * per_bay + 2
    nz = math.ceil((patch.girder_h or patch.web_h) / size) + 1
    require(
        nx * ny + nz * (nx * patch.n_bays + ny * len(patch.girder_x)) <= 100_000,
        "patch exceeds 100000 estimated elements",
    )
    mesh = build_mesh(patch, per_bay)
    require(
        math.isclose(math.fsum(mesh.nodal_fz.values()), -patch.load_n),
        "nodal forces do not sum to the requested load",
    )
    return write_calculix(patch, mesh, out / "patch.inp")


WRITERS = {
    "orcaflex": (orcaflex, {"wave_height_m", "wave_period_s", "wave_heading_deg"}),
    "orcawave": (orcawave, {"wave_period_s", "wave_heading_deg"}),
    "openfoam": (openfoam, {"wave_height_m", "wave_period_s"}),
    "calculix": (calculix, {"load_n"}),
}


def is_id(value):
    return (
        isinstance(value, str)
        and re.fullmatch(r"[A-Za-z0-9][A-Za-z0-9_-]{0,63}", value)
        and not re.fullmatch(r"CON|PRN|AUX|NUL|(?:COM|LPT)[0-9]", value, re.I)
    )


def inventory(root):
    files = {}
    for path in sorted(root.rglob("*")):
        require(not path.is_symlink(), "symlink in output")
        if not path.is_dir():
            require(path.is_file(), "expected regular files")
            files[path.relative_to(root).as_posix()] = hashlib.sha256(
                path.read_bytes()
            ).hexdigest()
    return files


def render(rows, models, root):
    fields = set().union(*(WRITERS[name][1] for name in models))
    ids = [row.get("case_id") if isinstance(row, dict) else None for row in rows]
    counts = Counter(key.lower() for key in ids if is_id(key))
    accepted, refused = [], []
    for index, (row, key) in enumerate(zip(rows, ids), start=1):
        try:
            require(
                is_id(key), "expected a safe case_id of 1-64 letters, digits, _ or -"
            )
            require(counts[key.lower()] == 1, "duplicate case_id")
            require(
                row.keys() == fields | {"case_id"},
                f"expected case_id and exact unit columns {sorted(fields)}",
            )
            loads = {name: number(row[name], name) for name in sorted(fields)}
            with TemporaryDirectory(dir=root) as staging:
                decks = {}
                for name, base in models.items():
                    out = Path(staging) / name
                    out.mkdir()
                    try:
                        entry = WRITERS[name][0](base, loads, out)
                    except (
                        ValueError,
                        TypeError,
                        KeyError,
                        ArithmeticError,
                        FileNotFoundError,
                    ) as exc:
                        reason = str(exc).replace(str(out), name)
                        raise ValueError(f"{name}: {reason}") from exc
                    files = inventory(out)
                    require(
                        entry.is_file() and entry.stat().st_size,
                        f"{name} wrote no deck",
                    )
                    decks[name] = {
                        "entry": entry.relative_to(out).as_posix(),
                        "files": files,
                    }
                Path(staging).rename(root / key)
            accepted.append({"case_id": key, "loads": loads, "decks": decks})
        except (ValueError, ArithmeticError) as exc:
            refused.append(
                {
                    "row": index,
                    "case_id": key if isinstance(key, str) else None,
                    "reason": str(exc),
                }
            )
    expected = len(rows) * len(models)
    expected_paths = {
        f"{case['case_id']}/{name}" for case in accepted for name in models
    }
    generated = {p.relative_to(root).as_posix() for p in root.glob("*/*") if p.is_dir()}
    require(
        generated == expected_paths, "generated directories do not match accepted cases"
    )
    actual = len(generated)
    require(actual + len(refused) * len(models) == expected, "unaccounted cases")
    return {
        "rows": len(rows),
        "solvers": list(models),
        "expected_decks": expected,
        "generated_decks": actual,
        "count_ok": actual == expected,
        "cases": accepted,
        "refused": refused,
    }


def main(argv=None):
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("matrix", type=Path)
    for name in WRITERS:
        parser.add_argument("--" + name, type=Path, metavar="MODEL")
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument(
        "--expect", type=int, help="require exactly this many input rows"
    )
    parser.add_argument(
        "--dry",
        action="store_true",
        help="render in temporary storage and print manifest only",
    )
    args = parser.parse_args(argv)
    models = {name: getattr(args, name) for name in WRITERS if getattr(args, name)}
    try:
        require(models, "select at least one solver model")
        rows = read_rows(args.matrix)
        require(
            args.expect is None or len(rows) == args.expect,
            f"expected {args.expect} cases, found {len(rows)}",
        )
        target = args.out
        require(
            not target.is_symlink() and not any(p.is_symlink() for p in target.parents),
            "refusing symlink destination",
        )
        require(
            not target.exists() or target.is_dir(), "destination must be a directory"
        )
        existing = target.is_dir() and any(target.iterdir())
        if existing:
            previous = target / "manifest.json"
            require(
                previous.is_file() and not previous.is_symlink(),
                "nonempty destination without a regular manifest.json",
            )
        if not args.dry:
            target.parent.mkdir(parents=True, exist_ok=True)
        with TemporaryDirectory(dir=None if args.dry else target.parent) as temp:
            root = Path(temp) / "decks"
            root.mkdir()
            manifest = render(rows, models, root)
            text = json.dumps(manifest, indent=2, sort_keys=True, allow_nan=False)
            (root / "manifest.json").write_text(text + "\n", encoding="utf-8")
            if existing:
                require(
                    previous.read_bytes() == (root / "manifest.json").read_bytes()
                    and inventory(target) == inventory(root),
                    "destination differs, choose a fresh --out directory",
                )
            elif not args.dry:
                root.rename(target)
            for failure in manifest["refused"]:
                print(f"row {failure['row']}: {failure['reason']}", file=sys.stderr)
            print(text)
            return int(bool(manifest["refused"]))
    except (OSError, ValueError, csv.Error, ImportError) as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    sys.exit(main())
