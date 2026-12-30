# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Write licensed-run inputs and instructions for the reference load cases.

    python scripts/fowt/write_iea15_run_packages.py <output_dir> [<wamit_dir>]

For each load case: ``spec.yml``, the generated OrcaFlex model (``model/``)
and ``run.md`` with the exact settings, the expected comparators and their
tolerances. Cases with waves need the public WAMIT files
alongside the first-order ``*_1stOrder.out.wamit`` text output. When
``wamit_dir`` is given, their SHA-256 digests are verified against the pinned
revision before anything is written, and the verified bytes are written into
``hydro/`` of those packages;
the text output is renamed to ``.out`` for the importer. Without that
directory, wave packages still require external hydrodynamic inputs.
Nothing is run or confirmed to load in the licensed solver.
"""
from __future__ import annotations

import hashlib
import json
import math
import sys
from pathlib import Path

import numpy as np
import yaml

from digitalmodel.floating_wind.fowt_static_checks import (
    equilibrium,
    model_from_spec,
    run_checks,
    tower_top_deflection,
)
from digitalmodel.floating_wind.iea15_mass_basis import mass_basis
from digitalmodel.floating_wind.iea15_orcaflex_spec import (
    build_flexible_spec,
    build_spec,
    WAVE_CASES,
    load_case_specs,
    load_sources,
    thrust_at,
)
from digitalmodel.floating_wind.run_package_folder import (
    prepare_case_folder,
    record_case_folder,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema.fowt import FowtSpec

COMMIT = "e4993d63de10f165389534461dd544006750fe60"
WAMIT = ["IEA-15-240-RWT-UMaineSemi.1", "IEA-15-240-RWT-UMaineSemi.3",
         "IEA-15-240-RWT-UMaineSemi.hst"]
WAMIT_OUTPUT = f"{Path(WAMIT[0]).stem}_1stOrder.out.wamit"
WAMIT_IMPORT = Path(WAMIT_OUTPUT).with_suffix("").name
WAMIT.append(WAMIT_OUTPUT)
# Expected bytes of the packaged files at COMMIT (HydroData folder), pinned
# independently of any supplied copy. The .1 and .hst values equal the
# extractor's pins for the same revision; the .3 and first-order output values
# are the SHA-256 of the public files at COMMIT, read 2026-11-13.
WAMIT_SHA256 = {
    "IEA-15-240-RWT-UMaineSemi.1":
        "bca0d60c95c9ab59a15980c4cdcf335f529ce51dd84f6e3a5c0b8d30b2295b92",
    "IEA-15-240-RWT-UMaineSemi.3":
        "a6fd78f6cb35dcbb79ab82982cee5c5abd11ca6ddc44b6f6f8d657032fb1ed35",
    "IEA-15-240-RWT-UMaineSemi.hst":
        "658421641ad3b523827c1b3f2faa16ec276e2298fc795c583e6350241ca76e27",
    "IEA-15-240-RWT-UMaineSemi_1stOrder.out.wamit":
        "89f85beedfcb5aaaed6fc99dfa03d6639a9cc062ec460a56d3f08e7988d989d4",
}
ALLEN = "Allen et al. (2020) NREL/TP-5000-76773"


def verify_wamit_sources(folder: Path) -> dict[str, bytes]:
    """Return the supplied hydrodynamic files, refusing bytes not the pinned revision's.

    Run before any package is written or replaced: the packages attribute these
    files to COMMIT, and the package manifest records only what was written.
    The returned bytes are the ones hashed; packages write exactly these, so a
    file replaced after verification cannot reach a package.
    """
    verified = {}
    for name in WAMIT:
        content = (folder / name).read_bytes()
        if hashlib.sha256(content).hexdigest() != WAMIT_SHA256[name]:
            raise ValueError(f"WAMIT source digest mismatch: {name} is not the file at "
                             f"commit {COMMIT}")
        verified[name] = content
    return verified


def _kn(value: float) -> str:
    return f"{value / 1000.0:,.0f} kN"


def expectations(basis: dict, data: dict) -> tuple[dict, dict]:
    spec = build_spec(basis, data)
    turbine = data["turbine"]
    hub = np.array([turbine["hub_overhang"]["value"], 0.0, turbine["hub_height"]["value"]])
    tilt = turbine["shaft_tilt"]["value"]
    rated = basis["turbine"]["rated_rotor_thrust"]["value"]
    r = run_checks(spec, data, rated, hub.tolist(), tilt)
    op_wind = basis["environment"]["operating"]["wind_speed"]["value"]
    op = equilibrium(model_from_spec(spec), thrust_at(data, op_wind), hub, tilt)
    still = r["still_water"]["position"]
    eq = {"surge": float(still[0]), "heave": float(still[2]),
          "pitch": float(math.degrees(still[4]))}
    return eq, {"checks": r, "operating_mean": op, "operating_thrust": thrust_at(data, op_wind),
                "mass_basis": mass_basis(spec, basis)}


def run_md(name: str, spec: dict, eq: dict, x: dict, basis: dict) -> str:
    r = x["checks"]
    periods = r["natural"]["periods"]
    published = basis["published"]["natural_periods"]["value"]
    pre = basis["mooring"]["published_pretension"]["value"]
    still = r["still_water"]
    masses = x["mass_basis"]
    head = [f"# {name}", "",
            "IEA 15 MW reference turbine on the UMaine VolturnUS-S semi-submersible, rigid",
            "representation, generated by the digitalmodel OrcaFlex modular generator",
            "(fowt model type). Units: te, kN, m, s, degree.", "",
            "## Run", "",
            "1. Open `model/master.yml` in OrcaFlex. Record the OrcaFlex version and whether",
            "   the model loads without errors or warnings. If loading fails at a line",
            "   connection to a 6D buoy, see issue #3971.",
            ]
    lines: list[str] = []
    if name == "LC0_statics":
        lines += ["2. Run statics only.", "",
                  "## Expected (licence-free hand calculation, same model data)", "",
                  "| Quantity | Expected | Tolerance | Other comparator |", "|---|---|---|---|",
                  f"| Vessel surge | {eq['surge']:.3f} m | 0.05 m | none published |",
                  f"| Vessel heave | {eq['heave']:.3f} m | 0.05 m | {ALLEN} section 1 and "
                  "Table 1: 20 m draft (heave 0) at "
                  f"{masses['published_system_mass'] / 1e3:,.0f} t with "
                  f"{_kn(masses['published_vertical_pretension'])} vertical pretension; does not "
                  f"apply to this model's {masses['system_mass'] / 1e3:,.1f} t "
                  f"({100 * masses['deviation']:+.2f} %), which gives the expected value; at the "
                  "published mass the calculation gives "
                  f"{masses['still_water_heave_at_published_mass']:.3f} m |",
                  f"| Vessel pitch (rotation about y) | {eq['pitch']:.3f} deg | 0.1 deg | none published |"]
        for k, line in enumerate(still["lines"]):
            lines.append(f"| Mooring{k + 1} End A effective tension | {_kn(line['tension'])} | 2 % "
                         f"| {_kn(pre)}, {ALLEN} Table 6, tolerance 2 % |")
        undisplaced = ", ".join(_kn(v) for v in masses["fairlead_tensions_undisplaced"])
        lines += ["", "The tensions are at the sunk and trimmed equilibrium. At the undisplaced",
                  f"position the same lines carry {undisplaced}. The sinkage follows from the",
                  "system mass, which is above the published value (see the example README)."]
    elif "decay" in name:
        mode = name.split("_")[1]
        i = {"surge": 0, "heave": 2, "pitch": 4}[mode]
        lines += ["2. Statics: the vessel is excluded from statics (IncludedInStatics: None) and",
                  "   starts displaced from the hand-calculated equilibrium as set in the model:",
                  f"   InitialPosition {spec['fowt']['hull']['initial_position']}, Orientation "
                  f"{spec['fowt']['hull']['initial_orientation']}.",
                  f"3. Run dynamics: stages {spec['simulation']['stages']} s, time step "
                  f"{spec['simulation']['time_step']} s, still water, no wind.",
                  f"4. Extract the vessel {mode} time history; take the mean period between",
                  "   successive up-crossings of the mean over the first three full cycles.", "",
                  "## Expected", "",
                  "| Quantity | Expected | Tolerance | Comparator |", "|---|---|---|---|",
                  f"| {mode} period | {periods[mode]:.2f} s (hand calculation, coupled "
                  "surge-heave-pitch, A(omega) iterated) | 5 % | "
                  f"{published[i]:.2f} s, {ALLEN} Table 11, tolerance "
                  f"{'10' if mode == 'surge' else '5'} % |"]
    elif name == "LC4a_rated_thrust_statics":
        f = r["loaded_free"]
        lines += ["2. Run statics only. The Hub load point carries the rated thrust "
                  f"({_kn(r['thrust'])}) along the tilted shaft.", "",
                  "## Expected (hand calculation)", "",
                  "| Quantity | Expected | Tolerance |", "|---|---|---|",
                  f"| Vessel surge | {f['position'][0]:.2f} m | 3 % |",
                  f"| Vessel heave | {f['position'][2]:.3f} m | 0.05 m |",
                  f"| Vessel pitch | {math.degrees(f['position'][4]):.2f} deg | 3 % |"]
        for k, line in enumerate(f["lines"]):
            lines.append(f"| Mooring{k + 1} End A effective tension | {_kn(line['tension'])} | 3 % |")
        lines += ["", "No published offset is tabulated (Allen et al. section 3.1 gives a "
                  "figure only)."]
    else:
        lines += ["2. Before statics, use the vessel type WAMIT data importer and select",
                  f"   `hydro/{WAMIT_IMPORT}` (the first-order text output, renamed",
                  "   from `.out.wamit`). The `.1`, `.3` and `.hst` files are retained for",
                  "   reference; they are not the file selected by this importer. If `hydro/`",
                  "   is absent, supply these files from the pinned public source first.",
                  "   Save the generated mass, centre of mass, displaced volume, centre of",
                  "   buoyancy, hydrostatic stiffness and other damping before import.",
                  "   Temporarily set the vessel type centre of mass to [0, 0, 0], matching",
                  "   the centre in the source output and the common hull datum. On the",
                  "   requested data page select first-order load RAOs only. Preserve the",
                  "   screened added mass and damping. Leave displacement RAOs, QTFs and",
                  "   mass properties unselected.",
                  "   Restore the saved generated properties afterwards. Confirm added mass,",
                  "   damping and load RAO origins and phase origins are all [0, 0, 0]; do not",
                  "   accept an origin shift caused by the rigid whole-system centre of mass.",
                  "   Use length scale 1 m and water density 1.025 te/m3. Record import warnings",
                  "   and overwritten values. The licensed import has not been exercised.",
                  "   The generated vessel type has first-order wave loading switched off,",
                  "   because it carries no load RAOs until this import. After the import,",
                  "   switch on the vessel's included effect Wave load (1st order).",
                  "3. Confirm the wave train reads JONSWAP with the Hs, Tp and gamma below.",
                  f"4. Run statics, then dynamics: stages {spec['simulation']['stages']} s.", "",
                  "## Settings", "",
                  f"- Waves: {spec['environment']['waves']}; raw "
                  f"{spec['environment']['raw_properties']['WaveTrains'][0]}",
                  f"- Wind: {spec['environment']['wind']} (no wind load is applied to the vessel)"]
        if name == "LC4_operating":
            mean = x["operating_mean"]["position"]
            lines += [f"- Rotor thrust {_kn(x['operating_thrust'])} (steady WISDEM value at "
                      f"{spec['fowt']['rotor_thrust']['wind_speed']} m/s).", "",
                      "## Expected", "",
                      "| Quantity | Expected | Tolerance | Comparator |", "|---|---|---|---|",
                      f"| Mean surge | {mean[0]:.2f} m | 5 % | hand calculation (steady thrust, "
                      "no mean drift) |",
                      f"| Mean pitch | {math.degrees(mean[4]):.2f} deg | 5 % | hand calculation |",
                      "| Surge, heave, pitch standard deviation | record | none | no tabulated "
                      "public value |",
                      "", "The mean wave drift load is not included (no QTF data in the model)."]
        else:
            lines += ["", "## Limitations", "",
                      "The parked rotor, nacelle and tower wind drag are not represented (no",
                      "Turbine object, vessel wind load off), and the mean wave drift load is",
                      "not included. The run gives the first-order wave response of the moored",
                      "hull only. It is not a DLC 6.1 result. Record mean, standard deviation",
                      "and maxima of surge, heave, pitch and Mooring1 to Mooring3 End A tension;",
                      "no tabulated public comparator exists."]
    lines += ["", "## Record", "",
              "Return the OrcaFlex version, the load and statics messages, the values in the",
              "table above, and the `.sim` file size. Do not describe the model as validated",
              "beyond the checks listed."]
    return "\n".join(head + lines) + "\n"


def flexible_case(basis: dict, data: dict) -> tuple[dict, str]:
    """LC0 with the flexible representation: spec and run.md."""
    spec = build_flexible_spec(basis, data, name="LC0_flexible_statics", stages=[10, 100])
    model = model_from_spec(spec)
    still = equilibrium(model)
    q = still["position"]
    deflection = tower_top_deflection(FowtSpec(**spec["fowt"]), (q[3], q[4], q[5]))
    top = spec["fowt"]["tower"]["base_elevation"] + sum(
        s["length"] for s in spec["fowt"]["tower"]["sections"])
    lines = [
        "# LC0_flexible_statics", "",
        "IEA 15 MW reference turbine on the UMaine VolturnUS-S semi-submersible, flexible",
        "representation (platform-only Vessel, finite-element Tower line, lumped RNA 6D",
        "buoy), generated by the digitalmodel OrcaFlex modular generator (fowt model",
        "type). Units: te, kN, m, s, degree.", "",
        "## Run", "",
        "1. Open `model/master.yml` in OrcaFlex. Record the OrcaFlex version and whether",
        "   the model loads without errors or warnings. The generated file lists the",
        "   Tower line, whose End A connects to the RNA buoy, before the 6D buoys",
        "   (issue #3971). If loading fails there, record the message; moving the",
        "   `6DBuoys` block above `Lines` in `includes/20_generic_objects.yml` is the",
        "   change that issue proposes. The RNA's principal moments sit on the",
        "   massless child buoy `RNA inertia`, connected to `RNA` and oriented on the",
        "   tensor's principal axes. Record whether OrcaFlex reports that child as",
        "   rigidly attached and whether its moments enter the RNA's rigid-body",
        "   inertia; the help pages read do not state it. Statics do not depend on it.",
        "2. Run statics only.",
        "3. Express the RNA buoy origin (the tower top) in vessel axes and subtract",
        f"   (0, 0, {top:.3f}) m to obtain the tower-top displacement relative to the hull.", "",
        "## Expected (licence-free hand calculation, same model data)", "",
        "| Quantity | Expected | Tolerance | Basis |", "|---|---|---|---|",
        f"| Vessel surge | {q[0]:.3f} m | 0.05 m | rigid-equivalent body; equals the rigid LC0 |",
        f"| Vessel heave | {q[2]:.3f} m | 0.05 m | as above |",
        f"| Vessel pitch | {math.degrees(q[4]):.3f} deg | 0.1 deg | as above |",
        f"| Tower-top displacement, vessel x | {deflection['top_displacement_x']:.3f} m | 10 % "
        "| first-order cantilever, base fixed to the hull, P-delta excluded |",
        f"| Tower-top rotation about vessel y | "
        f"{math.degrees(deflection['top_rotation_about_y']):.3f} deg | 10 % | as above |",
    ]
    for k, line in enumerate(still["lines"]):
        lines.append(f"| Mooring{k + 1} End A effective tension | {_kn(line['tension'])} | 2 % "
                     "| rigid-equivalent body |")
    lines += ["", "P-delta is expected to raise the tower-top values by a few per cent; a",
              "difference above 10 % indicates a modelling or convention difference to report.",
              "", "## Record", "",
              "Return the OrcaFlex version, the load and statics messages, the values in the",
              "table above, and the `.sim` file size. Do not describe the model as validated",
              "beyond the checks listed."]
    return spec, "\n".join(lines) + "\n"


def main(argv: list[str]) -> int:
    out = Path(argv[1])
    wamit = Path(argv[2]) if len(argv) > 2 else None
    verified = verify_wamit_sources(wamit) if wamit is not None else None
    basis, data = load_sources()
    eq, x = expectations(basis, data)
    cases = load_case_specs(basis, data, eq)
    index = []
    for name, spec in cases.items():
        folder = out / name
        # Never delete a package wholesale: saved solver results may sit in it.
        prepare_case_folder(folder)
        (folder / "spec.yml").write_text(yaml.safe_dump(spec, sort_keys=False, width=100),
                                         encoding="utf-8", newline="\n")
        ModularModelGenerator(folder / "spec.yml").generate(folder / "model")
        needs_hydro = name in WAVE_CASES
        generated = {"spec.yml", "run.md"}
        if needs_hydro and verified is not None:
            (folder / "hydro").mkdir()
            for file, content in verified.items():
                destination = WAMIT_IMPORT if file == WAMIT_OUTPUT else file
                (folder / "hydro" / destination).write_bytes(content)
                generated.add(f"hydro/{destination}")
        (folder / "run.md").write_text(run_md(name, spec, eq, x, basis), encoding="utf-8",
                                       newline="\n")
        record_case_folder(folder, generated=generated)
        digest = hashlib.sha256((folder / "model" / "includes" / "20_generic_objects.yml")
                                .read_bytes()).hexdigest()
        index.append({"case": name, "needs_wamit_import": needs_hydro,
                      "objects_sha256": digest})
    spec, text = flexible_case(basis, data)
    folder = out / "LC0_flexible_statics"
    prepare_case_folder(folder)  # never deletes files the writer did not produce
    (folder / "spec.yml").write_text(yaml.safe_dump(spec, sort_keys=False, width=100),
                                     encoding="utf-8", newline="\n")
    ModularModelGenerator(folder / "spec.yml").generate(folder / "model")
    (folder / "run.md").write_text(text, encoding="utf-8", newline="\n")
    record_case_folder(folder, generated={"spec.yml", "run.md"})
    digest = hashlib.sha256((folder / "model" / "includes" / "20_generic_objects.yml")
                            .read_bytes()).hexdigest()
    index.append({"case": "LC0_flexible_statics", "needs_wamit_import": False,
                  "objects_sha256": digest})
    (out / "index.json").write_text(json.dumps(
        {"reference_commit": COMMIT, "equilibrium": eq, "cases": index}, indent=1) + "\n",
        encoding="utf-8", newline="\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
