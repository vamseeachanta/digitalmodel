"""Extract the NREL 5 MW / OC3-Hywind spar hydrodynamic values for the generator.

    python scripts/fowt/extract_oc3_generator_data.py <raw_dir> <output_folder>

Writes ``generator_data.yml`` and ``wave_excitation_all_headings.csv`` (Spar.3 at
every heading, -180 to 180 deg in 10 deg steps, pinned in the YAML by its
SHA-256) into ``output_folder``; the YAML is in the layout of the OC4
folder (``docs/domains/orcaflex/wind/fowt-oc4/generator_data.yml``), so a later
OC3 builder can share the spec builder. ``basis.yml`` of the OC3 folder is not
written here; it holds the mass and mooring values.

Source: OpenFAST/r-test at the pinned revision (Apache-2.0): WAMIT
``Spar.hst``, ``Spar.1`` and ``Spar.3`` (wave excitation: heading 0, and
headings 0 to 180 deg in 30 deg steps for all six modes) and the HydroDyn input of case
5MW_OC3Spar_DLL_WTurb_WavesIrr (PtfmVol0, WAMITULEN, AddCLin, AddBLin,
AddBQuad, and the strip-theory members: member joints, cylindrical property
sets, simple cylindrical-member coefficients (model 1) and members). The definition report (Jonkman 2010, NREL/TP-500-47535) was not
read; no value here is taken from it.

``raw_dir`` holds the r-test files under their base names. Their SHA-256
digests are verified against the pinned values before parsing; any other
bytes are refused.
"""
from __future__ import annotations

import hashlib
import sys
from pathlib import Path

import yaml

COMMIT = "dd5feaaaa500ba7283140107806300d551cff0a7"
R = "OpenFAST/r-test"
FILES = {
    "hst": "glue-codes/openfast/5MW_Baseline/HydroData/Spar.hst",
    "wamit1": "glue-codes/openfast/5MW_Baseline/HydroData/Spar.1",
    "wamit3": "glue-codes/openfast/5MW_Baseline/HydroData/Spar.3",
    "hydrodyn": "glue-codes/openfast/5MW_OC3Spar_DLL_WTurb_WavesIrr/"
                "NRELOffshrBsline5MW_OC3Hywind_HydroDyn.dat",
}
# Expected bytes at COMMIT, pinned independently of the generated output;
# verified before any file is parsed.
EXPECTED_SHA256 = {
    "hst": "acdb81125dda17a8f94e8de9fe85dcceb8af62b516d0d96496792d94f5325ccf",
    "wamit1": "4e0ce3cd0acee4b6814bbc8db999f2c7063ff6bfc4a5dce364564d32c97f68c0",
    "wamit3": "76e3e22d3a8db60a999a2009e05b8242ba1955d3671f8f0325ffe01716b355a0",
    "hydrodyn": "833f81437077c99f0a2f7de1fc8d821919803086e601a83e0167798dc8326f11",
}


def src(key: str, where: str) -> str:
    return f"{R}; {FILES[key]}; {where}; commit {COMMIT}"


def item(value, unit: str, source: str) -> dict:
    return {"value": value, "unit": unit, "source": source}


def text(path: Path) -> list[str]:
    return path.read_text(encoding="utf-8").split("\n")


def value(path: Path, label: str) -> float:
    for line in text(path):
        parts = line.split()
        if len(parts) > 1 and parts[1] == label:
            return float(parts[0])
    raise KeyError(label)


def matrix(path: Path, label: str) -> tuple[list[list[float]], int]:
    """6 x 6 HydroDyn matrix whose first row carries ``label``; returns it and its line number."""
    lines = text(path)
    start = next(k for k, line in enumerate(lines)
                 if len(line.split()) > 6 and line.split()[6] == label)
    rows = [[float(x) for x in lines[start + r].split()[:6]] for r in range(6)]
    return rows, start + 1


def _cell(token: str):
    if token.upper() in ("TRUE", "FALSE"):
        return token.upper() == "TRUE"
    number = float(token)
    return int(number) if "." not in token and "e" not in token.lower() else number


def _columns(names: list[str], units: list[str]) -> list[str]:
    return [n if u.strip("()") in ("-", "switch", "flag") else f"{n} {u.strip('()')}"
            for n, u in zip(names, units)]


def section_table(path: Path, marker: str, count_label: str) -> tuple[list[str], list[list], int]:
    """HydroDyn table after the ``marker`` section line: count line, names, units, rows.

    Returns the column names (with units), the rows and the 1-based line of the
    first row.
    """
    lines = text(path)
    start = next(k for k, line in enumerate(lines) if marker in line and line.startswith("-"))
    count_line = lines[start + 1].split()
    if len(count_line) < 2 or count_line[1] != count_label:
        raise KeyError(f"{count_label} not after {marker}")
    n = int(count_line[0])
    units = lines[start + 3].split()
    names = lines[start + 2].split()[:len(units)]
    rows = [[_cell(t) for t in lines[start + 4 + r].split()[:len(units)]] for r in range(n)]
    return _columns(names, units), rows, start + 5


def simple_coefficients(path: Path, marker: str) -> tuple[dict, int]:
    """One-row HydroDyn simple-coefficient table: names, units, values."""
    lines = text(path)
    start = next(k for k, line in enumerate(lines) if marker in line and line.startswith("-"))
    names, values = lines[start + 1].split(), lines[start + 3].split()
    if len(names) != len(values):
        raise ValueError(f"{marker}: {len(names)} names, {len(values)} values")
    return {n: float(v) for n, v in zip(names, values)}, start + 4


def read_hst(path: Path) -> list[list[float]]:
    m = [[0.0] * 6 for _ in range(6)]
    for line in text(path):
        p = line.split()
        if len(p) == 3:
            m[int(p[0]) - 1][int(p[1]) - 1] = float(p[2])
    return m


def read_wamit1(path: Path):
    blocks: dict[float, dict] = {}
    for line in text(path):
        p = line.split()
        if len(p) < 4:
            continue
        period, i, j = float(p[0]), int(p[1]) - 1, int(p[2]) - 1
        e = blocks.setdefault(period, {"a": [[0.0] * 6 for _ in range(6)],
                                       "b": [[0.0] * 6 for _ in range(6)]})
        e["a"][i][j] = float(p[3])
        if len(p) > 4:
            e["b"][i][j] = float(p[4])
    zero, infinite = blocks.pop(-1.0)["a"], blocks.pop(0.0)["a"]
    rows = [[t, b["a"][0][0], b["a"][2][2], b["a"][4][4], b["a"][0][4], b["a"][5][5],
             b["b"][0][0], b["b"][2][2], b["b"][4][4], b["b"][0][4], b["b"][5][5]]
            for t, b in sorted(blocks.items())]
    return zero, infinite, rows


def read_wamit3(path: Path, heading: float = 0.0) -> list[list[float]]:
    """Rows [period, |X1|, phase1, |X3|, phase3, |X5|, phase5] at one wave heading.

    WAMIT .3 columns: period, heading, mode, |X|, phase (deg), Re, Im.
    """
    by_period: dict[float, dict[int, tuple[float, float]]] = {}
    for line in text(path):
        p = line.split()
        if len(p) < 7 or float(p[1]) != heading:
            continue
        by_period.setdefault(float(p[0]), {})[int(p[2])] = (float(p[3]), float(p[4]))
    return [[t, *m[1], *m[3], *m[5]] for t, m in sorted(by_period.items())]


#: Headings written to the per-heading table in generator_data.yml, deg (all headings: ALL_HEADINGS).
HEADINGS = (0.0, 30.0, 60.0, 90.0, 120.0, 150.0, 180.0)


def read_wamit3_all_modes(path: Path, heading: float) -> list[list[float]]:
    """Rows [period, |X1|, phase1, ..., |X6|, phase6] at one wave heading."""
    by_period: dict[float, dict[int, tuple[float, float]]] = {}
    for line in text(path):
        p = line.split()
        if len(p) < 7 or float(p[1]) != heading:
            continue
        by_period.setdefault(float(p[0]), {})[int(p[2])] = (float(p[3]), float(p[4]))
    if not by_period:
        raise KeyError(f"heading {heading} not in {path.name}")
    return [[t, *(v for mode in range(1, 7) for v in m[mode])]
            for t, m in sorted(by_period.items())]


#: Every heading of the WAMIT .3 files of these cases, deg.
ALL_HEADINGS = tuple(float(h) for h in range(-180, 181, 10))
#: Written beside generator_data.yml: the full table there would come to about
#: 979 kB for the spar, against the 1000 kB pre-commit file limit.
ALL_HEADINGS_FILE = "wave_excitation_all_headings.csv"
EXCITATION_COLUMNS = ["period s"] + [c for m in range(1, 7)
                                     for c in (f"|X{m}|", f"phase{m} deg")]


def wamit3_all_headings_csv(path: Path) -> str:
    """CSV of every heading of a WAMIT .3 file: heading, period, |X| and phase of modes 1 to 6."""
    found = sorted({float(p.split()[1]) for p in text(path) if len(p.split()) >= 7})
    if tuple(found) != ALL_HEADINGS:
        raise ValueError(f"{path.name}: headings {found} are not -180 to 180 deg in 10 deg steps")
    lines = [",".join(["heading deg", *EXCITATION_COLUMNS])]
    for h in ALL_HEADINGS:
        lines += [",".join(repr(v) for v in (h, *row)) for row in read_wamit3_all_modes(path, h)]
    return "\n".join(lines) + "\n"


def all_headings_entry(csv_text: str, source: str) -> dict:
    """The generator_data.yml entry that pins the all-headings CSV by its SHA-256."""
    return {
        "file": ALL_HEADINGS_FILE,
        "sha256": hashlib.sha256(csv_text.encode("utf-8")).hexdigest(),
        "columns": ["heading deg", *EXCITATION_COLUMNS],
        "headings_deg": list(ALL_HEADINGS),
        "unit": "X/(rho g A L^m), m = 2 forces, 3 moments; A wave amplitude; L=1 m; "
                "phase in degrees as written by WAMIT",
        "source": source,
    }


def build(raw: Path) -> dict:
    names = {k: raw / Path(v).name for k, v in FILES.items()}
    digests = {k: hashlib.sha256(p.read_bytes()).hexdigest() for k, p in names.items()}
    for key, digest in digests.items():
        if digest != EXPECTED_SHA256[key]:
            raise ValueError(f"source digest mismatch: {names[key].name}")
    hd = names["hydrodyn"]
    add_c, add_c_line = matrix(hd, "AddCLin")
    add_b, add_b_line = matrix(hd, "AddBLin")
    add_q, add_q_line = matrix(hd, "AddBQuad")
    zero, infinite, rows = read_wamit1(names["wamit1"])
    joints, joint_rows, joint_line = section_table(hd, "MEMBER JOINTS", "NJoints")
    props, prop_rows, prop_line = section_table(
        hd, "CYLINDRICAL MEMBER CROSS-SECTION PROPERTIES", "NPropSetsCyl")
    simple, simple_line = simple_coefficients(
        hd, "SIMPLE CYLINDRICAL-MEMBER HYDRODYNAMIC COEFFICIENTS (model 1)")
    members, member_rows, member_line = section_table(hd, "MEMBERS ---", "NMembers")
    return {
        "description": "Hydrodynamic values for the OC3-Hywind spar (NREL 5 MW).",
        "reference_commit": COMMIT,
        "retrieved": "2026-12-25",
        "source_url": f"https://github.com/OpenFAST/r-test/tree/{COMMIT}",
        "licence": "Apache License 2.0 (LICENSE at the pinned revision)",
        "extraction": "scripts/fowt/extract_oc3_generator_data.py",
        "source_sha256": {FILES[k]: digest for k, digest in digests.items()},
        "hydrodynamics": {
            "wamit_length_scale": item(value(hd, "WAMITULEN"), "m", src("hydrodyn", "WAMITULEN")),
            "reference_volume": item(value(hd, "PtfmVol0"), "m^3", src("hydrodyn", "PtfmVol0")),
            "hydrostatic_stiffness_nondimensional": item(
                read_hst(names["hst"]), "C/(rho g L^k); L=1 m", src("hst", "all entries")),
            "added_mass_zero_frequency_nondimensional": item(
                zero, "A/(rho L^k); L=1 m", src("wamit1", "period -1 (zero frequency)")),
            "added_mass_infinite_frequency_nondimensional": item(
                infinite, "A/(rho L^k); L=1 m", src("wamit1", "period 0 (infinite frequency)")),
            "radiation_by_period_nondimensional": {
                "columns": ["period s", "A11", "A33", "A55", "A15", "A66",
                            "B11", "B33", "B55", "B15", "B66"],
                "unit": "A/(rho L^k); B/(rho omega L^k); L=1 m",
                "value": rows,
                "source": src("wamit1", "positive-period rows, entries 11,33,55,15,66"),
            },
            "wave_excitation_by_period_nondimensional": {
                "columns": ["period s", "|X1|", "phase1 deg", "|X3|", "phase3 deg",
                            "|X5|", "phase5 deg"],
                "heading_deg": 0.0,
                "unit": "X/(rho g A L^m), m = 2 forces, 3 moments; A wave amplitude; L=1 m; "
                        "phase in degrees as written by WAMIT",
                "value": read_wamit3(names["wamit3"]),
                "source": src("wamit3", "heading 0 rows, modes 1, 3 and 5"),
            },
            "wave_excitation_by_heading_nondimensional": {
                "columns": ["period s"] + [c for m in range(1, 7)
                                           for c in (f"|X{m}|", f"phase{m} deg")],
                "unit": "X/(rho g A L^m), m = 2 forces, 3 moments; A wave amplitude; L=1 m; "
                        "phase in degrees as written by WAMIT",
                "value": [{"heading_deg": h, "value": read_wamit3_all_modes(names["wamit3"], h)}
                          for h in HEADINGS],
                "source": src("wamit3", "rows at headings 0 to 180 deg in 30 deg steps, "
                                        "modes 1 to 6"),
            },
            "wave_excitation_all_headings_nondimensional": all_headings_entry(
                wamit3_all_headings_csv(names["wamit3"]),
                src("wamit3", "rows at headings -180 to 180 deg in 10 deg steps, modes 1 to 6")),
            "member_joints": {
                "columns": joints, "unit": "m (joint coordinates, z up from SWL)",
                "value": joint_rows,
                "source": src("hydrodyn", f"MEMBER JOINTS, lines {joint_line}-"
                                          f"{joint_line + len(joint_rows) - 1}"),
            },
            "member_property_sets": {
                "columns": props, "unit": "m (outer diameter and wall thickness)",
                "value": prop_rows,
                "source": src("hydrodyn", f"CYLINDRICAL MEMBER CROSS-SECTION PROPERTIES, lines "
                                          f"{prop_line}-{prop_line + len(prop_rows) - 1}"),
            },
            "member_simple_coefficients": item(
                simple, "- (Morison drag, added-mass and pressure coefficients)",
                src("hydrodyn", f"SIMPLE CYLINDRICAL-MEMBER HYDRODYNAMIC COEFFICIENTS (model 1), "
                                f"line {simple_line}; used by every member (MCoefMod 1)")),
            "members": {
                "columns": members,
                "unit": "- (IDs and switches); MSpinOrient deg; MDivSize m",
                "value": member_rows,
                "source": src("hydrodyn", f"MEMBERS, lines {member_line}-"
                                          f"{member_line + len(member_rows) - 1}; PropPot TRUE: "
                                          "potential-flow (WAMIT) loads plus strip-theory drag"),
            },
            "additional_linear_stiffness": item(
                add_c, "N/m translation; N m/rad rotation",
                src("hydrodyn", f"AddCLin, lines {add_c_line}-{add_c_line + 5}; only the yaw "
                                "entry is non-zero")),
            "additional_linear_damping": item(
                add_b, "N/(m/s) translation; N m/(rad/s) rotation",
                src("hydrodyn", f"AddBLin, lines {add_b_line}-{add_b_line + 5}")),
            "additional_quadratic_damping": item(
                add_q, "N/(m/s)^2 translation; N m/(rad/s)^2 rotation",
                src("hydrodyn", f"AddBQuad, lines {add_q_line}-{add_q_line + 5} (all zero; "
                                "viscous drag is on the strip-theory members)")),
        },
    }


def main(argv: list[str]) -> int:
    raw, out = Path(argv[1]), Path(argv[2])
    data = build(raw)
    out.mkdir(parents=True, exist_ok=True)
    (out / ALL_HEADINGS_FILE).write_text(wamit3_all_headings_csv(raw / Path(FILES["wamit3"]).name),
                                         encoding="utf-8", newline="\n")
    (out / "generator_data.yml").write_text(yaml.safe_dump(data, sort_keys=False, width=100),
                                            encoding="utf-8", newline="\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
