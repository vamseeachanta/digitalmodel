"""Extract the WAMIT and HydroDyn values of the ITI Energy barge and the MIT/NREL TLP.

    python scripts/fowt/extract_wamit_platform_generator_data.py <platform> <raw_dir> <output_folder>

``platform`` is ``iti_barge`` or ``mit_nrel_tlp``. Writes ``generator_data.yml``
into ``output_folder`` in the layout of the OC3 folder
(``docs/domains/orcaflex/wind/fowt-oc3-hywind/generator_data.yml``), so a later
builder can share the spec builder. ``basis.yml`` of each folder is not written
here; it holds the mass and mooring values.

Source: OpenFAST/r-test at the pinned revision (Apache-2.0): the WAMIT ``.hst``,
``.1`` and ``.3`` files named by the HydroDyn PotFile of each case (``Barge`` for
5MW_ITIBarge_DLL_WTurb_WavesIrr, ``tlpmit`` for
5MW_TLP_DLL_WTurb_WavesIrr_WavesMulti) and that HydroDyn input (PtfmVol0,
WAMITULEN, AddCLin, AddBLin, AddBQuad, and the strip-theory member: joints,
cylindrical property set, simple cylindrical-member coefficients (model 1) and
member). Wave excitation is written at heading 0, and at headings 0 to 180 deg
in 30 deg steps for all six modes; every heading of the files (-180 to 180 deg
in 10 deg steps) goes to ``wave_excitation_all_headings.csv`` beside it, pinned
in ``generator_data.yml`` by its SHA-256. The definition reports were not read; no value here is taken from them.

``raw_dir`` holds the r-test files under their base names. Their SHA-256
digests are verified against the pinned values before parsing; any other
bytes are refused. The parsers are those of ``extract_oc3_generator_data.py``.
"""
from __future__ import annotations

import hashlib
import importlib.util
import sys
from pathlib import Path

import yaml

_OC3 = Path(__file__).with_name("extract_oc3_generator_data.py")
_spec = importlib.util.spec_from_file_location("extract_oc3_generator_data", _OC3)
oc3 = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(oc3)

COMMIT = oc3.COMMIT
R = "OpenFAST/r-test"
_HD = "glue-codes/openfast/5MW_Baseline/HydroData/"
# Files and the bytes expected at COMMIT, pinned independently of the generated
# output; verified before any file is parsed.
PLATFORMS = {
    "iti_barge": {
        "description": "Hydrodynamic values for the ITI Energy barge (NREL 5 MW).",
        "files": {
            "hst": _HD + "Barge.hst",
            "wamit1": _HD + "Barge.1",
            "wamit3": _HD + "Barge.3",
            "hydrodyn": "glue-codes/openfast/5MW_ITIBarge_DLL_WTurb_WavesIrr/"
                        "NRELOffshrBsline5MW_ITIBarge4_HydroDyn.dat",
        },
        "sha256": {
            "hst": "0af44d33f4c283f0015c83de506c93b2e374039d7cc286e6a76a83fa716c254b",
            "wamit1": "5c1a9660b2e4671d0f8a8a0b30bef9b35960ac210fc887a77626c698d0e0394e",
            "wamit3": "00d37c7fc0ad6be45fb7f87ac226aff743db9d2609b1824986e0d1c5702c08ea",
            "hydrodyn": "a2a09288842e9adf3229c96feaee95d1a819f11b16da6aa9b90ac18a0b76fe92",
        },
    },
    "mit_nrel_tlp": {
        "description": "Hydrodynamic values for the MIT/NREL TLP (NREL 5 MW).",
        "files": {
            "hst": _HD + "tlpmit.hst",
            "wamit1": _HD + "tlpmit.1",
            "wamit3": _HD + "tlpmit.3",
            "hydrodyn": "glue-codes/openfast/5MW_TLP_DLL_WTurb_WavesIrr_WavesMulti/"
                        "NRELOffshrBsline5MW_MIT_NREL_TLP_HydroDyn.dat",
        },
        "sha256": {
            "hst": "4353419a2e495c6602a25fd76e4df4fd1e49a85b4e2e2a155ea02810e0447af3",
            "wamit1": "0929b3c4d745ba87c69de10366d047e283343232a6b9445efb96348dc9addc6f",
            "wamit3": "3a8042b0492be2061a58eda4f01d4631c882dc19e4d4a38367b3cc0433dd9f02",
            "hydrodyn": "88d808ad35afd527fdc2cf1e078e32b7e46826c6792329f3d9b410130aaa1683",
        },
    },
}


def build(platform: str, raw: Path) -> dict:
    files, expected = PLATFORMS[platform]["files"], PLATFORMS[platform]["sha256"]

    def src(key: str, where: str) -> str:
        return f"{R}; {files[key]}; {where}; commit {COMMIT}"

    names = {k: raw / Path(v).name for k, v in files.items()}
    digests = {k: hashlib.sha256(p.read_bytes()).hexdigest() for k, p in names.items()}
    for key, digest in digests.items():
        if digest != expected[key]:
            raise ValueError(f"source digest mismatch: {names[key].name}")
    hd = names["hydrodyn"]
    add_c, add_c_line = oc3.matrix(hd, "AddCLin")
    add_b, add_b_line = oc3.matrix(hd, "AddBLin")
    add_q, add_q_line = oc3.matrix(hd, "AddBQuad")
    zero, infinite, rows = oc3.read_wamit1(names["wamit1"])
    joints, joint_rows, joint_line = oc3.section_table(hd, "MEMBER JOINTS", "NJoints")
    props, prop_rows, prop_line = oc3.section_table(
        hd, "CYLINDRICAL MEMBER CROSS-SECTION PROPERTIES", "NPropSetsCyl")
    simple, simple_line = oc3.simple_coefficients(
        hd, "SIMPLE CYLINDRICAL-MEMBER HYDRODYNAMIC COEFFICIENTS (model 1)")
    members, member_rows, member_line = oc3.section_table(hd, "MEMBERS ---", "NMembers")
    item = oc3.item
    return {
        "description": PLATFORMS[platform]["description"],
        "reference_commit": COMMIT,
        "retrieved": "2026-12-26",
        "source_url": f"https://github.com/OpenFAST/r-test/tree/{COMMIT}",
        "licence": "Apache License 2.0 (LICENSE at the pinned revision)",
        "extraction": f"scripts/fowt/extract_wamit_platform_generator_data.py {platform}",
        "source_sha256": {files[k]: digest for k, digest in digests.items()},
        "hydrodynamics": {
            "wamit_length_scale": item(oc3.value(hd, "WAMITULEN"), "m",
                                       src("hydrodyn", "WAMITULEN")),
            "reference_volume": item(oc3.value(hd, "PtfmVol0"), "m^3",
                                     src("hydrodyn", "PtfmVol0")),
            "hydrostatic_stiffness_nondimensional": item(
                oc3.read_hst(names["hst"]), "C/(rho g L^k); L=1 m", src("hst", "all entries")),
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
                "value": oc3.read_wamit3(names["wamit3"]),
                "source": src("wamit3", "heading 0 rows, modes 1, 3 and 5"),
            },
            "wave_excitation_by_heading_nondimensional": {
                "columns": ["period s"] + [c for m in range(1, 7)
                                           for c in (f"|X{m}|", f"phase{m} deg")],
                "unit": "X/(rho g A L^m), m = 2 forces, 3 moments; A wave amplitude; L=1 m; "
                        "phase in degrees as written by WAMIT",
                "value": [{"heading_deg": h,
                           "value": oc3.read_wamit3_all_modes(names["wamit3"], h)}
                          for h in oc3.HEADINGS],
                "source": src("wamit3", "rows at headings 0 to 180 deg in 30 deg steps, "
                                        "modes 1 to 6"),
            },
            "wave_excitation_all_headings_nondimensional": oc3.all_headings_entry(
                oc3.wamit3_all_headings_csv(names["wamit3"]),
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
                                f"line {simple_line}; used by the member (MCoefMod 1)")),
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
                src("hydrodyn", f"AddCLin, lines {add_c_line}-{add_c_line + 5} (all zero)")),
            "additional_linear_damping": item(
                add_b, "N/(m/s) translation; N m/(rad/s) rotation",
                src("hydrodyn", f"AddBLin, lines {add_b_line}-{add_b_line + 5} (all zero)")),
            "additional_quadratic_damping": item(
                add_q, "N/(m/s)^2 translation; N m/(rad/s)^2 rotation",
                src("hydrodyn", f"AddBQuad, lines {add_q_line}-{add_q_line + 5} (all zero; "
                                "viscous drag is on the strip-theory member)")),
        },
    }


def main(argv: list[str]) -> int:
    platform, raw, out = argv[1], Path(argv[2]), Path(argv[3])
    data = build(platform, raw)
    out.mkdir(parents=True, exist_ok=True)
    wamit3 = raw / Path(PLATFORMS[platform]["files"]["wamit3"]).name
    (out / oc3.ALL_HEADINGS_FILE).write_text(oc3.wamit3_all_headings_csv(wamit3),
                                             encoding="utf-8", newline="\n")
    (out / "generator_data.yml").write_text(yaml.safe_dump(data, sort_keys=False, width=100),
                                            encoding="utf-8", newline="\n")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
