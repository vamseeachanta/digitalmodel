# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Run the closed-form J-tube pull-in screen on the D04 OrcaFlex model geometry.

Every input except back tension is read from the monolithic D04 model file.
Back tension at the bellmouth is a result of the dynamic analysis, not a model
input, so it is supplied on the command line with its basis. See
docs/domains/installation/j-tube-pull-in.md for the table this prints.
"""

import argparse
import math
from pathlib import Path

import yaml

from digitalmodel.installation.pipelay.integrity import G_STANDARD
from digitalmodel.marine_ops.installation.jtube_pull_in import (
    Arc,
    Declared,
    LineSection,
    Product,
    Straight,
    jtube_pull_in,
)

ROOT = Path(__file__).resolve().parents[3]
MODEL = (
    ROOT
    / "docs/domains/orcaflex/library/model_library/d04_j_tube_pull_in/monolithic"
    / "D04 J-tube pull in.yml"
)
SECTIONS_KEY = "LineType, Length, TargetSegmentLength, PreBendCurvaturex, PreBendCurvaturey"
RISER_SECTIONS_KEY = "LineType, Length, TargetSegmentLength"
CONNECTION_KEY = (
    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
    "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo"
)
FEED_KEY = (
    "ConnectionInitialArclength, ConnectionPayoutRate, "
    "ConnectionShortestViableSegmentFactor, ConnectionApplyRamp, ConnectionUseSmoothGrowth"
)


def _named(items: list[dict], name: str) -> dict:
    return next(item for item in items if item["Name"] == name)


def load_model(path: Path = MODEL) -> dict:
    """Load the D04 model YAML; the file starts with a byte-order mark."""
    return yaml.safe_load(path.read_text(encoding="utf-8-sig"))


def d04_case(model: dict) -> dict:
    """Extract the J-tube path and the pulled-line properties from the model.

    The J-tube line runs from End A (top, declination 180, pointing down) to
    End B (bellmouth). PreBendCurvaturey turns the tube towards -x, so in the
    pull direction (bellmouth to top) the tilt alpha from vertical gives an
    inclination of travel above horizontal of pi/2 - alpha, rising towards +x.
    """
    density = model["Environment"]["Density"]  # te/m3
    line_types = model["LineTypes"]
    jtube = _named(model["Lines"], "J Tube")
    riser = _named(model["Lines"], "Riser")

    # Tilt from vertical along the J-tube from End A, then reverse for the pull.
    pieces, alpha = [], 0.0
    for _, length, _, _, curvature in jtube[SECTIONS_KEY]:
        start = alpha
        alpha += curvature * length
        pieces.append((length, curvature, start, alpha))
    path = []
    for length, curvature, start, end in reversed(pieces):
        if curvature == 0:
            path.append(Straight(length, math.pi / 2 - end))
        else:
            path.append(Arc(1 / abs(curvature), math.pi / 2 - end, math.pi / 2 - start))

    def submerged_kn_m(name: str) -> float:
        line_type = _named(line_types, name)
        displaced = density * math.pi * line_type["OD"] ** 2 / 4
        return (line_type["MassPerUnitLength"] - displaced) * G_STANDARD

    riser_type = _named(line_types, "Riser Props")
    tube_type = _named(line_types, "J Tube Line")
    contact = _named(model["LineContactData"]["Relationships"], "Relationship1")
    sections = riser[RISER_SECTIONS_KEY]
    stage_s = model["General"]["StageDuration"]
    top_z = jtube[CONNECTION_KEY][0][3]
    wire_end_z = riser[CONNECTION_KEY][0][3]
    return {
        "path": path,
        "path_length_m": sum(p.length_m for p in path),
        "riser_weight_kn_m": submerged_kn_m("Riser Props"),
        "pullhead_weight_kn_m": submerged_kn_m("Pullhead"),
        "wire_weight_kn_m": submerged_kn_m("Wire"),
        "wire_length_m": sections[0][1],
        "pullhead_length_m": sections[1][1],
        "wire_above_tube_m": wire_end_z - top_z,
        "product": Product(riser_type["OD"], riser_type["ID"], riser_type["EI"][0]),
        "friction": contact["AxialFrictionCoefficient"],
        "lateral_friction": contact["LateralFrictionCoefficient"],
        "radial_clearance_m": (tube_type["ID"] - riser_type["OD"]) / 2,
        "haul_in_rate_m_s": -riser[FEED_KEY][0][1],
        "main_stage_s": stage_s[1],
        "build_up_s": stage_s[0],
    }


def line_at(case: dict, haul_in_m: float) -> list[LineSection]:
    """Line sections from the bellmouth upwards after a given haul-in at End A.

    The pull-head front starts wire_length - wire_above_tube - path_length
    outside the bellmouth and advances one metre per metre hauled in.
    """
    tube = case["path_length_m"]
    front = haul_in_m - (case["wire_length_m"] - case["wire_above_tube_m"] - tube)
    head = case["pullhead_length_m"]
    sections = []
    riser = min(front - head, tube)
    if riser > 0:
        sections.append(
            LineSection("riser", riser, case["riser_weight_kn_m"], case["product"])
        )
    pullhead = min(front, tube) - max(front - head, 0.0)
    if front > 0 and pullhead > 0:
        sections.append(LineSection("pull head", pullhead, case["pullhead_weight_kn_m"]))
    wire = tube - max(front, 0.0)
    if wire > 0:
        sections.append(LineSection("wire", wire, case["wire_weight_kn_m"]))
    return sections


def screen(case: dict, haul_in_m: float, back_tension: Declared) -> dict:
    """Run the screen at one haul-in step with the model's friction and clearance."""
    return jtube_pull_in(
        case["path"],
        line_at(case, haul_in_m),
        friction=Declared(case["friction"], "D04 LineContactData Relationship1 axial"),
        back_tension_kn=back_tension,
        radial_clearance_m=Declared(
            case["radial_clearance_m"], "D04 (J Tube Line ID - Riser Props OD) / 2"
        ),
    )


def main() -> None:
    """Print top tension by haul-in step for caller-supplied back tensions."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--back-tension-kn", type=float, nargs="+", required=True)
    parser.add_argument("--back-tension-basis", required=True)
    parser.add_argument(
        "--haul-in-m", type=float, nargs="+", default=None,
        help="Haul-in steps [m]; default: the steps in the note",
    )
    args = parser.parse_args()
    case = d04_case(load_model())
    end = case["haul_in_rate_m_s"] * case["main_stage_s"]
    steps = args.haul_in_m or [0.0, 9.0, 13.0, 15.0, 17.0, 19.0, end]
    print(f"Path length {case['path_length_m']:.3f} m; haul-in at end of stage 1 {end:.1f} m")
    for back in args.back_tension_kn:
        for haul in steps:
            result = screen(case, haul, Declared(back, args.back_tension_basis))
            parts = result["components_kn"]
            stress = result["peak_bending_stress_mpa"]
            print(
                f"T_back={back:6.1f} haul-in={haul:5.1f} m  top={result['top_tension_kn']:7.2f} kN"
                f"  weight={parts['submerged_weight']:6.2f}"
                f"  straight={parts['straight_friction']:5.2f}"
                f"  bend={parts['bend_friction']:5.2f}"
                f"  q_max={result['max_bend_contact_kn_m']:5.2f} kN/m"
                f"  sigma_b={'-' if stress is None else f'{stress:6.1f}'} MPa"
            )


if __name__ == "__main__":
    main()
