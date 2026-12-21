"""Hand check of the isolated main pipe in the public B01 drilling example.

Only the reviewed deck is supported. Assume a vertical, inextensible riser
pinned at both initial positions, with no axial load from the slip joint or
auxiliary lines. These are reference values for #3958, not coupled statics.
See docs/domains/risers/worked-configurations/b01-hand-check.md.
"""

from __future__ import annotations

import argparse
import hashlib
import math
from dataclasses import dataclass
from pathlib import Path

import yaml

from .hand_checks import G, BeamSegment, effective_tension_chain, tensioned_beam_periods
from .spec import LineSection, tube_section

# SHA-256 of the UTF-8 master and its includes in deck order, LF line endings.
# A changed deck needs a fresh review of the geometry and load-path assumptions.
MODEL_SHA256 = "d26aa5b9ed68ff85fddd0b75667ab5c6a50e525df73fcc7031460b62f2c24398"


@dataclass(frozen=True)
class B01Result:
    ring_n: float
    flex_joint_n: float
    periods_s: tuple[float, ...]


def _read_model(folder: Path) -> dict:
    master = (folder / "master.yml").read_text(encoding="utf-8")
    digest = hashlib.sha256(master.encode())
    if digest.hexdigest() != "c9c5a69e3b6cebf0e4b2ac89662db0d21ff6dff305edad16cf320e92eb01edfa":
        raise ValueError("B01 master changed. Review the include list.")
    includes = {}
    for item in yaml.safe_load(master):
        path = (folder / item["includefile"]).resolve()
        if path.parent != (folder / "includes").resolve():
            raise ValueError("Unexpected B01 include path")
        content = path.read_text(encoding="utf-8")
        digest.update(content.encode())
        includes[path.name] = content
    if digest.hexdigest() != MODEL_SHA256:
        raise ValueError("B01 model changed. Review the hand-check assumptions.")
    data = {}
    for name in ("03_environment", "05_line_types", "07_lines", "08_buoys", "11_links"):
        data.update(yaml.safe_load(includes[name + ".yml"]))
    return data


def _vertical_force_n(link: dict, ring_z: float) -> float:
    """Interpolate spring force at initial length and resolve vertically.

    B01 Semisub is at the origin with zero rotation. All four lower
    attachments are at the ring centre. Spring table units are m and kN.
    """
    upper, _ = link["Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"]
    _, x, y, z = upper
    dz = z - ring_z
    length = math.hypot(x, y, dz)
    curve = link["SpringLength, SpringTension"]
    for (a, fa), (b, fb) in zip(curve, curve[1:]):
        if a <= length <= b:
            return 1000 * (fa + (fb - fa) * (length - a) / (b - a)) * dz / length
    raise ValueError("B01 spring length outside the tabulated range")


def b01_elements(folder: Path) -> list[BeamSegment]:
    """Read B01 SI deck values (m, tonne, kN) and form the main-line beam in SI."""
    data = _read_model(folder)
    line = next(row for row in data["Lines"] if row["Name"] == "Riser")
    (section,) = line["LineType, Length, TargetSegmentLength"]
    name, length, step = section
    pipe = next(row for row in data["LineTypes"] if row["Name"] == name)
    ring = next(row for row in data["6DBuoys"] if row["Name"] == "Tensioner Ring")
    top_z = ring["InitialPosition"][2]
    top = sum(_vertical_force_n(link, top_z) for link in data["Links"]) - 1000 * ring["Mass"] * G
    od, bore = pipe["OD"], pipe["ID"]
    tube = tube_section(od_m=od, wall_m=(od - bore) / 2, youngs_modulus_pa=1000 * float(pipe["E"]))
    element = LineSection(
        name=name, length_m=step, segment_length_m=step,
        mass_per_m_kg=1000 * pipe["MaterialDensity"] * tube["area_m2"],
        displaced_volume_per_m_m3=math.pi * od**2 / 4, bore_id_m=bore,
        ei_nm2=tube["ei_nm2"], ea_n=tube["ea_n"], drag_diameter_m=od,
        cd_normal=pipe["Cdn"], ca_normal=pipe["Can"],
    )
    water = 1000 * data["Environment"]["Density"]
    contents = 1000 * line["ContentsDensity"]
    # The reviewed mesh divides the line exactly and has a node at z = 0.
    chain = effective_tension_chain(
        [element] * (length // step), top_z_m=top_z, top_tension_n=top,
        rho_water=water, rho_contents=contents,
    )
    filled = element.mass_per_m_kg + contents * math.pi * bore**2 / 4
    added = element.ca_normal * water * element.displaced_volume_per_m_m3
    return [
        BeamSegment(step, element.ei_nm2, row["te_top_n"], row["te_bottom_n"],
                    filled + (added if row["top_z_m"] <= 0 else 0))
        for row in chain
    ]


def hand_check(folder: Path) -> B01Result:
    """Return effective end tensions and five lateral periods, fundamental first."""
    beam = b01_elements(folder)
    return B01Result(beam[0].te_top_n, beam[-1].te_bottom_n,
                     tuple(tensioned_beam_periods(beam, 5)))


def render(result: B01Result) -> str:
    periods = ", ".join(f"{t:.4f}" for t in result.periods_s)
    return (
        f"Ring effective tension (kN) = {result.ring_n / 1000:.3f}\n"
        f"Lower flex joint effective tension (kN) = {result.flex_joint_n / 1000:.3f}\n"
        f"Lateral periods (s), fundamental first = {periods}\n"
        "Agreement with coupled B01 statics and modes is not established."
    )


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true", help="Check the worked values from the repo root")
    args = parser.parse_args()
    values = render(hand_check(Path("docs/domains/orcaflex/examples/modular/B01/B01 Drilling riser")))
    print(values)
    note = Path("docs/domains/risers/worked-configurations/b01-hand-check.md")
    if args.check and f"```text\n{values}\n```" not in note.read_text(encoding="utf-8"):
        raise SystemExit("B01 worked values differ from the hand check")
