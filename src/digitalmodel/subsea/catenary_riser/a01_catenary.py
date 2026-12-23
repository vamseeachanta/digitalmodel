"""Solver-free static solution of the public A01 catenary riser example (#3957).

Only the reviewed deck is supported. The line is treated as an inextensible,
perfectly flexible catenary on a flat rigid seabed with no seabed friction and
no current. The grounded part runs straight from the touchdown point to the
anchor. The values are an open-source reference for the later OrcaFlex statics
readback, not coupled statics; the OrcaFlex model also carries bending
stiffness, axial stretch, an elastic seabed and a 0.7 m/s current.
See docs/domains/risers/worked-configurations/a01-catenary-hand-check.md.
"""

from __future__ import annotations

import argparse
import hashlib
import math
from dataclasses import dataclass
from pathlib import Path

import yaml
from scipy.optimize import brentq

G = 9.80665  # m/s^2, standard gravity

MODEL = Path("docs/domains/orcaflex/examples/modular/A01/A01 Catenary riser")
NOTE = Path("docs/domains/risers/worked-configurations/a01-catenary-hand-check.md")

# SHA-256 of the UTF-8 master and its includes in deck order. A changed deck
# needs a fresh review of the geometry and load assumptions below.
MODEL_SHA256 = "472e7ed0a01dfcace322cf10a12d56344c3371a2717822e184684b3b35c0df3e"


@dataclass(frozen=True)
class A01Inputs:
    """Deck values in SI (m, kg/m, kg/m^3)."""

    water_depth_m: float
    water_density: float
    contents_density: float
    od_m: float
    id_m: float
    mass_per_m_kg: float
    segment_lengths_m: tuple[float, ...]
    top_xz_m: tuple[float, float]
    anchor_xz_m: tuple[float, float]

    @property
    def length_m(self) -> float:
        return sum(self.segment_lengths_m)

    @property
    def submerged_weight_n_per_m(self) -> float:
        """w = (m_pipe + rho_c A_i - rho_w A_o) g."""
        a_o = math.pi * self.od_m**2 / 4
        a_i = math.pi * self.id_m**2 / 4
        return (self.mass_per_m_kg + self.contents_density * a_i
                - self.water_density * a_o) * G


@dataclass(frozen=True)
class A01Result:
    horizontal_n: float
    top_tension_n: float
    touchdown_tension_n: float
    top_angle_from_vertical_deg: float
    suspended_length_m: float
    grounded_length_m: float
    touchdown_x_m: float


def _read_model(folder: Path) -> dict:
    master = (folder / "master.yml").read_text(encoding="utf-8")
    digest = hashlib.sha256(master.encode())
    includes = {}
    for item in yaml.safe_load(master):
        path = (folder / item["includefile"]).resolve()
        if path.parent != (folder / "includes").resolve():
            raise ValueError("Unexpected A01 include path")
        content = path.read_text(encoding="utf-8")
        digest.update(content.encode())
        includes[path.name] = content
    if digest.hexdigest() != MODEL_SHA256:
        raise ValueError("A01 model changed. Review the hand-check assumptions.")
    data = {}
    for name in ("03_environment", "05_line_types", "06_vessels", "07_lines"):
        data.update(yaml.safe_load(includes[name + ".yml"]))
    return data


def a01_inputs(folder: Path = MODEL) -> A01Inputs:
    """Read the A01 catenary deck (m, te, te/m^3) and return SI inputs."""
    data = _read_model(folder)
    env = data["Environment"]
    if env["SeabedSlope"] != 0 or env["WaterSurfaceZ"] != 0:
        raise ValueError("A01 seabed must be flat with the water surface at z = 0")
    (line,) = data["Lines"]
    sections = line["LineType, Length, TargetSegmentLength"]
    (type_name,) = {row[0] for row in sections}
    pipe = next(row for row in data["LineTypes"] if row["Name"] == type_name)
    (vessel,) = data["Vessels"]
    if list(vessel["Orientation"]) != [0, 0, 0]:
        raise ValueError("A01 vessel must have zero rotation")
    key = next(k for k in line if k.startswith("Connection, ConnectionX"))
    top, bottom = line[key]
    if top[0] != vessel["Name"] or bottom[0] != "Anchored" or top[2] or bottom[2]:
        raise ValueError("A01 line must run in the x-z plane from the vessel to an anchor")
    vx, _, vz = vessel["InitialPosition"]
    depth = float(env["WaterDepth"])
    return A01Inputs(
        water_depth_m=depth,
        water_density=1000 * env["Density"],
        contents_density=1000 * line["ContentsDensity"],
        od_m=pipe["OD"],
        id_m=pipe["ID"],
        mass_per_m_kg=1000 * pipe["MassPerUnitLength"],
        segment_lengths_m=tuple(float(row[1]) for row in sections),
        top_xz_m=(vx + top[1], vz + top[3]),
        # An Anchored end's z is measured from the seabed.
        anchor_xz_m=(float(bottom[1]), -depth + bottom[3]),
    )


def solve(inp: A01Inputs) -> A01Result:
    """Grounded inextensible catenary between the hang-off and the anchor.

    With a = H/w and hang-off height h above the grounded line, the suspended
    length is s = sqrt(h (h + 2a)) and its horizontal reach is
    x_s = a acosh(1 + h/a). The grounded length L - s closes the span:
    x_s + (L - s) = X.
    """
    w = inp.submerged_weight_n_per_m
    h = inp.top_xz_m[1] - inp.anchor_xz_m[1]
    span = inp.anchor_xz_m[0] - inp.top_xz_m[0]
    length = inp.length_m
    if w <= 0 or h <= 0 or span <= 0:
        raise ValueError("A01 hand check needs a sinking line hung above a downstream anchor")
    if length >= span + h:
        raise ValueError("Line longer than span plus height: slack beyond a catenary")
    if length <= math.hypot(span, h):
        raise ValueError("Line shorter than the chord")

    def residual(a: float) -> float:
        s = math.sqrt(h * (h + 2 * a))
        return a * math.acosh(1 + h / a) + (length - s) - span

    lo = 1e-9 * h
    hi = h
    while residual(hi) < 0:
        hi *= 2
    if residual(lo) > 0:
        raise ValueError("No grounded catenary: the line is taut")
    a = brentq(residual, lo, hi, xtol=1e-12, rtol=1e-14)
    s = math.sqrt(h * (h + 2 * a))
    if s > length:
        # The root needs more suspended line than exists, i.e. a negative
        # grounded length: the line lifts off the seabed before the anchor and
        # this grounded model does not apply.
        raise ValueError(
            f"No touchdown: the root needs {s:.4f} m suspended but the line is "
            f"{length:.4f} m long, so the grounded length would be negative"
        )
    horizontal = w * a
    vertical = w * s
    return A01Result(
        horizontal_n=horizontal,
        top_tension_n=math.hypot(horizontal, vertical),
        touchdown_tension_n=horizontal,
        top_angle_from_vertical_deg=math.degrees(math.atan2(horizontal, vertical)),
        suspended_length_m=s,
        grounded_length_m=length - s,
        touchdown_x_m=inp.top_xz_m[0] + a * math.acosh(1 + h / a),
    )


def render(inp: A01Inputs, result: A01Result) -> str:
    return (
        f"Submerged weight (N/m) = {inp.submerged_weight_n_per_m:.3f}\n"
        f"Top effective tension (kN) = {result.top_tension_n / 1000:.3f}\n"
        f"Touchdown effective tension (kN) = {result.touchdown_tension_n / 1000:.3f}\n"
        f"Top angle from vertical (deg) = {result.top_angle_from_vertical_deg:.3f}\n"
        f"Touchdown arc length from End A (m) = {result.suspended_length_m:.3f}\n"
        f"Touchdown x (m) = {result.touchdown_x_m:.3f}\n"
        "Agreement with OrcaFlex A01 statics is not established."
    )


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true",
                        help="Fail when the worked values in the note differ (run from the repo root)")
    args = parser.parse_args()
    inputs = a01_inputs(MODEL)
    values = render(inputs, solve(inputs))
    print(values)
    if args.check and f"```text\n{values}\n```" not in NOTE.read_text(encoding="utf-8"):
        raise SystemExit("A01 worked values differ from the hand check")
