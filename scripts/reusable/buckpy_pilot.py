"""Run one BuckPy JSON request in a dedicated Python environment.

From the repository with digitalmodel installed, prepare and run the public pilot:

    python -c "from scripts.reusable.buckpy_pilot import m01_workbook; m01_workbook(1000).save('m01.xlsx')"
    echo '{"op":"run","args":{"workbook":"m01.xlsx","seed":42}}' | python scripts/reusable/buckpy_pilot.py
"""

import os
import subprocess
from pathlib import Path

PINS = {"buckpy": "0.1.4", "numpy": "1.26.4", "numba": "0.59.0",
        "scipy": "1.12.0", "pandas": "2.2.1"}


def m01_workbook(n_sim):
    """Return an openpyxl workbook for pipeline A, scenario 1.

    n_sim is a positive Python or NumPy integer with at most 15 decimal digits
    for Excel. The sheet layout follows BuckPy's 0.1.3 input documentation
    (https://buckpy-org.github.io/getting_started.html). Compatibility with
    the pinned release is assumed until the optional worker test runs.

    Use the M01 lateral buckling pipe, length and anchored ends. Assume a
    straight route without sleepers, empty weight throughout at 9.81 m/s²,
    and line-type friction instead of the resistance profile. Loads, spreads,
    out-of-straightness and residual buckle properties are illustrative.
    The worker's mean-input pass does not establish zero-variance agreement.
    """
    from numbers import Integral

    from openpyxl import Workbook

    from digitalmodel.common import validate
    from digitalmodel.subsea.pipeline.global_buckling.m01_example_inputs import (
        m01_pipe, read_m01_inputs,
    )

    if not isinstance(n_sim, Integral):
        raise TypeError("n_sim must be an integer")
    count = int(validate.in_range("n_sim", n_sim, 1, 10**15 - 1))
    model = read_m01_inputs("lateral_buckling")
    pipe = m01_pipe(model, gravity_m_s2=9.81)
    material = model["material"]
    length = model["line_length_m"]
    weight = pipe["submerged_weight_n_per_m"]
    book = Workbook()
    scenario = book.active
    scenario.title = "Scenario"
    scenario.append(["Pipeline", "Scenario", "Layout Set", "Loadcase Set", "Simulations",
                     "Friction Sampling", "Char. Friction Prob.", "Scenario Description"])
    scenario.append(["A", 1, 1, 1, count, 0, 0.5, "M01 straight pipe with illustrative loads"])

    section = book.create_sheet("Pipe")
    section.append(["Pipeline", "Pipe Set", "OD", "WT", "E", "Poisson", "Alpha", "sw Empty",
                    "sw Installation", "sw Hydrotest", "sw Operation", "Pipe Description"])
    section.append(["A", 1, pipe["od_m"], pipe["wt_m"], material["e_modulus_pa"],
                    material["poisson_ratio"], material["thermal_expansion_per_K"],
                    weight, weight, weight, weight, "M01 empty coated pipe"])

    route = book.create_sheet("Route")
    route.append(["Pipeline", "Layout Set", "Pipe Set", "Friction Set", "Route Type",
                  "Point ID From", "Point ID To", "KP From", "KP To", "Reaction Installation",
                  "Reaction Hydrotest", "Reaction Operation", "Bend Radius", "Sleeper Height",
                  "RCM Buckling Force", "HOOS Mean", "HOOS STD", "HOOS Reference Length",
                  "Residual Buckle Force Hydrotest", "Residual Buckle Length Hydrotest",
                  "Residual Buckle Force Operation", "Residual Buckle Length Operation"])
    route.append(["A", 1, 1, 1, "Fixed", "Start", "P1", 0, 0, 0, 0, 0])
    route.append(["A", 1, 1, 1, "Straight", "P1", "P2", 0, length, 0, 0, 0,
                  None, None, None, 1, 0.1, 100, 200_000, 50, 200_000, 50])
    route.append(["A", 1, 1, 1, "Fixed", "P2", "End", length, length, 0, 0, 0])

    soils = book.create_sheet("Soils")
    headers = ["Pipeline", "Friction Set"]
    values = ["A", 1]
    for group in ("Axial", "Lateral Hydrotest", "Lateral Operation"):
        direction = group.split()[0].lower()
        be = model["soil"][f"line_type_{direction}_friction"]
        headers.extend(f"{group} {key}" for key in ("LE", "BE", "HE", "Fit Bounds"))
        values.extend([0.8 * be, be, 1.2 * be, "LE_BE_HE"])
    soils.append(headers + ["Soil Description"])
    soils.append(values + ["Line-type coefficients with assumed bounds"])

    operating = book.create_sheet("Operating")
    operating.append(["Pipeline", "Loadcase Set", "KP", "Pressure Installation",
                      "Pressure Hydrotest", "Pressure Operation", "Temperature Installation",
                      "Temperature Hydrotest", "Temperature Operation", "RLT"])
    for kp in (0, length):
        operating.append(["A", 1, kp, 0, 1.5e6, 1e6, 0, 0, 12, -model["as_laid_tension_n"]])

    post = book.create_sheet("Post-Processing")
    post.append(["Pipeline", "Layout Set", "Post-Processing Set", "KP From", "KP To",
                 "Characteristic VAS Probability", "Post-Processing Description"])
    post.append(["A", 1, 1, 0, length, 0.5, "Full route"])
    return book


if __name__ == "__main__":
    worker = Path(__file__).resolve().parents[1] / "oss_pilots/buckpy_gpl_worker.py"
    python = os.environ.get("DIGITALMODEL_BUCKPY_PYTHON")
    command = [python] if python else ["uv", "run", "--no-project", "--isolated", "--python", "3.11"]
    if not python:
        for package, version in PINS.items():
            command.extend(["--with", f"{package}=={version}"])
        command.append("python")
    raise SystemExit(subprocess.call([*command, str(worker)]))
