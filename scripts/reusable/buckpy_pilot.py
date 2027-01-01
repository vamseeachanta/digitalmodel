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


def m01_single_buckle_workbook(n_sim):
    """Return the M01 workbook changed so that its mean-input pass forms one buckle.

    n_sim is checked as in :func:`m01_workbook`. The route is split into 5 m
    straight segments. Those from KP 490 to 510 m have HOOS mean 1, the others
    3, so only the middle can buckle. The operating temperature rise is 15 K.
    Residual buckle force is 400 kN, over a length of 0 m. Friction bounds are
    0.4999, 0.5 and 0.5001, so the fitted mean friction is 0.5 to within 1e-6.
    BuckPy's first pass uses the means, which is the zero-variance case.
    """
    book = m01_workbook(n_sim)
    route = book["Route"]
    header, start, leg, end = route.values
    route.delete_rows(2, route.max_row)
    route.append(start)
    for i in range(200):
        row = list(leg)
        row[5:9] = [f"P{i + 1}", f"P{i + 2}", 5 * i, 5 * (i + 1)]
        row[15] = 1 if 490 <= 5 * i < 510 else 3
        row[18:22] = [400_000, 0, 400_000, 0]
        route.append(row)
    route.append([*end[:5], "P201", *end[6:]])
    for row in book["Operating"].iter_rows(min_row=2):
        row[8].value = 15
    soils = book["Soils"]
    for column in range(3, 15, 4):
        for offset, value in enumerate((0.4999, 0.5, 0.5001)):
            soils.cell(2, column + offset, value)
    return book


def m01_single_buckle_reference():
    """Repository values for :func:`m01_single_buckle_workbook` [N, m].

    The buckle force is the DNV-RP-F110 step 1b Hobbs capacity with lateral
    resistance 0.5 W, scaled by 2.26/2.29 because BuckPy 0.1.4 uses 2.26 in
    place of 2.29 (buckpy_preprocessing, SChar). VAS is the repository's
    2 (S_fr - P_b) / f_a. BuckPy measures VAS between element edges, so its
    value is compared within two 5 m elements.
    """
    from digitalmodel.subsea.pipeline.global_buckling import PipeSection, effective_driving_force
    from digitalmodel.subsea.pipeline.global_buckling.axial_profile import (
        friction_force_per_length, virtual_anchor_spacing,
    )
    from digitalmodel.subsea.pipeline.global_buckling.f110_step1b import hobbs_infinite_capacity
    from digitalmodel.subsea.pipeline.global_buckling.m01_example_inputs import (
        m01_pipe, read_m01_inputs,
    )

    model = read_m01_inputs("lateral_buckling")
    pipe = m01_pipe(model, gravity_m_s2=9.81)
    material = model["material"]
    section = PipeSection.from_dimensions(
        e_modulus_pa=material["e_modulus_pa"], od_m=pipe["od_m"], wt_m=pipe["wt_m"],
        submerged_weight_N_m=pipe["submerged_weight_n_per_m"],
        thermal_expansion_per_K=material["thermal_expansion_per_K"])
    friction = friction_force_per_length(section.submerged_weight_N_m, 0.5)
    capacity = hobbs_infinite_capacity(
        bending_stiffness_nm2=section.EI, e_modulus_pa=section.e_modulus_pa,
        steel_area_m2=section.area_m2, lateral_resistance_lb_n_per_m=friction)["capacity_n"]
    restrained = effective_driving_force(section, temperature_rise_K=15, internal_pressure_pa=1e6,
                                         poisson_ratio=material["poisson_ratio"])
    return dict(hobbs_capacity_n=capacity, buckle_force_n=capacity * 2.26 / 2.29,
                restrained_force_n=restrained,
                vas_m=virtual_anchor_spacing(restrained, 400_000, friction),
                kp_range_m=(490, 510), vas_tolerance_m=10)


if __name__ == "__main__":
    worker = Path(__file__).resolve().parents[1] / "oss_pilots/buckpy_gpl_worker.py"
    python = os.environ.get("DIGITALMODEL_BUCKPY_PYTHON")
    command = [python] if python else ["uv", "run", "--no-project", "--isolated", "--python", "3.11"]
    if not python:
        for package, version in PINS.items():
            command.extend(["--with", f"{package}=={version}"])
        command.append("python")
    raise SystemExit(subprocess.call([*command, str(worker)]))
