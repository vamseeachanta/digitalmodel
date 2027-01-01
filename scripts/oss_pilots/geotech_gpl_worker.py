"""Subprocess worker for the GPL geotechnical libraries (openpile, groundhog).

openpile and groundhog are GPL-3.0. digitalmodel is MIT and never imports
them in its own process (#5773). ``digitalmodel.geotechnical.crosscheck``
starts this script in a separate interpreter that has the libraries, sends
one JSON request on stdin and reads one JSON reply on stdout:

    request: {"op": "<name>", "args": {...}}
    reply:   {"ok": true, "result": {...}} or {"ok": false, "error": "..."}

The scour operation loads the shared NumPy validators from the checkout
without importing the digitalmodel package. Default command (set ``DIGITALMODEL_GPL_PYTHON`` to override)::

    uv run --no-project --python 3.11 --with openpile==1.0.3 \
        --with groundhog==0.15.0 --with "numba<0.60" --with "pandas<3" python

Operations:

- ``probe``: library versions.
- ``openpile_lateral_head``: Winkler model with ``API_clay`` p-y curves.
- ``matlock_1970``: openpile's static Matlock (1970) curve.
- ``groundhog_clay``: API alpha per depth and plugged unit end bearing.
- ``groundhog_sand``: API RP 2GEO unit shaft friction per depth and end bearing.
- ``api_sand_py``: openpile's API sand p-y curve (``py_curves.api_sand``).
- ``api_clay_py``: openpile's API clay p-y curve (``py_curves.api_clay``), the
  function behind its ``API_clay`` model.
- ``pisa_py``: openpile's PISA p-y curves (``cowden_clay``, ``dunkirk_sand``).
- ``pisa_spring``: openpile's PISA distributed moment, base shear and base moment
  springs (``mt_curves``, ``Hb_curves``, ``Mb_curves``; ``cowden_clay``, ``dunkirk_sand``).
- ``openpile_sand_head``: Winkler model with ``API_sand`` p-y curves.
- ``openpile_sand_springs``: the p-y spring points that model builds.
- ``openpile_dunkirk_scour_head``: PISA ``Dunkirk_sand`` model (all four
  spring components) under a head displacement, soil top at or below the pile head.
"""

from __future__ import annotations

import json
import math
import numbers
import sys


def probe(args: dict) -> dict:
    from importlib.metadata import PackageNotFoundError, version

    found = {}
    for name in args.get("packages", ["openpile", "groundhog"]):
        try:
            found[name] = version(name)
        except PackageNotFoundError:
            found[name] = None
    return found


def openpile_lateral_head(a: dict) -> dict:
    from openpile.construct import CircularPileSection, Layer, Model, Pile, SoilProfile
    from openpile.materials import PileMaterial
    from openpile.soilmodels import API_clay

    d, wall = a["diameter_m"], a["wall_m"]
    inertia = math.pi * (d**4 - (d - 2 * wall) ** 4) / 64
    top, bottom = a["top_m"], a["bottom_m"]
    material = PileMaterial.custom(unitweight=24.0, young_modulus=a["ei_kn_m2"] / inertia,
                                   poisson_ratio=0.2, name="crosscheck")
    pile = Pile(name="crosscheck", material=material,
                sections=[CircularPileSection(top=top, bottom=bottom, diameter=d, thickness=wall)])
    soil = SoilProfile(name="clay", top_elevation=0, water_line=0, layers=[
        Layer(name="clay", top=0, bottom=bottom, weight=a["total_unit_weight_kn_m3"],
              lateral_model=API_clay(Su=a["su_kpa"], eps50=a["eps50"], J=a["j"], kind="static"))])
    model = Model(name="crosscheck", pile=pile, soil=soil, coarseness=a["coarseness"],
                  element_type=a.get("element_type", "Timoshenko"))
    model.set_support(elevation=bottom, Tz=True)
    model.set_pointload(elevation=top, Py=a["lateral_load_kn"])
    result = model.solve()
    disp, forces = result.displacements, result.forces
    return {
        "elevation_m": [float(v) for v in disp["Elevation [m]"]],
        "deflection_m": [float(v) for v in disp["Deflection [m]"]],
        "moment_elevation_m": [float(v) for v in forces["Elevation [m]"]],
        "moment_kn_m": [float(v) for v in forces["M [kNm]"]],
    }


def matlock_1970(a: dict) -> dict:
    from openpile.utils.py_curves import matlock_1970 as curve

    y, p = curve(sig=a["sig"], X=a["X"], Su=a["Su"], eps50=a["eps50"], D=a["D"], J=a["J"],
                 kind="static", output_length=a["output_length"])
    return {"y_m": [float(v) for v in y], "p_kn_m": [float(v) for v in p]}


def groundhog_clay(a: dict) -> dict:
    from groundhog.deepfoundations.axialcapacity.endbearing import API_unit_end_bearing_clay
    from groundhog.deepfoundations.axialcapacity.skinfriction import API_unit_shaft_friction_clay

    su = a["su_kpa"]
    alphas = [float(API_unit_shaft_friction_clay(undrained_shear_strength=su, sigma_vo_eff=s)["alpha [-]"])
              for s in a["sigma_vo_eff_kpa"]]
    base = float(API_unit_end_bearing_clay(undrained_shear_strength=su)["q_b_plugged [kPa]"])
    return {"alpha": alphas, "q_b_plugged_kpa": base}


def groundhog_sand(a: dict) -> dict:
    from groundhog.deepfoundations.axialcapacity.endbearing import API_unit_end_bearing_sand_rp2geo
    from groundhog.deepfoundations.axialcapacity.skinfriction import API_unit_shaft_friction_sand_rp2geo

    cls = a["rp2geo_class"]
    unit = [float(API_unit_shaft_friction_sand_rp2geo(cls, "Sand", sigma_vo_eff=s, fs_limit=True)
                  ["f_s_comp_out [kPa]"]) for s in a["sigma_vo_eff_kpa"]]
    base = float(API_unit_end_bearing_sand_rp2geo(cls, "Sand", sigma_vo_eff=a["sigma_vo_eff_base_kpa"],
                                                  qb_limit=True)["q_b_plugged [kPa]"])
    return {"f_s_comp_kpa": unit, "q_b_plugged_kpa": base}


def api_sand_py(a: dict) -> dict:
    from openpile.utils.py_curves import api_sand

    y, p = api_sand(sig=a["sig"], X=a["X"], phi=a["phi"], D=a["D"], kind=a.get("kind", "static"),
                    below_water_table=True, k=a.get("k", 0.0), output_length=a.get("output_length", 20))
    return {"y_m": [float(v) for v in y], "p_kn_m": [float(v) for v in p]}


def api_clay_py(a: dict) -> dict:
    from openpile.utils.py_curves import api_clay

    y, p = api_clay(sig=a["sig"], X=a["X"], Su=a["Su"], eps50=a["eps50"], D=a["D"], J=a["J"],
                    kind=a.get("kind", "static"), output_length=a.get("output_length", 8))
    return {"y_m": [float(v) for v in y], "p_kn_m": [float(v) for v in p]}


def pisa_py(a: dict) -> dict:
    from openpile.utils import py_curves

    if a["model"] == "cowden_clay":
        y, p = py_curves.cowden_clay(X=a["X"], Su=a["Su"], G0=a["G0"], D=a["D"],
                                     output_length=a.get("output_length", 20))
    elif a["model"] == "dunkirk_sand":
        y, p = py_curves.dunkirk_sand(sig=a["sig"], X=a["X"], Dr=a["Dr"], G0=a["G0"], D=a["D"],
                                      L=a["L"], output_length=a.get("output_length", 20))
    else:
        raise ValueError(f"unknown PISA model {a['model']!r}")
    return {"y_m": [float(v) for v in y], "p_kn_m": [float(v) for v in p]}


def pisa_spring(a: dict) -> dict:
    from openpile.utils import Hb_curves, Mb_curves, mt_curves

    module = {"distributed_moment": mt_curves, "base_shear": Hb_curves, "base_moment": Mb_curves}[a["component"]]
    if a["model"] not in ("cowden_clay", "dunkirk_sand"):
        raise ValueError(f"unknown PISA model {a['model']!r}")
    names = ("sig", "X", "Su", "Dr", "G0", "p", "D", "L", "output_length")
    x, y = getattr(module, a["model"])(**{k: a[k] for k in names if k in a})
    return {"deformation": [float(v) for v in x], "resistance": [float(v) for v in y]}


def _openpile_sand_model(a: dict):
    from openpile.construct import CircularPileSection, Layer, Model, Pile, SoilProfile
    from openpile.materials import PileMaterial
    from openpile.soilmodels import API_sand

    d, wall = a["diameter_m"], a["wall_m"]
    inertia = math.pi * (d**4 - (d - 2 * wall) ** 4) / 64
    top, bottom = a["top_m"], a["bottom_m"]
    material = PileMaterial.custom(unitweight=24.0, young_modulus=a["ei_kn_m2"] / inertia,
                                   poisson_ratio=0.2, name="crosscheck")
    pile = Pile(name="crosscheck", material=material,
                sections=[CircularPileSection(top=top, bottom=bottom, diameter=d, thickness=wall)])
    soil = SoilProfile(name="sand", top_elevation=0, water_line=0, layers=[
        Layer(name="sand", top=0, bottom=bottom, weight=a["total_unit_weight_kn_m3"],
              lateral_model=API_sand(phi=a["phi_deg"], kind="static",
                                     initial_subgrade_modulus=a["k_kn_m3"]))])
    return Model(name="crosscheck", pile=pile, soil=soil, coarseness=a["coarseness"],
                 element_type=a.get("element_type", "Timoshenko"))


def first_chord_ratios(springs, zg_bottom, k: float) -> tuple[list[float], list[float]]:
    """Depth and first chord p1/y1 / (k z) at every element bottom below the mudline.

    ``springs`` has openpile 1.0.3's ``_py_springs`` shape (elements, 2 element
    ends, 2 = (p, y), points); ``zg_bottom`` is the ground-relative bottom
    elevation of each element (negative below the mudline). A node below the
    mudline whose first spring point has nonpositive or nonfinite p1 or y1 raises
    ``ValueError``: it is a failed spring, not a node to skip.
    """
    def scalar(value, name):
        dtype = getattr(value, "dtype", None)
        if (isinstance(value, bool) or not isinstance(value, numbers.Real)
                or (dtype is not None and dtype.kind not in "iuf")):
            raise ValueError(f"{name} needs a real number")
        try:
            return float(value)
        except OverflowError:
            raise ValueError(f"{name} is not finite") from None

    k = scalar(k, "k")
    if not 0 < k < math.inf:
        raise ValueError("k must be finite and positive")
    if len(zg_bottom) != len(springs):
        raise ValueError(f"{len(springs)} spring elements but {len(zg_bottom)} element depths")
    depth_m, ratio = [], []
    for i, zg in enumerate(zg_bottom):
        zg = scalar(zg, "depth")
        if not math.isfinite(zg):
            raise ValueError(f"element {i}: depth {zg} is not finite")
        if zg >= 0:  # at or above the mudline: no soil spring
            continue
        z = -zg
        p1 = scalar(springs[i][1][0][1], "p1")
        y1 = scalar(springs[i][1][1][1], "y1")
        if not (math.isfinite(p1) and p1 > 0 and math.isfinite(y1) and y1 > 0):
            raise ValueError(f"spring at {z} m below the mudline has p1={p1}, y1={y1}")
        stiffness = k * z
        if not 0 < stiffness < math.inf or not 0 < (chord := p1 / y1 / stiffness) < math.inf:
            raise ValueError(f"invalid first chord at {z} m")
        depth_m.append(z)
        ratio.append(chord)
    if not depth_m:
        raise ValueError("no spring below the mudline")
    return depth_m, ratio


def openpile_sand_springs(a: dict) -> dict:
    """The p-y springs the ``Model`` itself builds (not ``api_sand``'s default length).

    openpile 1.0.3 ``Model`` stores them in ``_py_springs`` with shape
    (elements, 2 element ends, 2 = (p, y), points). Returns the point count and,
    at every element bottom below the mudline, the depth and the first chord
    p1/y1 divided by k z (``first_chord_ratios``).
    """
    model = _openpile_sand_model(a)
    springs = model._py_springs
    zg_bottom = model.soil_properties["zg_bottom [m]"].to_numpy()
    depth_m, ratio = first_chord_ratios(springs, zg_bottom, a["k_kn_m3"])
    return {"points": int(springs.shape[-1]), "depth_m": depth_m, "first_chord_over_kz": ratio}


def openpile_sand_head(a: dict) -> dict:
    top, bottom = a["top_m"], a["bottom_m"]
    model = _openpile_sand_model(a)
    model.set_support(elevation=bottom, Tz=True)
    model.set_pointload(elevation=top, Py=a["lateral_load_kn"])
    result = model.solve()
    disp, forces = result.displacements, result.forces
    return {
        "elevation_m": [float(v) for v in disp["Elevation [m]"]],
        "deflection_m": [float(v) for v in disp["Deflection [m]"]],
        "moment_elevation_m": [float(v) for v in forces["Elevation [m]"]],
        "moment_kn_m": [float(v) for v in forces["M [kNm]"]],
    }


def openpile_dunkirk_scour_head(a: dict) -> dict:
    """Return head shear, minimum shear and rotation for a general-scour run.

    All scalars must be finite reals. Head elevation and scour are nonnegative,
    with the toe below the soil top. Diameter exceeds twice the positive wall.
    EI, travel, coarseness, total weight and layer moduli are positive. DR is
    45 to 90 percent. At least one layer of positive thickness is required.
    Solver columns must be finite, with elevations descending from the head.
    """
    from importlib.util import module_from_spec, spec_from_file_location
    from pathlib import Path

    from openpile.construct import CircularPileSection, Layer, Model, Pile, SoilProfile
    from openpile.materials import PileMaterial
    from openpile.soilmodels import Dunkirk_sand

    # Keep this interpreter independent of a digitalmodel installation.
    path = Path(__file__).resolve().parents[2] / "src/digitalmodel/common/validate.py"
    spec = spec_from_file_location("digitalmodel.common.validate", path)
    validate = module_from_spec(spec)
    spec.loader.exec_module(validate)

    d = validate.positive("diameter_m", a["diameter_m"])
    wall = validate.in_range("wall_m", a["wall_m"], 0, d / 2, low_inclusive=False, high_inclusive=False)
    top = validate.non_negative("top_m", a["top_m"])
    bottom = validate.finite("bottom_m", a["bottom_m"])
    soil_top = validate.in_range("soil_top_m", a["soil_top_m"], bottom, 0, low_inclusive=False)
    ei = validate.positive("ei_kn_m2", a["ei_kn_m2"])
    weight = validate.positive("total_unit_weight_kn_m3", a["total_unit_weight_kn_m3"])
    dr = validate.in_range("dr_percent", a["dr_percent"], 45, 90)
    travel = validate.positive("head_displacement_m", a["head_displacement_m"])
    coarseness = validate.positive("coarseness", a["coarseness"])
    layers = []
    for i, layer in enumerate(a["layers"]):
        upper = validate.finite("layer top_m", layer["top_m"])
        lower = validate.finite("layer bottom_m", layer["bottom_m"])
        validate.positive("layer thickness", upper - lower)
        g0 = validate.positive("g0_kpa", layer["g0_kpa"])
        layers.append(Layer(name=f"sand{i}", top=upper, bottom=lower, weight=weight,
                            lateral_model=Dunkirk_sand(Dr=dr, G0=g0)))
    if not layers:
        raise ValueError("at least one soil layer is required")

    inertia = math.pi * (d**4 - (d - 2 * wall) ** 4) / 64
    material = PileMaterial.custom(unitweight=24.0, young_modulus=ei / inertia,
                                   poisson_ratio=0.2, name="crosscheck")
    pile = Pile(name="crosscheck", material=material,
                sections=[CircularPileSection(top=top, bottom=bottom, diameter=d, thickness=wall)])
    soil = SoilProfile(name="sand", top_elevation=soil_top, water_line=top, layers=layers)
    model = Model(name="crosscheck", pile=pile, soil=soil, coarseness=coarseness,
                  element_type="EulerBernoulli")
    model.set_support(elevation=bottom, Tz=True)
    model.set_pointdisplacement(elevation=top, Ty=travel)
    result = model.solve()
    disp = result.displacements
    shear = validate.finite_values("V [kN]", result.forces.get("V [kN]"))
    elevation = validate.finite_values("Elevation [m]", disp.get("Elevation [m]"))
    deflection = validate.finite_values("Deflection [m]", disp.get("Deflection [m]"))
    if shear.ndim != 1 or not shear.size:
        raise ValueError("expected a nonempty shear column")
    if elevation.ndim != 1 or elevation.shape != deflection.shape or elevation.size < 2:
        raise ValueError("expected matching elevation and deflection columns with at least two nodes")

    # Positive rotation means increasing deflection with elevation. At a
    # surface head only the element below exists, so use its one-sided slope.
    i = int(abs(elevation - soil_top).argmin())
    above = i
    if top > soil_top:
        above = next((j for j in range(i - 1, -1, -1) if elevation[j] > elevation[i]), None)
    below = next((j for j in range(i + 1, len(elevation)) if elevation[j] < elevation[i]), None)
    if above is None or below is None:
        raise ValueError("missing adjacent node for soil-top rotation")
    rotation = (deflection[above] - deflection[below]) / (elevation[above] - elevation[below])
    return {"head_force_kn": float(shear[0]), "min_shear_kn": float(shear.min()),
            "soil_top_rotation_rad": validate.finite("soil_top_rotation_rad", rotation)}


OPERATIONS = {f.__name__: f for f in (probe, openpile_lateral_head, matlock_1970,
                                      groundhog_clay, groundhog_sand, api_sand_py, api_clay_py,
                                      pisa_py, pisa_spring, openpile_sand_head, openpile_sand_springs,
                                      openpile_dunkirk_scour_head)}


def main() -> int:
    try:
        request = json.loads(sys.stdin.read())
        result = OPERATIONS[request["op"]](request.get("args", {}))
        reply = {"ok": True, "result": result}
    except Exception as exc:  # reported to the caller, which raises
        reply = {"ok": False, "error": f"{type(exc).__name__}: {exc}"}
    sys.stdout.write(json.dumps(reply))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
