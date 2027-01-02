"""Typed riser buoys (digitalmodel #3974).

The typed riser had no buoy object: a ``type: buoy`` line end referenced a
name that no typed builder created, and links could not attach to a buoy.
These tests cover the new ``riser.buoys`` lumped 6D buoys, their validation,
the buoy-supported riser example and its golden. Data names are compared with
the public example "A02 Lazy S simple". No OrcaFlex licence is used.
"""

from __future__ import annotations

import copy
import datetime
import math
from pathlib import Path

import numpy as np
import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

REPO = Path(__file__).resolve().parents[4]
EXAMPLE = REPO / "docs/domains/orcaflex/examples/modular/typed/riser_buoy_supported/spec.yml"
NATIVE_BUOYS = REPO / (
    "docs/domains/orcaflex/examples/modular/A02/A02 Lazy S simple/includes/08_buoys.yml"
)
GOLDEN = Path(__file__).parent / "goldens/typed/riser_buoy_supported"
CONNECTION_KEY = (
    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
    "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo"
)


@pytest.fixture
def example() -> dict:
    return yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))


def _generate(data: dict, out: Path) -> Path:
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(out)
    return out / "includes"


def _load(path: Path) -> dict:
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def test_example_generates_buoy_lines_and_tethers(example, tmp_path):
    includes = _generate(example, tmp_path / "out")
    buoys = _load(includes / "06_riser_buoys.yml")["6DBuoys"]
    assert [b["Name"] for b in buoys] == ["SupportBuoy"]
    buoy = buoys[0]
    assert buoy["BuoyType"] == "Lumped buoy"
    assert buoy["Mass"] == 150 and buoy["Volume"] == 400
    assert buoy["InitialPosition"] == [-200, 0, -100]

    lines = {line["Name"]: line for line in _load(includes / "07_riser_lines.yml")["Lines"]}
    assert lines["SCR"][CONNECTION_KEY][0][0] == "SupportBuoy"
    assert lines["Jumper"][CONNECTION_KEY][1][0] == "SupportBuoy"

    links = _load(includes / "08_riser_links.yml")["Links"]
    assert [link["Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"][0][0]
            for link in links] == ["SupportBuoy", "SupportBuoy"]

    master = (tmp_path / "out" / "master.yml").read_text(encoding="utf-8")
    assert master.index("06_riser_buoys.yml") < master.index("07_riser_lines.yml")


def test_buoy_data_names_match_native_lumped_buoy(example, tmp_path):
    includes = _generate(example, tmp_path / "out")
    emitted = _load(includes / "06_riser_buoys.yml")["6DBuoys"][0]
    native = _load(NATIVE_BUOYS)["6DBuoys"][0]
    assert native["BuoyType"] == "Lumped buoy"
    assert set(emitted) <= set(native)


def test_buoy_net_upthrust_matches_hand_value(example):
    """Comparator: 2549.7 kN recorded in the example header."""
    buoy = ProjectInputSpec(**example).riser.buoys[0]
    upthrust = (1.025 * buoy.volume - buoy.mass) * 9.80665
    assert upthrust == pytest.approx(2549.7, abs=0.1)


def test_line_end_on_undefined_buoy_rejected(example):
    data = copy.deepcopy(example)
    data["riser"]["lines"][0]["end_a"]["name"] = "MissingBuoy"
    with pytest.raises(ValidationError, match="not in riser.buoys"):
        ProjectInputSpec(**data)


def test_link_to_undefined_buoy_rejected(example):
    data = copy.deepcopy(example)
    data["riser"]["links"][0]["connections"][0]["object_name"] = "MissingBuoy"
    with pytest.raises(ValidationError, match="unknown object"):
        ProjectInputSpec(**data)


def test_duplicate_or_clashing_buoy_names_rejected(example):
    data = copy.deepcopy(example)
    data["riser"]["buoys"].append(copy.deepcopy(data["riser"]["buoys"][0]))
    with pytest.raises(ValidationError, match="Duplicate buoy names"):
        ProjectInputSpec(**data)
    data = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8").replace("SupportBuoy", "SCR"))
    with pytest.raises(ValidationError, match="clash"):
        ProjectInputSpec(**data)


def test_buoy_connection_must_be_builtin_or_vessel(example):
    data = copy.deepcopy(example)
    data["riser"]["buoys"][0]["connection"] = "SomewhereElse"
    with pytest.raises(ValidationError, match="connection"):
        ProjectInputSpec(**data)
    data["riser"]["buoys"][0]["connection"] = "FPSO"
    assert ProjectInputSpec(**data).riser.buoys[0].connection == "FPSO"


@pytest.mark.parametrize(
    "field", ["moments_of_inertia", "drag_area", "drag_coefficient", "added_mass_coefficient"],
)
def test_buoy_hydrodynamic_and_inertia_inputs_required(example, field):
    data = copy.deepcopy(example)
    del data["riser"]["buoys"][0][field]
    with pytest.raises(ValidationError, match=field):
        ProjectInputSpec(**data)


def test_riser_without_buoys_emits_no_buoy_include(example, tmp_path):
    data = copy.deepcopy(example)
    del data["riser"]["buoys"]
    del data["riser"]["links"]
    data["riser"]["lines"] = [data["riser"]["lines"][1]]
    data["riser"]["lines"][0]["end_b"] = {"type": "anchor", "position": [-200, 0, 0]}
    includes = _generate(data, tmp_path / "out")
    assert not (includes / "06_riser_buoys.yml").exists()


def test_example_matches_golden(example, tmp_path):
    includes = _generate(example, tmp_path / "out")
    golden_files = sorted(p.name for p in GOLDEN.glob("*.yml"))
    assert golden_files == sorted(p.name for p in includes.glob("*.yml"))
    for name in golden_files:
        assert _load(includes / name) == _load(GOLDEN / name), name


# Steel elastic constants behind the SCR line-type stiffness in the example.
# They are authored assumptions stated in the example header, not sourced values.
STEEL_E_KPA = 207e6
STEEL_POISSON = 0.3
STEEL_DENSITY = 7.85  # te/m3
ASSUMED_SCR_HORIZONTAL_KN = 150.0  # stated as assumed in the example header


def _jumper_catenary(w: float, span: float, drop: float, length: float) -> tuple[float, float]:
    """Inextensible catenary between two fixed ends, the lower end ``drop`` below.

    Returns (horizontal tension, vertical load the line applies at the lower end,
    positive downwards). Pure arithmetic, solved by bisection on the catenary
    parameter a = H / w from sqrt(L^2 - v^2) = 2 a sinh(span / 2a).
    """
    import math

    target = math.sqrt(length**2 - drop**2)
    lo, hi = 1e-3, 1e6
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if 2 * mid * math.sinh(span / (2 * mid)) > target:
            lo = mid
        else:
            hi = mid
    a = 0.5 * (lo + hi)
    # Catenary parameter at the lower end, measured from the vertex.
    u_low = span / (2 * a) - math.atanh(drop / length)
    return w * a, w * a * math.sinh(u_low)


def _header_figures(data: dict) -> dict[str, float]:
    """Recompute every header figure of the example from the spec inputs only.

    Geometry (hang-off height, jumper ends, tether length, anchor distance),
    the buoy cylinder, line weights, stiffness and the jumper catenary are all
    derived from ``data``; no load is copied from the header. The only
    non-spec inputs are the stated assumptions above (steel E, Poisson ratio,
    density and the SCR horizontal tension).
    """
    import math

    g = 9.80665
    spec = ProjectInputSpec(**data)
    riser = spec.riser
    rho = spec.environment.water.density
    seabed_z = -spec.environment.water.depth
    buoy = riser.buoys[0]
    bx, by, bz = buoy.position
    types = {lt.name: lt for lt in riser.line_types}
    lines = {line.name: line for line in riser.lines}

    f: dict[str, float] = {}
    f["upthrust"] = (rho * buoy.volume - buoy.mass) * g
    f["buoy_diameter"] = 2 * math.sqrt(buoy.volume / (math.pi * buoy.height))
    # The header rounds the diameter to 9.21 m and derives the inertia from it.
    r = round(f["buoy_diameter"], 2) / 2
    f["cylinder_volume"] = math.pi * r**2 * buoy.height
    f["ixx"] = buoy.mass * (3 * r**2 + buoy.height**2) / 12
    f["izz"] = buoy.mass * r**2 / 2
    f["side_area"] = 2 * r * buoy.height
    f["end_area"] = math.pi * r**2

    scr = lines["SCR"]
    scr_type = types[scr.sections[0].line_type]
    od, idia = scr_type.outer_diameter, scr_type.inner_diameter
    area = math.pi * (od**2 - idia**2) / 4
    second_moment = math.pi * (od**4 - idia**4) / 64
    f["scr_mass"] = STEEL_DENSITY * area
    f["scr_ei"] = STEEL_E_KPA * second_moment
    f["scr_ea"] = STEEL_E_KPA * area
    f["scr_gj"] = STEEL_E_KPA / (2 * (1 + STEEL_POISSON)) * 2 * second_moment
    w_scr = (scr_type.mass_per_length + scr.contents.density * math.pi * idia**2 / 4
             - rho * math.pi * od**2 / 4) * g
    f["scr_w"] = w_scr
    height = bz + scr.end_a.position[2] - seabed_z
    f["scr_height"] = height
    horizontal = ASSUMED_SCR_HORIZONTAL_KN
    a = horizontal / w_scr
    suspended = math.sqrt(height**2 + 2 * height * a)
    length = sum(s.length for s in scr.sections)
    f["scr_suspended"] = suspended
    f["scr_vertical"] = w_scr * suspended
    f["scr_angle"] = math.degrees(math.atan2(horizontal, w_scr * suspended))
    f["scr_span"] = a * math.asinh(suspended / a)
    f["scr_grounded"] = length - suspended
    f["scr_anchor_distance"] = length - suspended + f["scr_span"]
    f["scr_anchor_offset"] = (bx + scr.end_a.position[0]) - scr.end_b.position[0]

    jumper = lines["Jumper"]
    j_type = types[jumper.sections[0].line_type]
    vessel = riser.vessel.position
    top = [vessel[k] + jumper.end_a.position[k] for k in range(3)]
    bottom = [buoy.position[k] + jumper.end_b.position[k] for k in range(3)]
    w_j = (j_type.mass_per_length
           + jumper.contents.density * math.pi * j_type.inner_diameter**2 / 4
           - rho * math.pi * j_type.outer_diameter**2 / 4) * g
    j_span = math.hypot(bottom[0] - top[0], bottom[1] - top[1])
    j_h, j_v = _jumper_catenary(w_j, j_span, top[2] - bottom[2],
                                sum(s.length for s in jumper.sections))
    f["jumper_w"] = w_j
    f["jumper_h"] = j_h
    f["jumper_vertical"] = j_v

    links = riser.links
    tether_sum = f["upthrust"] - f["scr_vertical"] - j_v
    f["tether_sum"] = tether_sum
    f["tether_each"] = tether_sum / len(links)
    link = links[0]
    buoy_end, anchor_end = link.connections
    f["tether_ea"] = 0.78e8 * 0.1**2
    tether_length = math.dist(
        (bx + buoy_end.x, by + buoy_end.y, bz + buoy_end.z),
        (anchor_end.x, anchor_end.y, seabed_z + anchor_end.z),
    )
    f["tether_length"] = tether_length
    f["tether_unstretched"] = tether_length / (1 + f["tether_each"] / link.stiffness)
    f["buoy_net_horizontal"] = horizontal - j_h
    lateral_stiffness = tether_sum / tether_length
    f["tether_lateral_stiffness"] = lateral_stiffness
    offset = f["buoy_net_horizontal"] / lateral_stiffness
    f["buoy_offset"] = offset
    f["buoy_drop"] = tether_length - math.sqrt(tether_length**2 - offset**2)
    return f


# (figure, text in the example header, tolerance). Tolerances are half a unit
# of the last digit written in the header; "about" figures carry their own.
HEADER_FIGURES = [
    ("upthrust", "2549.7", 0.05),
    ("buoy_diameter", "9.21", 0.005),
    ("cylinder_volume", "399.7", 0.05),
    ("ixx", "1245.2", 0.05),
    ("izz", "1590.5", 0.05),
    ("side_area", "55.3", 0.05),
    ("end_area", "66.6", 0.05),
    ("scr_mass", "0.1552", 0.00005),
    ("scr_ei", "31,709", 0.5),
    ("scr_ea", "4.091e6", 500),
    ("scr_gj", "24,392", 0.5),
    ("scr_w", "1.314", 0.0005),
    ("scr_height", "397", 0.5),
    ("scr_suspended", "498.3", 0.05),
    ("scr_vertical", "654.6", 0.05),
    ("scr_angle", "12.9", 0.05),
    ("scr_span", "248.8", 0.05),
    ("scr_grounded", "801.7", 0.05),
    ("scr_anchor_distance", "1050.6", 0.05),
    ("jumper_w", "1.305", 0.0005),
    ("jumper_h", "66.5", 0.05),
    ("jumper_vertical", "101.2", 0.05),
    ("tether_sum", "1793.9", 0.05),
    ("tether_each", "896.9", 0.05),
    ("tether_ea", "780,000", 0.5),
    ("tether_length", "397", 0.5),
    ("tether_unstretched", "396.544", 0.0005),
    ("buoy_net_horizontal", "83.5", 0.05),
    ("tether_lateral_stiffness", "about 4.5", 0.05),
    ("buoy_offset", "about 18.5", 0.05),
    ("buoy_drop", "about 0.4", 0.05),
]


def _header_text() -> str:
    lines = EXAMPLE.read_text(encoding="utf-8").splitlines()
    return " ".join(line.lstrip("# ").strip() for line in lines if line.startswith("#"))


@pytest.mark.parametrize(("key", "text", "tol"), HEADER_FIGURES, ids=[h[0] for h in HEADER_FIGURES])
def test_example_header_figure_reproduced_from_spec(example, key, text, tol):
    """Each header figure is recomputed from the spec inputs within its rounding.

    These are arithmetic checks of the example header (inextensible catenaries,
    solid uniform cylinder buoy), not a licensed statics result.
    """
    assert text in _header_text(), f"header no longer states {text!r} for {key}"
    stated = float(text.removeprefix("about ").replace(",", ""))
    assert _header_figures(example)[key] == pytest.approx(stated, abs=tol)


def test_example_spec_values_match_hand_checks(example):
    """Spec inputs that the header derives agree with the recomputed values."""
    figures = _header_figures(example)
    spec = ProjectInputSpec(**example).riser
    buoy = spec.buoys[0]
    assert buoy.moments_of_inertia == pytest.approx(
        [figures["ixx"], figures["ixx"], figures["izz"]], abs=0.05)
    assert buoy.drag_area == pytest.approx(
        [figures["side_area"], figures["side_area"], figures["end_area"]], abs=0.05)
    scr_type = next(lt for lt in spec.line_types if lt.name == "scr_10in")
    assert scr_type.mass_per_length == pytest.approx(figures["scr_mass"], abs=0.00005)
    assert scr_type.bending_stiffness == pytest.approx(figures["scr_ei"], abs=0.5)
    assert scr_type.axial_stiffness == pytest.approx(figures["scr_ea"], abs=500)
    assert scr_type.torsional_stiffness == pytest.approx(figures["scr_gj"], abs=0.5)
    assert scr_type.poisson_ratio == STEEL_POISSON
    assert figures["scr_anchor_offset"] == pytest.approx(figures["scr_anchor_distance"], abs=0.05)
    for link in spec.links:
        assert link.stiffness == pytest.approx(figures["tether_ea"])
        assert link.unstretched_length == pytest.approx(figures["tether_unstretched"], abs=5e-4)


@pytest.mark.parametrize(
    ("path", "factor", "changed"),
    [
        (("line_types", 1, "mass_per_length"), 1.1,
         ["jumper_w", "jumper_vertical", "tether_each"]),
        (("lines", 1, "sections", 0, "length"), 1.05,
         ["jumper_h", "jumper_vertical", "tether_each"]),
        (("lines", 1, "end_a", "position", 2), 2.0, ["jumper_vertical", "tether_each"]),
        (("buoys", 0, "position", 2), 1.1, ["scr_height", "scr_vertical", "tether_length"]),
        (("buoys", 0, "mass"), 1.1, ["upthrust", "tether_each"]),
    ],
    ids=["jumper_mass", "jumper_length", "jumper_top_z", "buoy_z", "buoy_mass"],
)
def test_hand_checks_follow_spec_inputs(example, path, factor, changed):
    """Changing a spec input changes the dependent recomputed header figures.

    Guards against a hand check that copies a header load instead of deriving it.
    """
    base = _header_figures(example)
    data = copy.deepcopy(example)
    node = data["riser"]
    for key in path[:-1]:
        node = node[key]
    node[path[-1]] = node[path[-1]] * factor
    mutated = _header_figures(data)
    for key in changed:
        assert mutated[key] != pytest.approx(base[key], rel=1e-4), key


@pytest.mark.parametrize("bad", [
    float("nan"), float("inf"), float("-inf"), *yaml.safe_load("[yes, no]"),
    np.bool_(True), np.timedelta64(1), np.datetime64("2026-01-01"),
    datetime.timedelta(days=1), datetime.datetime(2026, 1, 1), np.ma.masked,
    None, np.complex128(1), "1", "bad",
], ids=repr)
@pytest.mark.parametrize(
    "field",
    ["position", "attitude", "moments_of_inertia", "centre_of_mass", "centre_of_volume",
     "drag_area", "drag_coefficient", "added_mass_coefficient"],
)
def test_buoy_vector_inputs_must_be_finite_reals(example, field, bad):
    data = copy.deepcopy(example)
    buoy = data["riser"]["buoys"][0]
    buoy[field] = [np.int32(1), np.int64(2), 0.0]
    assert getattr(ProjectInputSpec(**data).riser.buoys[0], field) == [1, 2, 0]
    buoy[field][1] = bad
    with pytest.raises(ValidationError, match=field):
        ProjectInputSpec(**data)


@pytest.mark.parametrize("bad", [float("nan"), float("inf")])
@pytest.mark.parametrize("field", ["mass", "volume", "height"])
def test_buoy_scalar_inputs_must_be_finite(example, field, bad):
    data = copy.deepcopy(example)
    data["riser"]["buoys"][0][field] = bad
    with pytest.raises(ValidationError, match=field):
        ProjectInputSpec(**data)


@pytest.mark.parametrize("bad", [float("nan"), float("inf")])
def test_buoy_vector_validators_reject_non_finite_directly(bad):
    """The vector validators themselves reject non-finite components."""
    from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import RiserBuoy

    with pytest.raises(ValueError, match="finite"):
        RiserBuoy.validate_vector3([bad, 1.0, 1.0])
    with pytest.raises(ValueError, match="finite"):
        RiserBuoy.validate_non_negative([bad, 1.0, 1.0])


# Moment hydrodynamics (#7296): optional; when given they are emitted under
# the native lumped-buoy data names, in the native key order.
MOMENT_FIELDS = {
    "drag_area_moment": ("DragAreaMoment", [2917, 407, 1333]),
    "drag_moment_coefficient": ("DragMomentCoefficient", [1, 1, 1]),
    "hydrodynamic_inertia": ("HydrodynamicInertia", [1622, 459, 1938]),
    "added_inertia_coefficient": ("AddedInertiaCoefficient", [0, 0.5, 0.2]),
}


def test_buoy_moment_hydrodynamics_emitted_when_given(example, tmp_path):
    data = copy.deepcopy(example)
    for field, (_, value) in MOMENT_FIELDS.items():
        data["riser"]["buoys"][0][field] = value
    includes = _generate(data, tmp_path / "out")
    emitted = _load(includes / "06_riser_buoys.yml")["6DBuoys"][0]
    native = list(_load(NATIVE_BUOYS)["6DBuoys"][0])
    for field, (key, value) in MOMENT_FIELDS.items():
        assert emitted[key] == value, key
    assert set(emitted) <= set(native)
    order = [k for k in emitted if k in native]
    assert order == [k for k in native if k in order]


def test_buoy_moment_hydrodynamics_omitted_when_not_given(example, tmp_path):
    includes = _generate(example, tmp_path / "out")
    emitted = _load(includes / "06_riser_buoys.yml")["6DBuoys"][0]
    assert not {key for key, _ in MOMENT_FIELDS.values()} & set(emitted)


@pytest.mark.parametrize("field", sorted(MOMENT_FIELDS))
@pytest.mark.parametrize("value", ([-1, 0, 0], [1, 1], [1, 1, float("inf")],
                                   [1622, False, 1938], [1, 0, np.timedelta64(1)]))
def test_buoy_moment_hydrodynamics_validated(example, field, value):
    data = copy.deepcopy(example)
    data["riser"]["buoys"][0][field] = value
    with pytest.raises(ValidationError, match=field):
        ProjectInputSpec(**data)


# Damping, slam and seabed contact (#7296): optional, emitted under the native
# lumped-buoy data names in the native key order. Values are illustrative.
CONTACT_VECTORS = {
    "unit_damping_force": ("UnitDampingForce", [1.0, 2.0, 3.0]),
    "unit_damping_moment": ("UnitDampingMoment", [4.0, 5.0, 6.0]),
}
CONTACT_SCALARS = {
    "slam_area": ("LumpedBuoySlamArea", 7.0),
    "slam_force_data_entry": ("LumpedBuoySlamForceDataEntry", 0.5),
    "slam_force_data_exit": ("LumpedBuoySlamForceDataExit", 0.25),
    "seabed_friction_coefficient": ("SeabedFrictionCoefficient", 0.3),
}


@pytest.mark.parametrize("bad", [
    np.datetime64("2026-01-01", "ns"), np.timedelta64(1, "ns"), np.complex128(1 + 2j),
    datetime.datetime(2026, 1, 1), datetime.timedelta(days=1), 1 + 0j,
    True, np.bool_(False), np.ma.masked, math.nan, math.inf, -1, "1", "bad",
], ids=repr)
def test_buoy_contact_rejects_invalid_values_before_emission(example, tmp_path, bad, recwarn):
    # Record warnings so a complex-to-real cast cannot pass as a validation error.
    buoy = example["riser"]["buoys"][0]
    for field in CONTACT_VECTORS:
        buoy[field] = [np.int32(0), bad, np.int64(2)]
    for field in CONTACT_SCALARS:
        buoy[field] = bad

    out = tmp_path / "out"
    with pytest.raises(ValidationError) as caught:
        _generate(example, out)
    assert not recwarn
    expected = {("riser", "buoys", 0, field, 1) for field in CONTACT_VECTORS}
    expected.update(("riser", "buoys", 0, field) for field in CONTACT_SCALARS)
    assert {error["loc"] for error in caught.value.errors()} == expected
    assert not (out / "includes" / "06_riser_buoys.yml").exists()


def test_buoy_contact_data_emitted_in_native_order(example, tmp_path):
    data = copy.deepcopy(example)
    for field, (_, value) in {**CONTACT_VECTORS, **CONTACT_SCALARS}.items():
        data["riser"]["buoys"][0][field] = value
    includes = _generate(data, tmp_path / "out")
    emitted = _load(includes / "06_riser_buoys.yml")["6DBuoys"][0]
    native = list(_load(NATIVE_BUOYS)["6DBuoys"][0])
    for field, (key, value) in {**CONTACT_VECTORS, **CONTACT_SCALARS}.items():
        assert emitted[key] == value, key
    assert set(emitted) <= set(native)
    order = [k for k in emitted if k in native]
    assert order == [k for k in native if k in order]


def test_buoy_contact_data_omitted_when_not_given(example, tmp_path):
    includes = _generate(example, tmp_path / "out")
    emitted = _load(includes / "06_riser_buoys.yml")["6DBuoys"][0]
    keys = {key for key, _ in {**CONTACT_VECTORS, **CONTACT_SCALARS}.values()}
    assert not keys & set(emitted)


@pytest.mark.parametrize("field", sorted(CONTACT_VECTORS))
@pytest.mark.parametrize("value", ([-1, 0, 0], [1, 1], [1, 1, float("nan")],
                                   [None, None, None], np.ma.masked_all(3),
                                   [np.datetime64("2026-01-01", "ns"), 0, 0],
                                   [0, 0, np.complex128(1 + 2j)],
                                   [False, 0, 0], [0, True, 0], [0, 0, False]))
def test_buoy_damping_validated(example, field, value):
    data = copy.deepcopy(example)
    data["riser"]["buoys"][0][field] = value
    with pytest.raises(ValidationError, match=field):
        ProjectInputSpec(**data)


@pytest.mark.parametrize("field", sorted(CONTACT_SCALARS))
@pytest.mark.parametrize("value", (-0.1, float("inf"), float("nan"), False, True))
def test_buoy_slam_and_friction_validated(example, field, value):
    data = copy.deepcopy(example)
    data["riser"]["buoys"][0][field] = value
    with pytest.raises(ValidationError, match=field):
        ProjectInputSpec(**data)


# Reference frame of the unit damping (#7296): optional, emitted after
# Connection as in the native lumped buoy; omitted when not given.
@pytest.mark.parametrize("frame", ("Fluid", "Earth"))
def test_buoy_damping_frame_emitted_in_native_order(example, tmp_path, frame):
    data = copy.deepcopy(example)
    data["riser"]["buoys"][0]["damping_relative_to"] = frame
    includes = _generate(data, tmp_path / "out")
    emitted = _load(includes / "06_riser_buoys.yml")["6DBuoys"][0]
    native = list(_load(NATIVE_BUOYS)["6DBuoys"][0])
    assert emitted["DampingRelativeTo"] == frame
    order = [k for k in emitted if k in native]
    assert order == [k for k in native if k in order]


def test_buoy_damping_frame_omitted_when_not_given(example, tmp_path):
    includes = _generate(example, tmp_path / "out")
    emitted = _load(includes / "06_riser_buoys.yml")["6DBuoys"][0]
    assert "DampingRelativeTo" not in emitted


@pytest.mark.parametrize("frame", ("fluid", "Vessel", ""))
def test_buoy_damping_frame_validated(example, frame):
    data = copy.deepcopy(example)
    data["riser"]["buoys"][0]["damping_relative_to"] = frame
    with pytest.raises(ValidationError, match="damping_relative_to"):
        ProjectInputSpec(**data)


# Hydrodynamic mass, fluid acceleration coefficients, contact area and applied
# loads (#7296): optional. A component or a contact area given as None is
# written as the OrcaFlex blank (~, the program's own value), as in the A02
# examples; a field not given is not written. Values are illustrative. The
# Steep S example is the comparator for key order: "Lazy S simple" has no
# applied-load rows.
NATIVE_STEEP_S_BUOYS = REPO / (
    "docs/domains/orcaflex/examples/modular/A02/A02 Steep S/includes/08_buoys.yml"
)
BLANKS = {
    "hydrodynamic_mass": ("HydrodynamicMass", [None, 2.0, None]),
    "fluid_acceleration_force_coefficient": (
        "FluidAccelerationForceCoefficient", [1.5, None, None]),
    "total_contact_area": ("TotalContactArea", None),
}
LOADS = {
    "global_applied_loads": ("GlobalAppliedLoads",
                             [{"origin": [0, 0, 1], "force": [2, 0, 0], "moment": [0, 0, 3]}]),
    "local_applied_loads": ("LocalAppliedLoads",
                            [{"origin": [0, 0, 0], "force": [0, 0, 0], "moment": [0, 0, 0]},
                             {"origin": [1, 0, 0], "force": [0, -4, 0], "moment": [0, 0, 0]}]),
}


def test_buoy_blanks_and_applied_loads_emitted_in_native_order(example, tmp_path):
    data = copy.deepcopy(example)
    for field, (_, value) in {**BLANKS, **LOADS}.items():
        data["riser"]["buoys"][0][field] = value
    includes = _generate(data, tmp_path / "out")
    emitted = _load(includes / "06_riser_buoys.yml")["6DBuoys"][0]
    native = list(_load(NATIVE_STEEP_S_BUOYS)["6DBuoys"][0])
    for field, (key, value) in BLANKS.items():
        assert emitted[key] == value, key
    for field, (key, value) in LOADS.items():
        assert emitted[key] == [{"Origin": row["origin"], "Force": row["force"],
                                 "Moment": row["moment"]} for row in value], key
    assert set(emitted) <= set(native)
    order = [k for k in emitted if k in native]
    assert order == [k for k in native if k in order]


def test_buoy_blanks_and_applied_loads_omitted_when_not_given(example, tmp_path):
    includes = _generate(example, tmp_path / "out")
    emitted = _load(includes / "06_riser_buoys.yml")["6DBuoys"][0]
    keys = {key for key, _ in {**BLANKS, **LOADS}.values()}
    assert not keys & set(emitted)


@pytest.mark.parametrize("field", ("hydrodynamic_mass", "fluid_acceleration_force_coefficient"))
@pytest.mark.parametrize("value", ([-1, None, None], [1, 1], [None, float("nan"), 1],
                                   [True, 0, None], [None, np.timedelta64(1), None]))
def test_buoy_blank_vectors_validated(example, field, value):
    data = copy.deepcopy(example)
    data["riser"]["buoys"][0][field] = value
    with pytest.raises(ValidationError, match=field):
        ProjectInputSpec(**data)


@pytest.mark.parametrize("value", (-0.1, float("inf"), False, np.bool_(True), np.timedelta64(1)))
def test_buoy_total_contact_area_validated(example, value):
    data = copy.deepcopy(example)
    data["riser"]["buoys"][0]["total_contact_area"] = value
    with pytest.raises(ValidationError, match="total_contact_area"):
        ProjectInputSpec(**data)


@pytest.mark.parametrize("load", (
    {"origin": [0, 0], "force": [0, 0, 0], "moment": [0, 0, 0]},
    {"origin": [0, 0, 0], "force": [0, float("nan"), 0], "moment": [0, 0, 0]},
    {"origin": [0, 0, 0], "force": [0, 0, 0]},
))
def test_buoy_applied_loads_validated(example, load):
    data = copy.deepcopy(example)
    data["riser"]["buoys"][0]["global_applied_loads"] = [load]
    with pytest.raises(ValidationError, match="global_applied_loads"):
        ProjectInputSpec(**data)


@pytest.mark.parametrize("table", sorted(LOADS))
@pytest.mark.parametrize("component", ["origin", "force", "moment"])
@pytest.mark.parametrize("bad", [True, np.bool_(False), np.timedelta64(1)])
def test_buoy_load_refuses_non_real_components(example, table, component, bad):
    data = copy.deepcopy(example)
    rows = copy.deepcopy(LOADS[table][1])
    rows[-1][component][0] = bad
    data["riser"]["buoys"][0][table] = rows
    with pytest.raises(ValidationError, match=component):
        ProjectInputSpec(**data)


def test_zero_volume_requires_explicit_non_displacing_connector(example):
    buoy = example["riser"]["buoys"][0]
    buoy["volume"] = 0
    with pytest.raises(ValidationError, match="volume"):
        ProjectInputSpec(**example)
    buoy["non_displacing"] = True
    assert ProjectInputSpec(**example).riser.buoys[0].volume == 0
    for key, bad in (("volume", 1), ("volume", False), ("mass", 0), ("mass", True),
                     ("height", "6"), ("non_displacing", "true")):
        changed = copy.deepcopy(example)
        changed["riser"]["buoys"][0][key] = bad
        with pytest.raises(ValidationError):
            ProjectInputSpec(**changed)


_BAD_BUOY_SCALARS = [
    np.bool_(True), np.bool_(False), True, False, None, "6", math.nan, math.inf,
    1 + 0j, np.complex128(1), np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
    datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1),
]


@pytest.mark.parametrize("field", ["mass", "volume", "height"])
@pytest.mark.parametrize("bad", _BAD_BUOY_SCALARS, ids=repr)
def test_buoy_mass_volume_height_refuse_non_real_scalars(example, field, bad):
    """Strict float still reads numpy.bool_ as 0.0/1.0; validate.real refuses it."""
    for non_displacing in (False, True):
        data = copy.deepcopy(example)
        buoy = data["riser"]["buoys"][0]
        if non_displacing:
            buoy.update(non_displacing=True, volume=0)
        buoy[field] = bad
        with pytest.raises(ValidationError, match=field):
            ProjectInputSpec(**data)


@pytest.mark.parametrize("field", ["mass", "volume", "height"])
@pytest.mark.parametrize("cast", [np.int32, np.int64, np.float32, np.float64,
                                  lambda v: np.array(v, dtype=np.int32)])
def test_buoy_mass_volume_height_accept_numpy_reals(example, field, cast):
    data = copy.deepcopy(example)
    buoy = data["riser"]["buoys"][0]
    expected = float(buoy[field])
    buoy[field] = cast(int(expected)) if expected.is_integer() else cast(expected)
    value = getattr(ProjectInputSpec(**data).riser.buoys[0], field)
    assert type(value) is float
    assert value == pytest.approx(float(buoy[field]))


def test_buoy_offset_is_a_fixed_load_estimate():
    header = _header_text()
    assert "fixed-load, tether-only estimate" in header
    assert "about 18.5 m" in header and "about 0.4 m" in header
    assert "coupled static equilibrium is not established" in header


@pytest.mark.parametrize("name", ["Anchored", "FREE", "fIxEd"])
def test_connection_keywords_cannot_name_buoys(name):
    renamed = EXAMPLE.read_text(encoding="utf-8").replace("SupportBuoy", name)
    with pytest.raises(ValidationError, match="reserved"):
        ProjectInputSpec(**yaml.safe_load(renamed))


@pytest.mark.parametrize("axis", ["x", "y", "z"])
@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_buoy_link_attachment_requires_finite_coordinates(example, axis, bad):
    connection = example["riser"]["links"][0]["connections"][0]
    assert connection["object_name"] == "SupportBuoy"
    connection[axis] = bad
    with pytest.raises(ValidationError, match="finite"):
        ProjectInputSpec(**example)
