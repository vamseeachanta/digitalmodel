# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Section API contracts using distinct library values and synthetic geometry."""

import json
import math
import subprocess
import sys
from types import MappingProxyType
from unittest.mock import Mock

import numpy as np
import pytest
from sectionproperties.pre.library import rectangular_section

from digitalmodel import sections


def test_import_does_not_load_analysis_stack():
    subprocess.run(
        [sys.executable, "-c",
         "import sys, digitalmodel.sections; "
         "assert not {'matplotlib', 'sectionproperties', 'pint'} & sys.modules.keys()"],
        check=True, timeout=10,
    )


def test_extraction_preserves_aisc_modulus_meanings(monkeypatch):
    """Plastic Z and positive-fibre elastic S retain both axis meanings."""
    library = Mock()
    for name, value in {
        "get_area": 8.0, "get_ic": (72.0, 18.0, 0.0),
        "get_z": (11.0, 12.0, 13.0, 14.0), "get_s": (21.0, 22.0),
        "get_j": 31.0, "get_gamma": 32.0,
    }.items():
        getattr(library, name).return_value = value
    monkeypatch.setattr("sectionproperties.analysis.Section", lambda geom: library)
    result = sections._analyze_section(Mock(), "synthetic", "custom", 20)
    assert result.to_dict() == dict(
        label="synthetic", section_type="custom", area=8.0, ixx=72.0, iyy=18.0,
        zx=21.0, zy=22.0, sx=11.0, sy=13.0, j=31.0, cw=32.0, rx=3.0, ry=1.5,
    )


@pytest.fixture(scope="module")
def rectangle():
    """Analyze a synthetic 20 by 40 mm rectangle once for both axes."""
    return sections._analyze_section(
        rectangular_section(d=40, b=20), "rectangle", "custom", 20
    )


@pytest.mark.parametrize("name,expected", [
    ("sx", 20 * 40**2 / 6), ("sy", 40 * 20**2 / 6),
    ("zx", 20 * 40**2 / 4), ("zy", 40 * 20**2 / 4),
])
def test_rectangle_moduli_match_area_integrals(rectangle, name, expected):
    """Use the integration suite's 1% numerical allowance, not a design limit."""
    assert getattr(rectangle, name) == pytest.approx(expected, rel=1e-2)


SHAPES = [
    ("i_section", dict(d=40, b=20, t_f=3, t_w=2, r=0, n_r=4)),
    ("chs", dict(d=20, t=2, n=32)),
    ("rhs", dict(d=40, b=20, t=2, r_out=3, n_r=16)),
    ("angle", dict(d=40, b=20, t=2, r_r=2, r_t=1, n_r=16)),
    ("channel", dict(d=40, b=20, t_f=3, t_w=2, r=0, n_r=4)),
    ("tee", dict(d=40, b=20, t_f=3, t_w=2, r=0, n_r=4)),
]


@pytest.mark.parametrize("section_type,dimensions", SHAPES)
def test_dispatch_forwards_options_without_mutating_input(
    monkeypatch, section_type, dimensions
):
    """Each selector calls its existing wrapper and preserves the caller mapping."""
    source = dict(dimensions, mesh_size=20, label="synthetic")
    result = sections.SectionProperties("synthetic", section_type, 1, 2, 3, 4, 5, 6, 7)
    calls = []

    def wrapper(**forwarded):
        calls.append(forwarded.copy())
        forwarded.clear()
        return result

    monkeypatch.setattr(sections, f"compute_{section_type}", wrapper)
    actual = sections.compute_section_properties(section_type, MappingProxyType(source))
    assert actual is result
    assert calls == [dict(dimensions, mesh_size=20, label="synthetic")]
    assert source == dict(dimensions, mesh_size=20, label="synthetic")
    assert json.loads(json.dumps(actual.to_dict())) == actual.to_dict()


@pytest.fixture
def no_analysis(monkeypatch):
    """Invalid requests cannot reach meshing or property analysis."""
    guard = Mock(side_effect=AssertionError("analysis reached for invalid input"))
    monkeypatch.setattr(sections, "_analyze_section", guard)
    return guard


@pytest.mark.parametrize("selector", ["bulb", "polygon", "__dict__", "CHS", "", None, []])
def test_unsupported_selectors_raise_before_analysis(no_analysis, selector):
    with pytest.raises(ValueError, match="Unsupported section type"):
        sections.compute_section_properties(selector, {"d": 20, "t": 2})
    no_analysis.assert_not_called()


@pytest.mark.parametrize("dimensions", [None, [], "d=20", 20])
def test_non_mapping_dimensions_raise_before_analysis(no_analysis, dimensions):
    with pytest.raises(TypeError, match="dimensions must be a mapping"):
        sections.compute_section_properties("chs", dimensions)
    no_analysis.assert_not_called()


@pytest.mark.parametrize("section_type,dimensions", SHAPES)
@pytest.mark.parametrize("invalid", ["missing", "extra"])
def test_invalid_keys_raise_before_analysis(no_analysis, section_type, dimensions, invalid):
    supplied = dict(dimensions)
    if invalid == "missing":
        del supplied["d"]
        message = "missing a required argument: 'd'"
    else:
        supplied["thickness"] = 2
        message = "unexpected keyword argument 'thickness'"
    with pytest.raises(TypeError, match=message):
        sections.compute_section_properties(section_type, supplied)
    no_analysis.assert_not_called()


class UnitBearingFloat(float):
    """Expose accidental acceptance or coercion of a unit-bearing scalar."""

    units = "mm"


@pytest.mark.parametrize("key,value", [
    ("d", "20"), ("d", UnitBearingFloat(20)), ("t", True),
    ("mesh_size", UnitBearingFloat(20)), ("n", "64"), ("label", 20),
    ("label", None), ("label", "  "), ("mesh_size", 0), ("t", -1),
    ("d", float("nan")), ("d", float("inf")),
    ("d", 10**400), ("d", -(10**400)), ("mesh_size", 10**400),
])
def test_invalid_values_raise_before_analysis(no_analysis, key, value):
    dimensions = {"d": 20, "t": 2, key: value}
    with pytest.raises(TypeError, match=key):
        sections.compute_section_properties("chs", dimensions)
    no_analysis.assert_not_called()


@pytest.mark.parametrize("section_type,dimensions", SHAPES)
@pytest.mark.parametrize("value", [4.5, 4.0, True, UnitBearingFloat(4)])
def test_point_counts_require_integers_before_dispatch(
    monkeypatch, no_analysis, section_type, dimensions, value
):
    """All selectors reject non-integer counts before geometry construction."""
    key = "n" if section_type == "chs" else "n_r"
    supplied = dict(dimensions, **{key: value})
    builders = {
        "i_section": "i_section", "chs": "circular_hollow_section",
        "rhs": "rectangular_hollow_section", "angle": "angle_section",
        "channel": "channel_section", "tee": "tee_section",
    }
    geometry = Mock(side_effect=AssertionError("geometry reached for invalid count"))
    monkeypatch.setattr("sectionproperties.pre.library." + builders[section_type], geometry)
    with pytest.raises(TypeError, match=rf"^{key} must be"):
        sections.compute_section_properties(section_type, supplied)
    geometry.assert_not_called()
    no_analysis.assert_not_called()


def test_dispatch_computes_serializable_chs_properties():
    """The public API analyzes a synthetic tube using the existing mm basis."""
    result = sections.compute_section_properties("chs", dict(d=20, t=2))
    assert isinstance(result, sections.SectionProperties)
    assert result.area == pytest.approx(math.pi * (10**2 - 8**2), rel=0.01)
    assert json.loads(json.dumps(result.to_dict())) == result.to_dict()


def test_tee_matches_two_rectangles():
    """Flange 60 x 10 mm over a 10 x 50 mm stem, no fillet.

    A = 600 + 500 = 1100 mm^2. Centroid from the stem tip:
    (600*55 + 500*25)/1100 = 45500/1100 = 41.3636 mm.
    Ixx = 60*10^3/12 + 600*(55 - 41.3636)^2 + 10*50^3/12 + 500*(41.3636 - 25)^2
        = 5000 + 111570.2 + 104166.7 + 133884.3 = 354621.2 mm^4.
    Flange side: S = Ixx/(60 - 41.3636) = 19028.5 mm^3.
    Equal-area axis: 550/60 = 9.1667 mm below the flange top, so
    Z = 60*9.1667^2/2 + 60*0.8333^2/2 + 500*(0.8333 + 25) = 15458.3 mm^3.
    """
    result = sections.compute_section_properties(
        "tee", dict(d=60, b=60, t_f=10, t_w=10, r=0, mesh_size=20)
    )
    assert result.section_type == "tee"
    assert result.area == pytest.approx(1100.0, rel=1e-9)
    assert result.ixx == pytest.approx(354621.2, rel=1e-6)
    assert result.sx == pytest.approx(19028.5, rel=1e-5)
    assert result.zx == pytest.approx(15458.3, rel=1e-3)


def test_custom_box_matches_rectangle_difference():
    """40 x 60 mm box with a 20 x 40 mm hole.

    A = 2400 - 800 = 1600 mm^2; Ixx = (40*60^3 - 20*40^3)/12 = 613333.3 mm^4;
    Iyy = (60*40^3 - 40*20^3)/12 = 293333.3 mm^4; Sx = Ixx/30 = 20444.4 mm^3.
    """
    outer = [(0, 0), (40, 0), (40, 60), (0, 60)]
    hole = [(10, 10), (30, 10), (30, 50), (10, 50)]
    result = sections.compute_section_properties(
        "custom", {"points": outer, "holes": [hole], "mesh_size": 20, "label": "box"}
    )
    assert (result.label, result.section_type) == ("box", "custom")
    assert result.area == pytest.approx(1600.0, rel=1e-9)
    assert result.ixx == pytest.approx(613333.333, rel=1e-6)
    assert result.iyy == pytest.approx(293333.333, rel=1e-6)
    assert result.sx == pytest.approx(20444.444, rel=1e-6)


@pytest.mark.parametrize("points", [
    None, "square", [(0, 0), (1, 0)], [(0, 0), (1, 0), (1,)],
    [(0, 0), (1, 0), (True, 1)], [(0, 0), (1, 0), (1, float("nan"))],
    [(0, 0), (1, 0), (UnitBearingFloat(1), 1)],
    [(0, 0), (1, 0), (np.timedelta64(1, "ns"), 1)],
    [(0, 0), (1, 0), b"11"],
])
def test_custom_rejects_bad_coordinates(no_analysis, points):
    with pytest.raises(TypeError, match="points must be"):
        sections.compute_section_properties("custom", {"points": points})
    no_analysis.assert_not_called()


@pytest.mark.parametrize("points,holes", [
    ([(0, 0), (10, 10), (10, 0), (0, 10)], ()),
    ([(0, 0), (5, 0), (10, 0)], ()),
    ([(0, 0), (10, 0), (10, 10), (0, 10)], [[(20, 20), (21, 20), (21, 21)]]),
])
def test_custom_rejects_invalid_polygons(no_analysis, points, holes):
    with pytest.raises(ValueError, match="one simple polygon"):
        sections.compute_section_properties("custom", {"points": points, "holes": holes})
    no_analysis.assert_not_called()


def test_pint_quantities_are_converted_to_mm(monkeypatch):
    """1 in = 25.4 mm and 1 cm^2 = 100 mm^2 by definition."""
    from digitalmodel.units import Q_

    wrapper = Mock()
    monkeypatch.setattr(sections, "_analyze_section", wrapper)
    sections.compute_section_properties(
        "chs", {"d": Q_(10, "inch"), "t": Q_(1, "cm"), "mesh_size": Q_(1, "cm**2"), "label": "x"}
    )
    geometry, *_, mesh_size = wrapper.call_args.args
    assert geometry.geom.bounds[2] - geometry.geom.bounds[0] == pytest.approx(254)
    assert mesh_size == pytest.approx(100)


def test_pint_polygon_coordinates_are_converted():
    from digitalmodel.units import Q_

    cm = [[Q_(x, "cm"), Q_(y, "cm")] for x, y in [(0, 0), (1, 0), (1, 1), (0, 1)]]
    result = sections.compute_section_properties("custom", {"points": cm})
    assert result.area == pytest.approx(100)


@pytest.mark.parametrize("key,unit", [("d", "kg"), ("d", "mm**2"), ("mesh_size", "mm"), ("n", "mm")])
def test_pint_quantities_with_the_wrong_dimension_are_rejected(no_analysis, key, unit):
    from digitalmodel.units import Q_

    with pytest.raises(TypeError, match=f"^{key} must be"):
        sections.compute_section_properties("chs", {"d": 20, "t": 2, key: Q_(20, unit)})
    no_analysis.assert_not_called()


@pytest.mark.parametrize("count", range(16))
def test_coarse_fillet_rejected_before_analysis(no_analysis, count):
    # At eight points the 40 mm fillet gives 234.49 MPa instead of 237.19.
    dims = dict(d=200, b=100, t_f=6, t_w=4, r=40, n_r=count, mesh_size=25)
    with pytest.raises(ValueError, match="n_r"):
        sections.compute_section_properties("i_section", dims)


@pytest.mark.parametrize("shape,dims", [
    ("rhs", dict(d=40, b=20, t=2, r_out=3)),
    ("angle", dict(d=40, b=20, t=2, r_r=0, r_t=1)),
    ("channel", dict(d=40, b=20, t_f=3, t_w=2, r=2)),
    ("tee", dict(d=40, b=20, t_f=3, t_w=2, r=2)),
])
def test_other_rounded_sections_reject_coarse_fillet(no_analysis, shape, dims):
    with pytest.raises(ValueError, match="n_r"):
        sections.compute_section_properties(shape, dict(dims, n_r=np.int32(15)))


@pytest.mark.parametrize("key", ["d", "b", "t", "mesh_size", "n_r", "r_r", "r_t"])
@pytest.mark.parametrize("value", [
    True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(16, "s"),
    np.datetime64("2026-01-01"), 1+2j, "16", -1,
])
def test_direct_fillet_inputs_checked_before_geometry(monkeypatch, key, value):
    def unexpected_geometry():
        pytest.fail("invalid fillet input reached the geometry library")

    monkeypatch.setattr(sections, "_preprocessor", unexpected_geometry)
    dims = dict(d=40, b=20, t=2, r_r=2, r_t=1, n_r=16)
    dims[key] = value
    with pytest.raises((TypeError, ValueError)):
        sections.compute_angle(**dims)


@pytest.mark.parametrize("label", [None, np.nan, True, np.ma.masked, "  "])
def test_direct_rounded_section_requires_nonblank_label(no_analysis, label):
    with pytest.raises(TypeError, match="label"):
        sections.compute_channel(d=40, b=20, t_f=3, t_w=2, r=2, label=label)


@pytest.mark.parametrize("key", ["d", "b", "t_f", "t_w", "mesh_size", "r", "n_r"])
def test_time_ticks_are_not_section_dimensions_or_counts(no_analysis, key):
    dims = dict(d=200, b=100, t_f=10, t_w=6, r=20, n_r=16, mesh_size=25)
    dims[key] = np.timedelta64(16, "ns")
    with pytest.raises(TypeError, match=key):
        sections.compute_section_properties("i_section", dims)


def test_pint_conversion_cannot_hide_boolean_radius(no_analysis):
    from digitalmodel.units import Q_

    dims = dict(d=200, b=100, t_f=10, t_w=6, r=Q_(np.bool_(True), "cm"))
    with pytest.raises(TypeError, match="r must be"):
        sections.compute_section_properties("i_section", dims)


@pytest.mark.parametrize("radius,count,area,sx,sy", [
    (0, 0, 3080, 209826.67, 33398.13),
    (10, 16, 3080 + (4 - math.pi) * 100, 216441.93, 33451.20),
    (20, np.int32(16), 3080 + (4 - math.pi) * 400, 234994.81, 33877.64),
    (25, 16, 3080 + (4 - math.pi) * 625, 248176.02, 34424.60),
])
def test_i_section_fillet_boundary(radius, count, area, sx, sy):
    """Integrate two flanges, web and four squares less quarter disks.

    Each fillet has area (1 - pi/4) r². From its circle centre toward
    the flange or web, the first and second moments are r³/6 and
    (1/3 - pi/16) r⁴. Shift by 90 - r for Ixx and -(3 + r) for Iyy.
    Elastic moduli divide the second moments by 100 and 50 mm respectively.
    """
    dims = dict(d=200, b=100, t_f=10, t_w=6, r=radius, n_r=count, mesh_size=25)
    result = sections.compute_section_properties("i_section", dims)
    assert (result.area, result.sx, result.sy) == pytest.approx((area, sx, sy), rel=0.01)
    if radius == 20:
        # Illustrative 55.8 kN m moment and 235 MPa limit, stress in N/mm².
        assert 55.8e6 / result.sx > 235


def test_large_fillet_stress_exceeds_illustrative_limit():
    """Use the same square-minus-quadrant integrals with 54 and -42 mm shifts."""
    dims = dict(d=200, b=100, t_f=6, t_w=4, r=40, n_r=np.int32(16), mesh_size=25)
    result = sections.compute_section_properties("i_section", dims)
    # Exact arcs. The 0.5% comparison is specific to this section.
    assert (result.area, result.sx, result.sy) == pytest.approx(
        (1952 + (4 - math.pi) * 40**2, 235249.90, 24849.71), rel=0.005
    )
    stress = 55.8e6 / result.sx
    assert stress > 235
    assert stress == pytest.approx(236.60, abs=0.005)
