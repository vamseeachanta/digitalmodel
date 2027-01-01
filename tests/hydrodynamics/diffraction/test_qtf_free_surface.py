"""Full QTF free surface inputs: schema rules, OrcaWave output and the recipe.

Expected recipe numbers are worked by hand from the formulas in
docs/domains/orcawave/reference/data-qtfs.md (deep water wavelength
L = 2 pi g / w^2, g = 9.80665 m/s2), not taken from the code under test.
"""

import math
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.hydrodynamics.bemrosetta.mesh.gdf_handler import GDFHandler
from digitalmodel.hydrodynamics.diffraction.input_schemas import (
    DiffractionSpec,
    FreeSurfaceZoneSpec,
    QTFOptions,
)
from digitalmodel.hydrodynamics.diffraction.mesh_orientation import orientation_report
from digitalmodel.hydrodynamics.diffraction.orcawave_backend import OrcaWaveBackend
from digitalmodel.hydrodynamics.diffraction.qtf_free_surface import (
    second_order_frequencies,
    suggested_free_surface_zone,
    wavelength_range,
)
from digitalmodel.hydrodynamics.diffraction.spec_converter import SpecConverter

REPO = Path(__file__).resolve().parents[3]
EXAMPLE = REPO / "examples/hydrodynamics/diffraction/full_qtf_cylinder"
NATIVE = REPO / "docs/domains/orcawave/L00_validation_wamit/3.2/benchmark/Sphere_input.yml"
QUADRATURE = {"number_of_annuli": 2, "radius_step": 2, "radial_nodes": 10,
              "azimuthal_nodes": 8}


def _example_spec() -> DiffractionSpec:
    """Example spec with its mesh path made absolute, as the converter does."""
    spec = DiffractionSpec.from_yaml(EXAMPLE / "spec.yml")
    geometry = spec.vessel.geometry
    geometry.mesh_file = str((EXAMPLE / geometry.mesh_file).resolve())
    return spec


def _native(zone: dict | None = None, qtf: dict | None = None, tmp_path=None) -> dict:
    data = _example_spec().model_dump(mode="json", exclude_none=True)
    if zone is not None:
        data["free_surface_zone"] = zone
    data["solver_options"]["qtf"] = {"enabled": True, **(qtf or {})}
    path = OrcaWaveBackend().generate_single(DiffractionSpec(**data), tmp_path)
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def _zone_keys(data: dict) -> dict:
    return {k: v for k, v in data.items()
            if k.startswith("FreeSurface") and "Pen" not in k and "Colour" not in k}


def test_zone_matches_a_native_orcawave_file(tmp_path):
    """Same names, values and order as a file saved by OrcaWave itself."""
    native = yaml.safe_load(NATIVE.read_text(encoding="utf-8-sig"))
    written = _native({
        "mesh_file": "PanelledZone.fdf", "inner_radius": 3, "quadrature": QUADRATURE,
        "outer_circle_segments": 20, "expansion_order": 10,
    }, tmp_path=tmp_path)
    assert list(_zone_keys(written).items()) == list(_zone_keys(native).items())


def test_generated_panels(tmp_path):
    written = _native({"type": "auto", "panel_size": 0.1, "inner_radius": 2.0},
                      tmp_path=tmp_path)
    assert _zone_keys(written) == {
        "FreeSurfacePanelledZoneType": "Automatically generated",
        "FreeSurfacePanelledZonePanelSize": 0.1,
        "FreeSurfacePanelledZoneInnerRadius": 2.0,
    }


def test_surface_forcing_left_out(tmp_path):
    """A blank mesh file name is OrcaWave's way to exclude the forcing."""
    written = _native({"type": "none"}, tmp_path=tmp_path)
    assert _zone_keys(written) == {
        "FreeSurfacePanelledZoneType": "Defined by mesh file",
        "FreeSurfacePanelledZoneMeshFileName": "",
    }


@pytest.mark.parametrize("zone, message", [
    ({"type": "auto", "panel_size": 0.1}, "inner_radius"),
    ({"type": "auto", "inner_radius": 2.0}, "panel_size"),
    ({"type": "auto", "panel_size": 0.1, "inner_radius": 2, "mesh_file": "a.fdf"},
     "no mesh_file"),
    ({"mesh_file": "a.fdf", "panel_size": 0.1}, "only to type='auto'"),
    ({"expansion_order": 24}, "need a panelled zone"),
    ({"mesh_file": "a.fdf", "quadrature": QUADRATURE}, "requires inner_radius"),
    ({"type": "none", "expansion_order": 24}, "leaves the surface forcing out"),
    ({"mesh_file": "a.fdf", "expansion_order": 33}, "less than or equal to 32"),
    ({"mesh_file": "a.fdf", "inner_radius": 2,
      "quadrature": {**QUADRATURE, "radius_step": 0}}, "greater than 0"),
])
def test_incomplete_or_conflicting_zone_is_rejected(zone, message):
    with pytest.raises(ValidationError, match=message):
        FreeSurfaceZoneSpec(**zone)


@pytest.mark.parametrize("qtf, types, mean_drift", [
    ({}, "Sum frequencies", False),
    ({"include_mean_drift": True}, "Sum frequencies", True),
    # Down to zero frequency the mean drift is already in: item hidden.
    ({"frequency_types": "difference"}, "Difference frequencies", None),
    ({"frequency_types": "both"}, "Both", None),
    ({"frequency_types": "both", "min_frequency": 0.1}, "Both", False),
])
def test_second_order_frequency_types(qtf, types, mean_drift, tmp_path):
    written = _native(qtf=qtf, tmp_path=tmp_path)
    assert written["QTFFrequencyTypes"] == types
    assert written.get("IncludeMeanDriftFullQTFs") is mean_drift


def test_default_frequency_types_are_unchanged():
    assert QTFOptions().frequency_types == "sum"


def test_second_order_frequencies():
    assert second_order_frequencies([1.0, 1.5, 3.0], "sum") == [2, 2.5, 3, 4, 4.5, 6]
    assert second_order_frequencies([1.0, 1.5, 3.0], "difference") == [0.5, 1.5, 2]
    assert second_order_frequencies(
        [1.0, 1.5, 3.0], "both", min_frequency=1.0, max_frequency=4.0
    ) == [1.5, 2, 2.5, 3, 4]


def test_wavelengths_cover_second_order_waves():
    """Deep water: shortest from w = 6, longest from the 0.5 rad/s difference."""
    deep = 2 * math.pi * 9.80665
    waves = wavelength_range([2.5, 3.0], math.inf, "both")
    assert waves.shortest == pytest.approx(deep / 36)
    assert waves.longest == pytest.approx(deep / 0.25)


@pytest.mark.parametrize("planes, azimuthal, segments", [
    (0, 45, 243),   # 12 pi 2 / 1.7116 = 44.05;  12 pi 11 / 1.7116 = 242.3
    (1, 23, 122),
    (2, 12, 61),
])
def test_recipe_hand_check(planes, azimuthal, segments):
    """R_SB 1, d 0.1, h 10, w 1.5 to 3: L_min = 2 pi g / 6^2 = 1.7116 m.

    R_IC = 1 + 10 x 0.1 = 2; the longest wave (27 m) exceeds the depth, so
    R_OC = 1 + 10 = 11; annuli = 9 / (2 x 1.7116) = 2.63, rounded up to 3.
    """
    zone = suggested_free_surface_zone(
        body_radius=1.0, panel_size=0.1, water_depth=10.0,
        frequencies_rad_s=[1.5, 2.0, 2.5, 3.0], symmetry_planes=planes,
    )
    assert zone.inner_radius == pytest.approx(2.0)
    assert zone.quadrature.number_of_annuli == 3
    assert zone.quadrature.radius_step == pytest.approx(3.0)
    assert zone.quadrature.radial_nodes == 12
    assert zone.quadrature.azimuthal_nodes == azimuthal
    assert zone.outer_circle_segments == segments
    assert zone.expansion_order == 24
    assert zone.outer_radius == pytest.approx(11.0)


def test_recipe_without_room_for_a_quadrature_zone():
    """Shallow water: R_OC = 50 + 10 lies inside R_IC = 50 + 10 x 2."""
    zone = suggested_free_surface_zone(
        body_radius=50.0, panel_size=2.0, water_depth=10.0,
        frequencies_rad_s=[0.4, 0.8], frequency_types="difference",
    )
    assert zone.quadrature is None
    assert zone.outer_radius == zone.inner_radius == pytest.approx(70.0)


@pytest.mark.parametrize("change", [
    {"body_radius": 0.0}, {"panel_size": math.nan}, {"symmetry_planes": 3},
    {"frequencies_rad_s": []}, {"frequency_types": "sums"}, {"water_depth": -1.0},
])
def test_recipe_rejects_bad_input(change):
    inputs = {"body_radius": 1.0, "panel_size": 0.1, "water_depth": 10.0,
              "frequencies_rad_s": [1.0, 2.0], **change}
    with pytest.raises(ValueError):
        suggested_free_surface_zone(**inputs)


def test_example_passes_the_spec_validator_and_holds_the_recipe():
    converter = SpecConverter(EXAMPLE / "spec.yml")
    assert converter.validate() == []
    assert all(gate.status != "FAIL" for gate in converter.check_mesh_quality())
    spec = DiffractionSpec.from_yaml(EXAMPLE / "spec.yml")
    recipe = suggested_free_surface_zone(
        body_radius=1.0, panel_size=0.1,
        water_depth=spec.environment.water_depth,
        gravity=spec.environment.gravity,
        frequencies_rad_s=spec.frequencies.to_frequencies_rad_s(),
    )
    actual, expected = spec.free_surface_zone.model_dump(), recipe.model_dump()
    assert actual.pop("quadrature") == pytest.approx(expected.pop("quadrature"))
    assert actual == pytest.approx(expected)


def test_example_generated_model_is_current(tmp_path):
    """The committed OrcaWave file is what the backend writes today."""
    written = OrcaWaveBackend().generate_single(_example_spec(), tmp_path)
    committed = EXAMPLE / "generated" / written.name
    assert yaml.safe_load(written.read_text(encoding="utf-8")) == yaml.safe_load(
        committed.read_text(encoding="utf-8")
    )


def test_example_mesh_encloses_the_stated_mass():
    """Outward panels, and displaced mass equal to the body mass (floats free)."""
    mesh = GDFHandler().read(EXAMPLE / "cylinder.gdf")
    report = orientation_report(mesh)
    assert report.consistent and report.outward and not report.inverted_panels
    mass = DiffractionSpec.from_yaml(EXAMPLE / "spec.yml").vessel.inertia.mass
    assert 1025.0 * report.volume == pytest.approx(mass, rel=1e-3)


def test_inclusive_frequency_limits():
    assert second_order_frequencies([0.4, 0.8], "sum", max_frequency=1.2) == pytest.approx([0.8, 1.2])
    assert second_order_frequencies([0.3, 0.6], "sum", min_frequency=0.9) == pytest.approx([0.9, 1.2])
