"""Offline tests for the gis.imagery AOI + manifest stages (no network)."""

from __future__ import annotations

import json

import pytest

from digitalmodel.gis.imagery import ImageryManifest
from digitalmodel.gis.imagery.aoi import build_aoi, local_utm_epsg, prepare_all

EXAMPLE_SITE = {
    "version": 1,
    "created_for_issue": 2538,
    "coordinate_crs": "EPSG:4326",
    "output_root": "outputs",
    "cache_root": "cache",
    "log_root": "logs",
    "defaults": {"property_radius_miles": 0.20, "neighborhood_radius_miles": 1.50},
    "addresses": [
        {
            "label": "Example Site",
            "slug": "example-site",
            "address": "100 Example Lane, Sample City, TX 00000",
            "latitude": 30.0,
            "longitude": -95.0,
            "geocode_source": "synthetic",
        }
    ],
}


def test_local_utm_epsg_example_site_is_zone_15n():
    # The example point (-95 lon, +30 lat) falls in UTM zone 15 North -> EPSG:32615.
    assert local_utm_epsg(30.0, -95.0) == 32615


def test_local_utm_epsg_southern_hemisphere():
    # Southern-hemisphere points use the 327xx band.
    assert local_utm_epsg(-33.86, 151.20) == 32756


def _write_manifest(tmp_path):
    manifest_path = tmp_path / "addresses.json"
    manifest_path.write_text(json.dumps(EXAMPLE_SITE))
    return manifest_path


def test_manifest_roots_resolved_relative_to_file(tmp_path):
    manifest = ImageryManifest.from_file(_write_manifest(tmp_path))
    # Relative roots in the manifest are resolved against the manifest's dir.
    assert manifest.output_root == (tmp_path / "outputs").resolve()
    assert manifest.created_for_issue == 2538


def test_manifest_radius_falls_back_to_defaults(tmp_path):
    manifest = ImageryManifest.from_file(_write_manifest(tmp_path))
    addr = manifest.addresses[0]
    assert manifest.property_radius(addr) == pytest.approx(0.20)
    assert manifest.neighborhood_radius(addr) == pytest.approx(1.50)


def test_build_aoi_writes_expected_geojson(tmp_path):
    manifest = ImageryManifest.from_file(_write_manifest(tmp_path))
    addr = manifest.addresses[0]
    meta = build_aoi(manifest, addr)

    slug = "example-site"
    aoi_dir = manifest.output_root / slug / "aoi"
    for name in (f"{slug}-point.geojson", f"{slug}-property-aoi.geojson", f"{slug}-neighborhood-aoi.geojson"):
        assert (aoi_dir / name).exists(), name

    # Neighborhood bbox must be wider than the property bbox (1.5 mi vs 0.2 mi).
    prop = meta["aoi"]["property"]["bounds_wgs84"]
    nbhd = meta["aoi"]["neighborhood"]["bounds_wgs84"]
    prop_width = prop[2] - prop[0]
    nbhd_width = nbhd[2] - nbhd[0]
    assert nbhd_width > prop_width
    assert meta["aoi"]["neighborhood"]["buffer_crs"] == "EPSG:32615"


def test_prepare_all_writes_batch_status(tmp_path):
    manifest = ImageryManifest.from_file(_write_manifest(tmp_path))
    batch = prepare_all(manifest)
    assert batch["issue"] == 2538
    assert batch["addresses_total"] == 1
    assert batch["addresses"][0]["status"] == "complete"
    assert (manifest.output_root / "batch-status.json").exists()


@pytest.mark.parametrize("lon,lat,zone", [(5, 60, 32), (10, 78, 33), (22, 78, 35),
                                          (38, 78, 37), (180, 0, 60)])
def test_utm_exceptions_and_endpoint(lon, lat, zone):
    # GeographicLib UTMUPS::StandardZone, Norway and Svalbard.
    from digitalmodel.gis.core.crs import detect_utm_zone

    assert detect_utm_zone(lon, lat) == (zone, "N")
    assert local_utm_epsg(lat, lon) == 32600 + zone


@pytest.mark.parametrize("lat", [-81, 85])
def test_polar_coordinates_are_outside_utm(lat):
    from digitalmodel.gis.core.crs import detect_utm_zone

    with pytest.raises(ValueError):
        detect_utm_zone(0, lat)
    with pytest.raises(ValueError):
        local_utm_epsg(lat, 0)


def test_projected_coordinates_cannot_be_read_as_degrees():
    with pytest.raises(ValueError, match="coordinate_crs"):
        ImageryManifest.model_validate(dict(EXAMPLE_SITE, coordinate_crs="EPSG:3857"))


def test_duplicate_output_slugs_refused(tmp_path):
    site = EXAMPLE_SITE["addresses"][0]
    data = dict(EXAMPLE_SITE, output_root=tmp_path, addresses=[site, dict(site, longitude=-94)])
    with pytest.raises(ValueError, match="slug"):
        ImageryManifest.model_validate(data)
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize("radius", [0, -1, float("nan"), float("inf")])
@pytest.mark.parametrize("key", ["property_radius_miles", "neighborhood_radius_miles"])
def test_invalid_buffer_radii(key, radius):
    with pytest.raises(ValueError):
        ImageryManifest.model_validate(dict(EXAMPLE_SITE, defaults={key: radius}))
    site = dict(EXAMPLE_SITE["addresses"][0], **{key: radius})
    with pytest.raises(ValueError):
        ImageryManifest.model_validate(dict(EXAMPLE_SITE, addresses=[site]))


def test_single_frame_and_invalid_year_limit():
    from digitalmodel.gis.imagery.renderer import choose_representative_by_year

    items = [{"properties": {"datetime": str(year)}} for year in (2020, 2021, 2022)]
    assert choose_representative_by_year(items, 1) == items[:1]
    for limit in (0, -1):
        with pytest.raises(ValueError):
            choose_representative_by_year(items, limit)


# FIX 081 round 2, point 4: Dock and ./Dock wrote out/Dock/aoi/Dock-point.geojson twice.
@pytest.mark.parametrize("slug", [
    "./Dock", "../Dock", "a/b", "a\\b", ".", "..", "", " Dock", "Dock ", "Dock.", "C:Dock",
    "Do\x00ck", "Do\nck", "CON", "nul.txt", "Do*ck",
])
def test_slug_must_be_one_file_name_component(slug):
    site = dict(EXAMPLE_SITE["addresses"][0], slug=slug)
    with pytest.raises(ValueError, match="slug"):
        ImageryManifest.model_validate(dict(EXAMPLE_SITE, addresses=[site]))


@pytest.mark.parametrize("pair", [("Dock", "dock"), ("DOCK", "dock"), ("caf\u00e9", "cafe\u0301")])
def test_slugs_that_share_a_destination_are_refused(tmp_path, pair):
    site = EXAMPLE_SITE["addresses"][0]
    addresses = [dict(site, slug=pair[0]), dict(site, slug=pair[1], longitude=-94)]
    with pytest.raises(ValueError, match="same output path"):
        ImageryManifest.model_validate(dict(EXAMPLE_SITE, output_root=tmp_path, addresses=addresses))
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize("slug", ["example-site", "Dock_2", "site.v2", "caf\u00e9"])
def test_ordinary_slugs_pass(slug):
    site = dict(EXAMPLE_SITE["addresses"][0], slug=slug)
    assert ImageryManifest.model_validate(dict(EXAMPLE_SITE, addresses=[site])).addresses[0].slug == slug


def test_non_text_slug_is_refused():
    site = dict(EXAMPLE_SITE["addresses"][0], slug=1)
    with pytest.raises(ValueError):
        ImageryManifest.model_validate(dict(EXAMPLE_SITE, addresses=[site]))
