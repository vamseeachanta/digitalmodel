from decimal import Decimal
import math
from math import sqrt

import pytest

from digitalmodel.marine_ops.artificial_lift.reference_catalog import (
    AmbiguousCatalogKeyError,
    coupling_properties,
    find_couplings,
    find_surface_units,
    load_catalog,
    rod_properties,
    surface_unit_geometry,
)


def test_rod_properties_preserve_catalog_values():
    rod = rod_properties(" ９７ ", "0.875")

    assert rod.grade == "97"
    assert rod.diameter_in == Decimal("0.875")
    assert rod.area_in2 == Decimal("0.601")
    assert rod.unit_weight_lbf_ft == Decimal("2.22")
    assert rod.modulus_psi == Decimal("30500000")
    assert rod.catalog_sonic_velocity_ft_s == Decimal("16000")
    assert rod.tensile_strength_psi == Decimal("140000")


def test_rod_sonic_velocity_matches_independent_physics():
    area_in2 = 0.601
    unit_weight_lbf_ft = 2.22
    modulus_psi = 30.5e6
    density_lbm_in3 = unit_weight_lbf_ft / (area_in2 * 12)
    computed_ft_s = sqrt(modulus_psi * 386.0886 / density_lbm_in3) / 12

    assert computed_ft_s == pytest.approx(16_299.1, abs=0.2)
    assert abs(computed_ft_s - 16_300) / 16_300 < 0.01
    assert float(
        rod_properties("97", Decimal("0.875")).weight_derived_velocity_ft_s
    ) == pytest.approx(computed_ft_s, rel=1e-9)


@pytest.mark.parametrize(
    "grade, diameter",
    [
        ("", "0.875"),
        (None, "0.875"),
        ("97", True),
        ("97", 0),
        ("97", -0.875),
        ("97", "nan"),
        ("97", "inf"),
        ("97", "0.8751"),
        ("97-0.875", "0.875"),
        ("97 - .875", "0.875"),
        ("97 - 1", "0.875"),
    ],
)
def test_rod_lookup_rejects_malformed_keys(grade, diameter):
    with pytest.raises((TypeError, ValueError)):
        rod_properties(grade, diameter)


def test_unknown_rod_key_raises_without_default():
    with pytest.raises(KeyError, match=r"UNKNOWN.*0\.875"):
        rod_properties("unknown", "0.875")


def test_coupling_lookup_never_silently_selects_a_diameter_match():
    matches = find_couplings("0.875")

    assert isinstance(matches, tuple)
    assert len(matches) > 1
    with pytest.raises(AmbiguousCatalogKeyError):
        coupling_properties("0.875")


def test_coupling_filters_return_literal_catalog_dimensions():
    coupling = coupling_properties(
        "0.875",
        manufacturer="Generic",
        size="Full Size",
        type="Spray Metal",
    )

    assert coupling.coupling_diameter_in == Decimal("1.8125")
    assert coupling.coupling_length_in == Decimal("4")
    assert coupling.tensile_strength_psi == Decimal("90000")
    assert coupling.friction_coefficient == Decimal("0.2")


def test_coupling_lookup_accepts_catalogued_five_place_diameter():
    matches = find_couplings("1.15625", type="Continuous Rod")

    assert len(matches) == 1
    assert matches[0].coupling_diameter_in == Decimal("1.15625")


def test_surface_unit_lookup_returns_source_qualified_raw_geometry():
    unit = surface_unit_geometry(
        "A",
        "T5F30-5B-D16B",
        source_catalog="surface_unit_catalog",
    )

    assert unit.geometry_code == "C"
    assert unit.gearbox_rating_raw == Decimal("16")
    assert unit.dimensional_a_raw == Decimal("45")
    assert unit.dimensional_c_raw == Decimal("45")
    assert unit.dimensional_i_raw == Decimal("45")
    assert unit.dimensional_k_raw == Decimal("61")
    assert unit.dimensional_p_raw == Decimal("60")


def test_surface_search_skips_rows_with_blank_model_keys():
    assert find_surface_units(
        "B", "not a catalog model", source_catalog="surface_unit_catalog"
    ) == ()


def test_surface_unit_cross_source_ambiguity_raises():
    matches = find_surface_units("A", "A-C-114-133-54")

    assert len(matches) == 2
    with pytest.raises(AmbiguousCatalogKeyError):
        surface_unit_geometry("A", "A-C-114-133-54")


def test_packaged_manifest_counts_and_hashes_validate():
    catalog = load_catalog()

    assert catalog.version == "v1"
    assert len(catalog.rods) > 700
    assert len(catalog.couplings) == 116
    assert len(catalog.surface_units) == 7_173
    assert catalog.manifest["schema_version"] == "1.0"
    assert catalog.manifest["sources"]["rod_details"]["relative_workbook"] == (
        "REF/Rod Detail Table.xlsx"
    )
    assert catalog.manifest["outputs"]["rod_details.csv"]["units"]["modulus_psi"] == (
        "psi"
    )
    assert catalog.manifest["outputs"]["rod_details.csv"]["units"][
        "raw_sonic_velocity_kft_s"
    ] == "thousand_ft_per_s"
    assert catalog.manifest["outputs"]["rodpump_units.csv"]["units"][
        "source_identifier"
    ] == "text_or_identifier"
    surface_source = catalog.manifest["sources"]["surface_unit_catalog"]
    assert surface_source["source_rows"] == 3_593
    assert surface_source["emitted_rows"] == 3_572
    assert surface_source["lookup_eligible_rows"] == 3_572
    assert surface_source["quarantined_rows"] == 21
    assert surface_source["blank_key_rows"] == 21
    assert surface_source["redacted_key_rows"] == 0
    assert sum(
        unit.lookup_disposition == "lookup_excluded"
        for unit in catalog.surface_units
    ) == 21
    falsification = catalog.manifest["physics_validation"]["independent_falsification"]
    assert Decimal(falsification["computed_ft_s"]) == pytest.approx(
        Decimal("16299.0966"), abs=Decimal("0.001")
    )
    assert Decimal(falsification["relative_difference"]) < Decimal("0.01")


def test_catalog_manifest_is_deeply_immutable():
    catalog = load_catalog()

    with pytest.raises(TypeError):
        catalog.manifest["outputs"]["rod_details.csv"]["row_count"] = 0
    with pytest.raises(TypeError):
        catalog.manifest["transformations"][0] = "tampered"


# --- #5432: quarantine of rod and pumping-unit rows at load time ------------

def test_rod_with_the_area_of_another_size_is_refused_by_name():
    """D 0.813 in lists 0.785 in2; pi * 0.813**2 / 4 = 0.5191 in2, +51.2 %."""
    from digitalmodel.marine_ops.artificial_lift.reference_catalog import (
        QuarantinedCatalogRowError,
    )

    with pytest.raises(QuarantinedCatalogRowError, match=r"D / 0\.813 in.*\+51\.2 %"):
        rod_properties("D", "0.813")


def test_eleven_rod_rows_beyond_three_percent_are_out_of_the_rod_list():
    catalog = load_catalog()
    assert len(catalog.quarantined_rods) == 11
    assert len(catalog.rods) + 11 == 719
    for row in catalog.rods:
        nominal = math.pi * float(row.diameter_in) ** 2 / 4
        assert abs(float(row.area_in2) / nominal - 1) <= 0.03, row
    # A rounded table area inside the band is kept: 0.601 for 0.875 in (-0.05 %).
    assert rod_properties("97", "0.875").area_in2 == Decimal("0.601")


def test_pumping_unit_rating_above_its_designation_is_refused_by_name():
    """Am C-25-67-28: structure rating 70 above the 67 of the designation."""
    from digitalmodel.marine_ops.artificial_lift.reference_catalog import (
        QuarantinedCatalogRowError,
    )

    with pytest.raises(QuarantinedCatalogRowError, match="structure rating 70 above 67"):
        find_surface_units("A", "Am C-25-67-28 (Beam Weights)")


def test_pumping_unit_stroke_pin_beyond_maximum_stroke_is_refused_by_name():
    """Pin 144.1 against 120 maximum is 20 % beyond; the limit is 5 %."""
    from digitalmodel.marine_ops.artificial_lift.reference_catalog import (
        QuarantinedCatalogRowError,
    )

    with pytest.raises(QuarantinedCatalogRowError, match=r"row 217: stroke pin 1 = 144\.1"):
        find_surface_units("A", "A-C-456-304-120 (Amcot) (TF)")


def test_quarantined_surface_rows_are_marked_and_not_returned():
    catalog = load_catalog()
    quarantined = [u for u in catalog.surface_units if u.lookup_disposition == "quarantined"]
    assert len(quarantined) == 100
    assert all(u.lookup_exclusion_reason for u in quarantined)
    # A key with an eligible and a quarantined row returns only the eligible one.
    rows = find_surface_units("A", "AMER C-640-256-144 (KB&KLB-117-53)")
    assert rows and all(u.lookup_disposition == "lookup_eligible" for u in rows)


def test_a_row_the_extractor_quarantined_stays_refused(monkeypatch):
    """Codex review on #5436: the extractor writes "quarantined"; the loader refuses it."""
    import dataclasses

    from digitalmodel.marine_ops.artificial_lift import reference_catalog as rc

    catalog = load_catalog()
    units = tuple(
        dataclasses.replace(u, lookup_disposition="quarantined",
                            lookup_exclusion_reason="stroke pin 1 = 99 more than 5 % beyond maximum stroke 30")
        if u.model_key == "T5F30-5B-D16B" else u
        for u in catalog.surface_units
    )
    patched = dataclasses.replace(catalog, surface_units=units)
    monkeypatch.setattr(rc, "load_catalog", lambda version="v1": patched)
    with pytest.raises(rc.QuarantinedCatalogRowError, match="stroke pin 1 = 99"):
        rc.find_surface_units("A", "T5F30-5B-D16B", source_catalog="surface_unit_catalog")


def test_catalog_dataclass_default_is_built_per_instance():
    """A mappingproxy class default fails dataclass creation on Python 3.11."""
    import dataclasses

    from digitalmodel.marine_ops.artificial_lift.reference_catalog import ReferenceCatalog

    field = {f.name: f for f in dataclasses.fields(ReferenceCatalog)}["quarantined_rods"]
    assert field.default is dataclasses.MISSING
    assert dict(field.default_factory()) == {}
