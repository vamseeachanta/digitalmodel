"""Regressions for the marine structure capacity and allocation audit."""

import pytest

from digitalmodel.cathodic_protection.marine_structure_cp import (
    ClimateRegion,
    ExposureZone,
    StructuralZone,
    anode_distribution,
    marine_structure_current_demand,
)


def _zone(name, area=10.0, exposure=ExposureZone.SUBMERGED):
    return StructuralZone(zone_name=name, exposure_zone=exposure, surface_area_m2=area)


def _size(temperature, *, edition="2021", **kwargs):
    # Temperate shallow bare steel: 10 m² at 0.100 A/m² gives 1 A mean.
    return marine_structure_current_demand(
        [_zone("steel")], edition=edition, design_life_years=1,
        utilization_factor=0.90, anode_surface_temperature_c=temperature, **kwargs,
    )


@pytest.mark.parametrize(("temperature", "capacity"), [(10, 2000), (30, 2000), (60, 1500), (80, 720)])
@pytest.mark.parametrize("length", [None, 2.0], ids=["mass", "standoff"])
def test_mass_uses_table_8_6_row(temperature, capacity, length):
    result = _size(temperature, anode_length_m=length)
    assert result.total_mean_current_A == 1.0
    # At 80 °C this rounds to 13.52 kg.
    assert result.total_anode_mass_kg == round(8760 / (capacity * 0.90), 2)
    assert "dnv-rp-b401 2021-05 Table 8-6" in result.citations


@pytest.mark.parametrize(("edition", "temperature"), [
    ("2021", 80.01), ("2017", 60),
    ("2010", float("nan")),
])
def test_missing_capacity_row_raises(edition, temperature):
    with pytest.raises(ValueError, match="(?i)row|temperature"):
        _size(temperature, edition=edition)


@pytest.mark.parametrize(("temperature", "capacity"), [(30.01, 1500), (70, 720)])
def test_between_rows_uses_next_row_up(temperature, capacity):
    # Shared Table 8-6 lookup: stepwise, next row up, no interpolation.
    result = _size(temperature)
    assert result.total_anode_mass_kg == round(8760 / (capacity * 0.90), 2)


@pytest.mark.parametrize("temperature", [70, 80])
def test_explicit_capacity_is_preserved(temperature):
    result = _size(temperature, anode_capacity_Ah_kg=1000)
    assert result.total_anode_mass_kg == 9.73
    assert "dnv-rp-b401 2021-05 Table 8-6" not in result.citations


def test_voltage_override_does_not_supply_missing_capacity():
    with pytest.raises(ValueError, match="(?i)row"):
        _size(80.01, anode_length_m=2.0, driving_voltage_V=0.2)


def test_capacity_override_does_not_supply_missing_potential():
    with pytest.raises(ValueError, match="(?i)row"):
        _size(80.01, anode_length_m=2.0, anode_capacity_Ah_kg=1000)


def test_both_overrides_allow_untabulated_temperature():
    result = _size(80.01, anode_length_m=2.0, anode_capacity_Ah_kg=1000, driving_voltage_V=0.2)
    assert result.total_anode_mass_kg == 9.73
    assert result.current_output_checked


@pytest.mark.parametrize(("areas", "count", "expected"), [
    # Fewer anodes (4) than zones with demand (7): three zeros cannot be avoided.
    pytest.param([1] * 7, 4, [1, 1, 1, 1, 0, 0, 0], id="seven-equal-four"),
    # Review follow-up (#4370): with enough anodes every zone with demand gets one.
    pytest.param([100, 1], 2, [1, 1], id="dominant-two"),
    pytest.param([10, 1, 1, 1], 4, [1, 1, 1, 1], id="dominant-four"),
    pytest.param([100, 1, 0], 2, [1, 1, 0], id="dominant-with-zero-zone"),
    pytest.param([100, 1, 1], 3, [1, 1, 1], id="dominant-exact"),
    pytest.param([100, 1], 5, [4, 1], id="dominant-surplus"),
    pytest.param([5, 1, 1], 2, [2, 0, 0], id="shortfall-keeps-proportion"),
    pytest.param([0] * 3, 2, [1, 1, 0], id="three-zero-two"),
    pytest.param([0] * 3, 8, [3, 3, 2], id="three-zero-eight"),
    pytest.param([1] * 3, 3, [1, 1, 1], id="equal-count"),
    pytest.param([1] * 3, 5, [2, 2, 1], id="surplus"),
    pytest.param([1], 4, [4], id="single"),
    pytest.param([1, 0], 0, [0, 0], id="zero-stock"),
    pytest.param([0, 0], 0, [0, 0], id="zero-both"),
    pytest.param([0, 8, 4, 1], 8, [0, 5, 2, 1], id="unequal"),
    # Quotas 1.5 and 16.5: the equal remainders follow input order whatever the density.
    pytest.param([1, 11], 18, [2, 16], id="equal-remainders"),
    pytest.param([1, 1], 2**54 + 3, [2**53 + 2, 2**53 + 1], id="large-count"),
    pytest.param([], 0, [], id="empty"),
])
def test_apportionment_by_final_demand(areas, count, expected):
    # Descending names distinguish input order from alphabetical tie-breaking.
    zones = [
        _zone(f"z{i}", area or 1, ExposureZone.SUBMERGED if area else ExposureZone.SPLASH)
        for i, area in zip(range(len(areas), 0, -1), areas, strict=True)
    ]
    result = anode_distribution(zones, count, edition="2021")
    assert result == dict(zip((zone.zone_name for zone in zones), expected, strict=True))
    assert all(type(n) is int and n >= 0 for n in result.values())
    assert sum(result.values()) == count


@pytest.mark.parametrize("region", list(ClimateRegion))
def test_equal_remainders_do_not_depend_on_rounding(region):
    zones = [_zone("first", 1), _zone("second", 11)]
    assert anode_distribution(zones, 18, climate_region=region, edition="2021") == {
        "first": 2, "second": 16}


@pytest.mark.parametrize(("zones", "count"), [
    pytest.param([], 1, id="no-recipient"),
    pytest.param([_zone("same"), _zone("same")], 2, id="duplicate-name"),
    pytest.param([_zone("steel")], -1, id="negative-count"),
    pytest.param([_zone("steel")], 1.5, id="fractional-count"),
    pytest.param([_zone("steel")], True, id="boolean-count"),
    pytest.param([_zone("steel", float("inf"))], 2, id="infinite-demand"),
])
def test_impossible_allocations_raise(zones, count):
    with pytest.raises(ValueError):
        anode_distribution(zones, count, edition="2021")
