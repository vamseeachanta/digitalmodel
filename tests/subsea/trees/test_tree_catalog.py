# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Behaviour of an unpopulated, source-bearing tree registry."""

import importlib
import math

import numpy as np
import pytest


def core():
    return importlib.import_module("digitalmodel.subsea.trees.tree_catalog")


def test_registry_does_not_invent_equipment():
    module = core()
    assert module.TreeCatalog().entries == ()
    with pytest.raises(KeyError):
        module.TreeCatalog().get("missing")


def fixture_entry(**changes):
    # Arithmetic fixture only: not a published equipment catalogue entry.
    values = dict(
        key="arithmetic-fixture", configuration="dual-bore", orientation="horizontal",
        production_bore_m=0.1, annulus_bore_m=0.05, rwp_pa=1e6,
        temperature_range_c=(0.0, 80.0), envelope_m=(2.0, 2.0, 3.0),
        dry_mass_kg=1000.0, wet_mass_kg=800.0, valve_count=4,
        source="https://example.org/arithmetic-fixture",
    )
    values.update(changes)
    return core().TreeEntry(**values)


def test_registry_selects_by_configuration_bore_and_pressure():
    entry = fixture_entry()
    registry = core().TreeCatalog((entry,))
    assert registry.get(entry.key) == entry
    assert registry.select("horizontal", 0.09, 1e6) == (entry,)
    assert registry.select("vertical", 0.09, 1e6) == ()
    assert registry.select("horizontal", 0.11, 1e6) == ()
    assert registry.select("horizontal", 0.09, 2e6) == ()
    with pytest.raises(ValueError, match="duplicate"):
        core().TreeCatalog((entry, entry))


@pytest.mark.parametrize("changes", [
    {"production_bore_m": math.nan}, {"rwp_pa": -1},
    {"configuration": "unknown"}, {"orientation": "unknown"},
    {"configuration": "single-bore"},
    {"envelope_m": (1, 2)}, {"source": ""},
    {"temperature_range_c": (80, 0)}, {"wet_mass_kg": math.inf},
])
def test_invalid_tree_data_rejected(changes):
    with pytest.raises(ValueError):
        fixture_entry(**changes)


def test_package_exports_delivered_tree_surface():
    package = importlib.import_module("digitalmodel.subsea.trees")
    for symbol in ("TreeEntry", "TreeCatalog", "trim_cv", "valve_pressure_drop",
                   "series_pressure_drop", "liquid_choke_flow", "bore_capacity",
                   "flow_handoff", "tree_rating_check", "select_rated_working_pressure"):
        assert symbol in package.__all__
        assert callable(getattr(package, symbol))


NON_REAL = [True, np.bool_(True), None, "1", 1 + 0j, np.ma.masked,
            np.timedelta64(1, "s"), np.datetime64("2026-01-01")]
NUMERIC_FIELDS = ["production_bore_m", "annulus_bore_m", "rwp_pa",
                  "dry_mass_kg", "wet_mass_kg"]


@pytest.mark.parametrize("value", NON_REAL)
@pytest.mark.parametrize("field", NUMERIC_FIELDS)
def test_entry_refuses_non_real_scalars(field, value):
    """Booleans, None, text, complex, masked and dates are not dimensions."""
    # None is the single-bore annulus value; a dual-bore entry refuses it as
    # a topology mismatch (ValueError) instead.
    expected = ValueError if (field, value) == ("annulus_bore_m", None) else TypeError
    with pytest.raises(expected):
        fixture_entry(**{field: value})


@pytest.mark.parametrize("value", NON_REAL)
@pytest.mark.parametrize("field,index", [("envelope_m", 0), ("envelope_m", 2),
                                         ("temperature_range_c", 0),
                                         ("temperature_range_c", 1)])
def test_entry_refuses_non_real_tuple_items(field, index, value):
    """The first and last item of each tuple is checked, not only the first."""
    items = list(fixture_entry().__getattribute__(field))
    items[index] = value
    with pytest.raises(TypeError):
        fixture_entry(**{field: tuple(items)})


@pytest.mark.parametrize("value", [True, np.bool_(True), 4.0, 1.5, "4", None,
                                   np.timedelta64(4), np.timedelta64(4, "s"),
                                   np.timedelta64(4, "ns"), np.timedelta64(0, "s")])
def test_valve_count_refuses_non_integers(value):
    with pytest.raises(TypeError):
        fixture_entry(valve_count=value)


@pytest.mark.parametrize("changes", [
    {"valve_count": 0}, {"valve_count": np.int32(0)}, {"key": "  "},
    {"envelope_m": (2.0, 0.0, 3.0)}, {"dry_mass_kg": math.nan},
    {"temperature_range_c": (0.0, math.nan)}, {"annulus_bore_m": -0.05},
])
def test_entry_refuses_out_of_domain_values(changes):
    with pytest.raises(ValueError):
        fixture_entry(**changes)


@pytest.mark.parametrize("field", ["key", "configuration", "orientation", "source"])
def test_entry_refuses_non_text_fields(field):
    with pytest.raises(TypeError):
        fixture_entry(**{field: 1})


def test_numpy_scalars_are_stored_as_python_numbers():
    entry = fixture_entry(production_bore_m=np.float32(0.25), rwp_pa=np.int32(1000000),
                          envelope_m=np.array([2, 2, 3], dtype=np.int64),
                          temperature_range_c=(np.int32(-18), np.float64(121.0)),
                          valve_count=np.int32(4))
    assert type(entry.rwp_pa) is float and entry.rwp_pa == 1e6
    assert entry.production_bore_m == 0.25
    assert entry.envelope_m == (2.0, 2.0, 3.0)
    assert all(type(v) is float for v in entry.envelope_m)
    assert entry.temperature_range_c == (-18.0, 121.0)
    assert type(entry.valve_count) is int and entry.valve_count == 4
    assert fixture_entry(valve_count=np.uint8(1)).valve_count == 1  # lower edge
    # A single-valued temperature range is allowed (lower == upper).
    assert fixture_entry(temperature_range_c=(20.0, 20.0)).temperature_range_c == (20.0, 20.0)


def test_catalog_refuses_non_entries():
    with pytest.raises(TypeError):
        core().TreeCatalog(({"key": "x"},))


@pytest.mark.parametrize("bore,pressure", [
    (True, 1e6), (0.1, np.bool_(True)), (None, 1e6), (0.1, "1e6"),
    (np.ma.masked, 1e6), (0.1, 1e6 + 0j),
])
def test_select_refuses_non_real_limits(bore, pressure):
    registry = core().TreeCatalog((fixture_entry(),))
    with pytest.raises(TypeError):
        registry.select("horizontal", bore, pressure)
    with pytest.raises(TypeError):
        registry.select(1, 0.1, 1e6)


def test_select_counts_a_limit_built_from_decimal_steps_as_met():
    """0.1 * 3 is 0.30000000000000004, so 0.1 * 3 MPa in Pa exceeds 0.3e6 in floats."""
    entry = fixture_entry(production_bore_m=0.3, rwp_pa=0.3e6)
    registry = core().TreeCatalog((entry,))
    assert 0.1 * 3 > 0.3
    assert registry.select("horizontal", 0.1 * 3, 0.3e6) == (entry,)
    assert 0.1 * 3 * 1e6 > 0.3e6
    assert registry.select("horizontal", 0.3, 0.1 * 3 * 1e6) == (entry,)
    assert registry.select("horizontal", np.int32(0) + 0.3, np.int64(300000)) == (entry,)
    # Just above the limit, beyond the 1e-9 relative tolerance, is not met.
    assert registry.select("horizontal", 0.3 * (1 + 1e-6), 0.3e6) == ()


def test_catalogue_rejects_below_absolute_zero():
    with pytest.raises(ValueError):
        fixture_entry(temperature_range_c=(-999, 120))
