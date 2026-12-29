"""Provider provenance and numeric/categorical validation, independent of solvers."""

from dataclasses import FrozenInstanceError, asdict
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.provider_data import ProviderDataRecord, ProviderDataSource, SpecValue


def _record(source_fields, parameters_payload):
    return ProviderDataRecord(
        provider=ProviderDataSource(**source_fields),
        system_name="15k Intervention Riser System",
        system_slug="irs-15k",
        specifications={
            key: SpecValue(**value)
            for key, value in parameters_payload["specifications"].items()
            if key != "bore_variants"
        },
    )


def test_provider_data_source_missing_field_raises(source_fields):
    source_fields.pop("vendor")
    with pytest.raises((TypeError, ValueError)):
        ProviderDataSource(**source_fields)


def test_provider_data_source_empty_field_raises(source_fields):
    for key in (
        "vendor",
        "vendor_slug",
        "document_name",
        "origin_url",
        "private_mount_path",
        "inventory_ref",
        "retrieved_date",
    ):
        for value in ("", "  ", None, 42):
            with pytest.raises(ValueError, match=key):
                ProviderDataSource(**(source_fields | {key: value}))


def test_spec_value_empty_unit_raises():
    for unit in ("", "  ", None, 42):
        with pytest.raises(ValueError, match="unit"):
            SpecValue(value=1.0, unit=unit)


def test_spec_value_categorical_round_trip(source_fields):
    spec = SpecValue(value="MUX", unit="categorical", note="Control system")
    assert SpecValue(**asdict(spec)) == spec
    assert spec.value == "MUX"
    with pytest.raises(FrozenInstanceError):
        spec.value = "modified"
    for value in ("", "  "):
        with pytest.raises(ValueError, match="categorical"):
            SpecValue(value=value, unit="categorical")
    source = ProviderDataSource(**source_fields)
    assert source.sha256 == ""
    assert source.note == ""
    assert ProviderDataSource(**asdict(source)) == source
    with pytest.raises(FrozenInstanceError):
        source.vendor = "modified"


def test_spec_value_string_with_non_categorical_unit_raises():
    for value, unit in (("MUX", "psi"), (15000, "categorical")):
        with pytest.raises(ValueError, match="categorical"):
            SpecValue(value=value, unit=unit)
    for value in (None, True, False, {}, []):
        with pytest.raises(ValueError, match="value"):
            SpecValue(value=value, unit="psi")


def test_provider_data_record_missing_required_spec_raises(
    source_fields,
    parameters_payload,
):
    record = _record(source_fields, parameters_payload)
    record.validate()
    record.specifications.pop("mwd_m")
    with pytest.raises(ValueError, match="mwd_m"):
        record.validate()


def test_provider_numeric_rating_domain(source_fields, parameters_payload):
    record = _record(source_fields, parameters_payload)
    for value in (
        -100.0, float("nan"), float("inf"), -float("inf"), None, True, np.bool_(True),
        np.ma.masked, np.ma.array(1, mask=True), datetime(2026, 1, 1), timedelta(days=1),
        np.datetime64("2026-01-01"), np.timedelta64(1, "ns"), 1 + 0j, "12:30",
    ):
        with pytest.raises(ValueError, match="value"):
            SpecValue(value=value, unit="psi")
    ratings = [SpecValue(value=np.int32(15000), unit="psi"), SpecValue(0.0, "psi")]
    record.specifications["mwp_psi"] = ratings
    record.validate()
    assert [spec.value for spec in ratings] == [15000, 0]


@pytest.mark.parametrize("key, spec", [
    ("mwd_m", SpecValue(10000, "ft")),
    ("mwd_ft", [SpecValue(10000, "ft"), SpecValue(3000, "ft")]),
    ("bore_production_id_in", SpecValue(5, "in")),
    ("subsea_package_weight_lbs", SpecValue(100000, "lbs")),
    ("mwp_psi", SpecValue("TBD", "categorical")),
    ("mwp_psi", [SpecValue(15000, "psi"), SpecValue("N/A", "categorical")]),
    ("design_temp_min_degF", SpecValue(301, "degF")),
    ("design_temp_max_degF", SpecValue(35, "degF")),
    ("bore_production_id_m", SpecValue(0, "m")),
])
def test_required_rating_limits(source_fields, parameters_payload, key, spec):
    record = _record(source_fields, parameters_payload)
    record.specifications[key] = spec
    with pytest.raises(ValueError, match=key):
        record.validate()


def test_paired_depth_units(source_fields, parameters_payload):
    record = _record(source_fields, parameters_payload)
    record.specifications["mwd_ft"] = SpecValue(10000, "ft")
    record.validate()  # 10,000 ft x 0.3048 m/ft = 3,048 m
    record.specifications["mwd_m"] = SpecValue(10000, "m")
    with pytest.raises(ValueError, match="mwd_m"):
        record.validate()
