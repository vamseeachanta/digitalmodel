# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Synthetic byte-binding and plot-state tests; no images or solver are opened."""

from dataclasses import replace
from decimal import Decimal
from hashlib import sha256

import pytest

from digitalmodel.ansys.native_plot_evidence import validate_plot_evidence
from digitalmodel.ansys.native_tensor_audit import CitedLimit, SampleKey, audit_tensors
from tests.ansys.test_native_tensor_audit import RESULT, KEYS, PATH, audit, sample


# All values are artificial fixture inputs, not engineering acceptance limits.
RESULT_BYTES = b"synthetic result bytes"
PNG_BYTES = b"synthetic native export bytes; no decoded pixels"
DIGEST = sha256(RESULT_BYTES).hexdigest()


def evidence():
    return {
        "result_sha256_before": DIGEST,
        "result_sha256_after": DIGEST,
        "png_sha256": sha256(PNG_BYTES).hexdigest(),
        "result_set": RESULT,
        "pressure_mpa": "2",
        "native_command": "PLESOL,S,EQV",
        "camera": "front",
        "surface": "SOLID",
        "layer": 0,
        "averaging": "UNAVERAGED",
        "dscale_command": "/DSCALE,1,OFF",
        "legend_min": "0",
        "legend_max": "10",
        "native_raw_vm_max": "6",
    }


def validate(record=None, *, tensor_audit=None, **kwargs):
    """Uniaxial SX=6 gives VM=6 by sqrt((36+0+36)/2)."""
    if tensor_audit is None:
        tensor_audit = audit(
            [sample(k, ("6", "0", "0", "0", "0", "0")) for k in KEYS],
            source_result_sha256=DIGEST,
        )
    return validate_plot_evidence(
        evidence() if record is None else record,
        result_before=RESULT_BYTES,
        result_after=RESULT_BYTES,
        png=PNG_BYTES,
        result_set=RESULT,
        pressure_mpa="2",
        tensor_audit=tensor_audit,
        peak_tolerance=CitedLimit("0", "Exact synthetic reconciliation"),
        **kwargs,
    )


def shell_audit(layers=(1,), surface="TOP"):
    """Every layer has SX=6, VM=sqrt((36+0+36)/2)=6; peaks cannot identify it."""
    keys = tuple(SampleKey(1, n, surface, layer) for layer in layers for n in (1, 2, 3))
    rows = [
        replace(
            sample(key, ("6", "0", "0", "0", "0", "0")),
            surface_basis="explicit",
            surface_reference="Synthetic surface and layer fields",
        )
        for key in keys
    ]
    paths = tuple(
        replace(
            PATH,
            name=f"layer-{layer}",
            points=tuple(zip(keys[i : i + 3], ("0", "1", "2"))),
        )
        for i, layer in zip(range(0, len(keys), 3), layers)
    )
    return audit_tensors(
        rows, expected=keys, result_set=RESULT, paths=paths, source_result_sha256=DIGEST
    )


@pytest.mark.parametrize("surface", ("TOP", "BOTTOM", "MID"))
@pytest.mark.parametrize("layer", (1, 2))
def test_matching_shell_surface_and_material_layer_qualify(surface, layer):
    record = dict(evidence(), surface=surface, layer=layer)
    result = validate(record, tensor_audit=shell_audit((layer,), surface))
    assert result["status"] == "COMPLETE"
    assert result["native_peak_reconciliation"]["status"] == "PASS"


@pytest.mark.parametrize("surface", ("TOP", "BOTTOM", "MID"))
def test_shell_capture_requires_selected_material_layer(surface):
    record = dict(evidence(), surface=surface)
    record.pop("layer")
    result = validate(record, tensor_audit=shell_audit(surface=surface))
    assert result["status"] == "INCOMPLETE"
    assert result["native_peak_reconciliation"]["status"] == "NOT_EVALUATED"
    assert any("layer" in error for error in result["errors"])


@pytest.mark.parametrize("layer", (None, "", "1", 0, -1, 2, True, 1.0, float("nan")))
def test_invalid_or_mismatched_shell_layer_refuses_even_when_peaks_agree(layer):
    record = dict(evidence(), surface="TOP", layer=layer)
    result = validate(record, tensor_audit=shell_audit())
    assert result["status"] == "INCOMPLETE"
    assert result["native_peak_reconciliation"]["status"] == "NOT_EVALUATED"
    assert any("layer" in error for error in result["errors"])


@pytest.mark.parametrize("layer", (1, 2))
def test_single_layer_plot_refuses_multiple_audited_layers_with_equal_peaks(layer):
    report = shell_audit((1, 2))
    assert report["raw_status"] == "COMPLETE"
    assert report["raw_von_mises"] == 6
    record = dict(evidence(), surface="TOP", layer=layer)
    result = validate(record, tensor_audit=report)
    assert result["status"] == "INCOMPLETE"
    assert result["native_peak_reconciliation"]["status"] == "NOT_EVALUATED"
    assert any("layer" in error for error in result["errors"])


def test_missing_audited_surface_layer_identity_refuses():
    report = shell_audit()
    report.pop("sample_surface_layers", None)
    record = dict(evidence(), surface="TOP", layer=1)
    result = validate(record, tensor_audit=report)
    assert result["status"] == "INCOMPLETE"
    assert result["native_peak_reconciliation"]["status"] == "NOT_EVALUATED"


@pytest.mark.parametrize("layer", (1, False, 0.0))
def test_solid_plot_requires_integer_layer_zero(layer):
    result = validate(dict(evidence(), layer=layer))
    assert result["status"] == "INCOMPLETE"


def test_plot_bytes_state_and_tensor_maximum_agree():
    result = validate(expected_legend=("0", "10"))
    assert result["status"] == "COMPLETE"
    assert result["native_peak_reconciliation"]["status"] == "PASS"
    assert result["shared_scale"]["status"] == "PASS"
    assert result["annotation_overlap"]["status"] == "NOT_EVALUATED"
    assert result["contour_pixels"]["status"] == "NOT_EVALUATED"


@pytest.mark.parametrize("command", ("/DSCALE,1,0", "/DSCALE,1,AUTO", "/DSCALE,1,1"))
def test_automatic_or_true_scale_is_not_undeformed(command):
    """2024 R2 /DSCALE: 0/AUTO magnifies, 1 is true scale, OFF removes deformation."""
    record = evidence()
    record["dscale_command"] = command
    assert validate(record)["status"] == "INCOMPLETE"


@pytest.mark.parametrize("field", tuple(evidence()))
def test_every_provenance_field_is_required(field):
    record = evidence()
    record.pop(field)
    assert validate(record)["status"] == "INCOMPLETE"


@pytest.mark.parametrize(
    "field,value",
    (
        ("result_sha256_before", "a" * 64),
        ("result_sha256_after", "a" * 64),
        ("png_sha256", "a" * 64),
        ("result_set", replace(RESULT, substep=2)),
        ("pressure_mpa", "3"),
        ("native_command", "PLNSOL,S,EQV"),
        ("averaging", "AVERAGED"),
        ("camera", ""),
        ("surface", ""),
        ("legend_min", "11"),
        ("legend_max", "NaN"),
        ("native_raw_vm_max", "5"),
        ("legend_max", "4"),
        ("surface", "TOP"),
    ),
)
def test_mismatched_evidence_refuses(field, value):
    record = evidence()
    record[field] = value
    assert validate(record)["status"] == "INCOMPLETE"


def test_comparison_requires_identical_shared_legend():
    assert validate(expected_legend=("0", "9"))["status"] == "INCOMPLETE"
    assert validate()["shared_scale"]["status"] == "NOT_EVALUATED"


def test_changed_source_bytes_are_a_raw_evidence_failure():
    report = audit([sample(k) for k in KEYS], source_result_sha256=DIGEST)
    result = validate_plot_evidence(
        evidence(),
        result_before=RESULT_BYTES,
        result_after=RESULT_BYTES + b"changed",
        png=PNG_BYTES,
        result_set=RESULT,
        pressure_mpa="2",
        tensor_audit=report,
        peak_tolerance=CitedLimit("0", "Synthetic exact comparison"),
    )
    assert result["status"] == "INCOMPLETE"
    assert result["native_peak_reconciliation"]["status"] == "NOT_EVALUATED"


def test_peak_reconciliation_uses_shared_absolute_residual_operator():
    """|6 - 6| = 0 <= 0 in the declared stress unit, recorded with provenance (#6997)."""
    result = validate()["native_peak_reconciliation"]
    assert result["status"] == "PASS"
    criterion = result["criterion"]["criterion"]
    assert criterion["operator"] == "absolute_residual"
    assert criterion["comparator"] == "<="
    assert criterion["response_unit"] == RESULT.stress_unit
    assert criterion["limit"] == {"value": "0", "unit": RESULT.stress_unit}
    assert criterion["source"] == "Exact synthetic reconciliation"
    assert result["criterion"]["value"] == {"value": "6", "unit": RESULT.stress_unit}


@pytest.mark.parametrize(
    "peak, tolerance, status",
    (("6.5", "0.5", "PASS"), ("6.5", "0.4", "NON_PASS"), ("5.5", "0.5", "PASS")),
)
def test_peak_reconciliation_bound_is_inclusive_and_two_sided(peak, tolerance, status):
    """|6.5 - 6| = |5.5 - 6| = 0.5: inclusive at 0.5, NON_PASS at 0.4 (#6997)."""
    tensor_audit = audit(
        [sample(k, ("6", "0", "0", "0", "0", "0")) for k in KEYS],
        source_result_sha256=DIGEST,
    )
    result = validate_plot_evidence(
        dict(evidence(), native_raw_vm_max=peak),
        result_before=RESULT_BYTES,
        result_after=RESULT_BYTES,
        png=PNG_BYTES,
        result_set=RESULT,
        pressure_mpa="2",
        tensor_audit=tensor_audit,
        peak_tolerance=CitedLimit(tolerance, "Synthetic tolerance"),
    )
    reconciliation = result["native_peak_reconciliation"]
    assert reconciliation["status"] == status
    assert reconciliation["difference"] == Decimal("0.5")
    assert reconciliation["criterion"]["status"] == (
        "PASS" if status == "PASS" else "FAIL"
    )
