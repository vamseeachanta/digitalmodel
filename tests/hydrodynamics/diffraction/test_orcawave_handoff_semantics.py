"""Offline OrcaWave workbook → persisted RAOs → OrcaFlex vessel data (#1790)."""

import hashlib
import json
from pathlib import Path

import numpy as np
import openpyxl
import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction.orcaflex_exporter import OrcaFlexExporter
from digitalmodel.hydrodynamics.diffraction.orcawave_to_orcaflex import (
    convert_orcawave_xlsx_to_orcaflex,
    rao_data_to_diffraction_results,
)
from digitalmodel.hydrodynamics.diffraction.output_schemas import DOF, DiffractionResults
from digitalmodel.hydrodynamics.hull_library.rao_database import RAODatabase
from digitalmodel.hydrodynamics.hull_library.rao_extractor import (
    populate_database_from_xlsx,
    xlsx_to_hydro_coefficients,
    xlsx_to_rao_data,
)

WORKBOOK = Path(__file__).resolve().parents[2] / "fixtures/solver/L00_test01.xlsx"


@pytest.fixture(scope="module")
def handoff(tmp_path_factory):
    db = RAODatabase()
    populate_database_from_xlsx(db, WORKBOOK, "cylinder", {}, vessel_name="Cylinder")
    path = tmp_path_factory.mktemp("handoff") / "responses.parquet"
    db.save_to_disk(path)
    restored = RAODatabase()
    restored.load_from_disk(path)
    entry = restored.get_by_id("cylinder")
    coeffs = xlsx_to_hydro_coefficients(WORKBOOK)
    results = rao_data_to_diffraction_results(entry.rao_data, coeffs)
    return entry, results


def test_bridge_converts_native_rotations_once_and_preserves_phase_leads(handoff):
    entry, results = handoff
    wb = openpyxl.load_workbook(WORKBOOK, read_only=True, data_only=True)
    rows = list(wb["Displacement RAOs"].values)
    wb.close()
    assert rows[8][2::2] == ("m/m",) * 3 + ("rad/m",) * 3
    assert rows[8][3::2] == ("deg",) * 6
    assert results.phase_convention == "iso_lead"
    # Compare to the actual sheet, independently of extractor/bridge indexing.
    data = np.array(rows[9:], dtype=float).reshape(2, 50, 14)
    for i, dof in enumerate(DOF):
        component = results.raos.get_component(dof)
        assert component.unit == ("m/m" if i < 3 else "deg/m")
        raw = data[:, :, 2 + 2 * i].T
        np.testing.assert_array_equal(entry.rao_data.amplitudes[:, :, i], raw)
        np.testing.assert_allclose(component.magnitude, raw if i < 3 else np.degrees(raw))
        np.testing.assert_array_equal(component.phase, data[:, :, 3 + 2 * i].T)


def test_handoff_keeps_literal_workbook_values(handoff):
    entry, results = handoff
    # L00_test01.xlsx: row 19, heading 0 degrees, frequency 1.0 rad/s.
    # Pin values independently of workbook reads so fixture changes are visible.
    k = 9
    assert entry.rao_data.frequencies[k] == 1.0
    assert entry.rao_data.directions[0] == 0.0
    for dof, amplitude, phase in [
        (DOF.HEAVE, 1.0024604011081513, 359.9997354348946),
        (DOF.ROLL, 1.3356959395784668e-15, 179.55013477635512),
        (DOF.PITCH, 0.16866214413505987, 89.9997922117609),
    ]:
        i = dof.value - 1
        assert entry.rao_data.amplitudes[k, 0, i] == pytest.approx(amplitude, rel=1e-12, abs=0)
        component = results.raos.get_component(dof)
        expected = amplitude if dof == DOF.HEAVE else np.degrees(amplitude)
        assert component.magnitude[k, 0] == pytest.approx(expected, rel=1e-12, abs=0)
        assert component.phase[k, 0] == pytest.approx(phase, rel=1e-12, abs=0)
    # Added mass and Damping sheets: D119, converted from te/kN to kg/N.
    assert results.added_mass.matrices[k].frequency == 1.0
    assert results.damping.matrices[k].frequency == 1.0
    assert results.added_mass.matrices[k].matrix[2, 2] == pytest.approx(2452.8901177085025)
    assert results.damping.matrices[k].matrix[2, 2] == pytest.approx(380.90742430842867)


@pytest.mark.parametrize(
    "sheet, family, units",
    [
        ("Added mass", "added_mass", ("kg", "kg.m", "kg.m^2")),
        ("Damping", "damping", ("N.s/m", "N.s/rad", "N.m.s/rad")),
    ],
)
def test_all_finite_matrices_keep_source_frequency_sign_and_units(handoff, sheet, family, units):
    entry, results = handoff
    wb = openpyxl.load_workbook(WORKBOOK, read_only=True, data_only=True)
    assert wb["Summary"]["B7"].value == "te"
    assert wb["Summary"]["B8"].value == "kN"
    rows = list(wb[sheet].values)
    wb.close()
    matrices = getattr(results, family)
    assert results.source_files == [WORKBOOK.name]
    assert matrices.source_file == results.raos.source_file == WORKBOOK.name
    assert len(matrices.matrices) == 50
    for k, matrix in enumerate(matrices.matrices):
        assert matrix.source == "solver"
        assert matrix.units == dict(zip(("linear", "coupling", "angular"), units))
        assert matrix.frequency == entry.rao_data.frequencies[k]
        assert rows[3 + 12 * k][1] == f"{sheet} for frequency {matrix.frequency}rad/s"
        start = 8 + 12 * k
        raw = np.array([row[1:] for row in rows[start:start + 6]])
        np.testing.assert_allclose(matrix.matrix, raw * 1000, rtol=1e-14)


RAO_TABLE = (
    "RAOPeriodOrFrequency, RAOSurgeAmp, RAOSurgePhase, RAOSwayAmp, RAOSwayPhase, "
    "RAOHeaveAmp, RAOHeavePhase, RAORollAmp, RAORollPhase, RAOPitchAmp, "
    "RAOPitchPhase, RAOYawAmp, RAOYawPhase"
)


@pytest.fixture(scope="module")
def exported(handoff, tmp_path_factory):
    _, results = handoff
    restored = DiffractionResults.from_dict(json.loads(json.dumps(results.to_dict(), allow_nan=False)))
    outputs = OrcaFlexExporter(restored, tmp_path_factory.mktemp("native")).export_all()
    return yaml.safe_load(outputs["native_vessel_type"].read_text())


def test_native_vessel_preserves_body_frame_source_and_all_rao_rows(handoff, exported):
    entry, results = handoff
    source = entry.metadata["orcawave_source"]
    assert source["sha256"] == hashlib.sha256(WORKBOOK.read_bytes()).hexdigest()
    assert source["body_name"] == "Test01 cylinder"
    assert entry.metadata["source_file"] == WORKBOOK.name
    assert source["body_position_m"] == [0, 0, 0]
    assert source["mesh_orientation_deg"] == [0, 0, 0]
    assert exported["General"]["UnitsSystem"] == "SI"
    for value in (WORKBOOK.name, source["sha256"], source["body_name"]):
        assert value in exported["General"]["Comments"]
    vessel, = exported["VesselTypes"]
    expected = {
        "Name": "Cylinder",
        "WavesReferredToBy": "frequency (rad/s)",
        "RAOResponseUnits": "degrees",
        "RAOWaveUnit": "amplitude",
        "RAOPhaseConvention": "leads",
        "RAOPhaseUnitsConvention": "degrees",
        "RAOPhaseRelativeToConvention": "crest",
        "SurgePositive": "forward", "SwayPositive": "port", "HeavePositive": "up",
        "RollPositiveStarboard": "down", "PitchPositiveBow": "down", "YawPositiveBow": "port",
    }
    assert {key: vessel[key] for key in expected} == expected
    draught, = vessel["Draughts"]
    displacement = draught["DisplacementRAOs"]
    assert displacement["RAOOrigin"] == draught["ReferenceOrigin"] == [0, 0, 0]
    assert displacement["PhaseOrigin"] == [0, 0, 0]
    tables = displacement["RAOs"]
    assert [table["RAODirection"] for table in tables] == [0, 27]
    for j, table in enumerate(tables):
        rows = np.array(table[RAO_TABLE])
        np.testing.assert_allclose(rows[:, 0], np.arange(1, 51) / 10)
        np.testing.assert_allclose(results.raos.surge.frequencies.periods, 2 * np.pi / rows[:, 0])
        amplitudes = entry.rao_data.amplitudes[:, j, :].copy()
        amplitudes[:, 3:] *= 180 / np.pi
        np.testing.assert_allclose(rows[:, 1::2], amplitudes, rtol=1e-14)
        np.testing.assert_array_equal(rows[:, 2::2], entry.rao_data.phases[:, j, :])


MASS_TABLE = (
    "AddedMassMatrixX, AddedMassMatrixY, AddedMassMatrixZ, "
    "AddedMassMatrixRx, AddedMassMatrixRy, AddedMassMatrixRz"
)
DAMPING_TABLE = "DampingX, DampingY, DampingZ, DampingRx, DampingRy, DampingRz"


def test_native_radiation_matrices_are_symmetric_in_tonnes_and_kn(handoff, exported):
    _, results = handoff
    draught = exported["VesselTypes"][0]["Draughts"][0]
    assert draught["AMDMethod"] == "Frequency dependent"
    tables = draught["FrequencyDependentAddedMassAndDamping"]
    tables = [row for row in tables if row["AMDPeriodOrFrequency"] != "Infinity"]
    assert len(tables) == 50
    for key, family in [(MASS_TABLE, results.added_mass), (DAMPING_TABLE, results.damping)]:
        assert any(not np.array_equal(m.matrix, m.matrix.T) for m in family.matrices)
        for record, matrix in zip(tables, family.matrices, strict=True):
            assert record["AMDPeriodOrFrequency"] == matrix.frequency
            native = np.asarray(record[key])
            np.testing.assert_array_equal(native, native.T)
            expected = (matrix.matrix + matrix.matrix.T) / 2000
            np.testing.assert_allclose(native, expected, rtol=1e-14)
    comments = exported["General"]["Comments"]
    assert "Added mass" in comments and "Damping" in comments
    assert "solver" in comments and "symmetric mean" in comments


def test_same_grid_from_different_workbook_cannot_claim_solver_provenance(handoff):
    entry, _ = handoff
    coeffs = xlsx_to_hydro_coefficients(WORKBOOK)
    coeffs.source_sha256 = "0" * 64
    with pytest.raises(ValueError, match="same workbook"):
        rao_data_to_diffraction_results(entry.rao_data, coeffs)


def test_period_workbook_sorts_rao_and_matrix_rows_together(tmp_path):
    path = WORKBOOK.with_name("L01_001_ship_raos.xlsx")
    outputs = convert_orcawave_xlsx_to_orcaflex(path, tmp_path, water_depth=30)
    native = yaml.safe_load(outputs["native_vessel_type"].read_text())
    draught = native["VesselTypes"][0]["Draughts"][0]
    wb = openpyxl.load_workbook(path, read_only=True, data_only=True)
    raos = list(wb["Displacement RAOs"].values)
    assert raos[8][1] == "s"
    source = np.array([r for r in raos[9:] if r[0] == 22.5])[::-1]
    frequencies = 2 * np.pi / source[:, 1]
    table = draught["DisplacementRAOs"]["RAOs"][1]
    assert table["RAODirection"] == 22.5
    rows = np.array(table[RAO_TABLE])
    np.testing.assert_allclose(rows[:, 0], frequencies)
    np.testing.assert_allclose(rows[:, 7], np.degrees(source[:, 8]))
    np.testing.assert_array_equal(rows[:, 8], source[:, 9])
    pairs = draught["FrequencyDependentAddedMassAndDamping"]
    pairs = [row for row in pairs if row["AMDPeriodOrFrequency"] != "Infinity"]
    np.testing.assert_allclose([p["AMDPeriodOrFrequency"] for p in pairs], frequencies)
    for name, key in [("Added mass", MASS_TABLE), ("Damping", DAMPING_TABLE)]:
        sheet = list(wb[name].values)
        assert sheet[3][1] == f"{name} for period 2.0s"
        np.testing.assert_allclose([p[key][0][0] for p in pairs], [r[1] for r in sheet[8:248:12]][::-1])
    wb.close()


@pytest.fixture(scope="module")
def sample_rows():
    # Two frequencies per heading keep destructive cell edits small and local.
    wb = openpyxl.load_workbook(WORKBOOK, read_only=True, data_only=True)
    raos = list(wb["Displacement RAOs"].values)
    sample = {
        "Summary": list(wb["Summary"].values),
        "Hydrostatics": list(wb["Hydrostatics"].values)[:5],
        "Displacement RAOs": raos[:11] + raos[59:61],
        "Added mass": list(wb["Added mass"].values)[:26],
        "Damping": list(wb["Damping"].values)[:26],
    }
    wb.close()
    return sample


@pytest.fixture
def edited_workbook(tmp_path, sample_rows):
    def write(*changes):
        wb = openpyxl.Workbook()
        wb.remove(wb.active)
        for title, rows in sample_rows.items():
            ws = wb.create_sheet(title)
            for row in rows:
                ws.append(row)
        for sheet, cell, value in changes:
            wb[sheet][cell].value = value
        path = tmp_path / WORKBOOK.name
        wb.save(path)
        wb.close()
        return path

    return write


@pytest.mark.parametrize(
    "sheet, cell, value, error",
    [
        ("Summary", "B7", "kg", "units"),
        ("Summary", "A3", "Forward speed (m/s)", "forward speed"),
        ("Damping", "A2", "Different calculation", "source"),
        ("Damping", "B4", "Damping for frequency 0.15rad/s", "frequency grid"),
        ("Added mass", "B9", None, "matrix"),
        ("Damping", "B6", "Other body", "body"),
        ("Added mass", "F7", "Roll", "DOF"),
    ],
)
def test_invalid_matrix_evidence_cannot_be_labelled_solver(edited_workbook, sheet, cell, value, error):
    path = edited_workbook((sheet, cell, value))
    with pytest.raises(ValueError, match=error):
        xlsx_to_hydro_coefficients(path)


@pytest.mark.parametrize(
    "cell, value, error",
    [
        ("B12", 0.125, "frequency grid"),  # first sample of the second heading
        ("I9", "m/m", "units"),
        ("C6", "Heave", "DOF"),
        ("D10", None, "RAO"),
        ("C10", -0.5, "magnitude"),
    ],
)
def test_native_reader_refuses_ambiguous_rao_rows(edited_workbook, cell, value, error):
    path = edited_workbook(("Displacement RAOs", cell, value))
    with pytest.raises(ValueError, match=error):
        xlsx_to_rao_data(path)


def test_infinite_frequency_added_mass_is_separate_from_solver_damping(handoff, exported):
    _, results = handoff
    wb = openpyxl.load_workbook(WORKBOOK, read_only=True, data_only=True)
    rows = list(wb["Added mass"].values)
    assert rows[-11][1] == "Added mass for infinite frequency"
    raw = np.array([row[1:] for row in rows[-6:]])
    wb.close()
    limit = results.added_mass.infinite_frequency
    assert limit.source == "solver"
    np.testing.assert_allclose(limit.matrix, raw * 1000, rtol=1e-14)
    draught = exported["VesselTypes"][0]["Draughts"][0]
    pairs = draught["FrequencyDependentAddedMassAndDamping"]
    infinite, = [row for row in pairs if row["AMDPeriodOrFrequency"] == "Infinity"]
    np.testing.assert_allclose(infinite[MASS_TABLE], (raw + raw.T) / 2)
    assert DAMPING_TABLE not in infinite


def test_offset_body_uses_global_phase_origin_in_vessel_coordinates(edited_workbook, tmp_path):
    path = edited_workbook(("Hydrostatics", "B5", 12.5))
    outputs = convert_orcawave_xlsx_to_orcaflex(path, tmp_path)
    native = yaml.safe_load(outputs["native_vessel_type"].read_text())
    draught = native["VesselTypes"][0]["Draughts"][0]
    assert draught["ReferenceOrigin"] == draught["DisplacementRAOs"]["RAOOrigin"] == [0, 0, 0]
    assert draught["DisplacementRAOs"]["PhaseOrigin"] == [-12.5, 0, 0]


@pytest.mark.parametrize("provenance", ["placeholder", "unknown"])
def test_unqualified_matrices_cannot_be_exported_as_native(handoff, tmp_path, provenance):
    entry, _ = handoff
    coeffs = None if provenance == "placeholder" else xlsx_to_hydro_coefficients(WORKBOOK)
    results = rao_data_to_diffraction_results(entry.rao_data, coeffs, matrix_source="unknown")
    for family in (results.added_mass, results.damping):
        assert {m.source for m in family.matrices} == {provenance}
    with pytest.raises(ValueError, match="solver matrices"):
        OrcaFlexExporter(results, tmp_path).export_native_vessel_type()
    assert not list(tmp_path.glob("*.yml"))


@pytest.mark.parametrize("outside_envelope", ["orientation", "position", "placeholder"])
def test_export_all_refuses_native_data_outside_envelope(handoff, tmp_path, outside_envelope):
    entry, original = handoff
    if outside_envelope == "placeholder":
        results = rao_data_to_diffraction_results(entry.rao_data)
        error = "solver matrices"
    else:
        payload = original.to_dict()
        if outside_envelope == "orientation":
            payload["orcawave_source"]["mesh_orientation_deg"] = [0, 0, 90]
        else:
            payload["orcawave_source"]["body_position_m"] = None
        results = DiffractionResults.from_dict(payload)
        error = "aligned OrcaWave body frame"
    with pytest.raises(ValueError, match=error):
        OrcaFlexExporter(results, tmp_path).export_all()
    assert list(tmp_path.iterdir()) == []


def test_native_reader_cannot_pair_displaced_rao_and_matrix_grids(edited_workbook, tmp_path):
    path = edited_workbook(
        ("Displacement RAOs", "B10", 0.15),
        ("Displacement RAOs", "B12", 0.15),
    )
    with pytest.raises(ValueError, match="frequency grid"):
        convert_orcawave_xlsx_to_orcaflex(path, tmp_path)


def test_signed_phase_lead_and_degree_amplitude_are_not_converted_twice(edited_workbook, tmp_path):
    sheet = "Displacement RAOs"
    path = edited_workbook(
        (sheet, "I9", "deg/m"), (sheet, "K9", "deg/m"), (sheet, "M9", "deg/m"),
        (sheet, "K10", 2.75), (sheet, "L10", -47.5),
    )
    outputs = convert_orcawave_xlsx_to_orcaflex(path, tmp_path)
    native = yaml.safe_load(outputs["native_vessel_type"].read_text())
    draught = native["VesselTypes"][0]["Draughts"][0]
    row = draught["DisplacementRAOs"]["RAOs"][0][RAO_TABLE][0]
    assert row[9:11] == [2.75, -47.5]


@pytest.mark.parametrize("field", ["axis", "heading", "phase", "frame", "source"])
def test_native_export_refuses_conflicting_metadata(handoff, tmp_path, field):
    _, results = handoff
    payload = results.to_dict()
    if field == "axis":
        payload["raos"]["raos"]["surge"]["frequencies"]["unit"] = "Hz"
    elif field == "heading":
        payload["raos"]["raos"]["sway"]["headings"]["unit"] = "rad"
    elif field == "phase":
        payload["phase_convention"] = "orcina_lag"
    elif field == "frame":
        payload["orcawave_source"]["mesh_orientation_deg"] = [0, 0, 90]
    else:
        payload["damping"]["source_file"] = "another.xlsx"
    with pytest.raises(ValueError):
        OrcaFlexExporter(DiffractionResults.from_dict(payload), tmp_path).export_native_vessel_type()
