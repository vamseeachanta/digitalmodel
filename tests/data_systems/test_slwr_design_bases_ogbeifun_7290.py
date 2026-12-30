"""FPSO-hosted SLWR rows at 1500 m (#7290).

Source: Ogbeifun, Oterkus, Race, Naik, Moorthy, Bhowmik and Ingram, "A tabular
optimisation technique for steel lazy wave riser", IOP Conf. Ser.: Mater. Sci.
Eng. 1052 (2021) 012022, doi:10.1088/1757-899X/1052/1/012022, CC BY 3.0 (page 1),
read on 26 Dec 2026 from the Strathprints copy (eprint 79380). Section 3.1
(page 7) names the 12 in X70 pipe and the FPSO host; Table 4 and Table 5 are
on page 8; Table 10 on page 12; Table 11 on page 15. Expected values are typed
from those tables, never from the data file.
"""
from __future__ import annotations

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_slwr_design_bases,
)
from digitalmodel.data_systems.slwr_pipe import ogbeifun_pipe_estimates

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "data" / "slwr_design_bases"
IDS = ("ogbeifun-2021-fpso-1500m-92a", "ogbeifun-2021-fpso-1500m-92b",
       "ogbeifun-2021-fpso-1500m-107a", "ogbeifun-2021-fpso-1500m-107b")
# Table 10 inputs and Table 11 geometry: (ysag m, AMR, dh m, s_b m, S_T m, t_b m)
TABLE_10_11 = {
    IDS[0]: (430.0, -1.5, 280.0, 665.87, 2986.01, 0.34),
    IDS[1]: (430.0, -1.5, 240.0, 627.47, 2890.03, 0.34),
    IDS[2]: (490.0, -1.75, 320.0, 640.42, 3008.41, 0.36),
    IDS[3]: (490.0, -1.75, 280.0, 607.04, 2916.61, 0.36),
}


def rows():
    return {r["id"]: r for r in load_slwr_design_bases(DATA) if r["id"].startswith("ogbeifun")}


def test_four_optimum_family_rows_hold_table_4():
    got = rows()
    assert set(got) == set(IDS)
    for row in got.values():
        assert row["citation"]["catalogue_number"].startswith("doi:10.1088/1757-899X/1052/1/012022")
        assert (row["host_type"], row["configuration"]) == ("fpso", "slwr")
        assert row["water_depth_m"] == 1500.0
        assert row["hang_off_angle_from_vertical_deg"] == 12.0  # (90 - theta) = 12 deg
        pipe = row["pipe"]
        assert pipe["nominal_size_in"] == 12.0
        assert pipe["wall_thickness_m"] == 0.0275  # 27.5 mm
        assert pipe["grade_printed"] == "X70"
        for key in ("od_m", "id_m", "mass_te_per_m", "smys_mpa", "allowable_tension_kn",
                    "minimum_bend_radius_m", "bending_stiffness_printed",
                    "bending_stiffness_kn_m2"):
            assert pipe[key] is None, key
        assert row["hang_off_stiffness_kn_m_per_deg"] == 12.0
        assert row["contents_density_kg_m3"] == 600.0
        assert row["buoyancy_material_density_kg_m3"] == 500.0
        assert row["internal_design_pressure_printed"] == "10ksi"
        # 10 ksi times 6.894757293168 MPa/ksi (exact psi definition)
        assert row["internal_design_pressure_mpa"] == pytest.approx(68.94757293168, rel=1e-12)
        assert row["flex_joint"] is None and row["buoys"] is None
        assert row["current_speed_range_m_s"] is None  # section 3.2: current excluded


def test_lazy_wave_geometry_matches_tables_10_and_11():
    for row_id, (ysag, amr, dh, sb, st, tb) in TABLE_10_11.items():
        row = rows()[row_id]
        wave = row["lazy_wave"]
        assert (wave["sag_bend_elevation_m"], wave["apparent_mass_ratio"],
                wave["arch_height_m"]) == (ysag, amr, dh)
        assert wave["buoyant_section_length_m"] == sb
        assert wave["smeared_buoyancy_thickness_m"] == tb
        assert row["line_length_m"] == st


def test_design_space_is_table_5():
    space = rows()[IDS[0]]["design_space"]
    assert space["sag_bend_elevation_m"] == [10.0 + 60.0 * i for i in range(14)]
    assert space["arch_height_m"] == [40.0 * i for i in range(14)]
    assert space["apparent_mass_ratio"] == [
        -0.10, -0.25, -0.50, -0.75, -1.00, -1.25, -1.50,
        -1.75, -2.00, -2.25, -2.50, -2.75, -3.00, -3.25]
    for row in rows().values():
        assert row["design_space"] == space


def test_gaps_name_what_the_paper_does_not_print():
    for row in rows().values():
        text = " ".join(row["gaps"])
        for phrase in ("outer diameter", "SMYS", "MN", "touchdown soil", "current"):
            assert phrase in text, phrase


def _copy(tmp_path, mutate):
    target = tmp_path / "slwr_design_bases"
    shutil.copytree(DATA, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    by_id = {r["id"]: r for r in data["records"]}
    mutate(by_id)
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    return target


@pytest.mark.parametrize("mutate, message", [
    (lambda r: r[IDS[0]]["lazy_wave"].update(sag_bend_elevation_m=1400.0), "water depth"),
    (lambda r: r[IDS[0]]["lazy_wave"].update(apparent_mass_ratio=0.5), "apparent mass ratio"),
    (lambda r: r[IDS[0]]["design_space"].update(arch_height_m=[0.0, 40.0, 20.0]), "monotonic"),
    (lambda r: r[IDS[0]]["pipe"].update(wall_thickness_m=-0.1), "validation failed"),
])
def test_refuses_inconsistent_rows(tmp_path, mutate, message):
    with pytest.raises(CatalogueValidationError, match=message):
        load_slwr_design_bases(_copy(tmp_path, mutate))


# Table 11 Vol_b (m³) and equation (16), Vol_b = pi t_b s_b (OD + t_b).
VOL_B = {IDS[0]: 452.76, IDS[1]: 426.66, IDS[2]: 479.01, IDS[3]: 454.04}


def test_assumed_pipe_reproduces_table_11_thickness_and_volume():
    estimates = ogbeifun_pipe_estimates(DATA)
    assert set(estimates) == set(IDS)
    for key, estimate in estimates.items():
        assert estimate["status"] == "assumed"
        assert estimate["citation_id"] == "ogbeifun-et-al-2021"
        # The printed "12-inch" read as OD 12.000 in = 304.800 mm (assumed).
        # Hand ID = 304.800 - 2 x 27.500 = 249.800 mm.
        assert estimate["od_m"] == pytest.approx(0.3048)
        assert estimate["id_m"] == pytest.approx(0.2498)
        assert "12.000 in" in estimate["od_basis"]
        # API 5L 46th ed. 9.3.2, via the public grade matrix.
        assert estimate["smys_mpa"] == 485
        assert "9.3.2" in estimate["smys_basis"]
        # Hand balance (kg/m): steel 188.0625 + contents 29.4053 - displaced 74.7900.
        assert estimate["bare_submerged_mass_kg_m"] == pytest.approx(142.6778, abs=0.0001)
        # Annulus areas 0.679418 and 0.747360 m². See the README for the hand steps.
        hand_t, hand_b = (0.336978, 0.679418) if key in IDS[:2] else (0.358597, 0.747360)
        thickness = estimate["smeared_buoyancy_thickness_m"]
        assert thickness == pytest.approx(hand_t, abs=0.000001)
        assert estimate["buoyancy_area_m2"] == pytest.approx(hand_b, abs=0.000001)
        published = TABLE_10_11[key][-1]
        assert estimate["published_thickness_m"] == published
        assert abs(thickness - published) < 0.005
        # Table 11 Vol_b / s_b: 0.67995, 0.67997, 0.74796, 0.74796 m².
        published_area = VOL_B[key] / TABLE_10_11[key][3]
        assert estimate["published_buoyancy_area_m2"] == pytest.approx(published_area, rel=1e-12)
        # Hand: -0.079 %, -0.081 %, -0.081 %, -0.080 %.
        assert abs(hand_b / published_area - 1) < 0.001


def test_nps_12_od_is_refused_by_the_table_11_volume(monkeypatch):
    # OD 12.750 in passes the 5 mm thickness gate (2.567 and 4.707 mm) but gives
    # annulus areas 0.717202 and 0.788922 m², 5.48 % above Vol_b / s_b.
    monkeypatch.setattr("digitalmodel.data_systems.slwr_pipe._OD_IN", 12.75)
    with pytest.raises(CatalogueValidationError, match="Vol_b"):
        ogbeifun_pipe_estimates(DATA)


def test_table_11_tension_header_cannot_supply_a_design_load():
    for estimate in ogbeifun_pipe_estimates(DATA).values():
        # Gross area pi * t * (OD - t) = 23957.000 mm², times 485 N/mm².
        force = estimate["gross_yield_force_mn"]
        assert force == pytest.approx(11.619145, abs=0.000001)
        # Table 11 endpoints if interpreted literally as MN.
        assert 2265.41 / force == pytest.approx(194.97, abs=0.01)
        assert 2400.12 / force == pytest.approx(206.57, abs=0.01)
        assert estimate["top_tension_unit"] == "not established"
        assert estimate["design_check"] == "not evaluated"
        assert "top_tension_mn" not in estimate


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), None, True, "0.0275", 0, -1, 0.2])
def test_refuse_invalid_pipe_inputs(tmp_path, bad):
    def mutate(records):
        records[IDS[0]]["pipe"]["wall_thickness_m"] = bad

    with pytest.raises(CatalogueValidationError, match="finite|wall_thickness_m"):
        ogbeifun_pipe_estimates(_copy(tmp_path, mutate))


@pytest.mark.parametrize("mutate", [
    lambda row: row["pipe"].pop("wall_thickness_m"),
    lambda row: row["pipe"].update(nominal_size_in=10),
    lambda row: row["pipe"].update(grade_printed="X65"),
    lambda row: row["pipe"].update(od_m=0.3048),
    lambda row: row["pipe"].update(id_m=0.2498),
    lambda row: row["pipe"].update(smys_mpa=485),
    lambda row: row.update(contents_density_kg_m3=0.6),
    lambda row: row.update(buoyancy_material_density_kg_m3=1025),
    lambda row: row.pop("lazy_wave"),
    lambda row: row["lazy_wave"].update(apparent_mass_ratio=-1.75),
    lambda row: row["lazy_wave"].update(smeared_buoyancy_thickness_m=0.35),
    lambda row: row["lazy_wave"].update(buoyant_section_length_m=700.0),
    lambda row: row["lazy_wave"].update(buoyant_section_length_m=float("nan")),
    lambda row: row["lazy_wave"].update(buoyant_section_length_m=None),
    lambda row: row["lazy_wave"].update(buoyant_section_length_m=True),
    lambda row: row["lazy_wave"].update(buoyant_section_length_m="665.87"),
    lambda row: row["lazy_wave"].pop("buoyant_section_length_m"),
    lambda row: row.update(id="unrecognised"),
])
def test_refuse_unsupported_assumptions_and_source_drift(tmp_path, mutate):
    with pytest.raises(CatalogueValidationError):
        ogbeifun_pipe_estimates(_copy(tmp_path, lambda records: mutate(records[IDS[0]])))


def test_refuse_a_pipe_that_misses_the_published_thickness(monkeypatch):
    # Assumed fresh water reduces uplift and moves the prediction outside 5 mm.
    monkeypatch.setattr("digitalmodel.data_systems.slwr_pipe._WATER_KG_M3", 1000.0)
    with pytest.raises(CatalogueValidationError, match="does not reproduce"):
        ogbeifun_pipe_estimates(DATA)


def _old_schema_copy(tmp_path, mutate):
    """Catalogue under the earlier version-1 schema, which had no Ogbeifun if/then."""
    target = _copy(tmp_path, mutate)
    schema = json.loads((target / "schema.json").read_text(encoding="utf-8"))
    record = schema["$defs"]["record"]
    record.pop("if")
    record.pop("then")
    (target / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    return target


@pytest.mark.parametrize("mutate", [
    lambda row: row["pipe"].update(grade_printed="X80"),
    lambda row: row["pipe"].update(grade_printed="x70"),
    lambda row: row["pipe"].update(nominal_size_in=10),
    lambda row: row["pipe"].update(wall_thickness_m=0.03),
    lambda row: row["pipe"].update(wall_thickness_m=float("nan")),
    lambda row: row["pipe"].update(od_m=0.3048),
    lambda row: row["lazy_wave"].update(buoyant_section_length_m=600.0),
    lambda row: row["pipe"].pop("wall_thickness_m"),
    lambda row: row["pipe"].pop("grade_printed"),
    lambda row: row.pop("contents_density_kg_m3"),
    lambda row: row.update(contents_density_kg_m3=700),
    lambda row: row.pop("buoyancy_material_density_kg_m3"),
    lambda row: row.pop("lazy_wave"),
])
@pytest.mark.parametrize("row_id", IDS)
def test_estimator_enforces_table_4_under_an_older_schema(tmp_path, row_id, mutate):
    # X80 would give 555 MPa and 11.619145 x 555/485 = 13.29614 MN (+14.43 %).
    directory = _old_schema_copy(tmp_path, lambda records: mutate(records[row_id]))
    with pytest.raises(CatalogueValidationError):
        ogbeifun_pipe_estimates(directory)


def test_older_schema_with_published_rows_still_reproduces(tmp_path):
    estimates = ogbeifun_pipe_estimates(_old_schema_copy(tmp_path, lambda records: None))
    assert {e["smys_mpa"] for e in estimates.values()} == {485}
    for estimate in estimates.values():
        assert estimate["gross_yield_force_mn"] == pytest.approx(11.619145, abs=0.000001)
