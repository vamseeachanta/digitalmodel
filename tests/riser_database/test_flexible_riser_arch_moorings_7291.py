"""Mid-water arch tethers, bridles and arch hydrodynamics in the flexible riser catalogue (#7291).

Comparator: the held public Orcina A02 Steep S and Pliant S models,
docs/domains/orcaflex/examples/modular/A02/<model>/includes/: 07_lines.yml
(the chain lines on the arch), 05_line_types.yml ('2" chain') and 08_buoys.yml
(6D lumped buoy 'Arch'), OrcaFlex SI units (m, te, kN), converted with
1 te = 1000 kg and 1 kN = 1000 N. The test reads the files itself and does not
call extract_row for these values.
"""

from __future__ import annotations

from pathlib import Path

import pytest
import yaml

from digitalmodel.riser_database.flexible_riser_cases import (
    DATABASE_DIR,
    expand_cases,
    load_flexible_rows,
    to_modular_spec,
)

ROOT = Path(__file__).resolve().parents[2]
ARCH_ROWS = {
    "orcina-a02-steep-s": "A02 Steep S",
    "orcina-a02-steep-s-west": "A02 Steep S",
    "orcina-a02-pliant-s": "A02 Pliant S",
    "orcina-a02-pliant-s-west": "A02 Pliant S",
}
CONNECTION_PREFIX = "Connection,"


def _include(model, part):
    path = ROOT / "docs/domains/orcaflex/examples/modular/A02" / model / "includes" / part
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def _ends(line):
    key = next(k for k in line if k.startswith(CONNECTION_PREFIX))
    return line[key]


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_flexible_rows(DATABASE_DIR) if row["id"] in ARCH_ROWS}


def test_every_arch_row_holds_its_moorings(rows):
    assert set(rows) == set(ARCH_ROWS)
    for row_id, model in ARCH_ROWS.items():
        lines = _include(model, "07_lines.yml")["Lines"]
        bridles = [x for x in lines if _ends(x)[0][0] == "Arch"
                   and _ends(x)[1][-1] == "End A"]
        tether_names = {_ends(x)[1][0] for x in bridles}
        tethers = [x for x in lines if x["Name"] in tether_names]
        moorings = rows[row_id]["arch_moorings"]
        assert [b["line_name"] for b in moorings["bridles"]] == [x["Name"] for x in bridles]
        assert [t["line_name"] for t in moorings["tethers"]] == [x["Name"] for x in tethers]
        for got, line in zip(moorings["tethers"], tethers):
            ((name, length, _seg),) = line["LineType, Length, TargetSegmentLength"]
            end_a, end_b = _ends(line)
            assert (end_a[0], end_b[0]) == ("Free", "Anchored")
            assert got["line_type"] == name == moorings["line_type"]["name"]
            assert got["length_m"] == float(length)
            assert got["end_a"]["free_position_m"] == pytest.approx(end_a[1:4], rel=1e-12)
            assert got["end_b"]["position_m"] == pytest.approx(end_b[1:4], rel=1e-12)
        for got, line in zip(moorings["bridles"], bridles):
            ((name, length, _seg),) = line["LineType, Length, TargetSegmentLength"]
            end_a, end_b = _ends(line)
            assert got["line_type"] == name
            assert got["length_m"] == float(length)
            assert got["end_a"] == {"buoy": "Arch",
                                    "position_on_buoy_m": pytest.approx(end_a[1:4], rel=1e-12)}
            assert got["end_b"] == {"line": end_b[0], "line_end": "End A"}
        chain = next(x for x in _include(model, "05_line_types.yml")["LineTypes"]
                     if x["Name"] == moorings["line_type"]["name"])
        lt = moorings["line_type"]
        assert lt["outer_diameter_m"] == chain["OD"]
        assert lt["mass_per_length_kg_m"] == pytest.approx(chain["MassPerUnitLength"] * 1000.0)
        assert lt["axial_stiffness_n"] == pytest.approx(float(chain["EA"]) * 1000.0)
        assert lt["normal_drag_coefficient"] == chain["Cd"][0]
        assert lt["axial_drag_coefficient"] == chain["Cd"][2]
        assert lt["normal_added_mass_coefficient"] == chain["Ca"][0]
        assert lt["axial_added_mass_coefficient"] == chain["Ca"][2]


def test_arch_mooring_spot_values(rows):
    # A02 Steep S: Tether E, 32 m of 2" chain, free End A at
    # (124.873911921651, 12.1779756054988, -66.4715252870643), anchored End B at
    # (138.925758599283, 15.2786353959911, 5); Bridle NE, 7.38 m, from the Arch at
    # (4, -3, -5.4) to Tether E End A. 2" chain: OD 0.0945 m, 0.05475 te/m, EA 252.5e3 kN.
    moorings = rows["orcina-a02-steep-s"]["arch_moorings"]
    tether = moorings["tethers"][0]
    assert tether["line_name"] == "Tether E" and tether["length_m"] == 32.0
    assert tether["end_b"]["position_m"] == [138.925758599283, 15.2786353959911, 5.0]
    bridle = moorings["bridles"][0]
    assert bridle["line_name"] == "Bridle NE" and bridle["length_m"] == 7.38
    assert bridle["end_a"]["position_on_buoy_m"] == [4.0, -3.0, -5.4]
    assert moorings["line_type"]["mass_per_length_kg_m"] == pytest.approx(54.75, rel=1e-12)
    assert moorings["line_type"]["axial_stiffness_n"] == pytest.approx(252.5e6, rel=1e-12)
    assert len(moorings["tethers"]) == 2 and len(moorings["bridles"]) == 4
    assert rows["orcina-a02-pliant-s"]["arch_moorings"]["tethers"][0]["line_name"] == "Tether East"


def test_arch_hydrodynamics(rows):
    # A02 Steep S 08_buoys.yml 'Arch': height 2.8 m; centre of mass (0, 0, -3.5) m;
    # centre of volume (0, 0, -3.3) m; moments of inertia (1798, 1559, 1798) te.m2;
    # drag area (26, 13, 62) m2; Cd (1.2, 1.1, 0.9); Ca (0.7, 0.3, 2.6).
    for row_id in ARCH_ROWS:
        arch = rows[row_id]["arch_buoy"]
        assert arch["height_m"] == 2.8
        assert arch["centre_of_mass_m"] == [0.0, 0.0, -3.5]
        assert arch["centre_of_volume_m"] == [0.0, 0.0, -3.3]
        assert arch["moments_of_inertia_kg_m2"] == [1_798_000.0, 1_559_000.0, 1_798_000.0]
        assert arch["drag_area_m2"] == [26.0, 13.0, 62.0]
        assert arch["drag_coefficient"] == [1.2, 1.1, 0.9]
        assert arch["added_mass_coefficient"] == [0.7, 0.3, 2.6]


def test_moorings_reach_the_neutral_case_and_the_bridge(rows):
    waves = [{"name": "source", "height_m": 7.0, "period_s": 8.0}]
    (case,) = expand_cases([rows["orcina-a02-steep-s"]], waves=waves, vessel_offsets_m=[0.0])
    geometry = case["geometry"]
    assert geometry["arch_moorings"] == rows["orcina-a02-steep-s"]["arch_moorings"]
    names = [line["name"] for line in to_modular_spec(case)["riser"]["lines"]]
    assert names[2:] == ["Tether E", "Tether W", "Bridle NE", "Bridle SE", "Bridle NW",
                         "Bridle SW"]
    (pliant,) = expand_cases([rows["orcina-a02-pliant-s"]], waves=waves, vessel_offsets_m=[0.0])
    pliant_names = [line["name"] for line in to_modular_spec(pliant)["riser"]["lines"]]
    assert pliant_names[2:4] == ["Tether East", "Tether West"]


def _copy_with(tmp_path, change):
    import json
    import shutil

    target = tmp_path / "catalogue"
    shutil.copytree(DATABASE_DIR, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    (row,) = [r for r in data["records"] if r["id"] == "orcina-a02-steep-s"]
    change(row)
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    return target


def test_schema_refuses_a_bridle_on_tether_end_b(tmp_path):
    from digitalmodel.data_systems.engineering_databases import CatalogueValidationError

    directory = _copy_with(tmp_path, lambda r: r["arch_moorings"]["bridles"][0]["end_b"].update(
        line_end="End B"))
    with pytest.raises(CatalogueValidationError, match="line_end"):
        load_flexible_rows(directory)


def test_schema_requires_arch_moorings_on_steep_s(tmp_path):
    from digitalmodel.data_systems.engineering_databases import CatalogueValidationError

    directory = _copy_with(tmp_path, lambda r: r.pop("arch_moorings"))
    with pytest.raises(CatalogueValidationError, match="required"):
        load_flexible_rows(directory)


# --- #7598 after-merge read -------------------------------------------------
# OrcaFlex 11.6 help, Linetypes,Dragliftdata.htm: the normal drag area is
# d_n l and the axial drag area pi d_a l; a drag diameter of ~ is the OD.
# A02 '2" chain': OD 0.0945, NormalDragLiftDiameter 0.05,
# AxialDragLiftDiameter 0.015915494309189534 (= 0.05 / pi), CompressionIsLimited Yes.

import datetime  # noqa: E402
import json  # noqa: E402
import math  # noqa: E402
import shutil  # noqa: E402

import numpy as np  # noqa: E402

from digitalmodel.data_systems.engineering_databases import (  # noqa: E402
    CatalogueValidationError,
)
from digitalmodel.riser_database.flexible_riser_cases import _arch_moorings  # noqa: E402


def test_chain_holds_its_drag_diameters_and_compression_limit(rows):
    for row_id, model in ARCH_ROWS.items():
        chain = next(x for x in _include(model, "05_line_types.yml")["LineTypes"]
                     if x["Name"] == '2" chain')
        lt = rows[row_id]["arch_moorings"]["line_type"]
        assert lt["normal_drag_diameter_m"] == chain["NormalDragLiftDiameter"] == 0.05
        assert lt["axial_drag_diameter_m"] == chain["AxialDragLiftDiameter"]
        assert lt["compression_is_limited"] is chain["CompressionIsLimited"] is True
        # Axial drag area per length pi d_a = 0.05 m; OD-based Cd would be
        # 2.6 * 0.05 / 0.0945 = 1.3757 and 1.4 * 0.0159155 / 0.0945 = 0.2358.
        assert math.pi * lt["axial_drag_diameter_m"] == pytest.approx(0.05, rel=1e-12)
        od = lt["outer_diameter_m"]
        assert lt["normal_drag_coefficient"] * lt["normal_drag_diameter_m"] / od == \
            pytest.approx(1.3757, abs=1e-4)
        assert lt["axial_drag_coefficient"] * lt["axial_drag_diameter_m"] / od == \
            pytest.approx(0.2358, abs=1e-4)


def _steep_s_lists():
    lines = _include("A02 Steep S", "07_lines.yml")["Lines"]
    types = _include("A02 Steep S", "05_line_types.yml")["LineTypes"]
    return lines, types


def _chain(types):
    return next(x for x in types if x["Name"] == '2" chain')


def test_blank_drag_diameter_is_the_od_and_compression_flag_is_read():
    lines, types = _steep_s_lists()
    _chain(types).update(NormalDragLiftDiameter=None, AxialDragLiftDiameter=None,
                         CompressionIsLimited=False)
    lt = _arch_moorings(lines, types, "Arch")["line_type"]
    assert lt["normal_drag_diameter_m"] == lt["axial_drag_diameter_m"] == 0.0945
    assert lt["compression_is_limited"] is False


def test_numpy_integer_and_float_inputs_are_accepted():
    lines, types = _steep_s_lists()
    _chain(types).update(NormalDragLiftDiameter=np.float64(0.05), OD=np.float32(0.0945),
                         MassPerUnitLength=np.int64(1))
    lt = _arch_moorings(lines, types, "Arch")["line_type"]
    assert lt["normal_drag_diameter_m"] == 0.05 and lt["mass_per_length_kg_m"] == 1000.0


BAD = [float("nan"), float("inf"), None, True, np.bool_(True), np.ma.masked,
       np.timedelta64(1, "s"), np.datetime64("2026-01-01"), datetime.timedelta(seconds=1),
       datetime.datetime(2026, 1, 1), 1 + 0j, "0.05 m", "1:30"]


@pytest.mark.parametrize("key", ["NormalDragLiftDiameter", "AxialDragLiftDiameter", "OD",
                                 "MassPerUnitLength", "EA"])
@pytest.mark.parametrize("bad", [b for b in BAD if b is not None], ids=repr)
def test_chain_numbers_outside_the_domain_are_refused(key, bad):
    lines, types = _steep_s_lists()
    _chain(types)[key] = bad
    with pytest.raises((TypeError, ValueError)):
        _arch_moorings(lines, types, "Arch")


@pytest.mark.parametrize("bad", [0.0, -0.05])
def test_drag_diameter_must_be_positive(bad):
    lines, types = _steep_s_lists()
    _chain(types)["AxialDragLiftDiameter"] = bad
    with pytest.raises(ValueError, match="positive"):
        _arch_moorings(lines, types, "Arch")


@pytest.mark.parametrize("bad", [None, 1, "Yes", np.bool_(True), float("nan")], ids=repr)
def test_compression_flag_must_be_yes_or_no(bad):
    lines, types = _steep_s_lists()
    _chain(types)["CompressionIsLimited"] = bad
    with pytest.raises(ValueError, match="CompressionIsLimited"):
        _arch_moorings(lines, types, "Arch")


def _tether(lines, name="Tether E"):
    return next(x for x in lines if x["Name"] == name)[
        "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
        "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo"]


@pytest.mark.parametrize("cell, bad", [(4, -10), (4, 361), (5, 999), (5, -1), (3, -0.5),
                                       (1, float("nan")), (2, None), (4, True),
                                       (5, np.timedelta64(1, "s")), (3, "five")])
def test_tether_anchor_outside_the_domain_is_refused(cell, bad):
    lines, _types = _steep_s_lists()
    _tether(lines)[1][cell] = bad
    with pytest.raises((TypeError, ValueError)):
        _arch_moorings(lines, _types, "Arch")


def test_bridle_partway_along_its_tether_is_refused():
    lines, types = _steep_s_lists()
    bridle = _tether(lines, "Bridle NE")
    bridle[1][3] = 10
    with pytest.raises(ValueError, match="End A only"):
        _arch_moorings(lines, types, "Arch")


@pytest.mark.parametrize("bad", [float("nan"), 0, -7.38, True, None, "7.38 m"], ids=repr)
def test_section_length_outside_the_domain_is_refused(bad):
    lines, types = _steep_s_lists()
    next(x for x in lines if x["Name"] == "Bridle NE")[
        "LineType, Length, TargetSegmentLength"][0][1] = bad
    with pytest.raises((TypeError, ValueError)):
        _arch_moorings(lines, types, "Arch")


def _edited(tmp_path, change):
    target = tmp_path / "catalogue"
    shutil.copytree(DATABASE_DIR, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    (row,) = [r for r in data["records"] if r["id"] == "orcina-a02-steep-s"]
    change(row)
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    return target


def _set(path, value):
    def change(row):
        obj = row["arch_moorings"]
        for key in path[:-1]:
            obj = obj[key]
        obj[path[-1]] = value
    return change


def _drop_bridles_of_tether_w(row):
    row["arch_moorings"]["bridles"] = [b for b in row["arch_moorings"]["bridles"]
                                       if b["end_b"]["line"] != "Tether W"]


@pytest.mark.parametrize("change, match", [
    (_set(["tethers", 0, "line_type"], "no such type"), "undefined line type"),
    (_set(["bridles", 0, "line_type"], "no such type"), "undefined line type"),
    (_set(["bridles", 0, "end_b", "line"], "Tether Q"), "names no tether"),
    (_set(["bridles", 0, "end_a", "buoy"], "Other"), "arch_buoy"),
    (_drop_bridles_of_tether_w, "carries no bridle"),
    (_set(["bridles", 1, "line_name"], "Bridle NE"), "unique"),
    (lambda r: r.pop("arch_buoy"), "arch_buoy|required"),
    (_set(["tethers", 0, "end_b", "declination_deg"], 999), "maximum"),
    (_set(["tethers", 0, "end_b", "azimuth_deg"], -10), "minimum"),
    (_set(["line_type", "normal_drag_diameter_m"], 0), "exclusiveMinimum"),
    (_set(["line_type", "compression_is_limited"], "Yes"), "compression_is_limited: type"),
    (_set(["line_type", "compression_is_limited"], 1), "compression_is_limited: type"),
    (lambda r: r["arch_moorings"]["line_type"].pop("axial_drag_diameter_m"), "required"),
    (lambda r: r["arch_moorings"]["line_type"].pop("compression_is_limited"), "required"),
], ids=["tether-type", "bridle-type", "bridle-tether", "bridle-buoy", "tether-no-bridle",
        "duplicate-name", "no-arch-buoy", "declination-999", "azimuth-minus-10",
        "drag-diameter-0", "compression-text", "compression-int", "no-axial-diameter",
        "no-compression-flag"])
def test_loader_refuses_a_broken_arch_moorings_row(tmp_path, change, match):
    with pytest.raises(CatalogueValidationError, match=match):
        load_flexible_rows(_edited(tmp_path, change))


def test_held_catalogue_still_loads():
    assert len([r for r in load_flexible_rows(DATABASE_DIR) if "arch_moorings" in r]) == 4


@pytest.mark.parametrize("key", ["OD", "MassPerUnitLength", "EA"])
def test_chain_number_none_is_refused(key):
    lines, types = _steep_s_lists()
    _chain(types)[key] = None
    with pytest.raises(TypeError, match="real scalar"):
        _arch_moorings(lines, types, "Arch")


# Each '2" chain' input of the held 05_line_types.yml is either held in
# arch_moorings.line_type or named in the gap line by the phrase given here.
# Cs and Ce are slam coefficients for water entry and exit (OrcaFlex help,
# Slammingtheory.htm and Linetypes,Addedmass,inertia,slamdata.htm), not damping.
HELD_CHAIN_KEYS = {"Name", "OD", "MassPerUnitLength", "EA", "EI", "Ca", "Cd",
                   "CompressionIsLimited", "NormalDragLiftDiameter",
                   "AxialDragLiftDiameter"}
GAP_PHRASES = {
    "Category": "category",
    "ID": "inner diameter (ID)",
    "CentreOfMass": "centre of mass",
    "BulkModulus": "bulk modulus",
    "AllowableTension": "allowable tension",
    "MinRadius": "minimum radius",
    "PoissonRatio": "Poisson ratio",
    "ExpansionTable": "expansion table",
    "GJ": "torsional stiffness (GJ)",
    "TensionTorqueCoupling": "tension-torque coupling",
    "OuterContactDiameter": "outer and inner contact diameters",
    "InnerContactDiameter": "outer and inner contact diameters",
    "ClashStiffness": "clash stiffness",
    "Cm": "inertia coefficients (Cm",
    "Cs": "slam coefficients for water entry and exit (Cs, Ce)",
    "Ce": "slam coefficients for water entry and exit (Cs, Ce)",
    "Cl": "lift coefficient (Cl)",
    "StressOD": "stress OD",
    "StressID": "stress ID",
    "AllowableStress": "allowable stress",
    "TensileStressLoadingFactor": "four stress loading factors",
    "BendingStressLoadingFactor": "four stress loading factors",
    "ShearStressLoadingFactor": "four stress loading factors",
    "TorsionalStressLoadingFactor": "four stress loading factors",
    "SeabedLateralFrictionCoefficient": "seabed lateral and axial friction coefficients",
    "SeabedAxialFrictionCoefficient": "seabed lateral and axial friction coefficients",
    "RayleighDampingCoefficients": "Rayleigh damping",
}


def test_chain_gap_line_names_every_input_not_held(rows):
    for row_id, model in ARCH_ROWS.items():
        name = rows[row_id]["arch_moorings"]["line_type"]["name"]
        chain = next(x for x in _include(model, "05_line_types.yml")["LineTypes"]
                     if x["Name"] == name)
        assert set(chain) == HELD_CHAIN_KEYS | set(GAP_PHRASES), row_id
        (gap,) = [g for g in rows[row_id]["gaps"] if "arch chain's line type" in g]
        assert "damping coefficients (Cs, Ce)" not in gap
        for key, phrase in GAP_PHRASES.items():
            assert phrase in gap, (row_id, key)
        assert "y-direction values of EI, Ca and Cd" in gap
        assert chain["EI"][1] is None and chain["Ca"][1] is None and chain["Cd"][1] is None


def test_module_docstring_states_the_steep_s_chain_and_bridge():
    from digitalmodel.riser_database import flexible_riser_cases as frc

    doc = " ".join(frc.__doc__.split())
    start = doc.index("The steep-S row (A02 Steep S")
    steep = doc[start:doc.index("The pliant-S rows", start)]
    assert "whether its compression is limited" in steep
    assert "the Cd apply to these, not to the OD" in steep
    assert "anchor z of a tether is a height above the seabed" in steep
    assert "The bridge writes both rows" in steep
    assert "ARCH_BRIDGE_GAPS" in steep
    assert "the bridge refuses both rows" not in steep
