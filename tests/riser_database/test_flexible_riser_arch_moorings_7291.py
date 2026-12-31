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
