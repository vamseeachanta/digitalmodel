"""West Africa (Gulf of Guinea) deepwater clay in the regional soil profiles (#7315).

Source RS01: Torisu, Pereira, De Gennaro, Delage and Puech, Geotechnique 62(9),
767-775 (2012), read in the HAL accepted manuscript hal-01157368, section
"Materials and testing procedures", first paragraph (manuscript p. 6): samples
from 600 to 1,300 m water depth, up to 8 m below the seabed; void ratio 3 - 5;
water content typically 150 - 250 % at the seabed and 100 - 150 % at 8 m;
cu = 5-30 kPa over 20 m depth; sensitivity between 2 and 5.
"""

import datetime
import json
import math
import shutil

import numpy as np
import pytest

from digitalmodel.geotechnical.regional_soil_profiles import (
    DATA_DIR,
    NOT_ESTABLISHED,
    RegionalSoilError,
    expand_soil_cases,
    load_regional_soil_profiles,
    select_profiles,
)

PID = "gulf_of_guinea_deepwater_clay"


@pytest.fixture(scope="module")
def catalogue():
    return load_regional_soil_profiles()


def test_gulf_of_guinea_clay_is_the_west_africa_profile(catalogue):
    assert [p.id for p in select_profiles(catalogue, region="west_africa")] == [PID]
    profile = catalogue.profiles[PID]
    assert profile.soil_type == "clay"
    assert "unit weight" in profile.gaps["total_unit_weight_kn_m3"]


def test_spot_values_match_the_cited_manuscript(catalogue):
    values = catalogue.profiles[PID].values
    su = values["su_range_kpa"]
    assert (su.minimum, su.maximum, su.value) == (pytest.approx(5.0), pytest.approx(30.0), None)
    assert su.depth_range == "0-20 m below seabed"
    assert (values["sensitivity"].minimum, values["sensitivity"].maximum) == (2.0, 5.0)
    assert (values["void_ratio"].minimum, values["void_ratio"].maximum) == (3.0, 5.0)
    for value in values.values():
        assert value.source_id == "RS01"
        assert value.locator == "Materials and testing procedures, para 1 (HAL manuscript p. 6)"
        assert value.confidence_grade == "B"


def test_typical_water_contents_keep_their_qualifier(catalogue):
    values = catalogue.profiles[PID].values
    seabed = values["water_content_at_seabed_percent"]
    assert seabed.value is None and seabed.minimum is None
    assert seabed.printed == "typically 150 to 250 %"
    assert "qualified" in catalogue.profiles[PID].gaps["water_content_at_8_m_percent"]


def test_worked_matrix_bounds_for_the_west_africa_clay(catalogue):
    # 1 profile x 2 estimates x 3 water depths inside the sampled 600 to 1,300 m.
    cases = expand_soil_cases([PID], water_depths_m=[600.0, np.int32(1000), 1300.0],
                              catalogue=catalogue)
    assert len(cases) == 1 * 2 * 3 == 6
    by_id = {c["case_id"]: c for c in cases}
    lower = by_id[f"{PID}-lower-wd1000"]["soil"]
    upper = by_id[f"{PID}-upper-wd600"]["soil"]
    assert lower["region"] == "west_africa"
    assert lower["parameters"]["su_range_kpa"]["value"] == pytest.approx(5.0)
    assert upper["parameters"]["su_range_kpa"]["value"] == pytest.approx(30.0)
    assert upper["parameters"]["sensitivity"]["bound"] == "maximum of printed range"
    assert lower["parameters"]["water_content_at_seabed_percent"]["value"] == NOT_ESTABLISHED


@pytest.mark.parametrize("depths", [
    [math.nan], [math.inf], [True], [np.bool_(True)], [None], [-1.0], [0.0], [1 + 0j],
    [datetime.timedelta(days=1)], [datetime.datetime(2020, 1, 1)], [np.ma.masked], "1000", b"12"])
def test_bad_water_depths_are_refused_for_the_new_profile(catalogue, depths):
    with pytest.raises(RegionalSoilError, match="water_depths_m"):
        expand_soil_cases([PID], water_depths_m=depths, catalogue=catalogue)


def _copy(tmp_path):
    target = tmp_path / "regional_soil_profiles"
    shutil.copytree(DATA_DIR, target)
    return target


def test_row_id_in_both_databases_is_refused(tmp_path):
    target = _copy(tmp_path)
    path = target / "rows.yaml"
    path.write_text(path.read_text(encoding="utf-8").replace("row_id: RP01", "row_id: P01"),
                    encoding="utf-8")
    with pytest.raises(RegionalSoilError, match="P01"):
        load_regional_soil_profiles(target)


def test_missing_rows_file_is_refused(tmp_path):
    target = _copy(tmp_path)
    (target / "rows.yaml").unlink()
    with pytest.raises(RegionalSoilError, match="rows.yaml"):
        load_regional_soil_profiles(target)


def test_locator_mismatch_for_an_added_row_is_refused(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    sources = (target / "sources.yml").read_text(encoding="utf-8")
    (target / "sources.yml").write_text(sources.replace("RP04: ", "RP04: x"), encoding="utf-8")
    assert data["profiles"][-1]["parameters"]["su_range_kpa"] == "RP04"
    with pytest.raises(RegionalSoilError, match="locator for RP04"):
        load_regional_soil_profiles(target)
