"""Pipe-soil stiffness from soil strength, DNV-RP-F105 (February 2006) Sec. 7.4 (#7315).

Values were read from the free DNV-RP-F105 February 2006 PDF: Table 7-1 and
Table 7-2 (page 36) and Table 7-5 and Table 7-6 (page 38), with the simplified
Sec. 7.4.10 expressions KV = CV / (1 - nu) (2/3 rs + 1/3) sqrt(D) and
KL = CL (1 + nu) (2/3 rs + 1/3) sqrt(D), in kN/m/m with D in metres.
"""

import json
import shutil
import sys
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_pipe_soil_dynamic_stiffness,
)
from digitalmodel.geotechnical.f105_soil_stiffness import (
    DEFAULT_CATALOGUE,
    NOT_ESTABLISHED,
    f105_soil_stiffness,
    soil_class_from_strength,
)

ROOT = Path(__file__).resolve().parents[2]
CATALOGUE = ROOT / "data" / "pipe_soil_dynamic_stiffness"
# class: (CV, CL kN/m^2.5, KV,S min, max kN/m/m, nu), Tables 7-1/7-5 and 7-2/7-6.
TABLES = {
    ("sand", "loose"): (10500, 9000, 250, 250, 0.35),
    ("sand", "medium"): (14500, 12500, 530, 530, 0.35),
    ("sand", "dense"): (21000, 18000, 1350, 1350, 0.35),
    ("clay", "very_soft"): (600, 500, 50, 100, 0.45),
    ("clay", "soft"): (1400, 1200, 160, 260, 0.45),
    ("clay", "firm"): (3000, 2600, 500, 800, 0.45),
    ("clay", "stiff"): (4500, 3900, 1000, 1600, 0.45),
    ("clay", "very_stiff"): (11000, 9500, 2000, 3000, 0.45),
    ("clay", "hard"): (12000, 10500, 2600, 4200, 0.45),
}


def test_catalogue_is_the_default_and_holds_the_nine_classes():
    assert DEFAULT_CATALOGUE == CATALOGUE
    rows = load_pipe_soil_dynamic_stiffness(CATALOGUE)
    got = {
        (r["soil"], r["soil_class"]): (
            r["cv_kn_m2_5"], r["cl_kn_m2_5"], r["static_vertical_stiffness_min_kn_m_m"],
            r["static_vertical_stiffness_max_kn_m_m"], r["poisson_ratio"])
        for r in rows
    }
    assert got == TABLES


def test_medium_sand_drained_hand_value():
    # D 0.5 m, rs 1.5, nu 0.35: (2/3 x 1.5 + 1/3) sqrt(0.5) = 0.9428090.
    out = f105_soil_stiffness("sand", "medium", 0.5, 1.5, drainage="drained")
    assert out["kv_kn_m_m"] == pytest.approx(21031.894, rel=1e-6)
    # Sec. 7.4.11: KL on sand takes loose-sand properties, CL 9000 not 12500.
    assert out["kl_kn_m_m"] == pytest.approx(11455.130, rel=1e-6)
    assert out["lateral_soil_class"] == "loose"
    assert out["static_vertical_stiffness_kn_m_m"] == (530.0, 530.0)
    assert out["poisson_ratio"] == 0.35
    as_class = f105_soil_stiffness("sand", "medium", 0.5, 1.5, drainage="drained",
                                   sand_lateral_as_loose=False)
    assert as_class["kl_kn_m_m"] == pytest.approx(15909.903, rel=1e-6)
    assert as_class["kv_kn_m_m"] == out["kv_kn_m_m"]


def test_firm_clay_undrained_uses_nu_one_half():
    # Sec. 7.4.10: undrained nu = 0.5. D 0.3239 m, rs 1.8.
    out = f105_soil_stiffness("clay", "firm", 0.3239, 1.8, drainage="undrained")
    assert out["poisson_ratio"] == 0.5
    assert out["kv_kn_m_m"] == pytest.approx(5235.924, rel=1e-6)
    assert out["kl_kn_m_m"] == pytest.approx(3403.350, rel=1e-6)
    assert out["lateral_soil_class"] == "firm"  # clay keeps its own class
    assert out["static_vertical_stiffness_kn_m_m"] == (500.0, 800.0)


@pytest.mark.parametrize("ratio", [1.2, 2.0])
def test_specific_mass_ratio_outside_validity_is_refused(ratio):
    with pytest.raises(ValueError, match="1.2 < rs < 2.0"):
        f105_soil_stiffness("sand", "loose", 0.5, ratio, drainage="drained")


@pytest.mark.parametrize(
    "soil, strength, expected",
    [("sand", 28.0, "loose"), ("sand", 41.0, "dense"),
     ("sand", 29.0, "loose"), ("sand", 33.0, "medium"), ("sand", 40.0, "dense"),
     ("clay", 5.0, "very_soft"), ("clay", 20.0, "soft"), ("clay", 75.0, "stiff"),
     ("clay", 300.0, "hard")],
)
def test_class_from_strength(soil, strength, expected):
    assert soil_class_from_strength(soil, strength) == expected


@pytest.mark.parametrize("soil, strength", [("sand", 30.0), ("sand", 25.0), ("sand", 45.0),
                                            ("sand", 36.0), ("clay", 12.5), ("clay", 25.0),
                                            ("clay", 50.0), ("clay", 100.0), ("clay", 200.0)])
def test_shared_edge_or_outside_range_is_not_established(soil, strength):
    # 30 deg closes loose (28-30) and opens medium (30-36); the table does not say which.
    with pytest.raises(ValueError, match=NOT_ESTABLISHED):
        soil_class_from_strength(soil, strength)


def _changed_catalogue(tmp_path, *changes):
    directory = tmp_path / CATALOGUE.name
    shutil.copytree(CATALOGUE, directory)
    path = directory / "data.json"
    document = json.loads(path.read_text(encoding="utf-8"))
    for index, key, value in changes:
        document["records"][index][key] = value
    path.write_text(json.dumps(document), encoding="utf-8")
    return directory


def test_lateral_factor_above_vertical_factor_is_refused(tmp_path):
    directory = _changed_catalogue(tmp_path, (0, "cl_kn_m2_5", 11000))
    with pytest.raises(CatalogueValidationError, match="CL"):
        load_pipe_soil_dynamic_stiffness(directory)


@pytest.mark.parametrize("bad", [True, False, 0, -1, float("inf"), -float("inf"), float("nan"),
                                 None, "5", "", [], 10**500])
def test_clay_strength_must_be_positive_and_finite(bad):
    with pytest.raises(ValueError, match="strength"):
        soil_class_from_strength("clay", bad)


def test_durations_are_not_diameters_or_strengths():
    # Sec. 7.4.10, D = 1 m: 14500 / 0.65 * 4/3 kN/m/m.
    def stiffness(diameter):
        return f105_soil_stiffness("sand", "medium", diameter, 1.5, drainage="drained")

    assert stiffness(np.int64(1))["kv_kn_m_m"] == pytest.approx(29743.589744)
    with pytest.raises(ValueError, match="outer_diameter_m"):
        stiffness(np.timedelta64(1, "ns"))
    with pytest.raises(ValueError, match="strength"):
        soil_class_from_strength("sand", np.timedelta64(33, "ns"))


@pytest.mark.parametrize(("key", "bad"), [
    ("outer_diameter_m", True), ("outer_diameter_m", float("inf")),
    ("outer_diameter_m", 10**500), ("outer_diameter_m", None),
    ("specific_mass_ratio", "1.5"), ("specific_mass_ratio", None),
    ("sand_lateral_as_loose", "False"), ("sand_lateral_as_loose", None),
    ("soil", []), ("soil_class", []), ("directory", None),
    ("specific_mass_ratio", np.timedelta64("NaT")),
])
def test_invalid_stiffness_arguments_name_the_input(key, bad):
    args = dict(soil="sand", soil_class="medium", outer_diameter_m=0.5,
                specific_mass_ratio=1.5, drainage="drained")
    args[key] = bad
    with pytest.raises(ValueError, match=key):
        f105_soil_stiffness(**args)


def test_synthetic_opt_in_requires_a_boolean():
    with pytest.raises(CatalogueValidationError, match="allow_synthetic"):
        load_pipe_soil_dynamic_stiffness(CATALOGUE, allow_synthetic="False")


@pytest.mark.parametrize(("index", "key", "bad"), [
    (0, "friction_angle_min_deg", None),
    (2, "friction_angle_max_deg", None),
    (4, "static_vertical_stiffness_min_kn_m_m", 40),
    (0, "citation_id", "dnv-rp-f105-2006-clay-tables-7-2-7-6"),
    (8, "cv_kn_m2_5", 10**500),
])
def test_invalid_class_data_is_refused(tmp_path, index, key, bad):
    with pytest.raises(CatalogueValidationError):
        load_pipe_soil_dynamic_stiffness(_changed_catalogue(tmp_path, (index, key, bad)))


def test_swapped_class_names_are_refused(tmp_path):
    directory = _changed_catalogue(tmp_path, (0, "soil_class", "medium"), (1, "soil_class", "loose"))
    with pytest.raises(CatalogueValidationError):
        load_pipe_soil_dynamic_stiffness(directory)


def test_overflow_cannot_return_infinite_stiffness(tmp_path):
    directory = _changed_catalogue(tmp_path, (8, "cv_kn_m2_5", sys.float_info.max))
    with pytest.raises(ValueError, match="stiffness"):
        f105_soil_stiffness("clay", "hard", 0.5, 1.5, drainage="undrained", directory=directory)
