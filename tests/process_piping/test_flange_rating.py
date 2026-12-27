"""ASME B16.5 pressure-temperature rating lookup from a user-supplied table (#3844).

Test table: tests/process_piping/data/b16_5_group_1_1_test_values.yaml.
Test values typed from memory, not a licensed table; confirm against the
cited edition. Group 1.1, psig at deg F:
    Class 150: 285 at 100, 260 at 200, 230 at 300.
    Class 300: 740 at 100, 680 at 200, 655 at 300.
"""

from pathlib import Path

import pytest

from digitalmodel.process_piping import hydrotest_pressure
from digitalmodel.process_piping.flange_rating import (
    PSI_TO_PA,
    hydrotest_with_flange_limit,
    load_rating_table,
    rated_pressure,
    rating_table_from_mapping,
    select_class,
    shell_test_pressure,
)

TABLE_PATH = Path(__file__).parent / "data" / "b16_5_group_1_1_test_values.yaml"
MIN_ROW = "Min. to 100 F"


@pytest.fixture
def table():
    return load_rating_table(TABLE_PATH)


@pytest.fixture
def min_table(table):
    return rating_table_from_mapping(
        {
            "edition": "test edition, Min. to 100 F lowest row",
            "lowest_row": MIN_ROW,
            "group": table.group,
            "source": table.source,
            "classes": {
                c: {"temperatures_f": list(r.temperatures_f),
                    "pressures_psig": list(r.pressures_psig)}
                for c, r in table.classes.items()
            },
        }
    )


def _mapping(**changes):
    base = {
        "edition": "test edition",
        "lowest_row": "-20 to 100 F",
        "group": "1.1",
        "source": "test",
        "classes": {150: {"temperatures_f": [100, 200, 300],
                          "pressures_psig": [285, 260, 230]}},
    }
    base.update(changes)
    return base


# Item 1: table loader and refusals


def test_loader_reads_edition_group_and_classes(table):
    assert table.edition == "test edition, -20 to 100 F lowest row"
    assert table.group == "1.1"
    assert sorted(table.classes) == [150, 300]
    assert table.classes[300].pressures_psig == (740.0, 680.0, 655.0)


@pytest.mark.parametrize("edition", [None, "", "  "])
def test_table_without_edition_is_refused(edition):
    data = _mapping(edition=edition)
    with pytest.raises(ValueError, match="edition"):
        rating_table_from_mapping(data)


def test_table_without_known_lowest_row_is_refused():
    with pytest.raises(ValueError, match="lowest_row"):
        rating_table_from_mapping(_mapping(lowest_row="unknown"))


@pytest.mark.parametrize("temps", [[100, 200, 200], [100, 300, 200]])
def test_non_increasing_temperatures_are_refused(temps):
    data = _mapping(classes={150: {"temperatures_f": temps,
                                   "pressures_psig": [285, 260, 230]}})
    with pytest.raises(ValueError, match="increase"):
        rating_table_from_mapping(data)


def test_pressure_rising_with_temperature_is_refused():
    data = _mapping(classes={150: {"temperatures_f": [100, 200, 300],
                                   "pressures_psig": [285, 290, 230]}})
    with pytest.raises(ValueError, match="rise"):
        rating_table_from_mapping(data)


def test_mismatched_lengths_are_refused():
    data = _mapping(classes={150: {"temperatures_f": [100, 200],
                                   "pressures_psig": [285, 260, 230]}})
    with pytest.raises(ValueError, match="same length"):
        rating_table_from_mapping(data)


# Item 2: interpolation and the upper limit


def test_class_150_at_250f_interpolates_to_245(table):
    """Class 150 at 250 F: 260 + (230 - 260) x 50 / 100 = 245.0 psig."""
    result = rated_pressure(table, 150, 250)
    assert result.rated_pressure_psig == pytest.approx(245.0)
    assert result.edition == table.edition
    assert result.group == "1.1"


def test_class_300_at_250f_interpolates_to_667_5(table):
    """Class 300 at 250 F: 680 + (655 - 680) x 50 / 100 = 667.5 psig."""
    assert rated_pressure(table, 300, 250).rated_pressure_psig == pytest.approx(667.5)


def test_tabulated_point_is_returned_exactly(table):
    """Class 300 at 200 F is a tabulated point: 680 psig."""
    assert rated_pressure(table, 300, 200).rated_pressure_psig == 680.0


def test_above_top_temperature_is_refused(table):
    with pytest.raises(ValueError, match="above the highest"):
        rated_pressure(table, 150, 301)


def test_unknown_class_is_refused(table):
    with pytest.raises(ValueError, match="Class 600"):
        rated_pressure(table, 600, 250)


# Item 3: edition rule for the lowest row


def test_old_edition_uses_lowest_row_from_minus_20_to_100f(table):
    """'-20 to 100 F' row: at -20 F and at 50 F Class 300 rates 740 psig."""
    assert rated_pressure(table, 300, -20).rated_pressure_psig == 740.0
    assert rated_pressure(table, 300, 50).rated_pressure_psig == 740.0


def test_old_edition_refuses_below_minus_20f(table):
    """'-20 to 100 F' edition: -40 F is below the row and is refused."""
    with pytest.raises(ValueError, match="-20"):
        rated_pressure(table, 300, -40)


def test_min_edition_requires_minimum_temperature_basis(min_table):
    """'Min.' edition at -40 F without a stated minimum and basis is refused."""
    with pytest.raises(ValueError, match="minimum design metal temperature"):
        rated_pressure(min_table, 300, -40)
    with pytest.raises(ValueError, match="basis"):
        rated_pressure(min_table, 300, -40,
                       minimum_design_metal_temperature_f=-50)


def test_min_edition_returns_100f_rating_at_minus_40f(min_table):
    """'Min.' edition at -40 F: Class 300 uses the 100 F rating, 740 psig."""
    result = rated_pressure(
        min_table, 300, -40,
        minimum_design_metal_temperature_f=-50,
        minimum_temperature_basis="B31.3-2024 323.2.2 impact-test exemption",
    )
    assert result.rated_pressure_psig == 740.0
    assert result.edition == min_table.edition
    assert result.minimum_temperature_basis.startswith("B31.3")
    assert any("piping code" in note for note in result.notes)


def test_min_edition_refuses_below_stated_minimum(min_table):
    with pytest.raises(ValueError, match="below the stated minimum"):
        rated_pressure(min_table, 300, -60,
                       minimum_design_metal_temperature_f=-50,
                       minimum_temperature_basis="B31.3 323.2.2")


# Item 4: lowest passing class with utilisation


def test_design_500_psig_at_250f_selects_class_300(table):
    """500 psig at 250 F: Class 150 fails (500 > 245.0);
    Class 300 passes, utilisation 500 / 667.5 = 0.749; lowest class 300."""
    result = select_class(table, 500, 250)
    assert result.lowest_passing_class == 300
    assert result.edition == table.edition
    by_class = {c.pressure_class: c for c in result.checks}
    assert not by_class[150].passes
    assert by_class[150].utilisation == pytest.approx(500 / 245.0)
    assert by_class[300].passes
    assert by_class[300].utilisation == pytest.approx(0.749, abs=5e-4)


def test_no_passing_class_reports_none(table):
    result = select_class(table, 700, 250)
    assert result.lowest_passing_class is None
    assert all(not c.passes for c in result.checks)


def test_rating_equal_to_design_pressure_passes(table):
    """245.0 psig at 250 F equals the Class 150 rating: utilisation 1.000."""
    assert select_class(table, 245.0, 250).lowest_passing_class == 150


# Item 5: shell test and hand-off


def test_shell_test_class_300_is_1125_psig(table):
    """1.5 x 740 = 1110 psig, rounded up to the next 25 psi: 1125 psig."""
    result = shell_test_pressure(table, 300)
    assert result.unrounded_psig == pytest.approx(1110.0)
    assert result.shell_test_psig == 1125.0
    assert result.shell_test_pa == pytest.approx(1125.0 * PSI_TO_PA)
    assert result.edition == table.edition


def test_shell_test_exact_multiple_is_not_raised(table):
    """Class 150: 1.5 x 285 = 427.5 -> 450 psig; a multiple of 25 stays."""
    assert shell_test_pressure(table, 150).shell_test_psig == 450.0
    data = _mapping(classes={150: {"temperatures_f": [100, 200],
                                   "pressures_psig": [300, 260]}})
    exact = rating_table_from_mapping(data)
    assert shell_test_pressure(exact, 150).shell_test_psig == 450.0


def test_hand_off_matches_direct_hydrotest_call(table):
    """The shell test (1125 psig = 7.756 MPa) becomes the component limit."""
    kwargs = dict(
        design_pressure_pa=3.0e6,
        design_allowable_pa=138e6,
        test_allowable_pa=138e6,
        design_temperature_k=373.15,
        test_temperature_k=293.15,
        outside_diameter_m=0.1683,
        minimum_test_wall_m=0.0061,
        test_yield_pa=240e6,
        other_longitudinal_stress_pa=0.0,
    )
    shell = shell_test_pressure(table, 300)
    via = hydrotest_with_flange_limit(shell, **kwargs)
    direct = hydrotest_pressure(component_test_limit_pa=1125.0 * PSI_TO_PA, **kwargs)
    assert via == direct
    assert via.target_pressure_pa == pytest.approx(4.5e6)
    assert via.component_limit_satisfied


def test_duplicate_yaml_rating(tmp_path):
    path = tmp_path / "ratings.yaml"
    path.write_text(TABLE_PATH.read_text().replace("300:", "150:"))
    with pytest.raises(ValueError, match="duplicate"):
        load_rating_table(path)


@pytest.mark.parametrize("temp, minimum", [(0, 32), (100, 120)])
def test_mdmt_governs_every_row(table, min_table, temp, minimum):
    with pytest.raises(ValueError, match="below the stated"):
        select_class(table if temp == 0 else min_table, 250, temp,
                     minimum_design_metal_temperature_f=minimum, minimum_temperature_basis="design")


def test_pressure_mapping_is_not_an_array():
    data = _mapping()
    data["classes"][150]["pressures_psig"] = {300: 230, 200: 260, 100: 285}
    with pytest.raises(ValueError, match="pressures_psig"):
        rating_table_from_mapping(data)


def test_b16_5_scope_excludes_class_200():
    with pytest.raises(ValueError, match="200"):
        rating_table_from_mapping(_mapping(classes={200: {"temperatures_f": [100],
                                                          "pressures_psig": [400]}}))
