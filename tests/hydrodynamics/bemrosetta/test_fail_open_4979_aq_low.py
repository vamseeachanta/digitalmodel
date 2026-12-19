"""Fail-closed regressions for AQ-05, AQ-20 and AQ-24 of issue #4979.

The listings and meshes are synthetic. ANSYS AQWA and WAMIT are not needed.
"""

import numpy as np
import pytest
from click.testing import CliRunner

from digitalmodel.hydrodynamics.aqwa.aqwa_lis_files import AqwaLISFiles
from digitalmodel.hydrodynamics.bemrosetta.cli import cli
from digitalmodel.hydrodynamics.bemrosetta.core.exceptions import ParserError
from digitalmodel.hydrodynamics.bemrosetta.mesh import GDFHandler
from digitalmodel.hydrodynamics.bemrosetta.models import BEMSolverMetadata
from digitalmodel.hydrodynamics.bemrosetta.parsers import AQWAParser

INF = float("inf")
VALUES = "   ".join(["1.00E+05"] * 12)
LISTING = f"""AQWA 19.2
{{depth}}
STRUCTURE NAME: Synthetic

ADDED MASS-VARIATION WITH WAVE PERIOD/FREQUENCY
   22.00   0.286   {VALUES}

DAMPING-VARIATION WITH WAVE PERIOD/FREQUENCY
   22.00   0.286   {VALUES}
"""


# ---- AQ-05: water depth ----


@pytest.mark.parametrize(
    "line, depth, text",
    [
        ("", None, "Not stated in file"),
        ("WATER DEPTH = INFINITE", INF, "Infinite"),
        ("WATER DEPTH = 100.00", 100.0, "100.0 m"),
    ],
)
def test_aq05_missing_depth_is_not_deep_water(tmp_path, line, depth, text):
    path = tmp_path / "a.LIS"
    path.write_text(LISTING.format(depth=line))
    parser = AQWAParser()
    parser.parse(path)
    assert parser.metadata.water_depth == depth
    assert parser.metadata.is_deep_water is (None if depth is None else depth == INF)
    shown = CliRunner().invoke(cli, ["info", str(path)])
    assert shown.exit_code == 0 and f"Water Depth: {text}" in shown.output


@pytest.mark.parametrize("depth", ["0.0", "1.2.3"])
def test_aq05_unusable_depth_is_a_parser_error(tmp_path, depth):
    path = tmp_path / "a.LIS"
    path.write_text(LISTING.format(depth=f"WATER DEPTH = {depth}"))
    with pytest.raises(ParserError, match="metadata"):
        AQWAParser().parse(path)


@pytest.mark.parametrize("depth", [None, INF, 600.0, 100.0])
def test_aq05_depth_survives_a_dictionary_round_trip(depth):
    data = BEMSolverMetadata(water_depth=depth).to_dict()
    assert data["water_depth"] == ("infinite" if depth == INF else depth)
    assert BEMSolverMetadata.from_dict(data).water_depth == depth


def test_aq05_absent_key_is_unknown():
    assert BEMSolverMetadata.from_dict({}).water_depth is None


@pytest.mark.parametrize("depth", [0.0, -10.0, float("nan")])
def test_aq05_invalid_depth_is_refused(depth):
    with pytest.raises(ValueError, match="water_depth"):
        BEMSolverMetadata(water_depth=depth)


# ---- AQ-20: GDF symmetry label ----


@pytest.mark.parametrize(
    "flags, label, copies",
    [("0 0", None, 1), ("1 0", "x", 2), ("0 1", "y", 2), ("1 1", "xy", 4)],
)
def test_aq20_label_names_the_mirrored_axes(tmp_path, flags, label, copies):
    """ISX is the plane x = 0 and ISY is y = 0 (WAMIT v7.4 User Manual, 6.1)."""
    trimesh = pytest.importorskip("trimesh")
    assert trimesh
    from digitalmodel.hydrodynamics.hull_library.curvature_screen import (
        panel_mesh_to_trimesh,
    )

    path = tmp_path / "bottom.gdf"
    path.write_text(f"t\n1.0 9.80665\n{flags}\n1\n0 0 -2\n0 3 -2\n4 3 -2\n4 0 -2\n")
    handler = GDFHandler()
    mesh = handler.read(path)
    assert mesh.symmetry_plane == label
    whole = panel_mesh_to_trimesh(mesh)
    # 4 m by 3 m panel: each mirrored plane doubles the area at the same level.
    assert whole.area == pytest.approx(12.0 * copies)
    assert np.allclose(whole.vertices[:, 2], -2.0)
    rewritten = handler.write(mesh, tmp_path / "out.gdf").read_text().splitlines()
    assert rewritten[2].split() == flags.split()


# ---- AQ-24: rows of an unhandled length ----

CONFIG = {
    "header": {"columns": ["period", "frequency", "a", "b", "c"]},
    "data": {"transform": {"scale": 1, "shift": 1}},
    "key_words": ["TABLE"],
}


def _table(*rows, search=("TABLE",)):
    return AqwaLISFiles().get_data_for_refine_data_line_number(
        ["TABLE", *rows], 1, CONFIG, {"key_words": list(search)}
    )


@pytest.mark.parametrize("row", ["2 3 4 5", "3 4 5", "2 3", "2 3 4 5 6 7", "2 ****** 4 5"])
def test_aq24_numeric_row_of_another_length_is_refused(row):
    with pytest.raises(ValueError, match="values for 5 columns"):
        _table("1 2 3 4 5", row, "6 7 8 9 10")


def test_aq24_text_blank_lines_and_page_mark_are_not_rows():
    rows = ["1 2 3 4 5", "", "UNITS M KN DEG", "6 7 8 9 10"]
    for end in ("END OF THE TABLE IN THIS LISTING", "1"):
        frame = _table(*rows, end, "11 12 13 14 15")
        assert frame["period"].tolist() == [1.0, 6.0]


def test_aq24_rao_continuation_is_still_read():
    frame = _table("1 2 3 4 5", "6 7 8", search=("R.A.O.S-VARIATION",))
    assert frame.values.tolist() == [[1, 2, 3, 4, 5], [1, 2, 6, 7, 8]]
