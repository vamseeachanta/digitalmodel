"""Port headings of the OCIMF polar plots mirror the same starboard row (#8591).

Oracle: the mirror rule of #5974, CX(360 - h) = CX(h) and CY(360 - h) = -CY(h),
read from the same tabulated row. The 0 and 180 rows lie on the symmetry axis
and are not mirrored, so each appears once. The table below is synthetic.
"""

import math

import numpy as np
import pytest

pd = pytest.importorskip("pandas")
pytest.importorskip("matplotlib")
pytest.importorskip("plotly")

from digitalmodel.marine_ops.marine_analysis.visualization import ocimf_charts  # noqa: E402
from digitalmodel.marine_ops.marine_analysis.reporting.ocimf_interactive_report import (  # noqa: E402
    OCIMFInteractiveReport,
)


def mirror_port_headings(data):
    """Look the helper up at call time so the plot tests run on old code too."""
    return ocimf_charts.mirror_port_headings(data)


HEADINGS = [15 * i for i in range(13)]  # 0 to 180 in 15-degree steps


def _table(headings=HEADINGS):
    return pd.DataFrame({
        "vessel_type": "tanker",
        "displacement_ratio": 1.0,
        "displacement": 100000.0,
        "heading": headings,
        "CXw": [1.0 + h / 100.0 for h in headings],
        "CYw": [0.3 + h / 100.0 for h in headings],
        "CMw": [0.05 + h / 1000.0 for h in headings],
    })


def _check_mirror(headings, cx, cy):
    """Each port point equals the starboard row it mirrors; 0 and 180 once."""
    rows = {h: (1.0 + h / 100.0, 0.3 + h / 100.0) for h in HEADINGS}
    headings = [round(float(h), 6) for h in headings]
    assert headings.count(180.0) == 1
    assert headings.count(0.0) == 1
    assert len(headings) == 24  # 13 tabulated rows + 11 mirrored (15..165)
    for h, x, y in zip(headings, cx, cy):
        if h <= 180:
            assert (x, y) == pytest.approx(rows[h])
        else:
            sx, sy = rows[360 - h]
            assert (x, y) == pytest.approx((sx, -sy))


def test_helper_345_uses_15_degree_row():
    out = mirror_port_headings(_table())
    _check_mirror(out["heading"], out["CXw"], out["CYw"])
    row = out[out["heading"] == 345].iloc[0]
    assert row["CXw"] == pytest.approx(1.15)
    assert row["CYw"] == pytest.approx(-0.45)
    assert row["CMw"] == pytest.approx(-0.065)


def test_matplotlib_polar_plot_mirrors_same_row(monkeypatch):
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    monkeypatch.setattr(plt, "show", lambda *a, **k: None)
    plt.close("all")
    ocimf_charts.plot_polar_diagrams(_table())
    fig = plt.gcf()
    cx_line = fig.axes[0].lines[0]
    cy_line = fig.axes[1].lines[0]
    headings = np.degrees(cx_line.get_xdata())
    _check_mirror(headings, cx_line.get_ydata(), cy_line.get_ydata())
    plt.close("all")


def test_plotly_polar_plot_mirrors_same_row():
    report = OCIMFInteractiveReport.__new__(OCIMFInteractiveReport)
    report.df = _table()
    fig = report.create_polar_diagrams()
    cx, cy = fig.data[0], fig.data[1]
    _check_mirror(cx.theta, cx.r, cy.r)


def test_full_circle_table_unchanged():
    table = _table([15 * i for i in range(24)])
    out = mirror_port_headings(table)
    assert out.equals(table)


def test_numpy_int32_headings_and_decimal_edge():
    table = _table()
    table["heading"] = np.array(HEADINGS, dtype=np.int32)
    out = mirror_port_headings(table)
    assert len(out) == 24
    # (0.1 + 0.2) * 600 is 180.00000000000003: one rounding step, still on the axis.
    edge_heading = (0.1 + 0.2) * 600
    assert edge_heading != 180.0
    edge = _table([0.0, 90.0, edge_heading])
    out = mirror_port_headings(edge)
    assert len(out) == 4
    assert math.isclose(out["heading"].iloc[-1], 270.0, rel_tol=1e-9)


@pytest.mark.parametrize("column, value", [
    ("heading", np.nan), ("CXw", np.nan), ("CYw", np.inf), ("CMw", np.nan),
    ("heading", -15.0), ("heading", True), ("CXw", "1.0"), ("CYw", 1 + 2j),
    ("heading", None), ("CXw", np.timedelta64(1, "s")),
])
def test_refuses_bad_entries(column, value):
    table = _table().astype({column: object})
    table.at[1, column] = value
    with pytest.raises(ValueError):
        mirror_port_headings(table)


@pytest.mark.parametrize("column", ["heading", "CXw", "CYw"])
def test_refuses_missing_column(column):
    with pytest.raises(ValueError, match=column):
        mirror_port_headings(_table().drop(columns=column))


def test_refuses_non_frame():
    with pytest.raises(TypeError):
        mirror_port_headings({"heading": [0, 15]})


def test_callers_keep_plotting_a_table_with_a_blank_cell(monkeypatch):
    """A blank CXw cell (NaN from a CSV) is a gap: its row and mirror drop out."""
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    table = _table()
    table.loc[table["heading"] == 30, "CXw"] = np.nan
    report = OCIMFInteractiveReport.__new__(OCIMFInteractiveReport)
    report.df = table
    theta = [float(t) for t in report.create_polar_diagrams().data[0].theta]
    assert 30.0 not in theta and 330.0 not in theta and len(theta) == 22

    monkeypatch.setattr(plt, "show", lambda *a, **k: None)
    plt.close("all")
    ocimf_charts.plot_polar_diagrams(table)
    headings = np.round(np.degrees(plt.gcf().axes[0].lines[0].get_xdata()), 6)
    assert 30.0 not in headings and 330.0 not in headings and len(headings) == 22
    plt.close("all")
