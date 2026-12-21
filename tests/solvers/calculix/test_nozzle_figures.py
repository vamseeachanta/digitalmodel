"""Check the plotting inputs independently of any solver run."""

from xml.etree import ElementTree

from examples.calculix.nozzle_figures import DOCS, figures, table


def test_table_reads_signed_samples_in_refinement_order():
    sample = """| h (mm) | Local xy (MPa) | Bricks |
|---:|---:|---:|
| 1 | −3 | 1,000 |
| 0.5 | −4 | 2,000 |
"""
    rows = table(sample, "Local xy (MPa)")
    assert [row["h (mm)"] for row in rows] == [1, 0.5]
    assert [row["Local xy (MPa)"] for row in rows] == [-3, -4]
    assert rows[-1]["Bricks"] == 2000


def test_report_figures_match_saved_tables():
    for name, svg in figures().items():
        assert ElementTree.fromstring(svg).tag == "{http://www.w3.org/2000/svg}svg"
        assert (DOCS / name).read_text(encoding="utf-8") == svg
