"""Public example elevation schematics (#3955): one inline SVG per catalogue row.

Values are compared with an independent read of the committed catalogue CSV and
an XML parse of each figure; the renderer is imported only for its --check mode.
"""
import csv
import html
import importlib.util
import re
import subprocess
import sys
import xml.etree.ElementTree as ET
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
PAGE = ROOT / "docs/domains/risers/public-example-elevations.html"
SVG_NS = "{http://www.w3.org/2000/svg}"
EXPECTED_IDS = [
    "orcaflex_a01_catenary", "orcaflex_a01_lazy_wave", "orcaflex_a01_steep_wave",
    "orcaflex_a01_pliant_wave", "orcaflex_a02_lazy_s_simple", "orcaflex_a02_lazy_s_detailed",
    "orcaflex_a02_steep_s", "orcaflex_a02_pliant_s", "orcaflex_a03_tower_jumper",
    "orcaflex_a05_semisub_catenary", "orcaflex_a05_spar_catenary",
    "orcaflex_a05_fpso_lazy_wave", "orcaflex_b01_drilling", "orcaflex_b06_running_bop",
]


def _catalog():
    with (ROOT / "data/riser_database/config_catalog.csv").open(newline="", encoding="utf-8") as fh:
        return {r["config_id"]: r for r in csv.DictReader(fh)
                if r["analysis_kind"] == "orcaflex_public_example"}


def _figures():
    text = PAGE.read_text(encoding="utf-8")
    return re.findall(r'<figure id="([^"]+)">\n(<svg.*?</svg>)\n<figcaption>(.*?)</figcaption>\n</figure>',
                      text, flags=re.S)


def test_one_figure_per_public_example_row_in_selection_order():
    figures = _figures()
    assert [f[0] for f in figures] == EXPECTED_IDS
    assert set(EXPECTED_IDS) == set(_catalog())


@pytest.mark.parametrize("number,config_id", list(enumerate(EXPECTED_IDS, start=1)))
def test_figure_matches_catalogue_and_uses_current_color(number, config_id):
    row = _catalog()[config_id]
    _, svg, caption = _figures()[number - 1]
    root = ET.fromstring(svg)
    assert root.get("data-topology") == row["riser_type"]
    for element in root.iter():
        for attr in ("fill", "stroke"):
            assert element.get(attr) in (None, "none", "currentColor"), (element.tag, attr)
        assert element.get("style") is None
        if element.tag == SVG_NS + "rect":  # no background panel
            assert float(element.get("width")) < 420 and float(element.get("height")) < 240
    assert not re.search(r"#[0-9a-fA-F]{3,6}\b|rgb\(", svg)
    depth = next(t for t in root.iter(SVG_NS + "text") if t.get("class") == "depth")
    assert depth.text == f'{row["water_depth_m"]} m'
    wall = f'{float(row["wt_mm"]):.3f} mm' if row["wt_mm"] else "not established"
    assert caption.startswith(f"Figure {number}. <code>{config_id}</code> ({row['riser_type']})")
    names = row["notes"].removeprefix("public example; bare ").removesuffix("; catalogue only")
    bare, line = names.split(" on ")
    assert f"line {line}, bare section {bare}." in html.unescape(caption)
    split_at_arch = config_id in {
        "orcaflex_a02_lazy_s_detailed", "orcaflex_a02_steep_s", "orcaflex_a02_pliant_s",
    }
    assert ("The selected upper line ends at the arch." in caption) == split_at_arch
    assert ("A separate lower line continues to the seabed." in caption) == split_at_arch
    assert f'water depth {row["water_depth_m"]} m, OD {row["od_mm"]} mm, wall {wall}.' in caption
    assert f'Source: <code>{row["source_path"]}</code>' in caption
    assert (ROOT / row["source_path"]).is_file()


def test_each_riser_type_has_a_distinct_topology():
    shapes = {}
    for _, svg, _ in _figures():
        root = ET.fromstring(svg)
        riser = next(p for p in root.iter(SVG_NS + "path") if p.get("class") == "riser")
        shapes.setdefault(root.get("data-topology"), set()).add(riser.get("d"))
    assert len(shapes) == 10 and all(len(d) == 1 for d in shapes.values())
    assert len({next(iter(d)) for d in shapes.values()}) == 10


def test_page_carries_no_local_paths_or_urls_beyond_svg_namespace():
    text = PAGE.read_text(encoding="utf-8").replace('xmlns="http://www.w3.org/2000/svg"', "")
    assert not re.search(r"(?i)https?://|[a-z]:\\|/home/|/mnt/|\\\\", text)
    assert b"\r\n" not in PAGE.read_bytes()


def test_riser_database_doc_links_the_schematics():
    doc = (ROOT / "docs/riser_database.md").read_text(encoding="utf-8")
    assert "domains/risers/public-example-elevations.html" in doc
    assert "elevation sketches remain a separate documentation slice" not in doc
    reproduce = doc.split("## Reproduce\n", 1)[1]
    commands = reproduce.split("```bash\n", 1)[1].split("```", 1)[0].splitlines()
    script = "scripts/riser_database/build_public_example_elevations.py"
    generate = f"PYTHONPATH=src uv run python {script}"
    assert commands.index(generate) < min(i for i, cmd in enumerate(commands) if cmd.endswith(" --check"))
    assert generate + " --check" in commands
    subprocess.run([sys.executable, script, "--check"], cwd=ROOT, check=True)


def test_check_mode_detects_drift_without_writing(tmp_path, monkeypatch):
    spec = importlib.util.spec_from_file_location(
        "public_example_schematics", ROOT / "scripts/riser_database/build_public_example_schematics.py")
    renderer = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(renderer)
    assert renderer.main(["--check"]) == 0
    page = tmp_path / PAGE.name
    page.write_bytes(PAGE.read_bytes() + b"stale\n")
    monkeypatch.setattr(renderer, "OUT_PATH", page)
    before = (page.read_bytes(), page.stat().st_mtime_ns)
    assert renderer.main(["--check"]) == 1
    assert (page.read_bytes(), page.stat().st_mtime_ns) == before
