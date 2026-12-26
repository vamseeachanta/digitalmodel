"""A02 pliant-S flexible riser rows through the OrcaFlex bridge (#7291).

Comparator: the held public Orcina A02 Pliant S model,
docs/domains/orcaflex/examples/modular/A02/A02 Pliant S/includes/: 11_links.yml
(tethers '10" tether East' and '10" tether West', from the seabed anchor to
the lower line at 55.4166666666667 m from End B, unstretched 2.2 m, stiffness
545e3 kN), 07_lines.yml and 08_buoys.yml (6D buoy 'Arch'), OrcaFlex SI units
(m, te, kN). The test reads the files itself; it does not call extract_row.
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
MODEL = ROOT / "docs/domains/orcaflex/examples/modular/A02/A02 Pliant S/includes"
WAVES = [{"name": "source", "height_m": 7.0, "period_s": 8.0}]
LINK_CONNECTION = "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"
ROWS = [
    ("orcina-a02-pliant-s", '10" upper East', '10" lower East', '10" tether East'),
    ("orcina-a02-pliant-s-west", '10" upper West', '10" lower West', '10" tether West'),
]


def _example(part):
    return yaml.safe_load((MODEL / part).read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_flexible_rows(DATABASE_DIR)}


def _spec(row):
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    (case,) = expand_cases([row], waves=WAVES, vessel_offsets_m=[0.0])
    return case, ProjectInputSpec.model_validate(to_modular_spec(case))


@pytest.mark.parametrize("row_id, upper, lower, link_name", ROWS)
def test_pliant_s_row_writes_the_lower_line_tether_link(rows, row_id, upper, lower, link_name):
    held = {x["Name"]: x for x in _example("11_links.yml")["Links"]}[link_name]
    on_line, anchor = held[LINK_CONNECTION]
    _, spec = _spec(rows[row_id])
    (link,) = spec.riser.links
    assert link.name == link_name
    assert link.link_type.value == "tether"
    ends = {c.object_name: c for c in link.connections}
    assert set(ends) == {"Anchored", lower}
    assert [ends["Anchored"].x, ends["Anchored"].y, ends["Anchored"].z] == pytest.approx(anchor[1:4])
    assert [ends[lower].x, ends[lower].y] == [0.0, 0.0]
    assert ends[lower].z == pytest.approx(on_line[3])  # 55.4166666666667 m
    assert ends[lower].z_relative_to == on_line[4] == "End B"
    assert link.unstretched_length == held["UnstretchedLength"] == 2.2
    assert link.stiffness == pytest.approx(float(held["Stiffness"]))  # 545e3 kN
    by_name = {line.name for line in spec.riser.lines}
    assert {upper, lower, "Tether East", "Tether West"} <= by_name
    (buoy,) = spec.riser.buoys
    assert buoy.name == "Arch"


@pytest.mark.parametrize("row_id, upper, lower, link_name", ROWS)
def test_pliant_s_row_builds_with_the_link(rows, tmp_path, row_id, upper, lower, link_name):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator

    case, spec = _spec(rows[row_id])
    out = tmp_path / case["case_id"]
    ModularModelGenerator.from_spec(spec).generate(out)
    (written,) = yaml.safe_load((out / "includes" / "08_riser_links.yml").read_text())["Links"]
    assert written["Name"] == link_name
    assert written[LINK_CONNECTION][1][0] == lower
    assert written[LINK_CONNECTION][1][3] == pytest.approx(55.4166666666667)
    assert written[LINK_CONNECTION][1][-1] == "End B"
    assert spec.metadata.description.endswith("pliant_s riser on a mid-water arch")
