# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""A02 mid-water Arch buoy in the umbilical catalogue (#7296).

Comparator: the held Orcina A02 Steep S and Pliant S model files,
``08_buoys.yml`` (6D buoy "Arch") and ``07_lines.yml`` (the Arch end of
"Umb upper" and "Umb lower"), OrcaFlex SI units (m, te). Net buoyancy is a
hand value: 147 m^3 x 1025 kg/m^3 - 99 te = 150,675 - 99,000 = 51,675 kg.
The initial attitude (2.78721094375088, -1.7634032629383, 10 deg) is read
from ``InitialAttitude`` of the same "Arch" rows.
"""

import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.subsea.umbilicals import umbilical_catalogue as uc

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "data/umbilicals"
EXAMPLES = ROOT / "docs/domains/orcaflex/examples/modular/A02"
# configuration id -> (model folder, line name, line end on the arch)
ARCH_ENDS = {
    "a02-umb-upper": ("A02 Steep S", "Umb upper", "End B"),
    "a02-umb-lower": ("A02 Steep S", "Umb lower", "End A"),
    "a02-pliant-s-umb-upper": ("A02 Pliant S", "Umb upper", "End B"),
    "a02-pliant-s-umb-lower": ("A02 Pliant S", "Umb lower", "End A"),
}


def _model(folder, part):
    return yaml.safe_load((EXAMPLES / folder / "includes" / part).read_text(encoding="utf-8"))


def _expected(folder, line_name, line_end):
    (buoy,) = [b for b in _model(folder, "08_buoys.yml")["6DBuoys"] if b["Name"] == "Arch"]
    (line,) = [x for x in _model(folder, "07_lines.yml")["Lines"] if x["Name"] == line_name]
    key = next(k for k in line if k.startswith("Connection,"))
    end = line[key][0 if line_end == "End A" else 1]
    assert end[0] == "Arch"
    return {
        "buoy": "Arch",
        "buoy_type": "lumped",
        "connection": buoy["Connection"].lower(),
        "mass_kg": buoy["Mass"] * 1000.0,
        "volume_m3": float(buoy["Volume"]),
        "initial_position_m": [float(v) for v in buoy["InitialPosition"]],
        "initial_attitude_deg": [float(v) for v in buoy["InitialAttitude"]],
        "line_end": line_end,
        "position_on_buoy_m": [float(v) for v in end[1:4]],
    }


@pytest.fixture(scope="module")
def catalogue():
    return uc.load_umbilicals(DIRECTORY)


def test_arch_buoy_matches_the_source_models(catalogue):
    configs = catalogue["configurations"]
    with_arch = {cid for cid, row in configs.items() if "arch_buoy" in row}
    assert with_arch == set(ARCH_ENDS)
    for config_id, (folder, line_name, line_end) in ARCH_ENDS.items():
        arch = configs[config_id]["arch_buoy"]
        expected = _expected(folder, line_name, line_end)
        # hydrodynamics, tethers and bridles: test_umbilical_arch_moorings_7296.py
        moorings = {"hydrodynamics", "tether_line_type", "tethers", "bridles"}
        assert arch.keys() - moorings == expected.keys(), config_id
        for key, value in expected.items():
            assert arch[key] == pytest.approx(value, rel=1e-12, abs=1e-12) if not isinstance(
                value, str) else arch[key] == value, (config_id, key)


def test_arch_spot_values(catalogue):
    # A02 Steep S 08_buoys.yml "Arch": Mass 99 te, Volume 147 m^3, Connection Free.
    arch = catalogue["configurations"]["a02-umb-upper"]["arch_buoy"]
    assert arch["mass_kg"] == 99_000.0
    assert arch["volume_m3"] == 147.0
    assert arch["connection"] == "free"
    # 07_lines.yml: Umb upper End B at z 0.127 m, Umb lower End A at z 0.178 m on the Arch.
    assert arch["position_on_buoy_m"] == [0.0, 0.0, 0.127]
    lower = catalogue["configurations"]["a02-umb-lower"]["arch_buoy"]
    assert lower["position_on_buoy_m"][2] == pytest.approx(0.178, abs=1e-12)


def test_case_spec_carries_arch_and_net_buoyancy():
    spec = uc.base_case_spec("a02-pliant-s-umb-upper", DIRECTORY)
    arch = spec["structure"]["arch_buoy"]
    assert arch["displaced_mass_kg"] == pytest.approx(150_675.0, rel=1e-12)
    assert arch["net_buoyancy_kg"] == pytest.approx(51_675.0, rel=1e-12)
    assert "breaking load" in arch["note"]
    assert "arch_buoy" not in uc.base_case_spec("a04-umb", DIRECTORY)["structure"]


def test_arch_buoy_must_be_the_line_end_it_names(tmp_path):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    row = next(r for r in data["configurations"] if r["id"] == "a02-umb-upper")
    row["arch_buoy"]["line_end"] = "End A"
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="arch buoy"):
        uc.load_umbilicals(directory)


def test_arch_load_frames_in_catalogue_and_schema():
    schema = json.loads((DIRECTORY / "schema.json").read_text(encoding="utf-8"))
    fields = schema["properties"]["configurations"]["items"]["properties"]
    hydro = fields["arch_buoy"]["properties"]["hydrodynamics"]
    # OrcaFlex 6D buoys, Applied loads. Yaw rotates only the local load axes.
    for text in (uc.__doc__, hydro["description"]):
        description = " ".join(text.lower().split())
        assert "global forces and moments use global axes" in description
        assert "local forces and moments use buoy axes" in description
        assert "both origins are relative to the buoy" in description
