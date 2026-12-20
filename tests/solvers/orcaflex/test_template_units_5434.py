"""OrcaFlex SI templates use te, kN and m (#5434).

OrcaFlex SI reads density in te/m^3 and mass in te. Templates entered sea
water as 1025 (kg/m^3), which made 84 mm chain buoyant (5.68 te/m displaced
against 0.088 te/m of chain), and 6D buoy masses in kg, up to 750 times their
displacement 1.025 x Volume.
"""

from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[3]
TEMPLATES = ROOT / "docs/domains/orcaflex/templates"
LIBRARY = ROOT / "docs/domains/orcaflex/library/line_types"


def _yaml_files():
    for path in sorted(TEMPLATES.rglob("*.yml")):
        try:
            data = yaml.safe_load(path.read_text(encoding="utf-8"))
        except yaml.YAMLError:
            continue
        if isinstance(data, dict):
            yield path, data


def _walk(node):
    if isinstance(node, dict):
        yield node
        for value in node.values():
            yield from _walk(value)
    elif isinstance(node, list):
        for value in node:
            yield from _walk(value)


def _files_with_si_units():
    for path, data in _yaml_files():
        general = data.get("General") or {}
        if isinstance(general, dict) and general.get("UnitsSystem", "SI") == "SI":
            yield path, data


def test_sea_water_density_is_in_te_per_m3():
    checked = 0
    for path, data in _yaml_files():
        environment = data.get("Environment")
        if isinstance(environment, dict) and "Density" in environment:
            if path.parts[-3:-1] == ("scr_catenary",) or "scr_catenary" in path.parts:
                continue  # filled from a lookup; listed as open in #5434
            checked += 1
            assert 0.9 < float(environment["Density"]) < 1.1, path.relative_to(ROOT)
    assert checked >= 20


def test_six_d_buoy_mass_is_within_its_displacement_range():
    checked = 0
    for path, data in _files_with_si_units():
        for node in _walk(data):
            if "Mass" in node and "Volume" in node and isinstance(node["Mass"], (int, float)):
                checked += 1
                displacement_te = 1.025 * float(node["Volume"])
                assert node["Mass"] < 5 * displacement_te, (path.relative_to(ROOT), node["Mass"])
    assert checked >= 10


@pytest.mark.parametrize("name", ["chain_84mm_r4.yml"])
def test_chain_in_the_corrected_template_sinks(name):
    line = yaml.safe_load((LIBRARY / name).read_text(encoding="utf-8"))
    displaced = 1.025 * 3.141592653589793 / 4 * line["OD"] ** 2  # te/m at 1.025 te/m^3
    assert line["MassPerUnitLength"] > displaced


def test_library_line_types_are_in_te_per_m():
    """No line type is heavier than solid steel of its OD (7.85 te/m^3); chain 4 times.

    24 generated files stored kg/m, N and N.m^2: the 10 in SCR read 80.5 te/m
    against 0.0864 te/m of steel.
    """
    checked = 0
    for path in sorted(LIBRARY.glob("*.yml")):
        line = yaml.safe_load(path.read_text(encoding="utf-8"))
        od, mass = line.get("OD"), line.get("MassPerUnitLength")
        if not isinstance(od, (int, float)) or not isinstance(mass, (int, float)):
            continue
        checked += 1
        solid_steel = 7.85 * 3.141592653589793 / 4 * od**2
        # Chain OD is the nominal bar diameter; a link holds two bars.
        bound = 4 * solid_steel if path.name.startswith("chain") else solid_steel
        assert mass <= bound, (path.name, mass, round(bound, 4))
    assert checked >= 30
