"""PipeSizing review fixes (#7853): pipe-in-pipe system and coated legacy chain."""

import math

import pytest

from digitalmodel.asset_integrity.custom.PipeSizing import PipeSizing

IN2 = 0.0254**2


def _pipe(od, wt):
    return {"Geometry": {"Nominal_OD": od, "Nominal_ID": None, "Design_WT": wt},
            "Material": {"Material": "steel", "Material_Grade": "G1"}}


def _cfg(inner):
    return {
        "Outer_Pipe": _pipe(0.2, 0.01),
        "Inner_Pipe": _pipe(0.1, 0.008) if inner else None,
        "Material": {"steel": {"E": 200e9, "Rho": 7800.0, "Poissionsratio": 0.3,
                               "Grades": {"G1": {"SMYS": 400e6, "SMUS": 500e6}}}},
    }


def test_pipe_in_pipe_system_sums_both_pipes():
    # Before #7853 this raised KeyError: 'section_properties'.
    out = PipeSizing(_cfg(inner=True)).get_pipe_system_properties()["section_properties"]["pipe"]
    a = math.pi / 4 * (0.2**2 - 0.18**2) + math.pi / 4 * (0.1**2 - 0.084**2)
    i = math.pi / 64 * (0.2**4 - 0.18**4) + math.pi / 64 * (0.1**4 - 0.084**4)
    g = 200e9 / 2.6
    assert out["MassPerUnitLength"] == pytest.approx(7800 * a, rel=1e-12)
    assert out["EA"] == pytest.approx(200e9 * a, rel=1e-12)
    assert out["EI"] == pytest.approx(200e9 * i, rel=1e-12)
    assert out["GJ"] == pytest.approx(g * 2 * i, rel=1e-12)


def test_single_pipe_system_unchanged():
    out = PipeSizing(_cfg(inner=False)).get_pipe_system_properties()["section_properties"]["pipe"]
    assert out["EA"] == pytest.approx(200e9 * math.pi / 4 * (0.2**2 - 0.18**2), rel=1e-12)


def _legacy_cfg():
    return {
        "geometry": {"NominalOD": 10.0, "NominalID": 9.0,
                     "ExternalCoating": {"Thickness": 1.0}, "Strakes": {"BaseThickness": None}},
        "Material": {"Steel": {"Rho": 7800.0}, "ExternalCoating": {"Rho": 900.0},
                     "SeaWater": {"Rho": 1025.0}},
        "default": {"Constants": {"g": 9.81}},
    }


def test_coated_legacy_chain_runs_and_matches_hand_values():
    # Before #7853 insulationSectionProperties raised NameError: sectionProperties.
    cfg = PipeSizing({}).pipeProperties(_legacy_cfg(), 1000.0)
    steel = math.pi / 4 * (100 - 81) * IN2
    coat = math.pi / 4 * (144 - 100) * IN2
    bore = math.pi / 4 * 81 * IN2
    outer = math.pi / 4 * 144 * IN2
    mass = steel * 7800 + coat * 900 + bore * 1000
    assert cfg["equivalentPipe"]["massPerUnitLength"] == pytest.approx(mass, rel=1e-12)
    assert cfg["equivalentPipe"]["weightPerUnitLength"] == pytest.approx(
        (mass - outer * 1025) * 9.81, rel=1e-12)


@pytest.mark.parametrize("field,bad", [
    ("E", True), ("E", None), ("G", 0), ("G", math.nan),
    ("Poissionsratio", -1), ("Poissionsratio", 0.6),
    ("Rho", -7800), ("Rho", "7800"),
])
def test_material_domain_before_mass_and_stiffness(field, bad):
    cfg = _cfg(False)
    cfg["Material"]["steel"][field] = bad
    with pytest.raises(ValueError, match=field):
        PipeSizing(cfg).get_pipe_system_properties()


def test_concentric_walls_cannot_overlap():
    cfg = _cfg(True)
    # Outer bore = 0.2 - 2 * 0.01 = 0.18 m, radial interference 5 mm.
    cfg["Inner_Pipe"]["Geometry"]["Nominal_OD"] = 0.19
    with pytest.raises(ValueError, match="Inner_Pipe"):
        PipeSizing(cfg).get_pipe_system_properties()


@pytest.mark.parametrize("field,bad", [
    ("FluidDensity", -1000), ("FluidDensity", True), ("Steel", 0),
    ("SeaWater", -1025), ("ExternalCoating", True), ("g", 0),
    ("Buoyancy", "False"),
])
def test_legacy_submerged_weight_inputs(field, bad):
    cfg = _legacy_cfg()
    if field in cfg["Material"]:
        cfg["Material"][field]["Rho"] = bad
    if field == "g":
        cfg["default"]["Constants"]["g"] = bad
    with pytest.raises(ValueError, match=field):
        PipeSizing({}).pipeProperties(cfg, bad if field == "FluidDensity" else 1000,
                                      bad if field == "Buoyancy" else False)


def test_empty_bore_remains_valid():
    # 19 and 44 square-inch diameter differences for steel and coating.
    mass = math.pi / 4 * IN2 * (19 * 7800 + 44 * 900)
    result = PipeSizing({}).pipeProperties(_legacy_cfg(), 0)
    assert result["equivalentPipe"]["massPerUnitLength"] == pytest.approx(mass)


@pytest.mark.parametrize("mass,weight", [(-100, 0), (10, math.nan)])
def test_strakes_require_physical_mass_and_finite_weight(mass, weight):
    cfg = _legacy_cfg()
    cfg["geometry"]["Strakes"]["BaseThickness"] = 0.1
    cfg["Material"]["Strakes"] = {"MassPerUnitLength": mass, "WeightPerUnitLength": weight}
    with pytest.raises(ValueError, match="Strakes"):
        PipeSizing({}).pipeProperties(cfg, 1000)


def test_buoyancy_density_cannot_be_negative():
    cfg = _legacy_cfg()
    cfg["LazyWaveCatenaryDefinition"] = {"UniformBuoyancy": {"Thickness": 1.0}}
    cfg["Material"]["Buoyancy"] = {"Rho": -500}
    with pytest.raises(ValueError, match="Buoyancy"):
        PipeSizing({}).pipeProperties(cfg, 1000, True)
