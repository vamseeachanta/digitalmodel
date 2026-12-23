"""Issue #5705: DNV-RP-C205 register entries checked against the public October 2010 copy.

Source: rules.dnv.com/docs/pdf/DNVPM/codes/docs/2010-10/RP-C205.pdf. Each assertion
pins a clause, page or value read from that copy.
"""
from digitalmodel.current_loads.sources import load_register as current_register
from digitalmodel.wave_loads.codes import reference_bases
from digitalmodel.wave_loads.sources import load_register as wave_register
from digitalmodel.wind.sources import load_register as wind_register


def test_wave_theory_chart_is_figure_3_2():
    entry = wave_register()["dnv.theory.chart"]
    assert "Figure 3-2, p. 25" in entry.clause and "Sec. 3.2.1" in entry.clause
    assert entry.clause_status == "confirmed"


def test_ursell_limit_clause():
    entry = wave_register()["dnv.theory.ursell_limit"]
    assert entry.value == 30.0
    assert entry.clause.startswith("Sec. 3.2.3.6, p. 27")


def test_doppler_is_a_module_rule_in_the_dnv_rows():
    reg = wave_register()
    assert "Doppler" not in reg["dnv.current.combination"].value
    assert "6.1.2.3, p. 52" in reg["dnv.current.combination"].clause
    assert "4.1.5, p. 45" in reg["dnv.current.combination"].clause
    assert reg["module.current.doppler_dnv_rows"].document.startswith("digitalmodel.wave_loads module rule")
    dnv_rows = [b for b in reference_bases() if b.code.startswith("DNV")]
    assert dnv_rows and all(b.doppler and "module.current.doppler_dnv_rows" in b.register_keys for b in dnv_rows)


def test_design_wave_entries_stay_to_verify_with_their_clause():
    reg = wave_register()
    assert "3.5.11.5, p. 36" in reg["dnv.design_wave.hmax_over_hs"].clause
    assert "3.7.4.1-3.7.4.2" in reg["dnv.design_wave.thmax_over_tp"].clause
    assert "3.3.4, p. 29" in reg["dnv.kinematics_factor"].clause
    for key in ("dnv.design_wave.hmax_over_hs", "dnv.design_wave.thmax_over_tp", "dnv.kinematics_factor"):
        assert reg[key].clause_status == "to verify"


def test_seawater_density_basis_is_recorded():
    for reg in (wave_register(), current_register()):
        entry = reg["fluid.seawater_density"]
        assert entry.value == 1025.0
        assert "Table F-1, p. 123" in entry.clause
        assert entry.document.endswith("module rule")


def test_seawater_viscosity_table_f1():
    entry = current_register()["fluid.seawater_kinematic_viscosity"]
    assert entry.value == 1.19e-6  # Table F-1, sea water, 15 degC
    assert entry.clause_status == "confirmed"


def test_dnv_wind_profile_table_2_1():
    reg = wind_register()
    exponent = reg["profile.dnv.power_exponent"].require()
    z0 = reg["profile.dnv.roughness_z0"].require()
    assert exponent["open_sea_with_waves"] == 0.12
    assert exponent["city_centres"] == 0.40
    assert z0["open_sea_without_waves"] == 1.0e-4
    assert z0["open_sea_with_waves"] == [1.0e-4, 1.0e-2]
    assert z0["forests_and_suburbs"] == 0.3
    assert reg["profile.dnv.roughness_z0"].source.locator == "2.3.2.4-2.3.2.10, Table 2-1, p. 16"
