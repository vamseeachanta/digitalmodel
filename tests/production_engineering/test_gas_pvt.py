"""Golden cases for gas pseudo-criticals, z factor and viscosity (#7824).

The expected values were computed by evaluating the legacy workbooks' own
formulas, with the two documented corrections, on synthetic inputs; they are
transcribed from issue #7824. They check the port against the workbook method,
not against laboratory PVT data.
"""

import math

import pytest

from digitalmodel.production_engineering.gas_pvt import (
    brill_beggs_coefficients,
    gas_density_lbm_ft3,
    gas_viscosity_ckb,
    gas_viscosity_one_atm,
    pseudo_critical_sour,
    pseudo_critical_standing,
    z_brill_beggs,
    z_hall_yarborough,
)

RTOL = 1e-6

# (T_F, p_psia, sg, y_N2, y_CO2, y_H2S)
INPUTS = [
    (150, 1500, 0.66, 0.01, 0.03, 0.0),
    (220, 3000, 0.75, 0.015, 0.04, 0.03),
    (110, 800, 0.6, 0.0, 0.0, 0.0),
    (250, 4500, 0.9, 0.0, 0.12, 0.06),
]

EXPECTED = {
    "Tpc_R": [371.613, 401.992, 357.57, 450.282],
    "Ppc_psia": [681.133, 698.2005, 673, 747.202],
    "Tpr": [1.64149263, 1.69157595, 1.59409346, 1.57678966],
    "Ppr": [2.20221308, 4.29676003, 1.18870728, 6.02246782],
    "Y": [0.07894674, 0.14754044, 0.04255108, 0.22541472],
    "z_hy": [0.86656268, 0.8628509, 0.90859803, 0.88387165],
    "rho": [5.05672272, 10.35384395, 2.50240936, 17.42493781],
    "bb_A": [0.48873869, 0.51100026, 0.46636076, 0.45784731],
    "bb_B": [0.76414138, 1.77567758, 0.3759318, 3.64580036],
    "bb_C": [0.06312354, 0.05894672, 0.06719559, 0.0687124],
    "bb_D": [0.99482126, 1.00844559, 0.9840044, 0.98054588],
    "z_bb": [0.86529459, 0.85023918, 0.91243902, 0.87161091],
    "mu1_unc": [0.01165717, 0.01237594, 0.01129618, 0.01227796],
    "mu1_cor": [0.01187581, 0.0127882, 0.01129618, 0.01317739],
    "ln_ratio": [0.71374031, 0.96144167, 0.54808255, 1.20052787],
    "mu_g": [0.01477059, 0.01977274, 0.01225877, 0.02776121],
}

CASES = list(range(4))


def _ex(key, i):
    return EXPECTED[key][i]


@pytest.mark.parametrize("i", CASES)
def test_pseudo_critical_sour(i):
    _, _, sg, yn2, yco2, yh2s = INPUTS[i]
    tpc, ppc = pseudo_critical_sour(sg, yn2, yco2, yh2s)
    assert tpc == pytest.approx(_ex("Tpc_R", i), rel=RTOL)
    assert ppc == pytest.approx(_ex("Ppc_psia", i), rel=RTOL)


@pytest.mark.parametrize("i", CASES)
def test_hall_yarborough_and_density(i):
    t_f, p, sg, yn2, yco2, yh2s = INPUTS[i]
    tpc, ppc = pseudo_critical_sour(sg, yn2, yco2, yh2s)
    t_r = t_f + 460.0
    assert t_r / tpc == pytest.approx(_ex("Tpr", i), rel=RTOL)
    assert p / ppc == pytest.approx(_ex("Ppr", i), rel=RTOL)
    z, y = z_hall_yarborough(t_r, p, tpc, ppc)
    assert y == pytest.approx(_ex("Y", i), rel=RTOL)
    assert z == pytest.approx(_ex("z_hy", i), rel=RTOL)
    assert gas_density_lbm_ft3(sg, p, z, t_r) == pytest.approx(_ex("rho", i), rel=RTOL)


@pytest.mark.parametrize("i", CASES)
def test_brill_beggs(i):
    t_f, p, sg, yn2, yco2, yh2s = INPUTS[i]
    tpc, ppc = pseudo_critical_sour(sg, yn2, yco2, yh2s)
    t_r = t_f + 460.0
    a, b, c, d = brill_beggs_coefficients(t_r / tpc, p / ppc)
    assert a == pytest.approx(_ex("bb_A", i), rel=RTOL)
    assert b == pytest.approx(_ex("bb_B", i), rel=RTOL)
    assert c == pytest.approx(_ex("bb_C", i), rel=RTOL)
    assert d == pytest.approx(_ex("bb_D", i), rel=RTOL)
    assert z_brill_beggs(t_r, p, tpc, ppc) == pytest.approx(_ex("z_bb", i), rel=RTOL)


@pytest.mark.parametrize("i", CASES)
def test_viscosity_ckb(i):
    t_f, p, sg, yn2, yco2, yh2s = INPUTS[i]
    tpc, ppc = pseudo_critical_sour(sg, yn2, yco2, yh2s)
    mu1_unc, mu1_cor = gas_viscosity_one_atm(t_f, sg, yn2, yco2, yh2s)
    assert mu1_unc == pytest.approx(_ex("mu1_unc", i), rel=RTOL)
    assert mu1_cor == pytest.approx(_ex("mu1_cor", i), rel=RTOL)
    mu_g = gas_viscosity_ckb(t_f, p, sg, yn2, yco2, yh2s, tpc, ppc)
    assert mu_g == pytest.approx(_ex("mu_g", i), rel=RTOL)
    tpr = (t_f + 460.0) / tpc
    assert math.log(mu_g * tpr / mu1_cor) == pytest.approx(_ex("ln_ratio", i), rel=RTOL)


def test_pseudo_critical_standing_formula():
    # Arithmetic anchor of the Standing sweet-gas form at sg = 0.7.
    tpc, ppc = pseudo_critical_standing(0.7)
    assert tpc == pytest.approx(168 + 325 * 0.7 - 12.5 * 0.49, rel=1e-12)
    assert ppc == pytest.approx(677 + 15 * 0.7 - 37.5 * 0.49, rel=1e-12)


@pytest.mark.parametrize(
    "call, name",
    [
        (lambda: z_brill_beggs(0.9 * 400.0, 1000.0, 400.0, 670.0), "Tpr"),
        (lambda: z_hall_yarborough(600.0, 0.0, 370.0, 680.0), "p_psia"),
        (lambda: z_hall_yarborough(-1.0, 1000.0, 370.0, 680.0), "T_R"),
        (lambda: pseudo_critical_sour(0.0, 0.0, 0.0, 0.0), "sg"),
        (lambda: pseudo_critical_sour(0.7, 1.2, 0.0, 0.0), "y_n2"),
        (lambda: pseudo_critical_sour(0.7, 0.0, -0.1, 0.0), "y_co2"),
        (lambda: gas_viscosity_ckb(150, 1500, 0.66, 0, 0, 2.0, 370.0, 680.0), "y_h2s"),
        (lambda: gas_density_lbm_ft3(0.7, 1000.0, 0.0, 600.0), "z"),
    ],
)
def test_out_of_range_inputs_raise(call, name):
    with pytest.raises(ValueError, match=name):
        call()


def test_hall_yarborough_non_convergence_raises():
    with pytest.raises(ValueError, match="Hall-Yarborough"):
        z_hall_yarborough(600.0, 1000.0, 370.0, 680.0, max_iter=0)


def test_brill_beggs_upper_temperature_limit():
    # Brill and Beggs (1974), A + (1 - A) exp(-B) + C Ppr**D at Tpr=2.4, Ppr=3.
    assert z_brill_beggs(960, 2010, 400, 670) == pytest.approx(0.993567527, abs=1e-9)
    with pytest.raises(ValueError, match="Tpr"):
        z_brill_beggs(961, 2010, 400, 670)
