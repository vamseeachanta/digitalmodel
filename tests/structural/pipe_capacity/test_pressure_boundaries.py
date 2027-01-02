"""Synthetic API 2RD Method 1, DNV F101 and F201 limiting cases."""

import math

import numpy as np
import pytest

from digitalmodel.structural.pipe_capacity.custom.API_STD_2RD import APISTD2RDMethods as api
from digitalmodel.structural.pipe_capacity.custom.API_STD_2RD.BurstPressure import (
    APISTD2RDMethods as burst,
)
from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F201 import dnv_os_f201_lrfd_wsd as f201
from .test_rigid_pipe_f101 import make_pipe, set_loads


def pipe_data():
    return dict(OD=12, ID=11, S=65000, U=77000, E=30e6, Poissionsratio=.3,
                t=.5, alphafab=1, CorrosionAllowance=0, k=.4, internalPressure=0,
                externalPressure=1000, LimitState="design",
                designFactors={"internalPressure": dict(hydroStaticTest=.9, design=.6,
                                                        incidentalPressure=.8),
                               "externalPressure": {"design": .5}})


def test_external_envelope():
    _, frame = api.nominalWTAPISTD2RDMethod1({}, pipe_data())
    # Ty sqrt(Fext² - (deltaP/Pc)²), Pc = 3579.61 psi.
    assert -frame.TArray.iloc[0] == pytest.approx(2165.85, abs=.01)


def test_corroded_external_envelope():
    # Remaining wall 0.375 in: Pc = 1803.10 psi, factored 0.5 x Pc = 901.55 psi < 1000 psi.
    data = pipe_data()
    data["CorrosionAllowance"] = .125
    with pytest.raises(ValueError, match="901.55 psi"):
        api.nominalWTAPISTD2RDMethod1({}, data)
    assert data["PcCorroded"] == pytest.approx(1803.10, abs=.01)
    assert data["Pc"] == pytest.approx(3579.615, abs=.001)


def test_corroded_external_tension():
    # 800 psi, CA 0.125 in: remaining area pi/4 (12² - 11.25²) = 13.695380 in², Ty = 65 ksi x
    # 13.695380 = 890.200 kip = 3959.81 kN; sqrt(0.25 - (800 / 1803.098)²) = 0.230537;
    # Tlimit = 912.883 kN. The nominal area pi/4 (12² - 11²) gave 1204.089 kN (31.9 % high).
    data = pipe_data()
    data.update(CorrosionAllowance=np.int32(0), externalPressure=800)
    _, frame = api.nominalWTAPISTD2RDMethod1({}, data)
    data = pipe_data()
    data.update(CorrosionAllowance=.125, externalPressure=800)
    _, corroded = api.nominalWTAPISTD2RDMethod1({}, data)
    ty = math.pi / 4 * (144 - 11.25**2) * 65 * 4.4482216152605
    assert -corroded.TArray.iloc[0] == pytest.approx(ty * math.sqrt(.25 - (800 / 1803.098)**2),
                                                     abs=.5)
    assert -corroded.TArray.iloc[0] == pytest.approx(912.883, abs=.01)
    assert -corroded.TArray.iloc[0] < -frame.TArray.iloc[0]
    # The same remaining section entered directly gives the same envelope and moment.
    direct = pipe_data()
    direct.update(t=.375, ID=11.25, externalPressure=800)
    direct_result, same = api.nominalWTAPISTD2RDMethod1({}, direct)
    assert -same.TArray.iloc[0] == pytest.approx(-corroded.TArray.iloc[0], rel=1e-12)
    assert data["My"] == pytest.approx(direct_result["My"], rel=1e-12)
    assert data["PcCorroded"] == pytest.approx(direct_result["Pc"], rel=1e-12)


def test_corroded_internal_tension():
    # Internal overpressure 500 psi, CA 0.125 in: the remaining-wall Pb and the remaining-wall
    # Ty apply together, so the envelope equals the remaining section entered directly.
    data = pipe_data()
    data.update(CorrosionAllowance=.125, externalPressure=0, internalPressure=500)
    _, corroded = api.nominalWTAPISTD2RDMethod1({}, data)
    direct = pipe_data()
    direct.update(t=.375, ID=11.25, externalPressure=0, internalPressure=500)
    _, same = api.nominalWTAPISTD2RDMethod1({}, direct)
    assert -corroded.TArray.iloc[0] == pytest.approx(-same.TArray.iloc[0], rel=1e-12)


@pytest.mark.parametrize("change", [dict(CorrosionAllowance=-.1), dict(CorrosionAllowance=.5),
                                    dict(CorrosionAllowance=math.nan), dict(CorrosionAllowance=True),
                                    dict(externalPressure=math.nan), dict(internalPressure=None),
                                    dict(externalPressure="1000")])
def test_envelope_domain(change):
    data = pipe_data()
    data.update(change)
    with pytest.raises((ValueError, TypeError)):
        api.nominalWTAPISTD2RDMethod1({}, data)


@pytest.mark.parametrize("module", [api, burst])
def test_k(module):
    result = module.APISTD2RDBurst(pipe_data())
    assert result["Pd"] == pytest.approx(.6 * .4 * 142000 * math.log(12 / 11))
    assert result["Pt"] == pytest.approx(.9 * .4 * 142000 * math.log(12 / 11))


def test_hot_propagation():
    pipe = make_pipe(fluidTemperature=25, external=.5, minimumInternal=0)
    pipe.temperatureDeratingValues(150)
    pipe.propagationBuckling(.5, "Seamless")
    # Assumed, not confirmed against the official October 2013 edition: the
    # 50 MPa reduction at 150 C is the repository's reading of the Figure 2
    # C-Mn curve (_C_MN_DERATING_POINTS in RigidPipe.py). The test checks the
    # arithmetic of the Eq. 5.16 propagation pressure with that reading.
    assert pipe.fy_temp * 6.894757293168361 == pytest.approx(50)
    assert pipe.propagationPressure / 1.449 == pytest.approx(.47455, abs=.00001)
    assert not pipe.propagationBucklingCheckPass


def test_revised_allowance():
    pipe = make_pipe(pli=4.1, plt=4.8, ph=6, external=.5)
    pipe.updateCorrosionAllowance(.125)
    pipe.DNVThickness()
    pipe.pressureContainment("operation")
    assert pipe.incidentPressureContainmentLimits["wall"] == pytest.approx(3.09041, abs=.00001)
    assert not pipe.incidentPressureburstCheckPass


@pytest.mark.parametrize("allowance", [-.125, .5, .6, math.nan, math.inf, True, np.bool_(True),
                                       "0.1", np.timedelta64(1, "s"), .1j])
def test_bad_allowance(allowance):
    pipe = make_pipe(pli=4.9, plt=6, ph=7, external=.5)
    with pytest.raises((ValueError, TypeError)):
        pipe.updateCorrosionAllowance(allowance)
    assert pipe.corrosionAllowance == 0 and pipe.thickness1["operation"] == .5


def test_negative_allowance_no_false_pass():
    # The review case: a -0.125 in allowance once raised the 0.5 in wall to 0.625 in.
    pipe = make_pipe(pli=4.9, plt=6, ph=7, external=.5)
    with pytest.raises(ValueError):
        pipe.updateCorrosionAllowance(-.125)
    pipe.pressureContainment("operation")
    assert pipe.thickness2["operation"] == .5
    assert pipe.incidentPressureContainmentLimits["wall"] == pytest.approx(4.16534, abs=.00001)
    assert not pipe.incidentPressureburstCheckPass


def test_allowance_refreshes_thickness():
    pipe = make_pipe(pli=4.1, plt=4.8, ph=6, external=.5)
    pipe.updateCorrosionAllowance(np.int32(0))
    pipe.updateCorrosionAllowance(.125)
    assert pipe.thickness1["operation"] == pytest.approx(.375)
    assert pipe.thickness3["operation"] == pytest.approx(.4375)


def test_missing_mill_pressure():
    pipe = make_pipe(pli=1.75, plt=2, ph=3, external=.5)
    pipe.pressureContainment("operation")
    assert pipe.incidentPressureburstCheckPass
    pipe.Parameters.loadPressure.ph = math.nan
    with pytest.raises(ValueError, match="ph"):
        pipe.pressureContainment("operation")
    assert pipe.incidentPressureburstCheckPass is None


@pytest.mark.parametrize("mode", ["Load", "Displacement"])
def test_missing_internal_pressure(mode):
    pipe = make_pipe(internal=math.nan, external=.5, minimumInternal=0)
    set_loads(pipe, moment={}, tension={}, strain={})
    check = getattr(pipe, f"localBucklingCombinedLoading{mode}Controlled")
    with pytest.raises(ValueError, match="internal"):
        check(.5, "Seamless", "operation")
    assert getattr(pipe, check.__name__ + "CheckPass") is None


def test_burst_boundary():
    check = f201.combined_loading_internal_overpressure
    assert not check(1200, 1000, 0, 5000, 40, 0, 40, 1.26).passes
    with pytest.raises(ValueError, match="burst"):
        check(1200, 1000, 0, 5000, 41, 0, 40, 1.26)


@pytest.mark.parametrize("check", [f201.combined_loading_internal_overpressure,
                                   f201.combined_loading_external_overpressure])
def test_overpressure_direction(check):
    with pytest.raises(ValueError):
        check(0, 1000, 0, 5000, 0, 12, 40, 1.26)
    external = f201.combined_loading_external_overpressure(0, 1000, 0, 5000, 12, 0, 10, 1.26)
    assert external.utilisation == pytest.approx(2.286144)


def test_missing_strength():
    with pytest.raises(ValueError, match="f_u"):
        f201.bursting_resistance(500, 20, 450, math.nan)
    assert f201.bursting_resistance(500, 20, 450, 475) == pytest.approx(39.7451, abs=.0001)


def test_wsd_usage_factor():
    with pytest.raises(ValueError, match="usage_factor"):
        f201.combined_loading_external_overpressure(800, 1000, 0, 5000, 4, 0, 10, usage_factor=True)


@pytest.mark.parametrize("method", [f201.plastic_moment_resistance, f201.plastic_axial_resistance,
                                    f201.bursting_resistance])
def test_impossible_bore(method):
    with pytest.raises(ValueError):
        method(100, 60, 450, 535 if method is f201.bursting_resistance else 1)


@pytest.mark.parametrize("change", ["corrosion", "temperature"])
def test_dnv_revised_inputs_clear_checks(change):
    pipe = make_pipe(pli=4.1, plt=4.8, ph=6, external=.5, minimumInternal=0,
                     fluidTemperature=25)
    set_loads(pipe, moment={}, tension={}, strain={})
    pipe.pressureContainment("operation")
    pipe.localBucklingUnderExternalPressure(.5, "Seamless")
    pipe.propagationBuckling(.5, "Seamless")
    pipe.localBucklingCombinedLoadingLoadControlled(.5, "Seamless", "operation")
    pipe.localBucklingCombinedLoadingDisplacementControlled(.5, "Seamless", "operation")
    assert pipe.incidentPressureburstCheckPass and pipe.propagationBucklingCheckPass
    assert pipe.incidentPressureContainmentLimits["wall"] == pytest.approx(4.165341)
    assert pipe.propagationPressure / 1.449 == pytest.approx(.534141, abs=1e-6)
    outputs = (
        "incidentPressureburstCheckPass", "incidentPressureburstcheckMargin",
        "incidentPressureContainmentLimits", "burstResistance", "systemPressureTestLimit",
        "systemPressureTestCheckPass", "systemPressureTestCheckMargin", "collapsePressure",
        "propagationPressure", "propagationBucklingCheckPass", "propagationBucklingCheckMargin",
        "propagationBucklingCheckStatus", "localBucklingExternalPressureCheckPass",
        "localBucklingExternalPressureCheckMargin", "plasticTensionCapacity", "plasticMomentCapacity",
        "localBucklingCombinedLoadingLoadControlledCheckPass",
        "localBucklingCombinedLoadingLoadControlledCheckMargin",
        "localBucklingCombinedLoadingDisplacementControlledCheckPass",
        "localBucklingCombinedLoadingDisplacementControlledCheckMargin",
    )
    assert all(getattr(pipe, key) is not None for key in outputs)
    if change == "corrosion":
        pipe.updateCorrosionAllowance(.125)
    else:
        pipe.temperatureDeratingValues(np.int32(150))
    assert all(getattr(pipe, key) is None for key in outputs)
    if change == "corrosion":
        pipe.pressureContainment("operation")
        assert pipe.incidentPressureContainmentLimits["wall"] == pytest.approx(3.090414)
        assert not pipe.incidentPressureburstCheckPass
    else:
        pipe.propagationBuckling(.5, "Seamless")
        # Same assumed 50 MPa reduction as test_hot_propagation.
        assert pipe.propagationPressure / 1.449 == pytest.approx(.474548, abs=1e-6)
        assert not pipe.propagationBucklingCheckPass


@pytest.mark.parametrize("method", ["temperatureDeratingValues", "updateCorrosionAllowance"])
def test_dnv_update_domain(method):
    pipe = make_pipe(fluidTemperature=25)
    for bad in (None, True, np.bool_(False), np.ma.masked, np.ma.array(.2, mask=True),
                np.datetime64("2020-01-01"), np.timedelta64(1, "s"), math.nan, math.inf,
                .1 + 0j, ".1", "bad"):
        with pytest.raises((TypeError, ValueError)):
            getattr(pipe, method)(bad)
        assert pipe.fy_temp == pipe.corrosionAllowance == 0
