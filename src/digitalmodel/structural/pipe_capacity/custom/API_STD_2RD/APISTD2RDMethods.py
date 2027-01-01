"""API STD 2RD pipe capacity calculation methods.

Conformity with licensed API STD 2RD clauses is assumed. The tests
check the implemented equations and the selected coefficient.
"""

import logging
import math

import numpy as np
import pandas as pd

from digitalmodel.subsea.pipeline.pipeline_pressure import (
    api_collapse_pressure,
    api_elastic_collapse_pressure,
)
from digitalmodel.common import validate
from digitalmodel.units import Q_


def APISTD2RDBurst(data):
    # No corrosion allowance considered for test pressure
    k = data.get("k", 0.45)
    if isinstance(k, bool) or not 0 < k <= 1:
        raise ValueError("k must be in (0, 1]")
    Pb = k * (data["S"] + data["U"]) * math.log(data["OD"] / data["ID"])
    Pt = data["designFactors"]["internalPressure"]["hydroStaticTest"] * Pb
    # Corrosion allowance considered for design and accidental pressure design
    Pb = (
        k
        * (data["S"] + data["U"])
        * math.log(data["OD"] / (data["ID"] + 2 * data["CorrosionAllowance"]))
    )
    Pd = data["designFactors"]["internalPressure"]["design"] * Pb
    Pa = data["designFactors"]["internalPressure"]["incidentalPressure"] * Pb

    data.update({"Pb": Pb, "Pd": Pd, "Pa": Pa, "Pt": Pt})
    return data


def variableWTBurst(cfg):
    # Prepare input/output dataframe
    header_row = ["OD", "ID", "t", "Pd", "Pa", "Pt", "Pb"]
    dataDF = pd.DataFrame(columns=header_row)

    if cfg["geometry"]["NominalOD"] != None:
        for t in range(0, len(cfg["geometry"]["NominalWT"])):
            newDFRow = [
                cfg["geometry"]["NominalOD"],
                cfg["geometry"]["NominalOD"] - 2 * cfg["geometry"]["NominalWT"][t],
                cfg["geometry"]["NominalWT"][t],
                None,
                None,
                None,
                None,
            ]
            dataDF.loc[len(dataDF)] = newDFRow

    elif cfg["geometry"]["NominalID"] != None:
        for t in range(0, len(cfg["geometry"]["NominalWT"])):
            newDFRow = [
                cfg["geometry"]["NominalID"] + 2 * cfg["geometry"]["NominalWT"][t],
                cfg["geometry"]["NominalID"],
                cfg["geometry"]["NominalWT"][t],
                None,
                None,
                None,
                None,
            ]
            dataDF.loc[len(dataDF)] = newDFRow

    #  Run the program row by row
    for i in range(0, len(dataDF)):
        inputData = dataDF.loc[i].to_dict()
        inputData.update(
            {
                "k": cfg["material"]["k"],
                "S": cfg["material"]["SMYS"],
                "U": cfg["material"]["SMUS"],
                "CorrosionAllowance": cfg["geometry"]["CorrosionAllowance"],
                "designFactors": cfg["designFactors"],
            }
        )
        output = APISTD2RDBurst(inputData)
        dataDF.loc[i]["Pd"] = output["Pd"]
        dataDF.loc[i]["Pa"] = output["Pa"]
        dataDF.loc[i]["Pt"] = output["Pt"]
        dataDF.loc[i]["Pb"] = output["Pb"]

    logging.critical(dataDF.to_string())
    return (cfg, dataDF)


def sectionProperties(data):
    A = (math.pi / 4) * (data["OD"] ** 2 - data["ID"] ** 2)
    Ai = (math.pi / 4) * (data["ID"] ** 2)
    Ao = (math.pi / 4) * (data["OD"] ** 2)
    I = (math.pi / 64) * (data["OD"] ** 4 - data["ID"] ** 4)

    data.update({"A": A, "Ai": Ai, "Ao": Ao, "I": I})

    return data


def APISTD2RDCollapse(data):
    """Collapse pressure, API STD 2RD (2013): Pc = Py Pel / sqrt(Py^2 + Pel^2).

    Py = 2 S t / OD and Pel = 2 E (t / OD)^3 / (1 - nu^2) use the outside
    diameter, as API RP 1111 (2009) Eqs. (10) to (12) and
    ``drilling_riser.postprocess.pressure``. The inside diameter used before
    overstated Pc. Pel and Pc come from the shared ``pipeline_pressure``
    functions.
    """
    Py = 2 * data["S"] * (data["t"] / data["OD"])
    Pel = api_elastic_collapse_pressure(
        data["OD"], data["t"], data["E"], data["Poissionsratio"]
    )
    Pp = 2 * (data["t"] / data["OD"]) * data["S"] * data["alphafab"]
    Pc = api_collapse_pressure(
        data["OD"], data["t"], data["S"], data["E"], data["Poissionsratio"]
    )
    # Collapse of the wall left after corrosion, as Pb uses ID + 2 CA. Domain:
    # a real, finite allowance with 0 <= CorrosionAllowance < t.
    allowance = validate.in_range(
        "CorrosionAllowance", data.get("CorrosionAllowance", 0), 0, data["t"],
        high_inclusive=False,
    )
    PcCorroded = api_collapse_pressure(
        data["OD"], data["t"] - allowance, data["S"], data["E"], data["Poissionsratio"]
    )

    data.update({"Py": Py, "Pel": Pel, "Pp": Pp, "Pc": Pc, "PcCorroded": PcCorroded})
    return data


def APISTD2RDMethod1(data):
    # check for internal over or external over pr if i.p to--
    # Moment Used in method 1
    # SigmaA = (data["AllowableStressFac"])*(data["S"])
    # Tension Check
    # Ty, My and the pressure resistance all use the wall left after corrosion:
    # internal loss, so OD stays, the bore becomes ID + 2 CA and the wall t - CA,
    # as Pb (ID + 2 CA) and PcCorroded (t - CA) do. Domain: 0 <= CA < t.
    allowance = validate.in_range(
        "CorrosionAllowance", data.get("CorrosionAllowance", 0), 0, data["t"],
        high_inclusive=False,
    )
    wall = data["t"] - allowance
    area = math.pi / 4 * (data["OD"] ** 2 - (data["ID"] + 2 * allowance) ** 2)
    Ty = Q_((data["S"] * area) / 1000, 'kip').to('kN').magnitude  # kN
    # Ta = SigmaA*data["A"]/1000
    # Te = (Ta-data["internalPressure"]*data["Ai"]+data["externalPressure"]*data["Ao"])/1000 # Unit lbs
    My = (
        math.pi
        / 4
        * (data["S"] * (data["OD"] - wall) ** 2 * wall)
        / 1000
        / 12
        * 1.355818
    )  # Unit kN.m
    data.update({"ACorroded": area, "tCorroded": wall, "Ty": Ty, "My": My})
    Mp = (4 / math.pi) * My

    # Method 1 Calculation
    # The pressure resistance is at the corroded wall too: Pb from ID + 2 CA
    # and, for external overpressure, PcCorroded (Pc when no allowance was evaluated).
    delta = (validate.finite("internalPressure", data["internalPressure"])
             - validate.finite("externalPressure", data["externalPressure"]))
    if delta >= 0:
        regime, resistance = "internalPressure", data["Pb"]
    else:
        regime, resistance = "externalPressure", data.get("PcCorroded", data["Pc"])
    factor = validate.in_range(
        "design factor", data["designFactors"][regime][data["LimitState"]], 0, 1,
        low_inclusive=False,
    )
    pressure_ratio = delta / validate.positive("pressure resistance", resistance)
    if abs(pressure_ratio) >= factor:
        raise ValueError(
            f"{regime} difference {abs(delta):.2f} psi reaches the factored resistance "
            f"{factor * resistance:.2f} psi: no allowable tension remains"
        )
    FDPressureCorrected = math.sqrt(factor**2 - pressure_ratio**2)
    Tlimiting = FDPressureCorrected * Ty
    # Method1 calculation
    Mlimiting1 = FDPressureCorrected * My

    # Method2 calculation
    Mlimiting2 = (FDPressureCorrected * Mp) * math.cos(0)

    # Method 4 Calculation
    TensionLimitCheck = math.hypot(pressure_ratio, Tlimiting / Ty) / factor
    if TensionLimitCheck <= 1:
        print("TensionLimitCheckPass = True")
    else:
        print("TensionLimitCheckPass = False")

    # Action:  Convert to Data Frame TypeError
    # 1 indicates Method1 calculation
    # 2 indicates Method2 calculation
    # Method 1& 2 plotting calculation

    TArray = np.arange(-Tlimiting, Tlimiting, 1)
    # print(TArray)
    MarrayPositive1 = []
    MarrayNegative1 = []
    MarrayPositive2 = []
    MarrayNegative2 = []

    for i in range(0, len(TArray)):
        MarrayPositive1.append(My * (FDPressureCorrected - abs(TArray[i] / Ty)))
        MarrayNegative1.append(-My * (FDPressureCorrected - abs(TArray[i] / Ty)))

        # Method 2 Plotting
        MarrayPositive2.append(
            Mp
            * (FDPressureCorrected)
            * math.cos((math.pi / 2) * ((TArray[i] / Ty) / FDPressureCorrected))
        )
        MarrayNegative2.append(
            -Mp
            * (FDPressureCorrected)
            * math.cos((math.pi / 2) * ((TArray[i] / Ty) / FDPressureCorrected))
        )

    resultMatrix = np.stack(
        (TArray, MarrayPositive1, MarrayNegative1, MarrayPositive2, MarrayNegative2),
        axis=-1,
    )
    resultDF = pd.DataFrame(
        resultMatrix,
        columns=[
            "TArray",
            "MarrayPositive1",
            "MarrayNegative1",
            "MarrayPositive2",
            "MarrayNegative2",
        ],
    )

    return (data, resultDF)


def nominalWTAPISTD2RDMethod1(cfg, inputData):

    inputData = sectionProperties(inputData)
    inputData = APISTD2RDBurst(inputData)
    inputData = APISTD2RDCollapse(inputData)
    resultData, resultDF = APISTD2RDMethod1(inputData)

    return (resultData, resultDF)


def APISTD2RDMethod1Utilization(cfg):
    # check for internal over or external over pr if i.p to--
    #
    Ty = Q_((cfg["Method1SLS"]["S"] * cfg["Method1SLS"]["A"]) / 1000, 'kip').to('kN').magnitude  # Unit kN
    My = (
        math.pi
        / 4
        * (
            cfg["Method1SLS"]["S"]
            * (cfg["Method1SLS"]["OD"] - cfg["Method1SLS"]["t"]) ** 2
            * cfg["Method1SLS"]["t"]
        )
        / 1000
        / 12
        * 1.355818
    )  # Unit kN

    for i in range(0, len(cfg["LoadingConditionResults"])):
        row = cfg["LoadingConditionResults"][i]
        pressure_difference = row["InternalPressure"] - row["ExternalPressure"]
        if row["InternalPressure"] >= row["ExternalPressure"]:
            condition = "Internal OverPressure"
            design_factor = cfg["designFactors"]["internalPressure"][row["LoadCategory"]]
            resistance = cfg["Method1SLS"]["Pb"]
        else:
            condition = "External OverPressure"
            design_factor = cfg["designFactors"]["externalPressure"][row["LoadCategory"]]
            resistance = cfg["Method1SLS"]["Pc"]

        corrected_factor = math.sqrt(design_factor**2 - (pressure_difference / resistance) ** 2)
        demand = abs(row["Tension"] / Ty) + abs(row["BendingMoment"] / My)
        row["Method1Utilization"] = demand / corrected_factor
        row["PressureCondition"] = condition
        row["DesignFactor"] = design_factor

    return cfg
