"""
Author : Vamsee Achanta
Date: 2018-07-12
Objective: To define pipe attributes (data) for offshore structural analysis
"""
import ast
import logging
import math
import os

if __package__:
    from .ConfigurationManager import ConfigurationManager
    from .solvePolynomialEquation import solvePolynomialEquation
else:  # legacy script layout with ``custom`` on sys.path
    from custom.DNV_OS_F101.ConfigurationManager import ConfigurationManager
    from custom.DNV_OS_F101.solvePolynomialEquation import solvePolynomialEquation

# configparser.read() silently skips a missing file, so the path is resolved
# beside this module rather than against the caller's working directory.
configuration_manager = ConfigurationManager(
    os.path.join(os.path.dirname(os.path.abspath(__file__)), "DNV-OS-F101.ini")
)

# The legacy section calculation uses inches and ksi (kip/in^2).
# NIST SP 811: 1 lbf = 4.4482216152605 N and 1 in = 0.0254 m.
_KIP_TO_KN = 4.4482216152605
_MOMENT_UNITS_PER_KIP_IN = {"kip-in": 1.0, "kNm": _KIP_TO_KN * 0.0254}
_FORCE_UNITS_PER_KIP = {"kip": 1.0, "kN": _KIP_TO_KN}


def _capacity_scale(units, key, scales):
    unit = units.get(key)
    if unit not in scales:
        raise ValueError(f"Unsupported {key} unit {unit!r}; expected one of {tuple(scales)}")
    return scales[unit]


class RigidPipe:
    thicknessFabricationTolerance = None
    corrosionAllowance = None
    erosionAllowance = None
    ovality = None

    def __init__(self, nominalDiameter, nominalWallThickness):
        self.nominalDiameter = nominalDiameter
        self.nominalWallThickness = nominalWallThickness


class DNVOSF101Pipe(RigidPipe):
    def __init__(self, nominalDiameter, nominalWallThickness, Parameters=None):
        super().__init__(nominalDiameter, nominalWallThickness)
        if Parameters is None:
            self.Parameters = configuration_manager.get_configured_values()
            self.Parameters.pressureTestSafetyFactors.system = ast.literal_eval(
                self.Parameters.pressureTestSafetyFactors.system
            )
            self.Parameters.pressureTestSafetyFactors.mill = ast.literal_eval(
                self.Parameters.pressureTestSafetyFactors.mill
            )
            self.Parameters.pressureContainment.safetyClass = ast.literal_eval(
                self.Parameters.pressureContainment.safetyClass
            )
            self.Parameters.materialFabrication.factors = ast.literal_eval(
                self.Parameters.materialFabrication.factors
            )
            self.Parameters.other.safetyClass = ast.literal_eval(
                self.Parameters.other.safetyClass
            )
            self.Parameters.loadEffectFactors.values = ast.literal_eval(
                self.Parameters.loadEffectFactors.values
            )
            self.Parameters.load.values = ast.literal_eval(self.Parameters.load.values)
            self.Parameters.conditionLoadEffectFactors.values = ast.literal_eval(
                self.Parameters.conditionLoadEffectFactors.values
            )
            self.Parameters.resistanceFactors.gammae = ast.literal_eval(
                self.Parameters.resistanceFactors.gammae
            )

        self.thickness1 = {}
        self.thickness2 = {}
        self.thickness3 = {}

    # ACTION: Find reference for fabrication tolerance per DNV standards
    def updateThicknessFabricationTolerance(self, thicknessFabricationTolerance=None):
        if self.thicknessFabricationTolerance is None:
            self.thicknessFabricationTolerance = thicknessFabricationTolerance

    # ACTION: Find reference for corrosion allowance per DNV standards or default value
    def updateCorrosionAllowance(self, CorrosionAllowance=None):
        if self.corrosionAllowance is None:
            self.corrosionAllowance = CorrosionAllowance

    # ACTION: Find reference for Erosion allowance per DNV standards or default value
    def updateErosionAllowance(self, ErosionAllowance=None):
        if self.erosionAllowance is None:
            self.erosionAllowance = ErosionAllowance

    # ACTION: Find reference for ovality per DNV standards. Default is 3%
    def updateOvality(self, Dmax=None, Dmin=None):
        if self.ovality is None:
            if (Dmax == None) or (Dmin == None):
                self.ovality = self.Parameters.defaults.ovality
            else:
                self.ovality = (Dmax - Dmin) / self.nominalDiameter
        if self.ovality < 0.005:
            self.ovality = 0.005

    # Temperature Derating
    def temperatureDeratingValues(self, fluidTemperature=None):
        if fluidTemperature is None:
            if (
                self.Parameters.loadPressure.fluidTemperature
                > self.Parameters.materialProperties.temperatureDerateLimit
            ):
                self.fy_temp = (
                    1.14 - self.Parameters.loadPressure.fluidTemperature / 850
                )  # Temperature Derating Factor for the Yield Stress.
                # Action:   Add ultimate Stress drating
                self.fu_temp = self.fy_temp
            else:
                self.fy_temp = 0  # Temperature Derating Factor for the Yield Stress
                self.fu_temp = self.fy_temp
        else:
            if (
                fluidTemperature
                > self.Parameters.materialProperties.temperatureDerateLimit
            ):
                self.fy_temp = (
                    1.14 - fluidTemperature / 850
                )  # Temperature Derating Factor for the Yield Stress
                #     Add ultimate Stress drating
                self.fu_temp = self.fy_temp
            else:
                self.fy_temp = 0  # Temperature Derating Factor for the Yield Stress
                self.fu_temp = self.fy_temp

    # Material strength values and derated values
    def updateStrengthValues(
        self, specifiedMinimumYieldStrength=None, specifiedMinimumTensileStrength=None
    ):
        if specifiedMinimumYieldStrength is not None:
            self.Parameters.materialProperties.specifiedMinimumYieldStrength = (
                specifiedMinimumYieldStrength
            )
        self.minimumYieldStrength = (
            self.Parameters.materialProperties.specifiedMinimumYieldStrength
            - self.fy_temp
        ) * self.Parameters.materialStrengthFactors.Normally

        if specifiedMinimumTensileStrength is not None:
            self.Parameters.materialProperties.specifiedMinimumTensileStrength = (
                specifiedMinimumTensileStrength
            )
        self.minimumTensileStrength = (
            self.Parameters.materialProperties.specifiedMinimumTensileStrength
            - self.fu_temp
        ) * self.Parameters.materialStrengthFactors.Normally

    def DNVThickness(self):
        self.thickness1["installation"] = (
            self.nominalWallThickness - self.thicknessFabricationTolerance
        )
        self.thickness1["operation"] = (
            self.nominalWallThickness
            - self.thicknessFabricationTolerance
            - self.corrosionAllowance
        )
        self.thickness2["installation"] = self.nominalWallThickness
        self.thickness2["operation"] = (
            self.nominalWallThickness - self.corrosionAllowance
        )
        self.thickness3["installation"] = self.nominalWallThickness
        self.thickness3["operation"] = (
            self.nominalWallThickness - 0.5 * self.corrosionAllowance
        )

    def _characteristicStrengths(self):
        """Characteristic (fy, fu) in ksi, DNV-OS-F101 (Oct 2013) eq. 5.4, 5.5.

        Uses the de-rated values from updateStrengthValues when available;
        otherwise SMYS and SMTS times alpha_U (Table 5-4) without de-rating.
        """
        alphaU = self.Parameters.materialStrengthFactors.Normally
        props = self.Parameters.materialProperties
        fy = getattr(self, "minimumYieldStrength", None)
        fu = getattr(self, "minimumTensileStrength", None)
        if fy is None:
            fy = props.specifiedMinimumYieldStrength * alphaU
        if fu is None:
            fu = props.specifiedMinimumTensileStrength * alphaU
        return fy, fu

    def pressureContainmentResistance(self, thickness=None):
        """Return current characteristic burst resistance in ksi without caching.

        DNV-OS-F101 (Oct 2013), pressure containment, eq. 5.8 and 5.9.
        Repeated calls use the current strengths and supplied wall thickness;
        callers shall use the returned value rather than a numeric attribute.
        """
        fy, fu = self._characteristicStrengths()
        yield_ContainmentOrBurst = min(fy, fu / 1.15)
        if thickness is None:
            thickness = self.nominalWallThickness
        return (
            2 * thickness / (self.nominalDiameter - thickness)
            * yield_ContainmentOrBurst * 2 / math.sqrt(3)
        )

    # ACTION : Need formulas for plt and ph
    def pressureContainment(
        self, operatingCondition, safetyClass="high", limitState="ULS"
    ):
        thickness = self.thickness1[operatingCondition]
        burstResistance = self.pressureContainmentResistance(thickness)
        quantity1 = (
            burstResistance
            / self.Parameters.pressureTestSafetyFactors.system[safetyClass]
            / self.Parameters.materialResistanceFactors[limitState]
        )
        quantity2 = (
            self.Parameters.loadPressure.plt
            / self.Parameters.pressureTestSafetyFactors.system[safetyClass]
            - self.Parameters.loadPressure.external
        )
        quantity3 = (
            self.Parameters.loadPressure.ph
            * self.Parameters.materialStrengthFactors.Normally
            / self.Parameters.pressureTestSafetyFactors.mill[safetyClass]
        )

        LHS = self.Parameters.loadPressure.pli - self.Parameters.loadPressure.external
        RHS = min(quantity1, quantity2, quantity3)
        self.incidentPressureburstcheckMargin = (RHS - LHS) / RHS
        if LHS <= RHS:
            self.incidentPressureburstCheckPass = True
        else:
            self.incidentPressureburstCheckPass = False

        LHS = self.Parameters.loadPressure.plt - self.Parameters.loadPressure.external
        RHS = min(quantity1, self.Parameters.loadPressure.ph)
        self.testPressureburstCheckMargin = (RHS - LHS) / RHS
        if LHS <= RHS:
            self.testPressureburstCheckPass = True
        else:
            self.testPressureburstCheckPass = False

    # DNV-OS-F101, Section 13 D700, Local Buckling - Collapse Check.
    def collapse(self, thickness, pipeFabricationMethod):
        self.dOverTRatio = self.nominalDiameter / thickness
        self.tOverDRatio = 1 / self.dOverTRatio
        self.elasticCollapseCapacity = (
            2
            * self.Parameters.materialProperties.youngsModulus
            * self.tOverDRatio**3
            / (1 - self.Parameters.materialProperties.poissionsratio**2)
        )
        self.plasticCollapseCapacity = (
            self.minimumYieldStrength
            * self.Parameters.materialFabrication.factors[pipeFabricationMethod]
            * 2
            * self.tOverDRatio
        )

        b = -self.elasticCollapseCapacity
        c = -(
            self.plasticCollapseCapacity**2
            + self.plasticCollapseCapacity
            * self.elasticCollapseCapacity
            * self.ovality
            * self.dOverTRatio
        )
        d = self.elasticCollapseCapacity * (self.plasticCollapseCapacity**2)
        u = 1 / 3 * (-(b**2) / 3 + c)
        v = 1 / 2 * (2 / 27 * (b**3) - b * c / 3 + d)
        phi = math.acos(-v / math.sqrt(-(u**3)))
        y = -2 * math.sqrt(-u) * math.cos(phi / 3 + 60 * math.pi / 180)

        self.collapsePressure = y - b / 3

    # Local Buckling - System Collapse Check (DNV
    def localBucklingUnderExternalPressure_polyMethod(
        self, thickness, pipeFabricationMethod
    ):
        self.collapse(thickness, pipeFabricationMethod)
        coefficientX3 = 1
        coefficientX2 = -self.elasticCollapseCapacity
        coefficientX1 = -(
            self.plasticCollapseCapacity**2
            + self.elasticCollapseCapacity
            * self.plasticCollapseCapacity
            * self.ovality
            * self.dOverTRatio
        )
        coefficientX0 = self.elasticCollapseCapacity * self.plasticCollapseCapacity**2
        polynomialCoefficients = [
            coefficientX3,
            coefficientX2,
            coefficientX1,
            coefficientX0,
        ]
        potentialRoots = solvePolynomialEquation(polynomialCoefficients)
        print(potentialRoots)

    def localBucklingUnderExternalPressure(
        self, thickness, pipeFabricationMethod, safetyClass="high", limitState="ULS"
    ):
        # Evalaute collapse pressure
        self.collapse(thickness, pipeFabricationMethod)

        LHS = (
            self.Parameters.loadPressure.external
            - self.Parameters.loadPressure.minimumInternal
        )
        RHS = (
            self.collapsePressure
            / self.Parameters.other.safetyClass[safetyClass]
            / self.Parameters.materialResistanceFactors[limitState]
        )
        self.localBucklingExternalPressureCheckMargin = (RHS - LHS) / RHS
        if LHS <= RHS:
            self.localBucklingExternalPressureCheckPass = True
        else:
            self.localBucklingExternalPressureCheckPass = False

    def propagationBuckling(
        self,
        thickness,
        pipeFabricationMethod,
        safetyClass="high",
        limitState="ULS",
        pipeCondition="Cold",
    ):
        # Update the wall thickness ratio for provided wall thickness
        self.collapse(thickness, pipeFabricationMethod)

        # Eq. 5.16 uses the same current characteristic yield basis as burst.
        yieldStrength, _ = self._characteristicStrengths()

        if self.dOverTRatio < 15 or self.dOverTRatio < 45:
            self.propagationPressure = (
                35
                * yieldStrength
                * self.Parameters.materialFabrication.factors[pipeFabricationMethod]
                * (self.tOverDRatio**2.5)
            )
        else:
            self.propagationPressure = None

        if self.propagationPressure is not None:
            LHS = (
                self.Parameters.loadPressure.external
                - self.Parameters.loadPressure.minimumInternal
            )
            RHS = (
                self.propagationPressure
                / self.Parameters.other.safetyClass[safetyClass]
                / self.Parameters.materialResistanceFactors[limitState]
            )
            self.propagationBucklingCheckMargin = (RHS - LHS) / RHS
            if LHS <= RHS:
                self.propagationBucklingCheckPass = True
            else:
                self.propagationBucklingCheckPass = False
        else:
            self.propagationBucklingCheckMargin = None
            self.propagationBucklingCheckPass = "Pipe out of code limits. Detailed FEA may be required to ascertain pipe bending capacity"

    # Action : Add buckle arrestor capacity design equations

    def _designLoadEffects(self, name, limitState, gammac):
        """Design load effects of one kind, one per load effect combination.

        DNV-OS-F101 (Oct 2013) eq. 4.5 to 4.8 with Table 4-4. For "ULS",
        combination b (local check, "ULS_Local") shall always be checked and
        combination a (system check, "ULS") is checked with it; each is also
        evaluated with gamma_F inverted for a favourable functional load
        (footnote 1). Other limit states use their own row only.
        """
        loads = self.Parameters.load.values[name]
        limitStates = ["ULS", "ULS_Local"] if limitState == "ULS" else [limitState]
        effects = []
        for state in limitStates:
            factorSet = self.Parameters.loadEffectFactors.values[state]
            for functionalFactor in (factorSet["functional"], 1 / factorSet["functional"]):
                effects.append(
                    loads["functional"] * functionalFactor * gammac
                    + loads["environmental"] * factorSet["environmental"]
                    + loads["interference"] * factorSet["interference"] * gammac
                    + loads["accidental"] * factorSet["accidental"] * gammac
                )
        return effects

    def localBucklingCombinedLoadingLoadControlled(
        self,
        thickness,
        pipeFabricationMethod,
        operatingCondition,
        safetyClass="high",
        limitState="ULS",
        pipeCondition="Cold",
        conditionEffect="Other",
    ):
        # Update the wall thickness ratio for provided wall thickness
        self.collapse(thickness, pipeFabricationMethod)
        # self.pressureContainment(operatingCondition, safetyClass)

        pInternal = self.Parameters.loadPressure.internal
        pExternal = self.Parameters.loadPressure.external
        if pInternal >= pExternal:
            logging.critical("Internal Overpressure")
            overPressureRatio = (
                pInternal - pExternal
            ) / self.pressureContainmentResistance(thickness)
        else:
            logging.critical("External Overpressure")
            overPressureRatio = (
                pExternal - self.Parameters.loadPressure.minimumInternal
            ) / self.collapsePressure

        if pipeCondition == "Cold":
            # DNV-OS-F101 (Oct 2013) eq. 5.4 with no temperature de-rating:
            # fy = SMYS x alpha_U (Table 5-4, materialStrengthFactors).
            yieldStrength = (
                self.Parameters.materialProperties.specifiedMinimumYieldStrength
                * self.Parameters.materialStrengthFactors.Normally
            )
        else:
            yieldStrength = self.minimumYieldStrength
        # Eq. 5.19 uses fu/fy on one strength basis: specified characteristic
        # strengths for Cold, current de-rated characteristic strengths otherwise.
        if pipeCondition == "Cold":
            tensileStrength = (
                self.Parameters.materialProperties.specifiedMinimumTensileStrength
                * self.Parameters.materialStrengthFactors.Normally
            )
        else:
            _, tensileStrength = self._characteristicStrengths()
        gammac = self.Parameters.conditionLoadEffectFactors.values[conditionEffect]

        combinations = list(
            zip(
                self._designLoadEffects("bendingMoment", limitState, gammac),
                self._designLoadEffects("effectiveTension", limitState, gammac),
            )
        )

        # Fully yielded thin-walled section: Sp = fy pi (D-t) t and
        # Mp = fy (D-t)^2 t. The latter is the first moment of the yielded
        # annulus, fy (Do^3 - Di^3) / 6, to within t^2 / (3 (D-t)^2).
        plasticTensionCapacity = (
            yieldStrength * math.pi * (self.nominalDiameter - thickness) * thickness
        )
        plasticMomentCapacity = (
            yieldStrength * ((self.nominalDiameter - thickness) ** 2) * thickness
        )
        self.plasticTensionCapacity = plasticTensionCapacity
        self.plasticMomentCapacity = plasticMomentCapacity

        # Retain native public capacities and the configured units of Msd/Ssd.
        # Convert each resistance once, including for the axial applicability check.
        units = self.Parameters.defaults.units
        if isinstance(units, str):
            units = ast.literal_eval(units)
        plasticMomentCapacity *= _capacity_scale(units, "loadBendingMoment", _MOMENT_UNITS_PER_KIP_IN)
        plasticTensionCapacity *= _capacity_scale(units, "loadEffectiveTension", _FORCE_UNITS_PER_KIP)

        beta = (60 - self.dOverTRatio) / 90
        alphaC = (1 - beta) + beta * (
            tensileStrength
        ) / yieldStrength
        if overPressureRatio < 2 / 3:
            alphaP = 1 - beta
        else:
            alphaP = 1 - 3 * beta * (1 - overPressureRatio)
        loadFactor = (
            self.Parameters.other.safetyClass[safetyClass]
            * self.Parameters.materialResistanceFactors[limitState]
        )

        if pInternal >= pExternal:
            LHS_Term2 = alphaP / alphaC * overPressureRatio
        else:
            LHS_Term2 = loadFactor * overPressureRatio

        def interaction(Msd, Ssd):
            # Bending enters by magnitude: reversing curvature swaps the
            # compressed fibre of a circular section, it does not relieve it.
            LHS_Term1a = loadFactor * abs(Msd) / alphaC / plasticMomentCapacity
            LHS_Term1b = loadFactor * Ssd / alphaC / plasticTensionCapacity
            return (LHS_Term1a + LHS_Term1b**2) ** 2 + LHS_Term2**2

        # Each load combination is checked with its own moment and tension;
        # the governing combination is the one with the larger interaction.
        ratios = [interaction(Msd, Ssd) for Msd, Ssd in combinations]
        governing = max(range(len(combinations)), key=ratios.__getitem__)
        self.Msd, self.Ssd = combinations[governing]
        interactionRatio = ratios[governing]

        RHS = 1
        if not 15 <= self.dOverTRatio <= 45:
            logging.critical(
                "CAUTION: D/t ratio outside of code limits. Adjust platic loads with FEA findings prior to use"
            )
        if any(abs(Ssd) / plasticTensionCapacity >= 0.4 for _, Ssd in combinations):
            logging.critical(
                "CAUTION: Tension loading ratio outside of code limits. Refer to code"
            )

        self.localBucklingCombinedLoadingLoadControlledCheckMargin = (
            RHS - interactionRatio
        ) / RHS
        if interactionRatio <= RHS:
            self.localBucklingCombinedLoadingLoadControlledCheckPass = True
        else:
            self.localBucklingCombinedLoadingLoadControlledCheckPass = False

    def _strainCapacityCoefficient(self, name):
        """Configured strain-capacity coefficient ``defaults.<name>``, validated.

        Both displacement-controlled branches use ``alphah`` and ``alphagw``;
        a missing or nonpositive value has no meaning in ``ec`` and is rejected
        rather than evaluated.
        """
        value = getattr(self.Parameters.defaults, name, None)
        if (
            isinstance(value, bool)
            or not isinstance(value, (int, float))
            or not math.isfinite(value)
            or value <= 0
        ):
            raise ValueError(
                f"defaults.{name} must be a finite positive number in the F101 "
                f"configuration; got {value!r}"
            )
        return float(value)

    def localBucklingCombinedLoadingDisplacementControlled(
        self,
        thickness,
        pipeFabricationMethod,
        operatingCondition,
        safetyClass="high",
        limitState="ULS",
        pipeCondition="Cold",
        conditionEffect="Other",
    ):
        # Update the wall thickness ratio for provided wall thickness
        self.collapse(thickness, pipeFabricationMethod)

        alphah = self._strainCapacityCoefficient("alphah")
        alphagw = self._strainCapacityCoefficient("alphagw")
        if not 15 <= self.dOverTRatio <= 45:
            logging.critical("CAUTION: D/t ratio outside of code limits. Refer to Code")

        gammac = self.Parameters.conditionLoadEffectFactors.values[conditionEffect]
        # Eq. 4.7 with the same Table 4-4 combinations as the load-controlled check.
        # Signed components may cancel within a combination. Every resulting
        # design demand shall be finite and nonnegative, with compression
        # positive; tensile design strains require a separate limit-state check.
        designStrains = self._designLoadEffects("strain", limitState, gammac)
        if any(not math.isfinite(strain) or strain < 0 for strain in designStrains):
            raise ValueError("Each design strain must be finite and nonnegative (compression positive)")
        esd = max(designStrains)

        pInternal = self.Parameters.loadPressure.internal
        pExternal = self.Parameters.loadPressure.external
        ec = 0.78 * (self.tOverDRatio - 0.01) * alphah**-1.5 * alphagw
        if pInternal >= pExternal:
            ec *= (
                1 + 5.75 * (self.Parameters.loadPressure.minimumInternal - pExternal)
                / self.pressureContainmentResistance(thickness)
            )
        if not math.isfinite(ec) or ec <= 0:
            raise ValueError("The strain capacity must be finite and positive")

        if pInternal >= pExternal:
            logging.critical("Internal Overpressure")

            # DNV-OS-F101 (Oct 2013) eq. 5.29: eps_Sd <= eps_c / gamma_eps.
            gammae = self.Parameters.resistanceFactors.gammae[safetyClass]
            self.localBucklingCombinedLoadingDisplacementControlledCheckMargin = (
                ec - esd * gammae
            ) / ec
            if esd * gammae <= ec:
                self.localBucklingCombinedLoadingDisplacementControlledCheckPass = True
            else:
                self.localBucklingCombinedLoadingDisplacementControlledCheckPass = False

        else:
            logging.critical("External Overpressure")
            pressureTerm = (
                pExternal - self.Parameters.loadPressure.minimumInternal
            ) / self.collapsePressure
            pressureTerm *= (
                self.Parameters.other.safetyClass[safetyClass]
                * self.Parameters.materialResistanceFactors[limitState]
            )
            LHS = (
                esd / ec * self.Parameters.resistanceFactors.gammae[safetyClass]
            ) ** 0.8 + pressureTerm
            RHS = 1
            self.localBucklingCombinedLoadingDisplacementControlledCheckMargin = (
                RHS - LHS
            ) / RHS
            if LHS <= RHS:
                self.localBucklingCombinedLoadingDisplacementControlledCheckPass = True
            else:
                self.localBucklingCombinedLoadingDisplacementControlledCheckPass = False
