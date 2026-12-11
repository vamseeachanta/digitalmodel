"""
Author : Vamsee Achanta
Date: 2018-07-12
Objective: To define pipe attributes (data) for offshore structural analysis
"""
import ast
import logging
import math
import os

try:
    from .ConfigurationManager import ConfigurationManager
    from .solvePolynomialEquation import solvePolynomialEquation
except ImportError:  # legacy script layout with ``custom`` on sys.path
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
_PRESSURE_UNITS_PER_KSI = {"ksi": 1.0, "psi": 1000.0}


def _capacity_scale(units, key, scales):
    if isinstance(units, str):
        units = ast.literal_eval(units)
    unit = units.get(key)
    if not isinstance(unit, str) or unit not in scales:
        raise ValueError(f"Unsupported {key} unit {unit!r}; expected one of {tuple(scales)}")
    return scales[unit]



# DNV-OS-F101 (Oct 2013) Figure 2, C-Mn yield de-rating (MPa) against
# temperature (C), read from the chart on PDF page 70 to +/-2 MPa.
_C_MN_DERATING_POINTS = ((50.0, 0.0), (100.0, 30.0), (150.0, 50.0), (200.0, 70.0))
_MPA_PER_KSI = 6.894757293168361


def _c_mn_yield_derating_mpa(temperature):
    """Linear interpolation of the Figure 2 C-Mn points; refuses above 200 C."""
    temperature = float(temperature)
    if not math.isfinite(temperature):
        raise ValueError(f"temperature must be finite; got {temperature!r}")
    first, last = _C_MN_DERATING_POINTS[0], _C_MN_DERATING_POINTS[-1]
    if temperature <= first[0]:
        return 0.0
    if temperature > last[0]:
        raise ValueError(
            f"temperature {temperature} C is above the DNV-OS-F101 Figure 2 range "
            f"(up to {last[0]:g} C); de-rating is not extrapolated"
        )
    for (t0, d0), (t1, d1) in zip(_C_MN_DERATING_POINTS, _C_MN_DERATING_POINTS[1:]):
        if temperature <= t1:
            return d0 + (d1 - d0) * (temperature - t0) / (t1 - t0)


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
            # Convert loadPressure once, from the INI's declared unit to the ksi
            # every check reads (carried over from #4353). A caller passing its
            # own Parameters supplies loadPressure in ksi.
            units = ast.literal_eval(self.Parameters.defaults.units)
            scale = _capacity_scale(units, "loadPressure", _PRESSURE_UNITS_PER_KSI)
            for field, value in self.Parameters.loadPressure.items():
                if field != "fluidTemperature":
                    self.Parameters.loadPressure[field] = value / scale
            units["loadPressure"] = "ksi"
            self.Parameters.defaults.units = repr(units)
        else:
            self.Parameters = Parameters
            units = getattr(getattr(Parameters, "defaults", None), "units", None)
            guidance = "pass loadPressure in ksi or omit Parameters to load and convert the INI"
            if isinstance(units, str):
                try:
                    units = ast.literal_eval(units)
                except (SyntaxError, ValueError) as exc:
                    raise ValueError(f"Invalid defaults.units {units!r}: {guidance}") from exc
            unit = units.get("loadPressure") if isinstance(units, dict) else None
            if unit != "ksi":
                raise ValueError(f"Supplied loadPressure unit {unit!r}: {guidance}")

        # ConfigurationManager returns these mappings as literals. A supplied
        # configuration may already contain decoded mappings.
        for section_name, field in (
            ("pressureTestSafetyFactors", "system"),
            ("pressureTestSafetyFactors", "mill"),
            ("pressureContainment", "safetyClass"),
            ("materialFabrication", "factors"),
            ("other", "safetyClass"),
            ("loadEffectFactors", "values"),
            ("load", "values"),
            ("conditionLoadEffectFactors", "values"),
            ("resistanceFactors", "gammae"),
        ):
            if Parameters is None:
                section = getattr(self.Parameters, section_name)
                value = getattr(section, field)
            else:
                section = getattr(Parameters, section_name, None)
                value = getattr(section, field, None)
            if isinstance(value, str):
                setattr(section, field, ast.literal_eval(value))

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
    def temperatureDeratingValues(self, fluidTemperature=None, material="C-Mn"):
        """Set the yield and tensile de-rating fy,temp and fu,temp in ksi.

        DNV-OS-F101 (Oct 2013) Sec. 5 C304: C-Mn steel is de-rated above
        50 C. Values come from the C-Mn curve of Figure 2, read from the chart
        (public text, PDF page 70) to +/-2 MPa, with linear interpolation
        between the read points. Per the guidance note, the yield de-rating
        is also applied to fu. Only C-Mn is implemented: 22Cr/25Cr follow a
        separate curve, and 13Cr normally requires testing (guidance note 2).
        Temperatures above the chart's last point (200 C) are refused.
        """
        if material != "C-Mn":
            raise ValueError(
                f"temperature de-rating is implemented for C-Mn steel only; got {material!r}"
            )
        if fluidTemperature is None:
            fluidTemperature = self.Parameters.loadPressure.fluidTemperature
        deratingMPa = _c_mn_yield_derating_mpa(fluidTemperature)
        self.fy_temp = deratingMPa / _MPA_PER_KSI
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

        Every strength path (pb, alpha_c, Mp, Sp, ppr, collapse) uses this one
        basis. Sec. 5 C304 requires temperature de-rating of fy and fu (for
        C-Mn steel above 50 C), so the de-rating applies whatever
        ``pipeCondition`` says; "Cold" no longer suppresses it. The de-rating
        values come from temperatureDeratingValues (Figure 2, C-Mn).

        Uses the de-rated values from updateStrengthValues when available;
        otherwise (SMYS - fy,temp) and (SMTS - fu,temp) times alpha_U
        (Table 5-4), with fy,temp/fu,temp from temperatureDeratingValues or,
        if that was not called, from loadPressure.fluidTemperature.
        """
        alphaU = self.Parameters.materialStrengthFactors.Normally
        props = self.Parameters.materialProperties
        fy = getattr(self, "minimumYieldStrength", None)
        fu = getattr(self, "minimumTensileStrength", None)
        if fy is None or fu is None:
            fyTemp = getattr(self, "fy_temp", None)
            fuTemp = getattr(self, "fu_temp", None)
            if fyTemp is None or fuTemp is None:
                fyTemp = fuTemp = (
                    _c_mn_yield_derating_mpa(self.Parameters.loadPressure.fluidTemperature)
                    / _MPA_PER_KSI
                )
        if fy is None:
            fy = (props.specifiedMinimumYieldStrength - fyTemp) * alphaU
        if fu is None:
            fu = (props.specifiedMinimumTensileStrength - fuTemp) * alphaU
        return fy, fu

    def pressureContainmentResistance(self, thickness=None):
        # Eq. 5.8, 5.9: fcb = min(fy, fu / 1.15) on characteristic strengths.
        fy, fu = self._characteristicStrengths()
        yield_ContainmentOrBurst = min(fy, fu / 1.15)
        if thickness is None:
            self.pressureContainmentResistance = (
                2
                * self.nominalWallThickness
                / (self.nominalDiameter - self.nominalWallThickness)
                * yield_ContainmentOrBurst
                * 2
                / math.sqrt(3)
            )
        else:
            self.pressureContainmentResistance = (
                2
                * thickness
                / (self.nominalDiameter - thickness)
                * yield_ContainmentOrBurst
                * 2
                / math.sqrt(3)
            )

    # ACTION : Need formulas for plt and ph
    def pressureContainment(
        self, operatingCondition, safetyClass="high", limitState="ULS"
    ):
        thickness = self.thickness1[operatingCondition]
        self.pressureContainmentResistance(thickness)
        # Eq. 5.6: pb(t1) / (gamma_m gamma_SC,PC), gamma_SC,PC from Table 5-3.
        quantity1 = (
            self.pressureContainmentResistance
            / self.Parameters.pressureContainment.safetyClass[safetyClass]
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
        # Test-pressure check keeps its legacy resistance basis (pb / alpha_spt / gamma_m).
        testResistance = (
            self.pressureContainmentResistance
            / self.Parameters.pressureTestSafetyFactors.system[safetyClass]
            / self.Parameters.materialResistanceFactors[limitState]
        )
        RHS = min(testResistance, self.Parameters.loadPressure.ph)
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
            self._characteristicStrengths()[0]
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
        """Propagation buckling, DNV-OS-F101 (Oct 2013) eq. 5.15 and 5.16.

        ``pipeCondition`` is deprecated and ignored: strengths always come
        from _characteristicStrengths (temperature de-rated). The parameter
        is kept because existing callers pass it positionally.
        """
        # Update the wall thickness ratio for provided wall thickness
        self.collapse(thickness, pipeFabricationMethod)

        # One strength basis for every path; see _characteristicStrengths.
        # pipeCondition no longer suppresses de-rating.
        yieldStrength = self._characteristicStrengths()[0]

        # Eq. 5.16 applies for 15 < D/t2 < 45.
        if 15 < self.dOverTRatio < 45:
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
            self.propagationBucklingCheckPass = LHS <= RHS
            self.propagationBucklingCheckStatus = "checked"
        else:
            # No verdict outside the eq. 5.16 range: Pass is None, not a
            # (truthy) message string.
            self.propagationBucklingCheckMargin = None
            self.propagationBucklingCheckPass = None
            self.propagationBucklingCheckStatus = (
                f"D/t = {self.dOverTRatio:.3g} outside eq. 5.16 range 15 < D/t2 < 45; "
                "detailed FEA may be required"
            )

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
        """Load-controlled local buckling, DNV-OS-F101 (Oct 2013) eq. 5.19 and 5.28.

        ``pipeCondition`` is deprecated and ignored: strengths always come
        from _characteristicStrengths (temperature de-rated). The parameter
        is kept because existing callers pass it positionally.
        """
        # Update the wall thickness ratio for provided wall thickness
        self.collapse(thickness, pipeFabricationMethod)
        # self.pressureContainment(operatingCondition, safetyClass)

        pInternal = self.Parameters.loadPressure.internal
        pExternal = self.Parameters.loadPressure.external
        if pInternal >= pExternal:
            logging.critical("Internal Overpressure")
            overPressureRatio = (
                pInternal - pExternal
            ) / self.pressureContainmentResistance
        else:
            logging.critical("External Overpressure")
            overPressureRatio = (
                pExternal - self.Parameters.loadPressure.minimumInternal
            ) / self.collapsePressure

        # One strength basis for every path; see _characteristicStrengths.
        # pipeCondition no longer suppresses de-rating.
        yieldStrength = self._characteristicStrengths()[0]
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
        # Characteristic fu (eq. 5.5). fy above comes from the same
        # _characteristicStrengths basis, so fy and fu are de-rated together
        # whatever pipeCondition says.
        alphaC = (1 - beta) + beta * self._characteristicStrengths()[1] / yieldStrength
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
        # Eq. 5.19 and 5.28 apply for 15 <= D/t2 <= 45 (Sec. 5 D605, D607).
        if not 15 <= self.dOverTRatio <= 45:
            logging.critical(
                "CAUTION: D/t ratio outside of code limits. Adjust platic loads with FEA findings prior to use"
            )
        if self.Ssd / plasticTensionCapacity >= 0.4:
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
        """Displacement-controlled local buckling, DNV-OS-F101 (Oct 2013) eq. 5.29 and 5.30.

        ``pipeCondition`` is deprecated and ignored: strengths always come
        from _characteristicStrengths (temperature de-rated). The parameter
        is kept because existing callers pass it positionally.
        """
        # Update the wall thickness ratio for provided wall thickness
        self.collapse(thickness, pipeFabricationMethod)

        alphah = self._strainCapacityCoefficient("alphah")
        alphagw = self._strainCapacityCoefficient("alphagw")
        # Eq. 5.29 applies for D/t2 <= 45 with pi >= pe (Sec. 5 D608); eq. 5.30
        # for D/t2 < 45 with pmin < pe (D609).
        if self.Parameters.loadPressure.internal >= self.Parameters.loadPressure.external:
            inRange = self.dOverTRatio <= 45
        else:
            inRange = self.dOverTRatio < 45
        if not inRange:
            logging.critical("CAUTION: D/t ratio outside of code limits. Refer to Code")

        gammac = self.Parameters.conditionLoadEffectFactors.values[conditionEffect]
        # Eq. 4.7 with the same Table 4-4 combinations as the load-controlled check.
        esd = max(self._designLoadEffects("strain", limitState, gammac))

        pInternal = self.Parameters.loadPressure.internal
        pExternal = self.Parameters.loadPressure.external
        if pInternal >= pExternal:
            ec = (
                0.78
                * (self.tOverDRatio - 0.01)
                * (
                    1
                    + 5.75
                    * (self.Parameters.loadPressure.minimumInternal - pExternal)
                    / self.pressureContainmentResistance
                )
                * alphah**-1.5
                * alphagw
            )
            logging.critical("Internal Overpressure")

            # DNV-OS-F101 (Oct 2013) eq. 5.29: eps_Sd <= eps_c / gamma_eps.
            gammae = self.Parameters.resistanceFactors.gammae[safetyClass]
            self.localBucklingCombinedLoadingDisplacementControlledCheckMargin = (
                esd * gammae - ec
            ) / ec
            if esd * gammae <= ec:
                self.localBucklingCombinedLoadingDisplacementControlledCheckPass = True
            else:
                self.localBucklingCombinedLoadingDisplacementControlledCheckPass = False

        else:
            ec = 0.78 * (self.tOverDRatio - 0.01) * alphah**-1.5 * alphagw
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
                LHS - RHS
            ) / RHS
            if LHS <= RHS:
                self.localBucklingCombinedLoadingDisplacementControlledCheckPass = True
            else:
                self.localBucklingCombinedLoadingDisplacementControlledCheckPass = False
