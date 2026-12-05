"""
Author : Vamsee Achanta
Date: 2018-07-12
Objective: To define pipe attributes (data) for offshore structural analysis
"""
import ast
import logging
import math
import warnings
from pathlib import Path

if __package__:
    from .ConfigurationManager import ConfigurationManager
    from .solvePolynomialEquation import solvePolynomialEquation
else:  # Bare RigidPipe import in the legacy layout with custom on the search path.
    from custom.DNV_OS_F101.ConfigurationManager import ConfigurationManager
    from custom.DNV_OS_F101.solvePolynomialEquation import solvePolynomialEquation

configuration_manager = ConfigurationManager(Path(__file__).with_name("DNV-OS-F101.ini"))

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
        else:
            self.Parameters = Parameters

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
            if Dmax is None or Dmin is None:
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

        This is the normal strength basis for pb, alpha_c, Mp, Sp, ppr and
        collapse. The system pressure test uses its own alpha_U per Table 5-3
        note 3. Sec. 5 C304 requires temperature de-rating of fy and fu (for
        C-Mn steel above 50 C), so the de-rating applies whatever
        ``pipeCondition`` says; "Cold" no longer suppresses it. The de-rating
        values come from temperatureDeratingValues (Figure 2, C-Mn).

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

    def _burstResistance(self, thickness, strengths=None):
        """Burst resistance in ksi at the supplied wall, eq. 5.8 and 5.9."""
        fy, fu = self._characteristicStrengths() if strengths is None else strengths
        fcb = min(fy, fu / 1.15)
        return 2 * thickness / (self.nominalDiameter - thickness) * fcb * 2 / math.sqrt(3)

    def pressureContainmentResistance(self, thickness=None):
        """Calculate, store and return the normal burst resistance in ksi."""
        if thickness is None:
            thickness = self.nominalWallThickness
        self.burstResistance = self._burstResistance(thickness)
        return self.burstResistance

    # ACTION : Need formulas for plt and ph
    def pressureContainment(
        self, operatingCondition, safetyClass="high", limitState="ULS"
    ):
        if safetyClass not in ("low", "medium", "high"):
            raise ValueError(f"Unknown safety class {safetyClass!r}. Expected low, medium or high.")

        thickness = self.thickness1[operatingCondition]
        pb = self.pressureContainmentResistance(thickness)
        # DNV-OS-F101 (2013) Sec.5 D 201 Eq. (5.6); Tables 5-2, 5-3, 5-9.
        gamma_m = self.Parameters.materialResistanceFactors[limitState]
        gamma_sc = self.Parameters.pressureContainment.safetyClass[safetyClass]
        wall_limit = pb / (gamma_m * gamma_sc)
        system_test_limit = (
            self.Parameters.loadPressure.plt
            / self.Parameters.pressureTestSafetyFactors.system[safetyClass]
            - self.Parameters.loadPressure.external
        )
        mill_test_limit = (
            self.Parameters.loadPressure.ph
            * self.Parameters.materialStrengthFactors.Normally
            / self.Parameters.pressureTestSafetyFactors.mill[safetyClass]
        )
        self.incidentPressureContainmentLimits = {
            "wall": wall_limit,
            "system_test": system_test_limit,
            "mill_test": mill_test_limit,
        }

        LHS = self.Parameters.loadPressure.pli - self.Parameters.loadPressure.external
        RHS = min(self.incidentPressureContainmentLimits.values())
        self.incidentPressureburstcheckMargin = (RHS - LHS) / RHS
        if LHS <= RHS:
            self.incidentPressureburstCheckPass = True
        else:
            self.incidentPressureburstCheckPass = False

        # DNV-OS-F101 (2013) Sec.5 B 204: low safety class during the test.
        # Table 5-3 note 3 sets alpha_U = 1.00, so use the de-rated SMYS and SMTS directly.
        # Test temperature basis OPEN: retain the current de-rating until the test
        # temperature is established separately from the design temperature.
        props = self.Parameters.materialProperties
        test_strengths = (
            props.specifiedMinimumYieldStrength - getattr(self, "fy_temp", 0.0),
            props.specifiedMinimumTensileStrength - getattr(self, "fu_temp", 0.0),
        )
        # Table 5-6: the pre-operation t1 excludes corrosion. Eq. (5.6) term 1
        # uses this wall resistance and the low-class pressure-containment factor.
        pb_test = self._burstResistance(self.thickness1["installation"], test_strengths)
        gamma_sc_low = self.Parameters.pressureContainment.safetyClass["low"]
        test_limit = pb_test / (gamma_m * gamma_sc_low)
        demand = self.Parameters.loadPressure.plt - self.Parameters.loadPressure.external
        self.systemPressureTestLimit = test_limit
        self.systemPressureTestCheckMargin = (test_limit - demand) / test_limit
        self.systemPressureTestCheckPass = demand <= test_limit

    @property
    def testPressureburstCheckMargin(self):
        warnings.warn(
            "testPressureburstCheckMargin is deprecated; use systemPressureTestCheckMargin",
            DeprecationWarning, stacklevel=2,
        )
        return self.systemPressureTestCheckMargin

    @property
    def testPressureburstCheckPass(self):
        warnings.warn(
            "testPressureburstCheckPass is deprecated; use systemPressureTestCheckPass",
            DeprecationWarning, stacklevel=2,
        )
        return self.systemPressureTestCheckPass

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

        Outside the wall-ratio or axial-force limits, CheckApplicable is
        False and both CheckPass and CheckMargin are None.

        ``pipeCondition`` is deprecated and ignored: strengths always come
        from _characteristicStrengths (temperature de-rated). The parameter
        is kept because existing callers pass it positionally.
        """
        # Update the wall thickness ratio for provided wall thickness
        self.collapse(thickness, pipeFabricationMethod)
        # One strength basis for every path; see _characteristicStrengths.
        # pipeCondition no longer suppresses de-rating.
        yieldStrength = self._characteristicStrengths()[0]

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

        # Eq. 5.19 and 5.28 apply for 15 <= D/t2 <= 45 (Sec. 5 D605, D607).
        if not 15 <= self.dOverTRatio <= 45:
            logging.critical(
                "CAUTION: D/t ratio outside of code limits. Adjust plastic loads with FEA findings prior to use"
            )
            self.Msd = self.Ssd = None
            self.localBucklingCombinedLoadingLoadControlledCheckApplicable = False
            self.localBucklingCombinedLoadingLoadControlledCheckMargin = None
            self.localBucklingCombinedLoadingLoadControlledCheckPass = None
            return

        # Retain native public capacities and the configured units of Msd/Ssd.
        # Convert each resistance once, including for the axial applicability check.
        units = self.Parameters.defaults.units
        if isinstance(units, str):
            units = ast.literal_eval(units)
        plasticMomentCapacity *= _capacity_scale(units, "loadBendingMoment", _MOMENT_UNITS_PER_KIP_IN)
        plasticTensionCapacity *= _capacity_scale(units, "loadEffectiveTension", _FORCE_UNITS_PER_KIP)

        pInternal = self.Parameters.loadPressure.internal
        pExternal = self.Parameters.loadPressure.external
        if pInternal >= pExternal:
            logging.critical("Internal Overpressure")
            overPressureRatio = (pInternal - pExternal) / self._burstResistance(thickness)
        else:
            logging.critical("External Overpressure")
            overPressureRatio = (
                pExternal - self.Parameters.loadPressure.minimumInternal
            ) / self.collapsePressure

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
        gammac = self.Parameters.conditionLoadEffectFactors.values[conditionEffect]

        combinations = list(
            zip(
                self._designLoadEffects("bendingMoment", limitState, gammac),
                self._designLoadEffects("effectiveTension", limitState, gammac),
            )
        )

        ratios = [interaction(Msd, Ssd) for Msd, Ssd in combinations]
        governing = max(range(len(combinations)), key=ratios.__getitem__)
        self.Msd, self.Ssd = combinations[governing]
        interactionRatio = ratios[governing]

        worstAxialRatio = max(abs(Ssd) / plasticTensionCapacity for _, Ssd in combinations)
        self.localBucklingCombinedLoadingLoadControlledCheckApplicable = worstAxialRatio < 0.4
        if not self.localBucklingCombinedLoadingLoadControlledCheckApplicable:
            logging.critical(
                "CAUTION: Tension loading ratio outside of code limits. Worst |Ssd|/Sp = %.6f (limit < 0.4)",
                worstAxialRatio,
            )
            self.localBucklingCombinedLoadingLoadControlledCheckMargin = None
            self.localBucklingCombinedLoadingLoadControlledCheckPass = None
            return

        self.localBucklingCombinedLoadingLoadControlledCheckMargin = 1 - interactionRatio
        self.localBucklingCombinedLoadingLoadControlledCheckPass = interactionRatio <= 1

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

        CheckMargin is (capacity - demand) / capacity. Outside the wall-ratio
        limit or for nonpositive strain capacity, CheckApplicable is False
        and CheckPass and CheckMargin are None.

        ``pipeCondition`` is deprecated and ignored: strengths always come
        from _characteristicStrengths (temperature de-rated). The parameter
        is kept because existing callers pass it positionally.
        """
        # Update the wall thickness ratio for provided wall thickness
        self.collapse(thickness, pipeFabricationMethod)

        # Eq. 5.29 applies for D/t2 <= 45 with pi >= pe (Sec. 5 D608); eq. 5.30
        # for D/t2 < 45 with pmin < pe (D609).
        pInternal = self.Parameters.loadPressure.internal
        pExternal = self.Parameters.loadPressure.external
        if pInternal >= pExternal:
            inRange = self.dOverTRatio <= 45
        else:
            inRange = self.dOverTRatio < 45
        self.localBucklingCombinedLoadingDisplacementControlledCheckApplicable = inRange
        if not inRange:
            logging.critical("CAUTION: D/t ratio outside of code limits. Refer to Code")
            self.localBucklingCombinedLoadingDisplacementControlledCheckMargin = None
            self.localBucklingCombinedLoadingDisplacementControlledCheckPass = None
            return

        alphah = self._strainCapacityCoefficient("alphah")
        alphagw = self._strainCapacityCoefficient("alphagw")
        gammac = self.Parameters.conditionLoadEffectFactors.values[conditionEffect]
        # Eq. 4.7 with the same Table 4-4 combinations as the load-controlled check.
        esd = max(self._designLoadEffects("strain", limitState, gammac))

        if pInternal >= pExternal:
            ec = (
                0.78
                * (self.tOverDRatio - 0.01)
                * (
                    1
                    + 5.75
                    * (self.Parameters.loadPressure.minimumInternal - pExternal)
                    / self._burstResistance(thickness)
                )
                * alphah**-1.5
                * alphagw
            )
            logging.critical("Internal Overpressure")

            # DNV-OS-F101 (Oct 2013) eq. 5.29: eps_Sd <= eps_c / gamma_eps.
            if ec <= 0:
                logging.critical("CAUTION: Eq. 5.29 gives nonpositive strain capacity ec = %g", ec)
                self.localBucklingCombinedLoadingDisplacementControlledCheckApplicable = False
                self.localBucklingCombinedLoadingDisplacementControlledCheckMargin = None
                self.localBucklingCombinedLoadingDisplacementControlledCheckPass = None
                return
            gammae = self.Parameters.resistanceFactors.gammae[safetyClass]
            LHS = esd * gammae
            RHS = ec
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

        self.localBucklingCombinedLoadingDisplacementControlledCheckMargin = (RHS - LHS) / RHS
        self.localBucklingCombinedLoadingDisplacementControlledCheckPass = LHS <= RHS
