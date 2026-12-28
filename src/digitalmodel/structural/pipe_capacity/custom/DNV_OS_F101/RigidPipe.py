"""
Author : Vamsee Achanta
Date: 2018-07-12
Objective: To define pipe attributes (data) for offshore structural analysis
"""
import ast
import logging
import math
import numbers
import warnings
from pathlib import Path

import numpy as np

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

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


def _capacity_scale(units, key, scales):
    unit = units.get(key)
    if unit not in scales:
        raise ValueError(f"Unsupported {key} unit {unit!r}; expected one of {tuple(scales)}")
    return scales[unit]



CONFIGURED_TEMPERATURE = object()
#: gamma_F for a favourable functional load effect under ULS combinations a and
#: b. DNV-OS-F101 (August 2012) Table 4-4, footnote 1 (Sec.4, page 61): "If the
#: functional load effect reduces the combined load effects, gammaF shall be
#: taken as 1/1.1." Applied to both combinations by the ruling on #4636 item 2.
_FAVOURABLE_FUNCTIONAL_FACTOR = 1 / 1.1
_FAVOURABLE_FUNCTIONAL_STATES = ("ULS", "ULS_Local")
# Assumed C-Mn chart points in °C and MPa. The Oct 2013 Figure 2 reading is unconfirmed.
_C_MN_DERATING_POINTS = ((50.0, 0.0), (100.0, 30.0), (150.0, 50.0), (200.0, 70.0))
_MPA_PER_KSI = 6.894757293168361

#: gamma_eps for pipe WITHOUT supplementary requirement U, DNV-OS-F101
#: (January 2000, amended October 2005) Sec. 5 Table 5-8, p. 39 (#5704). The
#: ini row ``resistanceFactors.gammae`` (2.0/2.5/3.3) is the row for pipe with
#: supplementary requirement U. Pass a value as ``gammaEpsilon`` to use it.
GAMMA_EPSILON_2005_WITHOUT_U = {"low": 2.1, "medium": 2.6, "high": 3.5}


def _gamma_epsilon(value):
    """Caller gamma_eps as float, None when not given; refuses non-numbers.

    Only a real numeric scalar is accepted (Python int/float, NumPy integer
    and floating types). Booleans (Python and NumPy), strings, bytes,
    complex numbers and NumPy durations are refused: each would otherwise
    convert to a factor. ``np.timedelta64`` subclasses ``np.signedinteger``,
    so it passes ``numbers.Real``; its float is a count in its own time unit
    (1 ns gives 1.0, the same 1000 ps gives 1000.0).
    """
    if value is None:
        return None
    gamma = None
    if isinstance(value, numbers.Real) and not isinstance(
        value, (bool, np.bool_, np.timedelta64)
    ):
        gamma = float(value)
    if gamma is None or not math.isfinite(gamma) or gamma <= 0:
        raise ValueError(f"gammaEpsilon must be a finite number > 0; got {value!r}")
    return gamma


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

    def _invalidate_checks(self):
        """Withhold the previous section's limits and verdicts until recalculation."""
        self.burstResistance = self.incidentPressureContainmentLimits = None
        self.incidentPressureburstCheckPass = self.incidentPressureburstcheckMargin = None
        self.systemPressureTestLimit = None
        self.systemPressureTestCheckPass = self.systemPressureTestCheckMargin = None
        self.dOverTRatio = self.tOverDRatio = None
        self.elasticCollapseCapacity = self.plasticCollapseCapacity = self.collapsePressure = None
        self.localBucklingExternalPressureCheckMargin = self.localBucklingExternalPressureCheckPass = None
        self.propagationPressure = self.propagationBucklingCheckStatus = None
        self.propagationBucklingCheckMargin = self.propagationBucklingCheckPass = None
        self.plasticTensionCapacity = self.plasticMomentCapacity = self.Msd = self.Ssd = None
        self.localBucklingCombinedLoadingLoadControlledCheckApplicable = None
        self.localBucklingCombinedLoadingLoadControlledCheckMargin = None
        self.localBucklingCombinedLoadingLoadControlledCheckPass = None
        self.localBucklingCombinedLoadingDisplacementControlledCriterion = None
        self.localBucklingCombinedLoadingDisplacementControlledCheckApplicable = None
        self.localBucklingCombinedLoadingDisplacementControlledCheckMargin = None
        self.localBucklingCombinedLoadingDisplacementControlledCheckPass = None

    def updateCorrosionAllowance(self, CorrosionAllowance):
        """Set finite corrosion (in) from zero to below nominal wall less tolerance.

        A changed allowance invalidates prior checks and refreshes derived walls.
        """
        allowance = validate.non_negative("CorrosionAllowance", CorrosionAllowance)
        tolerance = self.thicknessFabricationTolerance or 0.0
        if allowance >= self.nominalWallThickness - tolerance:
            raise ValueError(
                f"CorrosionAllowance {allowance} leaves no wall: nominal "
                f"{self.nominalWallThickness} less tolerance {tolerance}"
            )
        if allowance != self.corrosionAllowance:
            self._invalidate_checks()
        self.corrosionAllowance = allowance
        if self.thickness1:  # thicknesses derived from the previous allowance
            self.DNVThickness()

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
    def temperatureDeratingValues(self, fluidTemperature=CONFIGURED_TEMPERATURE, material="C-Mn"):
        """Refresh C-Mn strengths for a finite temperature up to 200 °C.

        Omission uses the configured temperature. The assumed DNV-OS-F101
        (Oct 2013) Figure 2 points give no reduction through 50 °C. Apply
        the same interpolated reduction to yield and tensile strength.
        """
        if not isinstance(material, str) or material != "C-Mn":
            raise ValueError(
                f"temperature de-rating is implemented for C-Mn steel only; got {material!r}"
            )
        if fluidTemperature is CONFIGURED_TEMPERATURE:
            fluidTemperature = self.Parameters.loadPressure.fluidTemperature
        temperature = validate.finite("fluidTemperature", fluidTemperature)
        reduction = _c_mn_yield_derating_mpa(temperature) / _MPA_PER_KSI
        if reduction != getattr(self, "fy_temp", None):
            self._invalidate_checks()
        self.fy_temp = self.fu_temp = reduction
        self.updateStrengthValues()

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
        otherwise derive both from current temperature and alpha_U (Table 5-4).
        """
        alphaU = self.Parameters.materialStrengthFactors.Normally
        props = self.Parameters.materialProperties
        fy = getattr(self, "minimumYieldStrength", None)
        fu = getattr(self, "minimumTensileStrength", None)
        if fy is None:
            fy = (props.specifiedMinimumYieldStrength - getattr(self, "fy_temp", 0)) * alphaU
        if fu is None:
            fu = (props.specifiedMinimumTensileStrength - getattr(self, "fu_temp", 0)) * alphaU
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

    def _check_pressures(self, *names):
        for name in names:
            value = getattr(self.Parameters.loadPressure, name, None)
            if value is None or not math.isfinite(value):
                raise ValueError(f"{name} pressure must be finite")

    # ACTION : Need formulas for plt and ph
    def pressureContainment(
        self, operatingCondition, safetyClass="high", limitState="ULS"
    ):
        self.incidentPressureburstCheckPass = self.incidentPressureburstcheckMargin = None
        self.systemPressureTestCheckPass = self.systemPressureTestCheckMargin = None
        self._check_pressures("pli", "plt", "ph", "external")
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
        self.incidentPressureburstCheckPass = within_limit(LHS, RHS)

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
        self.systemPressureTestCheckPass = within_limit(demand, test_limit)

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
        self.localBucklingExternalPressureCheckPass = within_limit(LHS, RHS)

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
            self.propagationBucklingCheckPass = within_limit(LHS, RHS)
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
        evaluated with gamma_F = 1/1.1 for a favourable functional load
        (footnote 1; August 2012 text, #4636 item 2). Other limit states use
        their own row only, with 1/gamma_F as the favourable variant.
        """
        loads = self.Parameters.load.values[name]
        limitStates = ["ULS", "ULS_Local"] if limitState == "ULS" else [limitState]
        effects = []
        for state in limitStates:
            factorSet = self.Parameters.loadEffectFactors.values[state]
            favourable = (
                _FAVOURABLE_FUNCTIONAL_FACTOR
                if state in _FAVOURABLE_FUNCTIONAL_STATES
                else 1 / factorSet["functional"]
            )
            for functionalFactor in (factorSet["functional"], favourable):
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
        self.localBucklingCombinedLoadingLoadControlledCheckPass = None
        self.localBucklingCombinedLoadingLoadControlledCheckMargin = None
        self._check_pressures("internal", "external", "minimumInternal")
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
        self.localBucklingCombinedLoadingLoadControlledCheckPass = within_limit(interactionRatio, 1)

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
        gammaEpsilon=None,
    ):
        """Displacement-controlled local buckling.

        DNV-OS-F101 (October 2013) Sec. 5 D608 Eq. 5.30 and D609 Eq. 5.31
        can both apply. Criterion identifies the clause with the smallest
        CheckMargin, (capacity - demand) / capacity. If a required wall-ratio
        limit is exceeded or D608 strain capacity is nonpositive, CheckApplicable
        is False and CheckPass, CheckMargin and Criterion are None.

        ``pipeCondition`` is deprecated and ignored: strengths always come
        from _characteristicStrengths (temperature de-rated). The parameter
        is kept because existing callers pass it positionally.

        ``gammaEpsilon`` overrides the strain resistance factor; None keeps the
        ini row for ``safetyClass``. For pipe without supplementary requirement
        U under the 2000/2005 edition, pass
        ``GAMMA_EPSILON_2005_WITHOUT_U[safetyClass]``.
        """
        gammae = _gamma_epsilon(gammaEpsilon)
        self.localBucklingCombinedLoadingDisplacementControlledCheckPass = None
        self.localBucklingCombinedLoadingDisplacementControlledCheckMargin = None
        self._check_pressures("internal", "external", "minimumInternal")
        # Update the wall thickness ratio for provided wall thickness
        self.collapse(thickness, pipeFabricationMethod)

        pInternal = self.Parameters.loadPressure.internal
        pExternal = self.Parameters.loadPressure.external
        pmin = self.Parameters.loadPressure.minimumInternal
        checkD608 = pInternal >= pExternal
        # Preserve the external branch for pi < pe even if the caller supplies pmin > pi.
        checkD609 = pmin < pExternal or not checkD608
        inRange = (not checkD608 or self.dOverTRatio <= 45) and (
            not checkD609 or self.dOverTRatio < 45
        )
        self.localBucklingCombinedLoadingDisplacementControlledCriterion = None
        self.localBucklingCombinedLoadingDisplacementControlledCheckApplicable = inRange
        if not inRange:
            logging.critical("CAUTION: D/t ratio outside of code limits. Refer to Code")
            self.localBucklingCombinedLoadingDisplacementControlledCheckMargin = None
            self.localBucklingCombinedLoadingDisplacementControlledCheckPass = None
            return

        if gammae is None:
            gammae = self.Parameters.resistanceFactors.gammae[safetyClass]
        alphah = self._strainCapacityCoefficient("alphah")
        alphagw = self._strainCapacityCoefficient("alphagw")
        gammac = self.Parameters.conditionLoadEffectFactors.values[conditionEffect]
        # Eq. 4.7 with the same Table 4-4 combinations as the load-controlled check.
        # D608/D609 use the compressive strain magnitude; a strain entered as a
        # negative (compressive) number enters by magnitude, as bending does, so
        # eq. 5.31's 0.8 power never sees a negative base.
        esd = max(abs(e) for e in self._designLoadEffects("strain", limitState, gammac))

        criteria = {}
        if checkD608:
            ec = (
                0.78
                * (self.tOverDRatio - 0.01)
                * (
                    1
                    + 5.75
                    * (pmin - pExternal)
                    / self._burstResistance(thickness)
                )
                * alphah**-1.5
                * alphagw
            )
            logging.critical("Internal Overpressure")

            # D608 Eq. 5.30 compares gamma_eps * eps_Sd with eps_c.
            if ec <= 0:
                logging.critical("CAUTION: D608 Eq. 5.30 gives nonpositive strain capacity ec = %g", ec)
                self.localBucklingCombinedLoadingDisplacementControlledCheckApplicable = False
                self.localBucklingCombinedLoadingDisplacementControlledCheckMargin = None
                self.localBucklingCombinedLoadingDisplacementControlledCheckPass = None
                return
            criteria["D608"] = (esd * gammae, ec)
        if checkD609:
            ec = 0.78 * (self.tOverDRatio - 0.01) * alphah**-1.5 * alphagw
            logging.critical("External Overpressure")
            pressureTerm = (pExternal - pmin) / self.collapsePressure
            pressureTerm *= (
                self.Parameters.other.safetyClass[safetyClass]
                * self.Parameters.materialResistanceFactors[limitState]
            )
            LHS = (
                esd / ec * gammae
            ) ** 0.8 + pressureTerm
            criteria["D609"] = (LHS, 1)

        margins = {name: (rhs - lhs) / rhs for name, (lhs, rhs) in criteria.items()}
        governing = min(margins, key=margins.get)
        self.localBucklingCombinedLoadingDisplacementControlledCriterion = governing
        self.localBucklingCombinedLoadingDisplacementControlledCheckMargin = margins[governing]
        self.localBucklingCombinedLoadingDisplacementControlledCheckPass = all(
            within_limit(lhs, rhs) for lhs, rhs in criteria.values()
        )
