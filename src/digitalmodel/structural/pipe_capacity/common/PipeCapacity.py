"""Common pipe capacity calculation methods and utilities.

Clause conformity is assumed for the API, ASME and DNV routes. The code
names identify calculation models. Licensed conformity is not established.
"""

import logging
import math
import operator

from digitalmodel.structural.pipe_capacity.custom import ASMEMethods
from digitalmodel.common.validate import finite, in_range, positive
from digitalmodel.infrastructure.utils.update_deep import (
    update_deep_dictionary as update_deep_dictionary,
)
from digitalmodel.structural.pipe_capacity._pressure_results import (
    PressureResults as IndexedPressureResults,
)
from digitalmodel.structural.pipe_capacity.burst_regime import (
    barlow_burst_pressure,
    barlow_required_wall,
    rp1111_burst_pressure,
    rp1111_required_wall,
)
from digitalmodel.structural.pipe_capacity.api_std_2rd import (
    APIStd2RDInverse,
    resolve_pressure_value,
)
from digitalmodel.structural.pipe_capacity.api_tr_5c3 import APITR5C3Citations
from digitalmodel.common import validate
from digitalmodel.units import Q_
from digitalmodel.well.tubulars.casing import collapse_pressure


class PressureResults(IndexedPressureResults):
    def _assessed_wall(self, pipe_flag):
        """Return the remaining wall for a configured pipe with 0 <= loss <= design wall."""
        if not isinstance(pipe_flag, str) or not self.cfg.get(pipe_flag):
            raise ValueError("pipe_flag must name a configured pipe")
        geometry = self.cfg[pipe_flag]["Geometry"]
        wall = validate.positive("Design_WT", geometry["Design_WT"])
        return wall - validate.in_range("Corrosion_Allowance", geometry["Corrosion_Allowance"], 0, wall)

    def _check_assessment(self, load_condition_index, pipe_flag, specification_code,
                          thickness, keys):
        """Check direct evaluator inputs and return the assessed wall in inches.

        Require an existing pipe, code string, nonnegative integer case index
        and finite wall below OD/2. Only routes with a consumed-wall limit
        accept zero. DNV permits signed finite gauge pressures. Other
        routes require nonnegative pressures. Resolving fluid columns
        here validates them. Several burst routes still require scalars.
        """
        if not isinstance(pipe_flag, str) or not self.cfg.get(pipe_flag):
            raise ValueError("pipe_flag must name a configured pipe")
        if not isinstance(specification_code, str) or not specification_code.strip():
            raise ValueError("specification_code must be a nonempty string")
        validate.in_range("load_condition_index", load_condition_index, 0, len(self.cfg["Design"]) - 1)
        code = specification_code.upper()
        dnv = "DNV" in code and ("F101" in code or "F201" in code)
        try:
            od = validate.positive("Nominal_OD", self.cfg[pipe_flag]["Geometry"]["Nominal_OD"])
            thickness = validate.in_range(
                "thickness", thickness, 0, od / 2, high_inclusive=False,
                low_inclusive=dnv or "API STD 2RD" in specification_code or "API RP 1111" in specification_code,
            )
        except TypeError as exc:
            # The collapse evaluator reports malformed geometry as ValueError.
            raise ValueError(str(exc)) from exc
        design = self.cfg["Design"][operator.index(load_condition_index)]
        for key in keys:
            if key not in design or not isinstance(design[key], dict) \
                    or pipe_flag not in design[key]:
                raise ValueError(
                    f"Design[{load_condition_index}].{key}.{pipe_flag} is required")
            value = design[key][pipe_flag]
            name = f"Design[{load_condition_index}].{key}.{pipe_flag}"
            if isinstance(value, dict):
                for field in ("fluid_density", "fluid_column"):
                    validate.non_negative(f"{name}.{field}", value.get(field))
                value = resolve_pressure_value(value)
            if dnv:
                validate.finite(name, value)
            else:
                validate.non_negative(name, value)
        return thickness

    def api_std_2rd_k(self, pipe_flag, specification_code, load_condition):
        """Burst factor k of API STD 2RD for this pipe, with no silent choice.

        ``DesignFactors[code][load condition].k`` is a number, or a table by pipe
        specification (API 5L, API 5CT, ASME). ``k_basis`` beside it names the
        row; without it the lowest k governs (the lower burst capacity and the
        larger minimum wall). The k used and its basis are recorded in the
        result under ``k_used`` (#5415, PRO-121). Before, the API 5L row was
        taken for every pipe.
        """
        factors = self.cfg["DesignFactors"][specification_code][load_condition]
        table = factors["k"]
        named = factors.get("k_basis")
        # Every k, selected or not, is a real, finite number in (0, 1] (no
        # Booleans, NaN, None, text, complex or time values), as the standalone
        # APISTD2RDBurst requires.
        label = f"DesignFactors.{specification_code}.{load_condition}.k"
        if not isinstance(table, dict):
            k, row, basis = (validate.in_range(label, table, 0, 1, low_inclusive=False),
                             None, "single k given")
        else:
            if not table:
                raise ValueError(f"{label} table is empty")
            table = {name: validate.in_range(f"{label}[{name!r}]", value, 0, 1, low_inclusive=False)
                     for name, value in table.items()}
            if named is not None:
                if named not in table:
                    raise ValueError(
                        f"{label}_basis {named!r} is not a row of k; rows: {sorted(table)}"
                    )
                k, row, basis = table[named], named, "k_basis names the row"
            else:
                k = min(table.values())
                row = ", ".join(sorted(name for name, v in table.items() if v == k))
                basis = "k_basis not given: the lowest k governs (lower burst capacity)"
        update_deep_dictionary(
            self.cfg,
            {self._result_key: {pipe_flag: {load_condition: {specification_code: {
                "k_used": {"k": k, "row": row, "basis": basis}}}}}},
        )
        return k


class PipeCapacity(PressureResults, APIStd2RDInverse):
    def __init__(self, cfg):
        self.cfg = cfg

    def evaluate_pipe_wall(self):
        if self.cfg["Outer_Pipe"] != None:
            self.evaluate_load_conditions(pipe_flag="Outer_Pipe")
        if self.cfg["Inner_Pipe"] != None:
            self.evaluate_load_conditions(pipe_flag="Inner_Pipe")

    def evaluate_load_conditions(self, pipe_flag):
        """Evaluate the current design list for Outer_Pipe or Inner_Pipe."""
        self._clear_load_indices(pipe_flag)
        self._sweeping = True
        try:
            self._evaluate_cases(pipe_flag)
        finally:
            self._sweeping = False

    def _evaluate_cases(self, pipe_flag):
        for load_condition_index in range(0, len(self.cfg["Design"])):
            for code_index in range(
                0, len(self.cfg["Design"][load_condition_index]["Code"])
            ):
                specification_code = self.cfg["Design"][load_condition_index]["Code"][
                    code_index
                ][pipe_flag]
                logging.info(
                    "Finished processing results for code: {0}".format(
                        specification_code
                    )
                )
                load_condition = self.cfg["Design"][load_condition_index][
                    "Load Condition"
                ][pipe_flag]
                if load_condition == "internal_pressure":
                    self.internal_pressure(
                        pipe_flag, specification_code, load_condition_index
                    )
                if load_condition == "external_pressure":
                    self.external_pressure(
                        pipe_flag, specification_code, load_condition_index
                    )
                if load_condition == "collapse_propagation":
                    self.collapse_propagation(
                        pipe_flag, specification_code, load_condition_index
                    )

    def internal_pressure(self, pipe_flag, specification_code, load_condition_index):
        remaining = self._assessed_wall(pipe_flag)
        thickness = self.cfg[pipe_flag]["Geometry"]["Design_WT"]
        load_condition = self.cfg["Design"][load_condition_index]["Load Condition"][
            pipe_flag
        ]

        (
            minimum_thickness,
            pressure,
        ) = self.internal_pressure_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness
        )
        self.update_pressure_results(
            minimum_thickness,
            pipe_flag,
            pressure,
            specification_code,
            thickness,
            load_condition,
            load_condition_index=load_condition_index,
            custom_tag="Zero Corrosion Allowance",
        )

        thickness = remaining
        (
            minimum_thickness,
            pressure,
        ) = self.internal_pressure_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness
        )

        self.update_pressure_results(
            minimum_thickness + self.cfg[pipe_flag]["Geometry"]["Corrosion_Allowance"],
            pipe_flag,
            pressure,
            specification_code,
            thickness,
            load_condition,
            load_condition_index=load_condition_index,
            custom_tag="With Corrosion Allowance",
        )

    def collapse_propagation(self, pipe_flag, specification_code, load_condition_index):
        remaining = self._assessed_wall(pipe_flag)
        thickness = self.cfg[pipe_flag]["Geometry"]["Design_WT"]
        load_condition = self.cfg["Design"][load_condition_index]["Load Condition"][
            pipe_flag
        ]

        (
            minimum_thickness,
            pressure,
        ) = self.collapse_propagation_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness
        )
        self.update_pressure_results(
            minimum_thickness,
            pipe_flag,
            pressure,
            specification_code,
            thickness,
            load_condition,
            load_condition_index=load_condition_index,
            custom_tag="Zero Corrosion Allowance",
        )

        thickness = remaining
        (
            minimum_thickness,
            pressure,
        ) = self.collapse_propagation_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness
        )

        self.update_pressure_results(
            minimum_thickness + self.cfg[pipe_flag]["Geometry"]["Corrosion_Allowance"],
            pipe_flag,
            pressure,
            specification_code,
            thickness,
            load_condition,
            load_condition_index=load_condition_index,
            custom_tag="With Corrosion Allowance",
        )

    def external_pressure(self, pipe_flag, specification_code, load_condition_index):
        remaining = self._assessed_wall(pipe_flag)
        thickness = self.cfg[pipe_flag]["Geometry"]["Design_WT"]
        load_condition = self.cfg["Design"][load_condition_index]["Load Condition"][
            pipe_flag
        ]

        (
            minimum_thickness,
            pressure,
        ) = self.external_pressure_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness
        )
        self.update_pressure_results(
            minimum_thickness,
            pipe_flag,
            pressure,
            specification_code,
            thickness,
            load_condition,
            load_condition_index=load_condition_index,
            custom_tag="Zero Corrosion Allowance",
        )

        thickness = remaining
        (
            minimum_thickness,
            pressure,
        ) = self.external_pressure_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness
        )

        self.update_pressure_results(
            minimum_thickness + self.cfg[pipe_flag]["Geometry"]["Corrosion_Allowance"],
            pipe_flag,
            pressure,
            specification_code,
            thickness,
            load_condition,
            load_condition_index=load_condition_index,
            custom_tag="With Corrosion Allowance",
        )

    def internal_pressure_specification_code_based_evaluation(
        self, load_condition_index, pipe_flag, specification_code, thickness
    ):
        """Assess a required wall and both pressures under _check_assessment."""
        thickness = self._check_assessment(
            load_condition_index, pipe_flag, specification_code, thickness,
            ("InternalPressure", "ExternalPressure"),
        )
        if "ASME B31" in specification_code:
            pressure = self.evaluate_burst_pressure_modified_burlow_equation(
                pipe_flag, specification_code, load_condition_index, thickness
            )
            minimum_thickness = (
                self.evaluate_burst_minimum_thickness_modified_burlow_equation(
                    pipe_flag, specification_code, load_condition_index
                )
            )

        elif "API STD 2RD-2013" in specification_code:
            pressure = self.evaluate_burst_pressure_API_STD_2RD(
                pipe_flag, specification_code, load_condition_index, thickness
            )
            minimum_thickness = self.evaluate_burst_minimum_thickness_API_STD_2RD(
                pipe_flag, specification_code, load_condition_index
            )

        elif "API RP 1111-2009" in specification_code:
            pressure = self.evaluate_burst_pressure_API_RP_1111(
                pipe_flag, specification_code, load_condition_index, thickness
            )
            minimum_thickness = self.evaluate_burst_minimum_thickness_API_RP_1111(
                pipe_flag, specification_code, load_condition_index
            )

        elif "API RP 16Q-2017" in specification_code:
            api_rp_16q = API_RP_16Q(self.cfg)
            pressure = api_rp_16q.get_burst_pressure(pipe_flag, load_condition_index, thickness)
            minimum_thickness = api_rp_16q.get_burst_minimum_thickness(
                pipe_flag, load_condition_index
            )

        elif "30 CFR Part 250" in specification_code:
            cfr_30_part_250 = CFR_30_Part_250(self.cfg)
            pressure = cfr_30_part_250.get_burst_pressure(
                pipe_flag, load_condition_index, thickness
            )
            minimum_thickness = cfr_30_part_250.get_burst_minimum_thickness(
                pipe_flag, load_condition_index
            )
        else:
            raise ValueError(f"unsupported specification_code {specification_code!r} for internal_pressure")

        return minimum_thickness, pressure

    def evaluate_burst_pressure_API_STD_2RD(
        self, pipe_flag, specification_code, load_condition_index, thickness
    ):
        load_condition = self.cfg["Design"][load_condition_index]["Load Condition"][
            pipe_flag
        ]
        pressure = (
            self.cfg["DesignFactors"][specification_code][load_condition]["Fd"]
            * self.api_std_2rd_k(pipe_flag, specification_code, load_condition)
            * (
                self.cfg[pipe_flag]["Material"]["SMYS"]
                + self.cfg[pipe_flag]["Material"]["SMUS"]
            )
            * math.log(
                self.cfg[pipe_flag]["Geometry"]["Nominal_OD"]
                / (self.cfg[pipe_flag]["Geometry"]["Nominal_OD"] - 2 * thickness)
            )
        )
        return pressure

    def _api_rp_1111_burst_terms(self, pipe_flag, specification_code, load_condition_index):
        """Outside diameter, factored strength f_d (SMYS + SMUS) and D/t transition."""
        load_condition = self.cfg["Design"][load_condition_index]["Load Condition"][
            pipe_flag
        ]
        factors = self.cfg["DesignFactors"][specification_code]
        strength = factors[load_condition]["Fd"] * (
            self.cfg[pipe_flag]["Material"]["SMYS"]
            + self.cfg[pipe_flag]["Material"]["SMUS"]
        )
        return (self.cfg[pipe_flag]["Geometry"]["Nominal_OD"], strength,
                factors["D_over_T_Trasition_Ratio"])


    def evaluate_burst_pressure_API_RP_1111(
        self, pipe_flag, specification_code, load_condition_index, thickness
    ):
        """Burst pressure of the wall ``thickness`` being assessed.

        The branch is chosen by the D/t of that thickness, not of the design
        wall (#4277 item 31, #5381): the thick-wall form 0.45 f (SMYS + SMUS)
        ln(D / (D - 2t)) at D/t <= transition, else the thin-wall form
        0.90 f (SMYS + SMUS) t / (D - t).
        """
        od, strength, transition = self._api_rp_1111_burst_terms(
            pipe_flag, specification_code, load_condition_index
        )
        if thickness <= 0.0:
            return 0.0  # wall fully consumed (corrosion allowance = design wall)
        return rp1111_burst_pressure(od, strength, transition, thickness)

    def evaluate_burst_minimum_thickness_API_RP_1111(
        self, pipe_flag, specification_code, load_condition_index
    ):
        """Smallest wall whose own regime's burst pressure meets the net pressure.

        The regime follows the wall solved for, not Design_WT, and the thin-wall
        root is taken when it lies in the thin regime, since it is the smaller
        wall (#5381, as #5376 for asset_integrity). Put back into the burst
        pressure, the result returns the net design pressure.
        """
        od, strength, transition = self._api_rp_1111_burst_terms(
            pipe_flag, specification_code, load_condition_index
        )
        design = self.cfg["Design"][load_condition_index]
        net = resolve_pressure_value(design["InternalPressure"][pipe_flag]) - resolve_pressure_value(
            design["ExternalPressure"][pipe_flag]
        )
        return rp1111_required_wall(od, strength, transition, net)

    def _barlow_burst_terms(self, pipe_flag, specification_code, load_condition_index):
        """Outside diameter, allowable hoop stress, D/t transition and design pressures."""
        load_condition = self.cfg["Design"][load_condition_index]["Load Condition"][
            pipe_flag
        ]
        design = self.cfg["Design"][load_condition_index]
        stress_hoop = (
            self.cfg[pipe_flag]["Material"]["SMYS"]
            * self.cfg["DesignFactors"][specification_code][load_condition]
            * self.cfg[pipe_flag]["Material"]["WeldFactor"]["Seamless"]
            * design["Material"]["temperature_derating"][pipe_flag][specification_code]
        )
        return (
            self.cfg[pipe_flag]["Geometry"]["Nominal_OD"],
            stress_hoop,
            self.cfg["DesignFactors"][specification_code]["D_over_T_Trasition_Ratio"],
            design["InternalPressure"][pipe_flag],
            design["ExternalPressure"][pipe_flag],
        )


    def evaluate_burst_pressure_modified_burlow_equation(
        self, pipe_flag, specification_code, load_condition_index, thickness
    ):
        """Modified Barlow burst of the wall ``thickness`` being assessed.

        The thin-wall form applies for D/t >= the transition ratio and the
        thick-wall form below it, by the D/t of that wall, not of Design_WT
        (#5381). The external pressure is added back.
        """
        od, stress_hoop, transition, _, external = self._barlow_burst_terms(
            pipe_flag, specification_code, load_condition_index
        )
        return barlow_burst_pressure(od, stress_hoop, transition, thickness, external)

    def evaluate_burst_minimum_thickness_modified_burlow_equation(
        self, pipe_flag, specification_code, load_condition_index
    ):
        """Required wall for modified Barlow burst, in the regime of that wall.

        The regime follows the wall solved for, not Design_WT (#5381, as #5376
        for asset_integrity). Put back into the burst pressure, the result
        returns the internal design pressure.
        """
        od, stress_hoop, transition, internal, external = self._barlow_burst_terms(
            pipe_flag, specification_code, load_condition_index
        )
        return barlow_required_wall(od, stress_hoop, transition, internal - external)

    def external_pressure_specification_code_based_evaluation(
        self, load_condition_index, pipe_flag, specification_code, thickness
    ):
        """Assess a required wall and external pressure under _check_assessment."""
        thickness = self._check_assessment(
            load_condition_index, pipe_flag, specification_code, thickness, ("ExternalPressure",)
        )
        if "API STD 2RD-2013" in specification_code:
            minimum_thickness = self.evaluate_collapse_minimum_thickness_API_STD_2RD(
                pipe_flag, specification_code, load_condition_index
            )
            pressure = self.evaluate_collapse_pressure_API_STD_2RD(
                pipe_flag, specification_code, load_condition_index, thickness
            )

        elif "API TR 5C3-2018" in specification_code:
            api_tr_5c3 = API_TR_5C3(self.cfg, pipe_flag, load_condition_index)
            pressure = api_tr_5c3.get_collapse_pressure(thickness)
            minimum_thickness = api_tr_5c3.get_collapse_minimum_thickness()
        else:
            raise ValueError(f"unsupported specification_code {specification_code!r} for external_pressure")

        return minimum_thickness, pressure

    def evaluate_collapse_pressure_API_STD_2RD(
        self, pipe_flag, specification_code, load_condition_index, thickness
    ):
        # The elastic/plastic collapse allowance tends to zero with the wall.
        self._validate_collapse_wall(pipe_flag, thickness)
        if thickness == 0:
            return 0.0
        load_condition = self.cfg["Design"][load_condition_index]["Load Condition"][
            pipe_flag
        ]

        d_over_t = self.cfg[pipe_flag]["Geometry"]["Nominal_OD"] / thickness
        t_over_d = 1 / d_over_t
        material = self.cfg[pipe_flag]["Material"]["Material"]
        E = self.cfg["Material"][material]["E"]
        Poissionsratio = self.cfg["Material"][material]["Poissionsratio"]

        Py = 2 * self.cfg[pipe_flag]["Material"]["SMYS"] * t_over_d
        Pel = 2 * E * (t_over_d**3) / (1 - Poissionsratio**2)
        Pc = Py * Pel / (math.sqrt(Py**2 + Pel**2))
        Pe = Pc * self.cfg["DesignFactors"][specification_code][load_condition]["Fd"]

        return Pe

    def collapse_propagation_specification_code_based_evaluation(
        self, load_condition_index, pipe_flag, specification_code, thickness
    ):
        """Assess a required wall and external pressure under _check_assessment."""
        thickness = self._check_assessment(
            load_condition_index, pipe_flag, specification_code, thickness, ("ExternalPressure",)
        )
        if (
            "API STD 2RD-2013" in specification_code
            or "API RP 1111-2009" in specification_code
        ):
            pressure = self.evaluate_collapse_propagation_pressure_API_RP_1111(
                pipe_flag, specification_code, load_condition_index, thickness
            )
            minimum_thickness = (
                self.evaluate_collapse_propagation_minimum_thickness_API_RP_1111(
                    pipe_flag, specification_code, load_condition_index
                )
            )
        else:
            raise ValueError(f"unsupported specification_code {specification_code!r} for collapse_propagation")

        return minimum_thickness, pressure

    def evaluate_collapse_propagation_pressure_API_RP_1111(
        self, pipe_flag, specification_code, load_condition_index, thickness
    ):
        load_condition = self.cfg["Design"][load_condition_index]["Load Condition"][
            pipe_flag
        ]
        Pp = (
            24
            * self.cfg[pipe_flag]["Material"]["SMYS"]
            * ((thickness / self.cfg[pipe_flag]["Geometry"]["Nominal_OD"]) ** 2.4)
        )

        pressure = (
            Pp * self.cfg["DesignFactors"][specification_code][load_condition]["Fp"]
        )

        return pressure

    def evaluate_collapse_propagation_minimum_thickness_API_RP_1111(
        self, pipe_flag, specification_code, load_condition_index
    ):
        load_condition = self.cfg["Design"][load_condition_index]["Load Condition"][
            pipe_flag
        ]
        # A plain pressure or a fluid column, resolved as in the custom copy;
        # the old branch indexed a plain pressure and failed (duplicate audit).
        Po = resolve_pressure_value(
            self.cfg["Design"][load_condition_index]["ExternalPressure"][pipe_flag]
        )
        if Po < 0.0:
            raise ValueError("External pressure must be nonnegative for propagation sizing")
        Pp = Po / self.cfg["DesignFactors"][specification_code][load_condition]["Fp"]
        minimum_thickness = (
            (Pp / 24 / self.cfg[pipe_flag]["Material"]["SMYS"]) ** (1 / 2.4)
        ) * self.cfg[pipe_flag]["Geometry"]["Nominal_OD"]

        return minimum_thickness


class InternalPressureMethods:
    pass


class OtherMethodsTobeIncorporated:
    ASMEB314InternalPressure = staticmethod(ASMEMethods.ASMEB314InternalPressure)
    ASMEB314LogitudinalStress = staticmethod(ASMEMethods.ASMEB314LogitudinalStress)
    ASMEB314EquivalentStress = staticmethod(ASMEMethods.ASMEB314EquivalentStress)
    ASMEB318InternalPressure = staticmethod(ASMEMethods.ASMEB318InternalPressure)
    ASMEB318LogitudinalStress = staticmethod(ASMEMethods.ASMEB318LogitudinalStress)
    ASMEB318EquivalentStress = staticmethod(ASMEMethods.ASMEB318EquivalentStress)


class API_RP_2RD:
    def __init__(self, cfg):
        self.cfg = cfg


class API_RP_16Q:
    """Assumed stress model using the mean-radius fibre in VonMises_Pipe."""

    def __init__(self, cfg):
        import datetime

        self.cfg = cfg
        self.edition = "second"
        self.release_date = datetime.date(2017, 4, 1)

    def get_burst_minimum_thickness(self, pipe_flag, load_condition_index):
        vm = VonMises_Pipe(self.cfg, pipe_flag, load_condition_index)
        minimum_thickness = vm.get_burst_minimum_thickness()

        return minimum_thickness

    def get_burst_pressure(self, pipe_flag, load_condition_index, thickness=None):
        vm = VonMises_Pipe(self.cfg, pipe_flag, load_condition_index)
        pressure = vm.get_burst_pressure(thickness)

        return pressure


class API_TR_5C3(APITR5C3Citations):
    def __init__(self, cfg, pipe_flag, load_condition_index):
        self.cfg = cfg
        self.edition = self.EDITION
        self.release_date = self.RELEASE_DATE
        self.init_calculate_required_properties(pipe_flag, load_condition_index)

    def init_calculate_required_properties(self, pipe_flag, load_condition_index):
        self.pipe_flag = pipe_flag
        self.D_o = self.cfg[pipe_flag]["Geometry"]["Nominal_OD"]
        self.D_i = self.cfg[pipe_flag]["Geometry"]["Nominal_ID"]
        self.t = self.cfg[pipe_flag]["Geometry"]["Design_WT"]
        self.loads = self.cfg["Design"][load_condition_index]
        self.P_o = self.loads["ExternalPressure"][pipe_flag]
        self.P_i = self.loads["InternalPressure"][pipe_flag]

    def _collapse(self, t=None):
        """Collapse pressure (psi) and regime at wall ``t``, no axial load.

        API TR 5C3 (first edition, 2008) splits collapse into yield, plastic,
        transition and elastic regimes by D/t, with limits and coefficients that
        depend on the minimum yield strength. The elastic formula alone overstates
        the resistance below the transition/elastic limit (#4634). Clause conformity
        is assumed. The 2018 dispatch label retains the 2008 model.
        """
        t = self.t if t is None else t
        smys = self.cfg[self.pipe_flag]["Material"]["SMYS"]
        if not (math.isfinite(smys) and smys > 0):
            raise ValueError(f"SMYS must be finite and positive, got {smys}")
        return collapse_pressure(self.D_o, t, smys)

    def get_collapse_pressure(self, t=None):
        return self._collapse(t)[0]

    def get_collapse_regime(self, t=None):
        """Governing regime: yield, plastic, transition or elastic."""
        return self._collapse(t)[1]

    def get_collapse_minimum_thickness(self, external_pressure=None):
        import numpy as np

        if external_pressure != None:
            self.P_o = external_pressure

        if not math.isfinite(self.t):
            self.P_o = self.loads["ExternalPressure"][self.pipe_flag]
            raise ValueError(f"wall thickness must be finite, got {self.t}")
        self.d_over_t = self.D_o / self.t
        d_over_t = []
        collapse_pressure = []
        number_of_steps = 100
        parameter_attribute = "d_over_t"
        # TODO Set attr to run it further. Generalize the code for reuse as common code.
        # Below D/t = 2 (a solid bar) the yield formula falls again (#4634).
        parameter_min = max(self.d_over_t / 2, 2.0)
        parameter_max = self.d_over_t * 30
        for step in range(1, number_of_steps):
            self.d_over_t = (
                parameter_min + (parameter_max - parameter_min) / number_of_steps * step
            )
            d_over_t.append(self.d_over_t)
            collapse_pressure.append(
                self.get_collapse_pressure(self.D_o / self.d_over_t)
            )

        # The argument sets the target when given; otherwise the load case (#4629).
        x = (external_pressure if external_pressure is not None
             else self.loads["ExternalPressure"][self.pipe_flag])
        if not math.isfinite(x):
            self.P_o = self.loads["ExternalPressure"][self.pipe_flag]
            self.d_over_t = self.D_o / self.t
            raise ValueError(f"external pressure must be finite, got {x}")
        xp = collapse_pressure
        fp = d_over_t
        if x > max(xp):
            # The required wall is thicker than the thickest trial (#4626): refuse
            # rather than return that trial, which would be unconservative.
            ceiling = self.D_o / min(fp)
            self.P_o = self.loads["ExternalPressure"][self.pipe_flag]
            self.d_over_t = self.D_o / self.t
            raise ValueError(
                f"Required wall is above the search ceiling of {ceiling:.4f} in "
                f"(D/t {min(fp):.3f}); collapse pressure at the ceiling is "
                f"{max(xp):.0f} psi against an external pressure of {x:.0f} psi."
            )
        if x < min(xp):
            # Below the thinnest trial the conservative thinnest trial is kept (#4626).
            target_d_over_t = float(np.interp(x, xp[::-1], fp[::-1]))
        else:
            # Root-solve Pe(D/t) = x inside the bracketing trials (#4629). Linear
            # interpolation on the convex collapse curve returned a thin wall. The
            # thicker end (lower D/t, Pe >= x) of the final bracket is returned.
            k = next(i for i in range(len(xp) - 1) if xp[i] >= x >= xp[i + 1])
            lo, hi = fp[k], fp[k + 1]
            for _ in range(100):
                mid = (lo + hi) / 2
                if self.get_collapse_pressure(self.D_o / mid) >= x:
                    lo = mid
                else:
                    hi = mid
            target_d_over_t = lo
        min_wall_thickness_at_limit = self.D_o / target_d_over_t

        self.P_o = self.loads["ExternalPressure"][self.pipe_flag]
        self.d_over_t = self.D_o / self.t

        return min_wall_thickness_at_limit


class VonMises_Pipe:
    def __init__(self, cfg, pipe_flag, load_condition_index):
        self.cfg = cfg
        self.init_calculate_required_properties(pipe_flag, load_condition_index)
        self.vm_stress = self.get_stress()

    def init_calculate_required_properties(self, pipe_flag, load_condition_index):
        """Read a configured pipe and integer case index, with inch/psi geometry and loads.

        Require positive diameters and wall below OD/2, nonnegative pressures,
        a finite bending moment (kN m) and exactly one signed finite force (kN).
        """
        if not isinstance(pipe_flag, str) or not self.cfg.get(pipe_flag):
            raise ValueError("pipe_flag must name a configured pipe")
        validate.in_range("load_condition_index", load_condition_index, 0, len(self.cfg["Design"]) - 1)
        self.pipe_flag = pipe_flag
        geometry = self.cfg[pipe_flag]["Geometry"]
        self.D_o = validate.positive("Nominal_OD", geometry["Nominal_OD"])
        self.D_i = validate.in_range("Nominal_ID", geometry["Nominal_ID"], 0, self.D_o,
                                     low_inclusive=False, high_inclusive=False)
        self.t = validate.in_range("Design_WT", geometry["Design_WT"], 0, self.D_o / 2,
                                   low_inclusive=False, high_inclusive=False)
        self.loads = self.cfg["Design"][load_condition_index]
        self.P_o = validate.non_negative("ExternalPressure", self.loads["ExternalPressure"][pipe_flag])
        self.P_i = validate.non_negative("InternalPressure", self.loads["InternalPressure"][pipe_flag])

        # The assessed pipe's own section and strength. The concentric
        # equivalent section holds only mass and stiffness, not SMYS.
        own = self.cfg[pipe_flag].get("section_properties", {}).get("pipe")
        if own is None and self.cfg.get("Inner_Pipe") is None:
            own = self.cfg.get("equivalent_pipe", getattr(self.cfg, "equivalent_pipe", {}))[
                "section_properties"]["pipe"]
        if own is None:
            raise ValueError(f"{pipe_flag} section_properties are required for the von Mises check")
        self.section_properties = own

        self.M = validate.finite("BendingMoment", self.loads["BendingMoment"]) * 8.850746 * 1000
        # T_wall = T_eff + Pi Ai - Po Ao in lbf (#4277).
        axial, effective = self.loads["AxialForce"], self.loads["EffectiveTension"]
        if (axial is None) == (effective is None):
            raise ValueError("supply exactly one of AxialForce and EffectiveTension")
        if axial is None:
            self.T_eff = Q_(validate.finite("EffectiveTension", effective), "kN").to("lbf").magnitude
            self.T = self._wall_tension()
        else:
            self.T = Q_(validate.finite("AxialForce", axial), "kN").to("lbf").magnitude
            self.T_eff = self.T - math.pi / 4 * (self.P_i * self.D_i**2 - self.P_o * self.D_o**2)

    def _smys(self):
        """SMYS of the assessed pipe: real, finite and positive."""
        if "SMYS" not in self.section_properties:
            raise ValueError(f"{self.pipe_flag} section_properties carry no SMYS")
        return validate.positive(f"{self.pipe_flag} SMYS", self.section_properties["SMYS"])

    def _wall_tension(self):
        """Wall tension (lbf) at the current trial pressure and bore.

        A supplied axial (wall) force stays fixed. Otherwise closed-end equilibrium
        T_wall = T_eff + P_i*A_i - P_o*A_o is evaluated with the pressures and the
        current bore. The stress equations cancel this pressure contribution
        against the mean of the hoop and radial stresses.
        """
        if self.loads["AxialForce"] is not None:
            return self.T
        A_i = math.pi / 4 * self.D_i**2
        A_o = math.pi / 4 * self.D_o**2
        return self.T_eff + self.P_i * A_i - self.P_o * A_o

    def _stress_terms(self, t):
        """Return the two fibre quadratics for a finite wall 0 < t < OD/2 (in).

        For q = Pi - Po, von Mises squared is 3(hoop - radial)²/4 plus
        (axial - (hoop + radial)/2)². The mean of hoop and radial stress
        is -Po + q Di²/(Do² - Di²). Closed-end thrust cancels this mean
        for a specified effective tension, but a fixed wall force does not.
        """
        od = self.D_o
        t = validate.in_range("t", t, 0, od / 2, low_inclusive=False, high_inclusive=False)
        bore = od - 2 * t
        diff = 4 * t * (od - t)  # OD² - bore²
        area = math.pi / 4 * diff
        inertia = math.pi / 64 * diff * (od**2 + bore**2)
        # Assumed RP 16Q model inherited from main. The bending fibre
        # is at mean radius (OD - t)/2. Licensed confirmation is pending.
        bending = self.M * (od - t) / (2 * inertia)
        transverse = math.sqrt(3) * od * bore / diff
        if self.loads["AxialForce"] is None:
            offset, slope = self.T_eff / area, 0.0
        else:
            offset, slope = self.T / area + self.P_o, bore**2 / diff
        return transverse, slope, (offset + bending, offset - bending)

    def get_stress(self):
        """Maximum fibre stress (psi) at the current wall and nonnegative pressures."""
        transverse, slope, offsets = self._stress_terms(self.t)
        q = validate.non_negative("InternalPressure", self.P_i) - self.P_o
        return max(math.hypot(transverse * q, c - slope * q) for c in offsets)

    def get_burst_minimum_thickness(self, internal_pressure=None):
        import numpy as np

        if internal_pressure != None:
            self.P_i = internal_pressure

        t = []
        sigma = []
        number_of_steps = 30
        parameter_attribute = "t"
        # TODO Set attr to run it further. Generalize the code for reuse as common code.
        parameter_min = self.t / 8
        parameter_max = self.t * 2
        # Steps -1 and 0 extend the grid below the old first trial (0.1875 x the
        # nominal wall) down to t/16, so a thinner required wall is found, not
        # clamped to that first trial (#4608). Trials from step 1 are unchanged.
        for step in range(-1, number_of_steps):
            self.t = (
                parameter_min + (parameter_max - parameter_min) / number_of_steps * step
            )
            t.append(self.t)
            sigma.append(self.get_stress())

        x = (
            self.loads["allowable_stress_to_yield_ratio"]
            * self._smys()
        )
        if sigma[0] <= x:
            # The required wall is at or below the thinnest trial. Return the floor
            # as a conservative upper bound and warn; do not raise, so a nearly
            # unloaded case cannot abort the load-condition loop.
            floor = t[0]
            nominal = self.cfg[self.pipe_flag]["Geometry"]["Design_WT"]
            logging.warning(
                f"Required wall is at or below the search floor of {floor:.3f} in "
                f"({floor / nominal:.4f} x the nominal wall); stress at the floor is "
                f"{sigma[0]:.0f} psi against a limit of {x:.0f} psi. Returning the "
                f"floor as a conservative upper bound."
            )
            min_wall_thickness_at_limit = float(floor)
        elif x < min(sigma):
            # The required wall is thicker than the thickest trial (#4626): refuse
            # rather than return that trial, which would be unconservative.
            ceiling = t[-1]
            nominal = self.cfg[self.pipe_flag]["Geometry"]["Design_WT"]
            self.P_i = self.loads["InternalPressure"][self.pipe_flag]
            self.P_o = self.loads["ExternalPressure"][self.pipe_flag]
            self.t = nominal
            raise ValueError(
                f"Required wall is above the search ceiling of {ceiling:.4f} in "
                f"({ceiling / nominal:.4f} x the nominal wall); stress at the ceiling is "
                f"{sigma[-1]:.0f} psi against a limit of {x:.0f} psi."
            )
        else:
            # Stress can fall and then rise with wall thickness. Only the first
            # failing-to-passing pair brackets the thin-side crossing.
            min_wall_thickness_at_limit = float(t[-1])
            for index in range(len(t) - 1):
                if sigma[index] > x >= sigma[index + 1]:
                    result = float(np.interp(
                        x, [sigma[index + 1], sigma[index]],
                        [t[index + 1], t[index]],
                    ))
                    self.t = result
                    # A chord need not meet the limit on a concave stress curve.
                    # In that case use this pair's known passing endpoint.
                    if self.get_stress() > x:
                        result = float(t[index + 1])
                    min_wall_thickness_at_limit = result
                    break

        # Restore the load-case state, including P_i when the argument replaced it.
        self.P_i = self.loads["InternalPressure"][self.pipe_flag]
        self.P_o = self.loads["ExternalPressure"][self.pipe_flag]
        self.t = self.cfg[self.pipe_flag]["Geometry"]["Design_WT"]

        # TODO send results to DB
        return min_wall_thickness_at_limit

    def get_burst_pressure(self, t=None):
        """Highest passing Pi >= Po (psi) at nominal or specified 0 < t < OD/2.

        Require finite positive SMYS and a finite allowable ratio in (0, 1].
        Intersect both fibres' passing intervals with nonnegative overpressure.
        """
        ratio = validate.in_range("allowable_stress_to_yield_ratio",
                                  self.loads["allowable_stress_to_yield_ratio"],
                                  0, 1, low_inclusive=False)
        limit = ratio * self._smys()
        transverse, slope, offsets = self._stress_terms(self.t if t is None else t)
        # Complete the square in (transverse*q)² + (c - slope*q)².
        norm = math.hypot(transverse, slope)
        low, high = 0.0, math.inf
        for c in offsets:
            centre = (c / norm) * (slope / norm)
            minimum = abs(c) * (transverse / norm)
            if minimum > limit:
                raise ValueError("no feasible internal pressure at the allowable stress")
            radius = math.sqrt((limit - minimum) * (limit + minimum)) / norm
            low, high = max(low, centre - radius), min(high, centre + radius)
        if low > high:
            raise ValueError("no feasible internal pressure at or above external pressure")
        return validate.finite("burst pressure", self.P_o + high)


class CFR_30_Part_250:
    def __init__(self, cfg):

        self.cfg = cfg
        self.specification_code = "30 CFR Part 250"

    def get_burst_minimum_thickness(self, pipe_flag, load_condition_index):
        """Return burst wall in OD units for a configured pipe and integer design index.

        Signed pressures must be finite in the same units as SMYS. OD, SMYS,
        Fd, weld and temperature factors must be finite and positive. The
        existing differential-pressure model is an assumption (#9072).
        External collapse is assessed separately.
        """
        if not isinstance(pipe_flag, str) or pipe_flag not in ("Outer_Pipe", "Inner_Pipe"):
            raise ValueError("pipe_flag must be Outer_Pipe or Inner_Pipe")
        designs = self.cfg["Design"]
        in_range("load_condition_index", load_condition_index, 0, len(designs) - 1)
        design = designs[operator.index(load_condition_index)]
        pipe = self.cfg[pipe_flag]
        if pipe is None:
            raise ValueError(f"{pipe_flag} must be configured")
        code = self.specification_code
        try:
            internal = finite("InternalPressure", design["InternalPressure"][pipe_flag])
            external = finite("ExternalPressure", design["ExternalPressure"][pipe_flag])
            od = positive("Nominal_OD", pipe["Geometry"]["Nominal_OD"])
            material = pipe["Material"]
            smys = positive("SMYS", material["SMYS"])
            weld = positive("Seamless", material["WeldFactor"]["Seamless"])
            condition = design["Load Condition"][pipe_flag]
            fd = positive("Fd", self.cfg["DesignFactors"][code][condition]["Fd"])
            derating = positive(
                "temperature_derating", design["Material"]["temperature_derating"][pipe_flag][code]
            )
        except KeyError as exc:
            raise ValueError(f"missing {code} input {exc} for {pipe_flag}") from exc

        allowable = positive("allowable hoop stress", smys * fd * weld * derating)
        if internal <= external:
            return 0.0
        return finite("minimum_thickness", (internal - external) * od / 2 / allowable)

    def get_burst_pressure(self, pipe_flag, load_condition_index, thickness=None):
        specification_code = self.specification_code
        load_condition = self.cfg["Design"][load_condition_index]["Load Condition"][
            pipe_flag
        ]
        if thickness is None:
            thickness = self.cfg[pipe_flag]["Geometry"]["Design_WT"]
        stress_hoop_allowable = (
            self.cfg[pipe_flag]["Material"]["SMYS"]
            * self.cfg["DesignFactors"][specification_code][load_condition]["Fd"]
            * self.cfg[pipe_flag]["Material"]["WeldFactor"]["Seamless"]
            * self.cfg["Design"][load_condition_index]["Material"][
                "temperature_derating"
            ][pipe_flag][specification_code]
        )

        pressure = (
            2
            * thickness
            * stress_hoop_allowable
            / self.cfg[pipe_flag]["Geometry"]["Nominal_OD"]
            + self.cfg["Design"][load_condition_index]["ExternalPressure"][pipe_flag]
        )

        return pressure
