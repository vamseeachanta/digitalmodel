"""Custom pipe capacity methods for asset integrity assessments.

Collapse pressure per API TR 5C3 (performance properties of pipe used as casing
or tubing); burst per Barlow / thick-wall.
"""

import logging
import math

from digitalmodel.structural.pipe_capacity.api_std_2rd import APIStd2RDCollapseInverse
from digitalmodel.structural.pipe_capacity.api_tr_5c3 import APITR5C3Citations
from digitalmodel.units import Q_
from digitalmodel.well.tubulars.casing import collapse_pressure
from ..common.update_deep import update_deep_dictionary


SUPPORTED_LOAD_CONDITIONS = (
    'internal_pressure',
    'external_pressure',
    'collapse_propagation',
)


class PipeCapacity(APIStd2RDCollapseInverse):

    def __init__(self, cfg):
        self.cfg = cfg

    def evaluate_pipe_wall(self):
        pipes = [flag for flag in ('Outer_Pipe', 'Inner_Pipe')
                 if self.cfg.get(flag) is not None]
        if not pipes:
            raise ValueError(
                "no pipe to evaluate: Outer_Pipe and Inner_Pipe are both missing")
        for pipe_flag in pipes:
            self.evaluate_load_conditions(pipe_flag=pipe_flag)

    def validate_load_conditions(self, pipe_flag):
        """Refuse an empty check set or unsupported load condition (#3279 A80)."""
        design = self.cfg.get('Design')
        if not design:
            raise ValueError(
                f"no design conditions to evaluate for {pipe_flag}; pipe capacity "
                "is not evaluated")
        for load_condition_index, condition in enumerate(design):
            if not condition.get('Code'):
                raise ValueError(
                    f"no design code given in load condition {load_condition_index} "
                    f"for {pipe_flag}; pipe capacity is not evaluated")
            load_condition = condition['Load Condition'][pipe_flag]
            if load_condition not in SUPPORTED_LOAD_CONDITIONS:
                raise ValueError(
                    f"load condition {load_condition!r} in design condition "
                    f"{load_condition_index} for {pipe_flag} is not supported; "
                    f"expected one of {SUPPORTED_LOAD_CONDITIONS}")

    def evaluate_load_conditions(self, pipe_flag):
        self.validate_load_conditions(pipe_flag)
        self.reset_pressure_results(pipe_flag)
        for load_condition_index in range(0, len(self.cfg['Design'])):
            for code_index in range(
                    0, len(self.cfg['Design'][load_condition_index]['Code'])):
                specification_code = self.cfg['Design'][load_condition_index][
                    'Code'][code_index][pipe_flag]
                logging.info("Finished processing results for code: {0}".format(
                    specification_code))
                load_condition = self.cfg['Design'][load_condition_index][
                    'Load Condition'][pipe_flag]
                if load_condition == 'internal_pressure':
                    self.internal_pressure(pipe_flag, specification_code,
                                           load_condition_index)
                if load_condition == 'external_pressure':
                    self.external_pressure(pipe_flag, specification_code,
                                           load_condition_index)
                if load_condition == 'collapse_propagation':
                    self.collapse_propagation(pipe_flag, specification_code,
                                              load_condition_index)

    def internal_pressure(self, pipe_flag, specification_code,
                          load_condition_index):
        thickness = self.cfg[pipe_flag]['Geometry']['Design_WT']
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]

        minimum_thickness, pressure = self.internal_pressure_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness)
        self.update_pressure_results(minimum_thickness,
                                     pipe_flag,
                                     pressure,
                                     specification_code,
                                     thickness,
                                     load_condition,
                                     custom_tag='Zero Corrosion Allowance',
                                     load_condition_index=load_condition_index)

        thickness = self.cfg[pipe_flag]['Geometry']['Design_WT'] - self.cfg[
            pipe_flag]['Geometry']['Corrosion_Allowance']
        minimum_thickness, pressure = self.internal_pressure_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness)

        self.update_pressure_results(
            minimum_thickness +
            self.cfg[pipe_flag]['Geometry']['Corrosion_Allowance'],
            pipe_flag,
            pressure,
            specification_code,
            thickness,
            load_condition,
            custom_tag='With Corrosion Allowance',
            load_condition_index=load_condition_index)

    def collapse_propagation(self, pipe_flag, specification_code,
                             load_condition_index):
        thickness = self.cfg[pipe_flag]['Geometry']['Design_WT']
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]

        minimum_thickness, pressure = self.collapse_propagation_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness)
        self.update_pressure_results(minimum_thickness,
                                     pipe_flag,
                                     pressure,
                                     specification_code,
                                     thickness,
                                     load_condition,
                                     custom_tag='Zero Corrosion Allowance',
                                     load_condition_index=load_condition_index)

        thickness = self.cfg[pipe_flag]['Geometry']['Design_WT'] - self.cfg[
            pipe_flag]['Geometry']['Corrosion_Allowance']
        minimum_thickness, pressure = self.collapse_propagation_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness)

        self.update_pressure_results(
            minimum_thickness +
            self.cfg[pipe_flag]['Geometry']['Corrosion_Allowance'],
            pipe_flag,
            pressure,
            specification_code,
            thickness,
            load_condition,
            custom_tag='With Corrosion Allowance',
            load_condition_index=load_condition_index)

    def external_pressure(self, pipe_flag, specification_code,
                          load_condition_index):
        thickness = self.cfg[pipe_flag]['Geometry']['Design_WT']
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]

        minimum_thickness, pressure = self.external_pressure_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness)
        self.update_pressure_results(minimum_thickness,
                                     pipe_flag,
                                     pressure,
                                     specification_code,
                                     thickness,
                                     load_condition,
                                     custom_tag='Zero Corrosion Allowance',
                                     load_condition_index=load_condition_index)

        thickness = self.cfg[pipe_flag]['Geometry']['Design_WT'] - self.cfg[
            pipe_flag]['Geometry']['Corrosion_Allowance']
        minimum_thickness, pressure = self.external_pressure_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness)

        self.update_pressure_results(
            minimum_thickness +
            self.cfg[pipe_flag]['Geometry']['Corrosion_Allowance'],
            pipe_flag,
            pressure,
            specification_code,
            thickness,
            load_condition,
            custom_tag='With Corrosion Allowance',
            load_condition_index=load_condition_index)

    def reset_pressure_results(self, pipe_flag):
        """Drop pressure results of an earlier run for this pipe (#3279 A83).

        Governing values are formed only from the design conditions of the
        current evaluation; a removed condition or code cannot govern.
        """
        pipe_results = self.cfg.get('Result', {}).get(pipe_flag)
        if isinstance(pipe_results, dict):
            for load_condition in SUPPORTED_LOAD_CONDITIONS:
                pipe_results.pop(load_condition, None)

    def update_pressure_results(self, minimum_thickness, pipe_flag, pressure,
                                specification_code, thickness, load_condition,
                                custom_tag, *, load_condition_index):
        """Record one design condition and recompute the governing result.

        Each design condition is kept under ``by_design_condition`` (#3279 A83).
        The top-level keys hold the governing values over all recorded conditions:
        the largest minimum thickness and the smallest maximum pressure, compared
        unrounded. ``governing_design_condition`` names the condition for each.
        """
        for name, value in (('minimum_thickness', minimum_thickness),
                            ('pressure', pressure), ('thickness', thickness)):
            if not math.isfinite(value):
                raise ValueError(
                    f"{name} for {pipe_flag} {load_condition} {specification_code} "
                    f"({custom_tag}, design condition {load_condition_index}) must be "
                    f"finite, got {value}")

        result = self.cfg.setdefault('Result', {}).setdefault(pipe_flag, {}) \
            .setdefault(load_condition, {}).setdefault(specification_code, {})
        per_condition = result.setdefault('by_design_condition', {})
        for index, record in per_condition.items():
            recorded = record.get('thickness', {}).get(custom_tag)
            if index != load_condition_index and recorded is not None \
                    and recorded != thickness:
                raise ValueError(
                    f"evaluated wall {thickness} for design condition "
                    f"{load_condition_index} differs from wall {recorded} of design "
                    f"condition {index} ({custom_tag}); no governing result is formed")
        update_deep_dictionary(
            per_condition, {
                load_condition_index: {
                    'thickness': {custom_tag: thickness},
                    'Design_WT_Max_Pressure': {custom_tag: pressure},
                    'minimum_thickness': {custom_tag: minimum_thickness},
                }
            })

        entries = [(index, record) for index, record in per_condition.items()
                   if custom_tag in record.get('minimum_thickness', {})]
        governing_thickness = max(
            entries, key=lambda item: item[1]['minimum_thickness'][custom_tag])
        governing_pressure = min(
            entries, key=lambda item: item[1]['Design_WT_Max_Pressure'][custom_tag])
        update_deep_dictionary(
            result, {
                'thickness': {custom_tag: thickness},
                'Design_WT_Max_Pressure': {
                    custom_tag:
                    governing_pressure[1]['Design_WT_Max_Pressure'][custom_tag]
                },
                'minimum_thickness': {
                    custom_tag:
                    governing_thickness[1]['minimum_thickness'][custom_tag]
                },
                'governing_design_condition': {
                    custom_tag: {
                        'minimum_thickness': governing_thickness[0],
                        'Design_WT_Max_Pressure': governing_pressure[0],
                    }
                },
            })

    def internal_pressure_specification_code_based_evaluation(
            self, load_condition_index, pipe_flag, specification_code,
            thickness):
        if 'ASME B31' in specification_code:
            pressure = self.evaluate_burst_pressure_modified_burlow_equation(
                pipe_flag, specification_code, load_condition_index, thickness)
            minimum_thickness = self.evaluate_burst_minimum_thickness_modified_burlow_equation(
                pipe_flag, specification_code, load_condition_index)

        if 'API STD 2RD-2013' in specification_code:
            pressure = self.evaluate_burst_pressure_API_STD_2RD(
                pipe_flag, specification_code, load_condition_index, thickness)
            minimum_thickness = self.evaluate_burst_minimum_thickness_API_STD_2RD(
                pipe_flag, specification_code, load_condition_index)

        if 'API RP 1111-2009' in specification_code:
            pressure = self.evaluate_burst_pressure_API_RP_1111(
                pipe_flag, specification_code, load_condition_index, thickness)
            minimum_thickness = self.evaluate_burst_minimum_thickness_API_RP_1111(
                pipe_flag, specification_code, load_condition_index)

        if 'API RP 16Q-2017' in specification_code:
            api_rp_16q = API_RP_16Q(self.cfg)
            pressure = api_rp_16q.get_burst_pressure(pipe_flag,
                                                     load_condition_index,
                                                     thickness)
            minimum_thickness = api_rp_16q.get_burst_minimum_thickness(
                pipe_flag, load_condition_index)

        if '30 CFR Part 250' in specification_code:
            cfr_30_part_250 = CFR_30_Part_250(self.cfg)
            pressure = cfr_30_part_250.get_burst_pressure(
                pipe_flag, load_condition_index, thickness)
            minimum_thickness = cfr_30_part_250.get_burst_minimum_thickness(
                pipe_flag, load_condition_index)

        return minimum_thickness, pressure

    def evaluate_burst_pressure_API_STD_2RD(self, pipe_flag, specification_code,
                                            load_condition_index, thickness):
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        pressure = self.cfg['DesignFactors'][specification_code][load_condition]['Fd'] \
                *self.cfg['DesignFactors'][specification_code][load_condition]['k']['API 5L'] \
                *(self.cfg[pipe_flag]['Material']['SMYS'] + self.cfg[pipe_flag]['Material']['SMUS']) \
                *math.log(self.cfg[pipe_flag]['Geometry']['Nominal_OD'] \
                          /(self.cfg[pipe_flag]['Geometry']['Nominal_OD'] - 2*thickness))
        return pressure

    def _assessed_d_over_t(self, pipe_flag, thickness):
        """D/t of the wall being assessed (#3279 A81).

        The burst branches chose their thin- or thick-wall form from the
        configured Design_WT, so a corrosion-reduced wall was evaluated with
        the regime of the nominal wall.
        """
        od = self.cfg[pipe_flag]['Geometry']['Nominal_OD']
        if (isinstance(thickness, bool) or not isinstance(thickness, (int, float))
                or not math.isfinite(thickness) or not 0 < thickness < od / 2):
            raise ValueError(
                f"assessed wall thickness must be finite, positive and below OD/2 "
                f"({od / 2}), got {thickness!r}")
        return od / thickness

    def evaluate_burst_pressure_API_RP_1111(self, pipe_flag, specification_code,
                                            load_condition_index, thickness):
        d_over_t = self._assessed_d_over_t(pipe_flag, thickness)
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]

        if d_over_t <= self.cfg['DesignFactors'][specification_code][
                'D_over_T_Trasition_Ratio']:
            pressure = self.cfg['DesignFactors'][specification_code][load_condition]['Fd'] \
                *0.45*(self.cfg[pipe_flag]['Material']['SMYS'] + self.cfg[pipe_flag]['Material']['SMUS']) \
                *math.log(self.cfg[pipe_flag]['Geometry']['Nominal_OD'] \
                          /(self.cfg[pipe_flag]['Geometry']['Nominal_OD'] - 2*thickness))
        else:
            pressure = self.cfg['DesignFactors'][specification_code][load_condition]['Fd'] \
                *0.90*(self.cfg[pipe_flag]['Material']['SMYS'] + self.cfg[pipe_flag]['Material']['SMUS']) \
                *(thickness /(self.cfg[pipe_flag]['Geometry']['Nominal_OD'] - thickness))

        return pressure

    @staticmethod
    def _required_wall_in_its_regime(od, transition, thin_wall, thick_wall, is_thin):
        """Smallest wall whose own regime's formula meets the design pressure (#5376).

        ``thin_wall`` and ``thick_wall`` solve the thin- and thick-wall burst
        formulas for the design pressure. ``is_thin(t)`` is the regime test
        that the burst pressure applies to a wall ``t``. Capacity rises with
        the wall in each regime, and the thin regime holds the thinner walls,
        so a thin-wall answer inside the thin regime is the minimum. Otherwise
        the answer lies in the thick regime: the thick-wall solution, or the
        first wall of the thick regime (D/t at the transition ratio) when that
        solution falls inside the thin regime. The capacity there is above the
        design pressure. With no net internal pressure, burst needs no wall: 0.
        """
        if thin_wall <= 0 and thick_wall <= 0:
            return 0.0
        for name, wall in (("thin-wall", thin_wall), ("thick-wall", thick_wall)):
            if not math.isfinite(wall) or not 0 < wall < od / 2:
                raise ValueError(
                    f"{name} required wall must be finite, positive and below OD/2 "
                    f"({od / 2}), got {wall!r}")
        if is_thin(thin_wall):
            return thin_wall
        wall = max(thick_wall, od / transition)
        while is_thin(wall):  # floating-point steps over the boundary
            wall = math.nextafter(wall, math.inf)
        return wall

    def _burst_design_inputs(self, pipe_flag, load_condition_index):
        design = self.cfg['Design'][load_condition_index]
        od = self.cfg[pipe_flag]['Geometry']['Nominal_OD']
        differential = (design['InternalPressure'][pipe_flag]
                        - design['ExternalPressure'][pipe_flag])
        return od, differential

    def evaluate_burst_minimum_thickness_API_RP_1111(self, pipe_flag,
                                                     specification_code,
                                                     load_condition_index):
        """Required wall for API RP 1111 burst, in the regime of that wall.

        The thick-wall form applies for D/t <= the transition ratio and the
        thin-wall form above it, as in the burst pressure. The regime follows
        the wall solved for, not Design_WT (#5376).
        """
        od, differential = self._burst_design_inputs(pipe_flag, load_condition_index)
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        factors = self.cfg['DesignFactors'][specification_code]
        strength = factors[load_condition]['Fd'] * (
            self.cfg[pipe_flag]['Material']['SMYS'] + self.cfg[pipe_flag]['Material']['SMUS'])
        transition = factors['D_over_T_Trasition_Ratio']

        thick_ratio = differential / 0.45 / strength
        thick_wall = 0.5 * (od - od / math.exp(thick_ratio))
        thin_ratio = differential / 0.90 / strength
        thin_wall = thin_ratio * od / (1 + thin_ratio)
        return self._required_wall_in_its_regime(
            od, transition, thin_wall, thick_wall,
            lambda wall: od / wall > transition)

    def evaluate_burst_minimum_thickness_API_STD_2RD(self, pipe_flag,
                                                     specification_code,
                                                     load_condition_index):
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        burst_by_factored_strength = (self.cfg['Design'][load_condition_index]['InternalPressure'][pipe_flag] \
                                       - self.cfg['Design'][load_condition_index]['ExternalPressure'][pipe_flag]) \
                    /self.cfg['DesignFactors'][specification_code][load_condition]['k']['API 5L'] \
                    /self.cfg['DesignFactors'][specification_code][load_condition]['Fd'] \
                    /(self.cfg[pipe_flag]['Material']['SMYS'] + self.cfg[pipe_flag]['Material']['SMUS'])

        minimum_thickness = 0.5*(self.cfg[pipe_flag]['Geometry']['Nominal_OD'] \
                 - self.cfg[pipe_flag]['Geometry']['Nominal_OD']/math.exp(burst_by_factored_strength))

        return minimum_thickness

    def evaluate_burst_pressure_modified_burlow_equation(
            self, pipe_flag, specification_code, load_condition_index,
            thickness):
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        stress_hoop_allowable = self.cfg[pipe_flag]['Material']['SMYS'] \
                      *self.cfg['DesignFactors'][specification_code][load_condition] \
                      *self.cfg[pipe_flag]['Material']['WeldFactor']['Seamless'] \
                      *self.cfg['Design'][load_condition_index]['Material']['temperature_derating'][pipe_flag][specification_code]
        d_over_t = self._assessed_d_over_t(pipe_flag, thickness)

        if d_over_t >= self.cfg['DesignFactors'][specification_code][
                'D_over_T_Trasition_Ratio']:
            pressure = 2*thickness*stress_hoop_allowable/self.cfg[pipe_flag]['Geometry']['Nominal_OD'] \
                       + self.cfg['Design'][load_condition_index]['ExternalPressure'][pipe_flag]
        else:
            pressure = 2*thickness*stress_hoop_allowable/(self.cfg[pipe_flag]['Geometry']['Nominal_OD'] - thickness) \
                       + self.cfg['Design'][load_condition_index]['ExternalPressure'][pipe_flag]

        return pressure

    def evaluate_burst_minimum_thickness_modified_burlow_equation(
            self, pipe_flag, specification_code, load_condition_index):
        """Required wall for modified Barlow burst, in the regime of that wall.

        The thin-wall form applies for D/t >= the transition ratio and the
        thick-wall form below it, as in the burst pressure. The regime follows
        the wall solved for, not Design_WT (#5376).
        """
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        stress_hoop = self.cfg[pipe_flag]['Material']['SMYS']\
                      *self.cfg['DesignFactors'][specification_code][load_condition]\
                      *self.cfg[pipe_flag]['Material']['WeldFactor']['Seamless'] \
                      *self.cfg['Design'][load_condition_index]['Material']['temperature_derating'][pipe_flag][specification_code]
        od, differential = self._burst_design_inputs(pipe_flag, load_condition_index)
        transition = self.cfg['DesignFactors'][specification_code][
            'D_over_T_Trasition_Ratio']

        thin_wall = differential * od / (2 * stress_hoop)
        thick_wall = differential * od / (2 * stress_hoop + differential)
        return self._required_wall_in_its_regime(
            od, transition, thin_wall, thick_wall,
            lambda wall: od / wall >= transition)

    def external_pressure_specification_code_based_evaluation(
            self, load_condition_index, pipe_flag, specification_code,
            thickness):
        if 'API STD 2RD-2013' in specification_code:
            minimum_thickness = self.evaluate_collapse_minimum_thickness_API_STD_2RD(
                pipe_flag, specification_code, load_condition_index)
            pressure = self.evaluate_collapse_pressure_API_STD_2RD(
                pipe_flag, specification_code, load_condition_index, thickness)

        if 'API TR 5C3-2018' in specification_code:
            api_tr_5c3 = API_TR_5C3(self.cfg, pipe_flag, load_condition_index)
            # Evaluated (possibly corrosion-reduced) wall, not cfg Design_WT (#3279 A81).
            pressure = api_tr_5c3.get_collapse_pressure(thickness)
            minimum_thickness = api_tr_5c3.get_collapse_minimum_thickness()

        return minimum_thickness, pressure

    def evaluate_collapse_pressure_API_STD_2RD(self, pipe_flag,
                                               specification_code,
                                               load_condition_index, thickness):
        # The elastic/plastic collapse allowance tends to zero with the wall.
        self._validate_collapse_wall(pipe_flag, thickness)
        if thickness == 0:
            return 0.0
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]

        d_over_t = self.cfg[pipe_flag]['Geometry']['Nominal_OD'] / thickness
        t_over_d = 1 / d_over_t
        material = self.cfg[pipe_flag]['Material']['Material']
        E = self.cfg['Material'][material]['E']
        Poissionsratio = self.cfg['Material'][material]['Poissionsratio']

        Py = 2 * self.cfg[pipe_flag]['Material']['SMYS'] * t_over_d
        Pel = 2 * E * (t_over_d**3) / (1 - Poissionsratio**2)
        Pc = Py * Pel / (math.sqrt(Py**2 + Pel**2))
        Pe = Pc * self.cfg['DesignFactors'][specification_code][load_condition][
            'Fd']

        return Pe

    def collapse_propagation_specification_code_based_evaluation(
            self, load_condition_index, pipe_flag, specification_code,
            thickness):
        if 'API STD 2RD-2013' in specification_code or 'API RP 1111-2009' in specification_code:
            pressure = self.evaluate_collapse_propagation_pressure_API_RP_1111(
                pipe_flag, specification_code, load_condition_index, thickness)
            minimum_thickness = self.evaluate_collapse_propagation_minimum_thickness_API_RP_1111(
                pipe_flag, specification_code, load_condition_index)

        return minimum_thickness, pressure

    def evaluate_collapse_propagation_pressure_API_RP_1111(
            self, pipe_flag, specification_code, load_condition_index,
            thickness):
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        Pp = 24*self.cfg[pipe_flag]['Material']['SMYS']\
                              *((thickness/self.cfg[pipe_flag]['Geometry']['Nominal_OD'])**2.4)

        pressure = Pp * self.cfg['DesignFactors'][specification_code][
            load_condition]['Fp']

        return pressure

    def evaluate_collapse_propagation_minimum_thickness_API_RP_1111(
            self, pipe_flag, specification_code, load_condition_index):
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        if self.cfg['Design'][load_condition_index]['ExternalPressure'][
                pipe_flag] == None:
            Po = self.cfg['Design'][load_condition_index]['ExternalPressure'][
                pipe_flag]
        else:
            Po = self.cfg['Design'][load_condition_index]['ExternalPressure'][pipe_flag]['fluid_density']\
                *self.cfg['Design'][load_condition_index]['ExternalPressure'][pipe_flag]['fluid_column']*12

        Pp = Po / self.cfg['DesignFactors'][specification_code][load_condition][
            'Fp']
        minimum_thickness = ((Pp/24/self.cfg[pipe_flag]['Material']['SMYS'])**(1/2.4)) \
                        *self.cfg[pipe_flag]['Geometry']['Nominal_OD']

        return minimum_thickness


class InternalPressureMethods():
    pass


class OtherMethodsTobeIncorporated():
    # TODO LogitudinalStress, EquivalentStress
    def ASMEB314InternalPressure(data):
        DesignPressure = 2 * data['S'] * data['t'] / data['D'] * data[
            'F'] * data['WeldFactor'] * data['T']
        Stress_Hoop = data['S'] * data['F'] * data['WeldFactor'] * data['T']

        if data['D'] / data['t'] >= 30:
            ThicknessMinimum_Pressure = (
                data['Pi'] - data['Po']) * data['D'] / (2 * Stress_Hoop)
        else:
            ThicknessMinimum_Pressure = (data['Pi'] -
                                         data['Po']) * data['D'] / (
                                             2 * Stress_Hoop +
                                             (data['Pi'] - data['Po']))

        data.update({
            "MaximumDesignPressure": DesignPressure,
            "MinimumWallThickness_Pressure": ThicknessMinimum_Pressure
        })
        return data

    def ASMEB314LogitudinalStress(data):
        if data['Condition'] == "Restrained":
            Stress_Elongation = -data['E'] * data['Alpha'] * (data['T1'] -
                                                              data['T2'])
            Stress_Longitudinal = data['S'] * data['F'] * data[
                'WeldFactor'] * data['T']
            Stress_Moment = 0
            Stress_Axial = 0
            Stress_Hoop = (Stress_Longitudinal - Stress_Elongation -
                           Stress_Moment -
                           Stress_Axial) / data['Poissionsratio']

            DbytRatio = data['D'] / data['t']
            if DbytRatio >= 30:
                ThicknessMinimum_Longitudinal = (
                    data['Pi'] - data['Po']) * data['D'] / (2 * Stress_Hoop)
            else:
                ThicknessMinimum_Longitudinal = (data['Pi'] -
                                                 data['Po']) * data['D'] / (
                                                     2 * Stress_Hoop +
                                                     (data['Pi'] - data['Po']))

            data.update({"MinimumWallThickness_Longitudinal": ThicknessMinimum_Longitudinal, \
            "Stress_Elongation": Stress_Elongation, "Stress_Logitudinal": Stress_Longitudinal,
            "Stress_Hoop": Stress_Hoop, "Stress_Axial": Stress_Axial,
            "Stress_Moment": Stress_Moment})

            return data

    def ASMEB314EquivalentStress(data):
        if data['Condition'] == "Restrained":
            Stress_Elongation = -data['E'] * data['Alpha'] * (data['T1'] -
                                                              data['T2'])
            Stress_Equivalent = data['S'] * data['F'] * data[
                'WeldFactor'] * data['T']
            Stress_Moment = 0
            Stress_Axial = 0
            Stress_Torsion = 0
            Stress_Hoop = ((-1*math.sqrt(Stress_Equivalent**2/2 - Stress_Torsion)/(data['Poissionsratio']-1)) \
                            - Stress_Elongation - Stress_Moment)/(1+data['Poissionsratio'])

            DbytRatio = data['D'] / data['t']
            if DbytRatio >= 30:
                ThicknessMinimum_Equivalent = (
                    data['Pi'] - data['Po']) * data['D'] / (2 * Stress_Hoop)
            else:
                ThicknessMinimum_Equivalent = (data['Pi'] -
                                               data['Po']) * data['D'] / (
                                                   2 * Stress_Hoop +
                                                   (data['Pi'] - data['Po']))

            data.update({"MinimumWallThickness_Equivalent": ThicknessMinimum_Equivalent, \
            "Stress_Elongation": Stress_Elongation,
            "Stress_Hoop": Stress_Hoop, "Stress_Axial": Stress_Axial,
            "Stress_Moment": Stress_Moment, "Stress_Equivalent" : Stress_Equivalent})

            return data

    def ASMEB318InternalPressure(data):
        DesignPressure = 2 * data['S'] * data['t'] / data['D'] * data[
            'F'] * data['WeldFactor'] * data['T']

        DbytRatio = data['D'] / data['t']
        if DbytRatio >= 30:
            ThicknessMinimum_Pressure = (
                data['Pi'] - data['Po']) * data['D'] / (
                    2 * data['S'] * data['F'] * data['WeldFactor'] * data['T'])
        else:
            ThicknessMinimum_Pressure = (
                data['Pi'] - data['Po']) * data['D'] / (
                    2 * data['S'] * data['F'] * data['WeldFactor'] * data['T'] +
                    (data['Pi'] - data['Po']))

        data.update({
            "MaximumDesignPressure": DesignPressure,
            "MinimumWallThickness": ThicknessMinimum_Pressure
        })

        return data

    def ASMEB318LogitudinalStress(data):
        if data['Condition'] == "Restrained":
            Stress_Elongation = -data['E'] * data['Alpha'] * (data['T1'] -
                                                              data['T2'])
            Stress_Longitudinal = data['S'] * data['F'] * data[
                'WeldFactor'] * data['T']
            Stress_Moment = 0
            Stress_Axial = 0
            Stress_Hoop = (Stress_Longitudinal - Stress_Elongation -
                           Stress_Moment) / data['Poissionsratio']

            DbytRatio = data['D'] / data['t']
            if DbytRatio >= 30:
                ThicknessMinimum_Longitudinal = (
                    data['Pi'] - data['Po']) * data['D'] / (2 * Stress_Hoop)
            else:
                ThicknessMinimum_Longitudinal = (data['Pi'] -
                                                 data['Po']) * data['D'] / (
                                                     2 * Stress_Hoop +
                                                     (data['Pi'] - data['Po']))

            data.update({"MinimumWallThickness_Longitudinal": ThicknessMinimum_Longitudinal, \
            "Stress_Elongation": Stress_Elongation, "Stress_Logitudinal": Stress_Longitudinal,
            "Stress_Hoop": Stress_Hoop, "Stress_Axial": Stress_Axial,
            "Stress_Moment": Stress_Moment})

            return data

    def ASMEB318EquivalentStress(data):
        if data['Condition'] == "Restrained":
            Stress_Elongation = -data['E'] * data['Alpha'] * (data['T1'] -
                                                              data['T2'])
            Stress_Equivalent = data['S'] * data['F'] * data[
                'WeldFactor'] * data['T']
            Stress_Moment = 0
            Stress_Axial = 0
            Stress_Torsion = 0
            Stress_Hoop = ((-1*math.sqrt(Stress_Equivalent**2/2 - Stress_Torsion)/(data['Poissionsratio']-1)) \
                            - Stress_Elongation - Stress_Moment)/(1+data['Poissionsratio'])

            DbytRatio = data['D'] / data['t']
            if DbytRatio >= 30:
                ThicknessMinimum_Equivalent = (
                    data['Pi'] - data['Po']) * data['D'] / (2 * Stress_Hoop)
            else:
                ThicknessMinimum_Equivalent = (data['Pi'] -
                                               data['Po']) * data['D'] / (
                                                   2 * Stress_Hoop +
                                                   (data['Pi'] - data['Po']))

            data.update({"MinimumWallThickness_Equivalent": ThicknessMinimum_Equivalent, \
            "Stress_Elongation": Stress_Elongation,
            "Stress_Hoop": Stress_Hoop, "Stress_Axial": Stress_Axial,
            "Stress_Moment": Stress_Moment, "Stress_Equivalent" : Stress_Equivalent})

            return data


class API_RP_2RD():

    def __init__(self, cfg):
        self.cfg = cfg


class API_RP_16Q():

    def __init__(self, cfg):
        import datetime
        self.cfg = cfg
        self.edition = 'second'
        self.release_date = datetime.date(2017, 4, 1)

    def get_burst_minimum_thickness(self, pipe_flag, load_condition_index):
        vm = VonMises_Pipe(self.cfg, pipe_flag, load_condition_index)
        minimum_thickness = vm.get_burst_minimum_thickness()

        return minimum_thickness

    def get_burst_pressure(self, pipe_flag, load_condition_index, thickness):
        vm = VonMises_Pipe(self.cfg, pipe_flag, load_condition_index)
        pressure = vm.get_burst_pressure(t=thickness)

        return pressure


class API_TR_5C3(APITR5C3Citations):

    def __init__(self, cfg, pipe_flag, load_condition_index):
        self.cfg = cfg
        self.edition = self.EDITION
        self.release_date = self.RELEASE_DATE
        self.init_calculate_required_properties(pipe_flag, load_condition_index)

    def init_calculate_required_properties(self, pipe_flag,
                                           load_condition_index):
        self.pipe_flag = pipe_flag
        self.D_o = self.cfg[pipe_flag]['Geometry']['Nominal_OD']
        self.D_i = self.cfg[pipe_flag]['Geometry']['Nominal_ID']
        self.t = self.cfg[pipe_flag]['Geometry']['Design_WT']
        self.loads = self.cfg['Design'][load_condition_index]
        self.P_o = self.loads['ExternalPressure'][pipe_flag]
        self.P_i = self.loads['InternalPressure'][pipe_flag]

    def _collapse(self, t=None):
        """Collapse pressure (psi) and regime at wall ``t``, no axial load.

        API TR 5C3 (first edition, 2008) splits collapse into yield, plastic,
        transition and elastic regimes by D/t, with limits and coefficients that
        depend on the minimum yield strength. The elastic formula alone overstates
        the resistance below the transition/elastic limit (#4634). Clause text
        not checked against the licensed copy.
        """
        t = self.t if t is None else t
        smys = self.cfg[self.pipe_flag]['Material']['SMYS']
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

        self.d_over_t = self.D_o / self.t
        d_over_t = []
        collapse_pressure = []
        number_of_steps = 100
        parameter_attribute = 'd_over_t'
        # TODO Set attr to run it further. Generalize the code for reuse as common code.
        # Below D/t = 2 (a solid bar) the yield formula falls again (#4634).
        parameter_min = max(self.d_over_t / 2, 2.0)
        parameter_max = self.d_over_t * 30
        for step in range(1, number_of_steps):
            self.d_over_t = parameter_min + (
                parameter_max - parameter_min) / number_of_steps * step
            d_over_t.append(self.d_over_t)
            collapse_pressure.append(
                self.get_collapse_pressure(self.D_o / self.d_over_t))

        # The argument sets the target when given; otherwise the load case (#4629).
        x = (external_pressure if external_pressure is not None
             else self.loads['ExternalPressure'][self.pipe_flag])
        if not math.isfinite(x):
            self.P_o = self.loads['ExternalPressure'][self.pipe_flag]
            self.d_over_t = self.D_o / self.t
            raise ValueError(f"external pressure must be finite, got {x}")
        if not math.isfinite(self.t):
            self.P_o = self.loads['ExternalPressure'][self.pipe_flag]
            raise ValueError(f"wall thickness must be finite, got {self.t}")
        xp = collapse_pressure
        fp = d_over_t
        if x > max(xp):
            # The required wall is thicker than the thickest trial (#4626): refuse
            # rather than return that trial, which would be unconservative.
            ceiling = self.D_o / min(fp)
            self.P_o = self.loads['ExternalPressure'][self.pipe_flag]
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

        self.P_o = self.loads['ExternalPressure'][self.pipe_flag]
        self.d_over_t = self.D_o / self.t

        return min_wall_thickness_at_limit


class VonMises_Pipe():

    def __init__(self, cfg, pipe_flag, load_condition_index):
        self.cfg = cfg
        self.init_calculate_required_properties(pipe_flag, load_condition_index)
        self.vm_stress = self.get_stress()

    def init_calculate_required_properties(self, pipe_flag,
                                           load_condition_index):
        self.pipe_flag = pipe_flag
        self.D_o = self.cfg[pipe_flag]['Geometry']['Nominal_OD']
        self.D_i = self.cfg[pipe_flag]['Geometry']['Nominal_ID']
        self.t = self.cfg[pipe_flag]['Geometry']['Design_WT']
        self.loads = self.cfg['Design'][load_condition_index]
        self.P_o = self.loads['ExternalPressure'][pipe_flag]
        self.P_i = self.loads['InternalPressure'][pipe_flag]

        self.section_properties = self.cfg.equivalent_pipe[
            'section_properties']['pipe']

        self.M = self.loads['BendingMoment'] * 8.850746 * 1000
        # Closed-end equilibrium: T_wall = T_eff + P_i*A_i - P_o*A_o, all in lbf
        # (#4277 item 24); pressure times diameter is a force per length.
        A_i = math.pi / 4 * self.D_i**2
        A_o = math.pi / 4 * self.D_o**2
        if self.loads['AxialForce'] is None:
            self.T_eff = Q_(self.loads['EffectiveTension'], 'kN').to('lbf').magnitude
            self.T = self.T_eff + self.P_i * A_i - self.P_o * A_o
        elif self.loads['EffectiveTension'] is None:
            self.T = Q_(self.loads['AxialForce'], 'kN').to('lbf').magnitude
            self.T_eff = self.T - self.P_i * A_i + self.P_o * A_o
        else:
            raise (
                "Set Axial force or Effective tension to None to proceed with calculation"
            )

    def _wall_tension(self):
        """Wall tension (lbf) at the current trial pressure and bore.

        A supplied axial (wall) force stays fixed. Otherwise closed-end equilibrium
        T_wall = T_eff + P_i*A_i - P_o*A_o is evaluated with the pressures and the
        bore of the current trial, so the burst and thickness searches see the
        pressure thrust change with each trial.
        """
        if self.loads['AxialForce'] is not None:
            return self.T
        A_i = math.pi / 4 * self.D_i**2
        A_o = math.pi / 4 * self.D_o**2
        return self.T_eff + self.P_i * A_i - self.P_o * A_o

    def get_stress(self):
        import copy

        from ..common.data import AttributeDict
        from .PipeSizing import PipeSizing
        cfg_temp = AttributeDict(copy.deepcopy(self.cfg))
        cfg_temp['Outer_Pipe']['Geometry']['Design_WT'] = self.t
        cfg_temp['Outer_Pipe']['Geometry']['Nominal_ID'] = cfg_temp[
            'Outer_Pipe']['Geometry']['Nominal_OD'] - 2 * cfg_temp[
                'Outer_Pipe']['Geometry']['Design_WT']
        self.D_i = cfg_temp['Outer_Pipe']['Geometry']['Nominal_ID']
        Pipe = PipeSizing(cfg_temp)
        Pipe.evaluate_pipe_system_properties()
        T_wall = self._wall_tension()
        section_properties = cfg_temp['Outer_Pipe']['section_properties'][
            'pipe']

        import math
        sigma_radial = -1 * (self.P_o * self.D_o +
                             self.P_i * self.D_i) / (self.D_o + self.D_i)
        sigma_hoop = (self.P_i - self.P_o) * self.D_o / (2 * self.t) - self.P_i
        sigma_axial_addition = T_wall / section_properties['A'] + \
                               (self.M / 2 / section_properties['I']) * (self.D_o - self.t)
        sigma_axial_subtraction = T_wall / section_properties['A'] - \
                                  (self.M / 2 / section_properties['I']) * (self.D_o - self.t)
        sigma_under_root_addition = (sigma_radial - sigma_hoop)**2 + (
            sigma_hoop - sigma_axial_addition)**2 + (sigma_axial_addition -
                                                     sigma_radial)**2
        sigma_under_root_subtraction = (sigma_radial - sigma_hoop)**2 + (
            sigma_hoop - sigma_axial_subtraction)**2 + (
                sigma_axial_subtraction - sigma_radial)**2

        sigma_under_root = max(sigma_under_root_addition,
                               sigma_under_root_subtraction)
        sigma = math.sqrt(sigma_under_root / 2)

        self.D_i = self.cfg['Outer_Pipe']['Geometry']['Nominal_ID']

        return sigma

    def get_burst_minimum_thickness(self, internal_pressure=None):
        import numpy as np
        if internal_pressure != None:
            self.P_i = internal_pressure

        t = []
        sigma = []
        number_of_steps = 30
        parameter_attribute = 't'
        # TODO Set attr to run it further. Generalize the code for reuse as common code.
        parameter_min = self.t / 8
        parameter_max = self.t * 2
        # Steps -1 and 0 extend the grid below the old first trial (0.1875 x the
        # nominal wall) down to t/16, so a thinner required wall is found, not
        # clamped to that first trial (#4608). Trials from step 1 are unchanged.
        for step in range(-1, number_of_steps):
            self.t = parameter_min + (parameter_max -
                                      parameter_min) / number_of_steps * step
            t.append(self.t)
            sigma.append(self.get_stress())

        x = self.loads[
            'allowable_stress_to_yield_ratio'] * self.section_properties['SMYS']
        if not math.isfinite(x) or not all(math.isfinite(s) for s in sigma):
            # NaN stresses fail every comparison below and used to fall through
            # to the ceiling trial (#3279 A85).
            self.P_i = self.loads['InternalPressure'][self.pipe_flag]
            self.P_o = self.loads['ExternalPressure'][self.pipe_flag]
            self.t = self.cfg[self.pipe_flag]['Geometry']['Design_WT']
            raise ValueError(
                f"Required wall is not evaluated: limit stress {x} or a sampled "
                f"von Mises stress is not finite."
            )
        if sigma[0] <= x:
            # The required wall is at or below the thinnest trial. Return the floor
            # as a conservative upper bound and warn; do not raise, so a nearly
            # unloaded case cannot abort the load-condition loop.
            floor = t[0]
            nominal = self.cfg[self.pipe_flag]['Geometry']['Design_WT']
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
            nominal = self.cfg[self.pipe_flag]['Geometry']['Design_WT']
            self.P_i = self.loads['InternalPressure'][self.pipe_flag]
            self.P_o = self.loads['ExternalPressure'][self.pipe_flag]
            self.t = nominal
            raise ValueError(
                f"Required wall is above the search ceiling of {ceiling:.4f} in "
                f"({ceiling / nominal:.4f} x the nominal wall); stress at the ceiling is "
                f"{sigma[-1]:.0f} psi against a limit of {x:.0f} psi."
            )
        else:
            # Stress can fall and then rise with wall thickness. Only the first
            # failing-to-passing pair brackets the thin-side crossing.
            min_wall_thickness_at_limit = None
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
            if min_wall_thickness_at_limit is None:
                # No failing-to-passing pair: never report the ceiling trial as a
                # required wall (#3279 A85).
                self.P_i = self.loads['InternalPressure'][self.pipe_flag]
                self.P_o = self.loads['ExternalPressure'][self.pipe_flag]
                self.t = self.cfg[self.pipe_flag]['Geometry']['Design_WT']
                raise ValueError(
                    f"Required wall is not evaluated: no thickness trial brackets "
                    f"the limit of {x:.0f} psi."
                )

        # Restore the load-case state, including P_i when the argument replaced it.
        self.P_i = self.loads['InternalPressure'][self.pipe_flag]
        self.P_o = self.loads['ExternalPressure'][self.pipe_flag]
        self.t = self.cfg[self.pipe_flag]['Geometry']['Design_WT']

        # TODO send results to DB
        return min_wall_thickness_at_limit

    def get_burst_pressure(self, t=None):
        import numpy as np
        if t != None:
            self.t = t

        P_i = []
        sigma = []
        if self.P_i > 200:
            number_of_steps = 30
            parameter_min = self.P_i / 2
            parameter_max = self.P_i * 2
        else:
            number_of_steps = 100
            parameter_min = 0
            parameter_max = 25000    # Currently at 20 k designs for typical offshore design
        for step in range(1, number_of_steps):
            self.P_i = parameter_min + (
                parameter_max - parameter_min) / number_of_steps * (step - 1)
            P_i.append(self.P_i)
            sigma.append(self.get_stress())

        x = self.loads[
            'allowable_stress_to_yield_ratio'] * self.section_properties['SMYS']
        xp = sigma
        fp = P_i

        # Restore the load-case state before any refusal or return.
        self.P_i = self.loads['InternalPressure'][self.pipe_flag]
        self.t = self.cfg[self.pipe_flag]['Geometry']['Design_WT']

        # np.interp clamps to a sweep endpoint outside the sampled stresses and is
        # undefined for non-monotone samples (#3279 A85). Require finite samples,
        # stress non-decreasing with pressure, and an allowable bracketed by the
        # sweep; otherwise refuse rather than report an endpoint as a capacity.
        if not math.isfinite(x) or not all(math.isfinite(s) for s in xp):
            raise ValueError(
                f"Burst pressure is not evaluated: allowable stress {x} or a "
                f"sampled von Mises stress is not finite."
            )
        if any(b < a for a, b in zip(xp, xp[1:])):
            raise ValueError(
                "Burst pressure is not evaluated: von Mises stress is not "
                "monotone over the internal pressure sweep "
                f"{fp[0]:.0f} to {fp[-1]:.0f} psi, so the crossing is not unique."
            )
        if not xp[0] <= x <= xp[-1]:
            raise ValueError(
                f"Burst pressure is not evaluated: allowable stress {x:.0f} psi is "
                f"outside the sampled stress range {xp[0]:.0f} to {xp[-1]:.0f} psi "
                f"over internal pressures {fp[0]:.0f} to {fp[-1]:.0f} psi."
            )
        result = np.interp(x, xp, fp)
        burst_pressure_at_limit = float(result)

        # TODO expose these results and include them in graphs

        return burst_pressure_at_limit


class CFR_30_Part_250():

    def __init__(self, cfg):
        import datetime
        self.cfg = cfg
        self.specification_code = '30 CFR Part 250'

    def get_burst_minimum_thickness(self, pipe_flag, load_condition_index):
        specification_code = self.specification_code
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        internal_pressure = self.cfg['Design'][load_condition_index][
            'InternalPressure'][pipe_flag]
        external_pressure = self.cfg['Design'][load_condition_index][
            'ExternalPressure'][pipe_flag]
        stress_hoop_allowable = self.cfg[pipe_flag]['Material']['SMYS'] \
                      *self.cfg['DesignFactors'][specification_code][load_condition]['Fd'] \
                      *self.cfg[pipe_flag]['Material']['WeldFactor']['Seamless'] \
                      *self.cfg['Design'][load_condition_index]['Material']['temperature_derating'][pipe_flag][specification_code]

        minimum_thickness = (internal_pressure - external_pressure) * self.cfg[
            pipe_flag]['Geometry']['Nominal_OD'] / 2 / stress_hoop_allowable

        return minimum_thickness

    def get_burst_pressure(self, pipe_flag, load_condition_index, thickness):
        specification_code = self.specification_code
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        stress_hoop_allowable = self.cfg[pipe_flag]['Material']['SMYS'] \
                      *self.cfg['DesignFactors'][specification_code][load_condition]['Fd'] \
                      *self.cfg[pipe_flag]['Material']['WeldFactor']['Seamless'] \
                      *self.cfg['Design'][load_condition_index]['Material']['temperature_derating'][pipe_flag][specification_code]

        pressure = 2*thickness*stress_hoop_allowable/self.cfg[pipe_flag]['Geometry']['Nominal_OD'] \
                   + self.cfg['Design'][load_condition_index]['ExternalPressure'][pipe_flag]

        return pressure
