"""Custom pipe capacity methods for asset integrity assessments.

Collapse pressure per API TR 5C3 (performance properties of pipe used as casing
or tubing); burst per Barlow / thick-wall.
"""

import logging
import math

from digitalmodel.structural.pipe_capacity.api_std_2rd import (
    APIStd2RDCollapseInverse,
    resolve_pressure_value,
)
from digitalmodel.structural.pipe_capacity.burst_regime import (
    barlow_required_wall,
    required_wall_in_its_regime,
)
from digitalmodel.structural.pipe_capacity.api_tr_5c3 import APITR5C3Citations
from digitalmodel.common import validate
from digitalmodel.units import Q_
from digitalmodel.well.tubulars.casing import collapse_pressure
from ..common.update_deep import update_deep_dictionary


SUPPORTED_LOAD_CONDITIONS = (
    'internal_pressure',
    'external_pressure',
    'collapse_propagation',
)


def _factor(name, value):
    return validate.in_range(name, value, 0, 1, low_inclusive=False)


def _wall(od, thickness):
    diameter = validate.positive("Nominal_OD", od)
    try:
        return validate.in_range("assessed wall thickness", thickness, 0, diameter / 2,
                                 low_inclusive=False, high_inclusive=False)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _check_specification_code(code):
    # Decorated selectors are allowed, but a single entry selects one model.
    models = ('ASME B31', 'API STD 2RD-2013', 'API RP 1111-2009',
              'API RP 16Q-2017', '30 CFR Part 250', 'API TR 5C3-2018')
    if not isinstance(code, str) or sum(model in code for model in models) != 1:
        raise ValueError(f"Expected one supported specification_code, got {code!r}")


def _check_external_pressure(value):
    # The shared fluid-column resolver casts through float, which also accepts
    # text and NumPy booleans. Check the input quantities before that conversion.
    try:
        if isinstance(value, dict):
            for field in ('fluid_density', 'fluid_column'):
                validate.non_negative(field, value.get(field))
        else:
            validate.non_negative('ExternalPressure', value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _burst_demand(design, pipe_flag):
    internal = validate.non_negative('InternalPressure', design['InternalPressure'][pipe_flag])
    external = validate.non_negative('ExternalPressure', design['ExternalPressure'][pipe_flag])
    # External overpressure is a collapse case. It cannot give a negative burst wall.
    return max(internal - external, 0.0)


def _hoop_allowance(material, design, pipe_flag, code, factor):
    return (validate.positive('SMYS', material['SMYS'])
            * _factor('design factor', factor)
            * _factor('Seamless', material['WeldFactor']['Seamless'])
            * _factor('temperature_derating',
                      design['Material']['temperature_derating'][pipe_flag][code]))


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

    def _design_wall(self, pipe_flag):
        geometry = self.cfg[pipe_flag]['Geometry']
        thickness = _wall(geometry['Nominal_OD'], geometry['Design_WT'])
        allowance = validate.in_range('Corrosion_Allowance', geometry['Corrosion_Allowance'],
                                      0, thickness)
        return thickness, allowance

    def internal_pressure(self, pipe_flag, specification_code,
                          load_condition_index):
        thickness, allowance = self._design_wall(pipe_flag)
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

        thickness -= allowance
        minimum_thickness, pressure = self.internal_pressure_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness)

        self.update_pressure_results(
            minimum_thickness + allowance,
            pipe_flag,
            pressure,
            specification_code,
            thickness,
            load_condition,
            custom_tag='With Corrosion Allowance',
            load_condition_index=load_condition_index)

    def collapse_propagation(self, pipe_flag, specification_code,
                             load_condition_index):
        thickness, allowance = self._design_wall(pipe_flag)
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

        thickness -= allowance
        minimum_thickness, pressure = self.collapse_propagation_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness)

        self.update_pressure_results(
            minimum_thickness + allowance,
            pipe_flag,
            pressure,
            specification_code,
            thickness,
            load_condition,
            custom_tag='With Corrosion Allowance',
            load_condition_index=load_condition_index)

    def external_pressure(self, pipe_flag, specification_code,
                          load_condition_index):
        thickness, allowance = self._design_wall(pipe_flag)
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

        thickness -= allowance
        minimum_thickness, pressure = self.external_pressure_specification_code_based_evaluation(
            load_condition_index, pipe_flag, specification_code, thickness)

        self.update_pressure_results(
            minimum_thickness + allowance,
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
        _check_specification_code(specification_code)
        if 'ASME B31' in specification_code:
            pressure = self.evaluate_burst_pressure_modified_burlow_equation(
                pipe_flag, specification_code, load_condition_index, thickness)
            minimum_thickness = self.evaluate_burst_minimum_thickness_modified_burlow_equation(
                pipe_flag, specification_code, load_condition_index)

        elif 'API STD 2RD-2013' in specification_code:
            pressure = self.evaluate_burst_pressure_API_STD_2RD(
                pipe_flag, specification_code, load_condition_index, thickness)
            minimum_thickness = self.evaluate_burst_minimum_thickness_API_STD_2RD(
                pipe_flag, specification_code, load_condition_index)

        elif 'API RP 1111-2009' in specification_code:
            pressure = self.evaluate_burst_pressure_API_RP_1111(
                pipe_flag, specification_code, load_condition_index, thickness)
            minimum_thickness = self.evaluate_burst_minimum_thickness_API_RP_1111(
                pipe_flag, specification_code, load_condition_index)

        elif 'API RP 16Q-2017' in specification_code:
            api_rp_16q = API_RP_16Q(self.cfg)
            pressure = api_rp_16q.get_burst_pressure(pipe_flag,
                                                     load_condition_index,
                                                     thickness)
            minimum_thickness = api_rp_16q.get_burst_minimum_thickness(
                pipe_flag, load_condition_index)

        elif '30 CFR Part 250' in specification_code:
            cfr_30_part_250 = CFR_30_Part_250(self.cfg)
            pressure = cfr_30_part_250.get_burst_pressure(
                pipe_flag, load_condition_index, thickness)
            minimum_thickness = cfr_30_part_250.get_burst_minimum_thickness(
                pipe_flag, load_condition_index)
        else:
            raise ValueError(f"Unsupported specification_code {specification_code!r} for internal_pressure")

        return minimum_thickness, pressure

    def _api_strength(self, pipe_flag, code, index):
        material = self.cfg[pipe_flag]['Material']
        load = self.cfg['Design'][index]['Load Condition'][pipe_flag]
        fd = _factor('Fd', self.cfg['DesignFactors'][code][load]['Fd'])
        return fd * (validate.positive('SMYS', material['SMYS'])
                     + validate.positive('SMUS', material['SMUS']))

    def _std_burst_strength(self, pipe_flag, code, index):
        load = self.cfg['Design'][index]['Load Condition'][pipe_flag]
        k = _factor('API 5L', self.cfg['DesignFactors'][code][load]['k']['API 5L'])
        return k * self._api_strength(pipe_flag, code, index)

    def evaluate_burst_pressure_API_STD_2RD(self, pipe_flag, specification_code,
                                            load_condition_index, thickness):
        od = self.cfg[pipe_flag]['Geometry']['Nominal_OD']
        thickness = _wall(od, thickness)
        strength = self._std_burst_strength(pipe_flag, specification_code, load_condition_index)
        return strength * math.log(od / (od - 2 * thickness))

    def _assessed_d_over_t(self, pipe_flag, thickness):
        """D/t of the wall being assessed (#3279 A81)."""
        od = self.cfg[pipe_flag]['Geometry']['Nominal_OD']
        return od / _wall(od, thickness)

    def _transition(self, code):
        return validate.positive('D/t transition',
                                 self.cfg['DesignFactors'][code]['D_over_T_Trasition_Ratio'])

    def evaluate_burst_pressure_API_RP_1111(self, pipe_flag, specification_code,
                                            load_condition_index, thickness):
        d_over_t = self._assessed_d_over_t(pipe_flag, thickness)
        strength = self._api_strength(pipe_flag, specification_code, load_condition_index)
        od = self.cfg[pipe_flag]['Geometry']['Nominal_OD']
        if d_over_t <= self._transition(specification_code):
            return 0.45 * strength * math.log(od / (od - 2 * thickness))
        return 0.90 * strength * thickness / (od - thickness)

    @staticmethod
    def _required_wall_in_its_regime(od, transition, thin_wall, thick_wall, is_thin):
        """Smallest wall whose own regime's formula meets the design pressure (#5376).

        One calculation for this module and both ``structural/pipe_capacity``
        copies: see ``structural.pipe_capacity.burst_regime`` (#5381).
        """
        return required_wall_in_its_regime(od, transition, thin_wall, thick_wall, is_thin)

    def _burst_design_inputs(self, pipe_flag, load_condition_index):
        design = self.cfg['Design'][load_condition_index]
        od = self.cfg[pipe_flag]['Geometry']['Nominal_OD']
        return validate.positive("Nominal_OD", od), _burst_demand(design, pipe_flag)

    def evaluate_burst_minimum_thickness_API_RP_1111(self, pipe_flag,
                                                     specification_code,
                                                     load_condition_index):
        """Required wall for API RP 1111 burst, in the regime of that wall.

        The thick-wall form applies for D/t <= the transition ratio and the
        thin-wall form above it, as in the burst pressure. The regime follows
        the wall solved for, not Design_WT (#5376).
        """
        od, differential = self._burst_design_inputs(pipe_flag, load_condition_index)
        strength = self._api_strength(pipe_flag, specification_code, load_condition_index)
        transition = self._transition(specification_code)

        thick_ratio = differential / 0.45 / strength
        thick_wall = -0.5 * od * math.expm1(-thick_ratio)
        thin_ratio = differential / 0.90 / strength
        thin_wall = thin_ratio * od / (1 + thin_ratio)
        return self._required_wall_in_its_regime(
            od, transition, thin_wall, thick_wall,
            lambda wall: od / wall > transition)

    def evaluate_burst_minimum_thickness_API_STD_2RD(self, pipe_flag,
                                                     specification_code,
                                                     load_condition_index):
        od, differential = self._burst_design_inputs(pipe_flag, load_condition_index)
        strength = self._std_burst_strength(pipe_flag, specification_code, load_condition_index)
        if differential == 0:
            return 0.0
        return _wall(od, -0.5 * od * math.expm1(-differential / strength))

    def evaluate_burst_pressure_modified_burlow_equation(
            self, pipe_flag, specification_code, load_condition_index,
            thickness):
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        design = self.cfg['Design'][load_condition_index]
        stress_hoop_allowable = _hoop_allowance(
            self.cfg[pipe_flag]['Material'], design, pipe_flag, specification_code,
            self.cfg['DesignFactors'][specification_code][load_condition])
        external = validate.non_negative('ExternalPressure', design['ExternalPressure'][pipe_flag])
        d_over_t = self._assessed_d_over_t(pipe_flag, thickness)

        diameter = self.cfg[pipe_flag]['Geometry']['Nominal_OD']
        if d_over_t < self._transition(specification_code):
            diameter = diameter - thickness
        return 2 * thickness * stress_hoop_allowable / diameter + external

    def evaluate_burst_minimum_thickness_modified_burlow_equation(
            self, pipe_flag, specification_code, load_condition_index):
        """Required wall for modified Barlow burst, in the regime of that wall.

        The thin-wall form applies for D/t >= the transition ratio and the
        thick-wall form below it, as in the burst pressure. The regime follows
        the wall solved for, not Design_WT (#5376).
        """
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        stress_hoop = _hoop_allowance(
            self.cfg[pipe_flag]['Material'], self.cfg['Design'][load_condition_index],
            pipe_flag, specification_code, self.cfg['DesignFactors'][specification_code][load_condition])
        od, differential = self._burst_design_inputs(pipe_flag, load_condition_index)
        transition = self._transition(specification_code)

        thin_wall = differential * od / (2 * stress_hoop)
        thick_wall = differential * od / (2 * stress_hoop + differential)
        return self._required_wall_in_its_regime(
            od, transition, thin_wall, thick_wall,
            lambda wall: od / wall >= transition)

    def external_pressure_specification_code_based_evaluation(
            self, load_condition_index, pipe_flag, specification_code,
            thickness):
        _check_specification_code(specification_code)
        if 'API STD 2RD-2013' in specification_code:
            minimum_thickness = self.evaluate_collapse_minimum_thickness_API_STD_2RD(
                pipe_flag, specification_code, load_condition_index)
            pressure = self.evaluate_collapse_pressure_API_STD_2RD(
                pipe_flag, specification_code, load_condition_index, thickness)

        elif 'API TR 5C3-2018' in specification_code:
            thickness = _wall(self.cfg[pipe_flag]['Geometry']['Nominal_OD'], thickness)
            api_tr_5c3 = API_TR_5C3(self.cfg, pipe_flag, load_condition_index)
            # Evaluated (possibly corrosion-reduced) wall, not cfg Design_WT (#3279 A81).
            pressure = api_tr_5c3.get_collapse_pressure(thickness)
            minimum_thickness = api_tr_5c3.get_collapse_minimum_thickness()
        else:
            raise ValueError(f"Unsupported specification_code {specification_code!r} for external_pressure")

        return minimum_thickness, pressure

    def evaluate_collapse_minimum_thickness_API_STD_2RD(
            self, pipe_flag, specification_code, load_condition_index):
        _check_external_pressure(self.cfg['Design'][load_condition_index]['ExternalPressure'][pipe_flag])
        return super().evaluate_collapse_minimum_thickness_API_STD_2RD(
            pipe_flag, specification_code, load_condition_index)

    def evaluate_collapse_pressure_API_STD_2RD(self, pipe_flag,
                                               specification_code,
                                               load_condition_index, thickness):
        # The elastic/plastic collapse allowance tends to zero with the wall.
        self._validate_collapse_inputs(pipe_flag, specification_code, load_condition_index)
        self._validate_collapse_wall(pipe_flag, thickness)
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        fd = _factor('Fd', self.cfg['DesignFactors'][specification_code][load_condition]['Fd'])
        if thickness == 0:
            return 0.0

        d_over_t = self.cfg[pipe_flag]['Geometry']['Nominal_OD'] / thickness
        t_over_d = 1 / d_over_t
        material = self.cfg[pipe_flag]['Material']['Material']
        E = self.cfg['Material'][material]['E']
        Poissionsratio = self.cfg['Material'][material]['Poissionsratio']

        Py = 2 * self.cfg[pipe_flag]['Material']['SMYS'] * t_over_d
        Pel = 2 * E * (t_over_d**3) / (1 - Poissionsratio**2)
        Pc = Py * Pel / (math.sqrt(Py**2 + Pel**2))
        return Pc * fd

    def collapse_propagation_specification_code_based_evaluation(
            self, load_condition_index, pipe_flag, specification_code,
            thickness):
        _check_specification_code(specification_code)
        if 'API STD 2RD-2013' in specification_code or 'API RP 1111-2009' in specification_code:
            pressure = self.evaluate_collapse_propagation_pressure_API_RP_1111(
                pipe_flag, specification_code, load_condition_index, thickness)
            minimum_thickness = self.evaluate_collapse_propagation_minimum_thickness_API_RP_1111(
                pipe_flag, specification_code, load_condition_index)
        else:
            raise ValueError(f"Unsupported specification_code {specification_code!r} for collapse_propagation")

        return minimum_thickness, pressure

    def evaluate_collapse_propagation_pressure_API_RP_1111(
            self, pipe_flag, specification_code, load_condition_index,
            thickness):
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        od = self.cfg[pipe_flag]['Geometry']['Nominal_OD']
        wall = _wall(od, thickness)
        smys = validate.positive('SMYS', self.cfg[pipe_flag]['Material']['SMYS'])
        fp = _factor('Fp', self.cfg['DesignFactors'][specification_code][load_condition]['Fp'])
        return 24 * smys * (wall / od) ** 2.4 * fp

    def evaluate_collapse_propagation_minimum_thickness_API_RP_1111(
            self, pipe_flag, specification_code, load_condition_index):
        load_condition = self.cfg['Design'][load_condition_index][
            'Load Condition'][pipe_flag]
        # A plain pressure or a fluid column, resolved as in the structural
        # custom copy; the old branch indexed a plain pressure and failed.
        external = self.cfg['Design'][load_condition_index]['ExternalPressure'][pipe_flag]
        _check_external_pressure(external)
        Po = resolve_pressure_value(external)

        od = validate.positive('Nominal_OD', self.cfg[pipe_flag]['Geometry']['Nominal_OD'])
        smys = validate.positive('SMYS', self.cfg[pipe_flag]['Material']['SMYS'])
        fp = _factor('Fp', self.cfg['DesignFactors'][specification_code][load_condition]['Fp'])
        if Po == 0:
            return 0.0
        return _wall(od, (Po / fp / 24 / smys) ** (1 / 2.4) * od)


def _restrained_stress_inputs(data):
    """Check the legacy restrained-pipe inputs (#3279 A86) before any write.

    Use consistent length, stress and temperature units. The wall must leave
    a bore, pressure loading must be internal or balanced, and the design,
    weld and temperature factors must be in (0, 1]. Only absent or exactly
    zero moment, axial and torsional stresses are supported. E and S are
    positive, Alpha and both pressures nonnegative, Poissionsratio in
    (0, 0.5]. Positive T1 - T2 gives compressive thermal stress.
    """
    if not isinstance(data['Condition'], str) or data['Condition'] != "Restrained":
        raise ValueError(
            f"Condition must be 'Restrained', got {data['Condition']!r}")
    for name in ('Stress_Moment', 'Stress_Axial', 'Stress_Torsion'):
        if name in data:
            validate.finite(name, data[name])
            # A nonzero Decimal or extended scalar may round to float zero.
            if data[name] != 0:
                raise NotImplementedError(f"{name} is not included in this helper")

    values = {name: validate.positive(name, data[name])
              for name in ('D', 't', 'S', 'E')}
    if values['t'] >= values['D'] / 2:
        raise ValueError("t must be below D/2")
    for name in ('F', 'WeldFactor', 'T'):
        values[name] = validate.in_range(name, data[name], 0, 1, low_inclusive=False)
    values.update({name: validate.non_negative(name, data[name])
                   for name in ('Alpha', 'Pi', 'Po')})
    if values['Pi'] < values['Po']:
        raise ValueError("Pi must be at least Po for an internal pressure wall")
    values.update({name: validate.finite(name, data[name])
                   for name in ('T1', 'T2')})
    values['Poissionsratio'] = validate.in_range(
        'Poissionsratio', data['Poissionsratio'], 0, 0.5, low_inclusive=False)
    values['limit'] = validate.positive(
        "factored stress", values['S'] * values['F'] * values['WeldFactor'] * values['T'])
    values['thermal'] = -values['E'] * values['Alpha'] * (values['T1'] - values['T2'])
    # With no hoop load, both checks reduce to uniaxial thermal stress.
    if values['Pi'] == values['Po'] and abs(values['thermal']) > values['limit']:
        raise ValueError("Restrained thermal stress exceeds the limit for every wall")
    return values


def _restrained_minimum_wall(v, stress_hoop):
    """Use the required wall's own D/t regime, including the jump at 30 (#5376)."""
    hoop = validate.positive("hoop stress allowance", stress_hoop)
    pressure = v['Pi'] - v['Po']
    if pressure == 0:
        return 0.0
    # Scale both stresses by the allowance to avoid overflowing 2 * hoop.
    ratio = validate.positive("pressure / hoop stress", pressure / hoop)
    wall = barlow_required_wall(v['D'], 1.0, 30, ratio)
    return validate.positive("minimum wall", wall)


def _restrained_longitudinal(data):
    v = _restrained_stress_inputs(data)
    stress_elongation = v['thermal']
    stress_longitudinal = v['limit']
    stress_hoop = (stress_longitudinal - stress_elongation) / v['Poissionsratio']
    data.update({
        "MinimumWallThickness_Longitudinal": _restrained_minimum_wall(v, stress_hoop),
        "Stress_Elongation": stress_elongation,
        "Stress_Logitudinal": stress_longitudinal,
        "Stress_Hoop": stress_hoop, "Stress_Axial": 0, "Stress_Moment": 0})
    return data


def _restrained_equivalent(data):
    v = _restrained_stress_inputs(data)
    stress_elongation = v['thermal']
    stress_equivalent = v['limit']
    nu = v['Poissionsratio']
    # Legacy expression. Avoid squaring a large equivalent stress.
    stress_hoop = (stress_equivalent * math.sqrt(0.5) / (1 - nu)
                   - stress_elongation) / (1 + nu)
    data.update({
        "MinimumWallThickness_Equivalent": _restrained_minimum_wall(v, stress_hoop),
        "Stress_Elongation": stress_elongation,
        "Stress_Hoop": stress_hoop, "Stress_Axial": 0, "Stress_Moment": 0,
        "Stress_Equivalent": stress_equivalent})
    return data


class InternalPressureMethods():
    pass


def _legacy_internal_pressure(data, wall_key):
    diameter = validate.positive('D', data['D'])
    wall = _wall(diameter, data['t'])
    hoop = validate.positive('S', data['S'])
    for name in ('F', 'WeldFactor', 'T'):
        hoop *= _factor(name, data[name])
    demand = max(0.0, validate.non_negative('Pi', data['Pi'])
                 - validate.non_negative('Po', data['Po']))
    # Retain the legacy nominal D/t switch for positive demand.
    divisor = 2 * hoop if diameter / wall >= 30 else 2 * hoop + demand
    data.update({"MaximumDesignPressure": 2 * hoop * wall / diameter,
                 wall_key: demand * diameter / divisor})
    return data


class OtherMethodsTobeIncorporated():
    # TODO LogitudinalStress, EquivalentStress
    def ASMEB314InternalPressure(data):
        return _legacy_internal_pressure(data, "MinimumWallThickness_Pressure")

    def ASMEB314LogitudinalStress(data):
        """Restrained longitudinal check; see ``_restrained_stress_inputs``."""
        return _restrained_longitudinal(data)

    def ASMEB314EquivalentStress(data):
        """Restrained equivalent check; see ``_restrained_stress_inputs``."""
        return _restrained_equivalent(data)

    def ASMEB318InternalPressure(data):
        return _legacy_internal_pressure(data, "MinimumWallThickness")

    def ASMEB318LogitudinalStress(data):
        """Restrained longitudinal check; see ``_restrained_stress_inputs``."""
        return _restrained_longitudinal(data)

    def ASMEB318EquivalentStress(data):
        """Restrained equivalent check; see ``_restrained_stress_inputs``."""
        return _restrained_equivalent(data)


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
        pressure = vm.get_burst_pressure(
            t=_wall(self.cfg[pipe_flag]['Geometry']['Nominal_OD'], thickness))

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
        wall = _wall(self.D_o, self.t)
        self.d_over_t = self.D_o / wall
        x = (external_pressure if external_pressure is not None
             else self.loads['ExternalPressure'][self.pipe_flag])
        x = validate.non_negative('external pressure', x)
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

        self.D_o = validate.positive("Nominal_OD", self.D_o)
        self.t = _wall(self.D_o, self.t)
        self.D_i = validate.positive("Nominal_ID", self.D_i)
        if not math.isclose(self.D_i, self.D_o - 2 * self.t):
            raise ValueError("Nominal_ID must equal Nominal_OD minus twice Design_WT")

        # The combined pipe-in-pipe section has stiffnesses but no grade.
        section = self.cfg[pipe_flag].get('section_properties')
        if section is None:
            section = self.cfg.equivalent_pipe['section_properties']
        self.section_properties = section['pipe']

        self.P_i = validate.non_negative('InternalPressure', self.P_i)
        self.P_o = validate.non_negative('ExternalPressure', self.P_o)
        if validate.finite('Torsion', self.loads.get('Torsion', 0)) != 0:
            raise NotImplementedError("Torsion is not included in the von Mises check")
        moment = validate.finite('BendingMoment', self.loads['BendingMoment'])
        self.M = Q_(moment, 'kN*m').to('lbf*inch').magnitude
        # Closed-end equilibrium: T_wall = T_eff + P_i*A_i - P_o*A_o, all in lbf
        # (#4277 item 24); pressure times diameter is a force per length.
        A_i = math.pi / 4 * self.D_i**2
        A_o = math.pi / 4 * self.D_o**2
        axial = self.loads['AxialForce']
        effective = self.loads['EffectiveTension']
        if (axial is None) == (effective is None):
            raise ValueError("Specify exactly one of AxialForce and EffectiveTension")
        if axial is None:
            self.T_eff = Q_(validate.finite('EffectiveTension', effective), 'kN').to('lbf').magnitude
            self.T = self.T_eff + self.P_i * A_i - self.P_o * A_o
        else:
            self.T = Q_(validate.finite('AxialForce', axial), 'kN').to('lbf').magnitude
            self.T_eff = self.T - self.P_i * A_i + self.P_o * A_o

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

    def _limit_stress(self):
        """Allowable von Mises stress (psi): ratio in (0, 1] times a finite, positive SMYS.

        Each pipe's grade is checked here, before any search, so a zero, negative,
        Boolean or non-numeric yield strength cannot return a capacity or a wall.
        """
        ratio = _factor('allowable_stress_to_yield_ratio',
                        self.loads['allowable_stress_to_yield_ratio'])
        return ratio * validate.positive('SMYS', self.section_properties['SMYS'])

    def get_stress(self):
        import copy

        from ..common.data import AttributeDict
        from .PipeSizing import PipeSizing
        cfg_temp = AttributeDict(copy.deepcopy(self.cfg))
        geometry = cfg_temp[self.pipe_flag]['Geometry']
        geometry['Design_WT'] = self.t
        geometry['Nominal_ID'] = self.D_o - 2 * self.t
        self.D_i = geometry['Nominal_ID']
        Pipe = PipeSizing(cfg_temp)
        Pipe.evaluate_pipe_system_properties()
        T_wall = self._wall_tension()
        section_properties = cfg_temp[self.pipe_flag]['section_properties'][
            'pipe']

        import math
        sigma_radial = -1 * (self.P_o * self.D_o +
                             self.P_i * self.D_i) / (self.D_o + self.D_i)
        sigma_hoop = (self.P_i - self.P_o) * self.D_o / (2 * self.t) - self.P_i
        # Extreme fibres of the annulus are at +/- OD/2 (elastic bending Mc/I).
        bending = self.M * self.D_o / (2 * section_properties['I'])
        sigma_axial_addition = T_wall / section_properties['A'] + bending
        sigma_axial_subtraction = T_wall / section_properties['A'] - bending
        sigma_under_root_addition = (sigma_radial - sigma_hoop)**2 + (
            sigma_hoop - sigma_axial_addition)**2 + (sigma_axial_addition -
                                                     sigma_radial)**2
        sigma_under_root_subtraction = (sigma_radial - sigma_hoop)**2 + (
            sigma_hoop - sigma_axial_subtraction)**2 + (
                sigma_axial_subtraction - sigma_radial)**2

        sigma_under_root = max(sigma_under_root_addition,
                               sigma_under_root_subtraction)
        sigma = math.sqrt(sigma_under_root / 2)

        self.D_i = self.cfg[self.pipe_flag]['Geometry']['Nominal_ID']

        return sigma

    def get_burst_minimum_thickness(self, internal_pressure=None):
        import numpy as np
        x = self._limit_stress()
        if internal_pressure is not None:
            # Same domain as the load-case pressure: a finite, non-negative real.
            self.P_i = validate.non_negative('internal_pressure', internal_pressure)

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
            if self.t >= self.D_o / 2:
                break  # The trial grid can extend beyond a hollow section.
            t.append(self.t)
            sigma.append(self.get_stress())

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
        x = self._limit_stress()
        if t is not None:
            self.t = _wall(self.D_o, t)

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

    def _allowance(self, pipe_flag, design):
        load = design['Load Condition'][pipe_flag]
        factor = self.cfg['DesignFactors'][self.specification_code][load]['Fd']
        return _hoop_allowance(self.cfg[pipe_flag]['Material'], design, pipe_flag,
                               self.specification_code, factor)

    def get_burst_minimum_thickness(self, pipe_flag, load_condition_index):
        design = self.cfg['Design'][load_condition_index]
        od = validate.positive('Nominal_OD', self.cfg[pipe_flag]['Geometry']['Nominal_OD'])
        wall = _burst_demand(design, pipe_flag) * od / (2 * self._allowance(pipe_flag, design))
        return _wall(od, wall) if wall else 0.0

    def get_burst_pressure(self, pipe_flag, load_condition_index, thickness):
        design = self.cfg['Design'][load_condition_index]
        od = self.cfg[pipe_flag]['Geometry']['Nominal_OD']
        external = validate.non_negative('ExternalPressure', design['ExternalPressure'][pipe_flag])
        return 2 * _wall(od, thickness) * self._allowance(pipe_flag, design) / od + external
