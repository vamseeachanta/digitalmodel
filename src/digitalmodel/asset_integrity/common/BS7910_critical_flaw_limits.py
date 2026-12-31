"""BS 7910:2013 critical flaw size limit calculations (legacy engine).

The allowable Kr comes from the repo's single Option 1 curve,
:func:`digitalmodel.asset_integrity.assessment.crack_fad.fad_curve_option1`
(#2160).
"""

import logging
import math
import numpy as np
import pandas as pd
from multiprocessing import Pool

from digitalmodel.units import Q_
from digitalmodel.common.limits import within_limit, within_limit_each
from digitalmodel.common.validate import (finite, in_range, non_negative,
                                          non_negative_values, positive)
from .data import AttributeDict
from .data import ReadData
from .math_solvers import Scipy_Interpolation
from .parallel_process_components import \
    ParallelProcessComponents
from .yml_utilities import WorkingWithYAML

ww_yaml = WorkingWithYAML()


def _finite_width_secant(a, c, W, thickness):
    """fw = sqrt(sec(sqrt(pi c / W * sqrt(2 a / thickness)))).

    A domain failure used to fall back to fw = 1, the no-amplification case
    (#3279 A73). The secant is valid only for an argument in [0, pi/2);
    outside it the geometry is unsupported and the flaw is not assessed.
    """
    where = "a={}, c={}, W={}, thickness={}".format(a, c, W, thickness)
    try:
        sec_of_value = math.sqrt(math.pi * c / W * math.sqrt(2 * a / thickness))
        fw = math.sqrt(1 / math.cos(sec_of_value))
    except (ValueError, ZeroDivisionError, TypeError) as exc:
        raise ValueError("finite-width correction undefined for {}: {}".format(
            where, exc)) from exc
    if not (0 <= sec_of_value < math.pi / 2) or not math.isfinite(fw):
        raise ValueError(
            "finite-width correction undefined for {}: secant argument {} "
            "outside [0, pi/2)".format(where, sec_of_value))
    return fw


class FlawApplicabilityError(ValueError):
    """Flaw dimensions outside the solution's code limits (#3279 A72)."""


class _WallReached(FlawApplicabilityError):
    """The part-wall solution ends here, even if earlier depths fit."""


def _flaw_length(c):
    """Keep invalid lengths local to the current sweep entry."""
    try:
        return positive('c', c)
    except (TypeError, ValueError) as exc:
        raise FlawApplicabilityError(str(exc)) from exc


def _not_assessed(stage, flaw, flaw_length, error):
    """Record of a swept flaw length that is not assessed; no allowable flaw."""
    return {'stage': stage, 'flaw_location': flaw.location,
            'flaw_orientation': flaw.orientation, 'flaw_length': flaw_length,
            'assessed': False, 'reason': str(error)}


BASIS_COLUMNS = ['stress_intensity_solution_basis',
                 'stress_intensity_solution_qualified']
DEMAND_BASIS_COLUMN = 'demand_basis'
DEMAND_BASIS_CONFIRMED_ZERO = 'CONFIRMED_ZERO'
DEMAND_BASIS_HISTOGRAM = 'HISTOGRAM'


def with_not_assessed_rows(df, entries, stage, length_column,
                           location=None):
    """Saved table with a row per not-assessed flaw length (#3279 A72).

    Assessed rows get ``assessed=True``. Each not-assessed entry of
    ``stage`` (and ``location`` when given) becomes a row with
    ``assessed=False``, its flaw length in ``length_column`` and the
    applicability failure in ``not_assessed_reason``; it carries no flaw
    depth or FAD values, so it cannot be read as an allowable flaw.
    """
    table = df.copy()
    table['assessed'] = True
    table['not_assessed_reason'] = None
    rows = [{
        'component': entry.get('component'),
        'flaw_location': entry['flaw_location'],
        'flaw_orientation': entry['flaw_orientation'],
        length_column: entry['flaw_length'],
        'assessed': False,
        'not_assessed_reason': entry['reason'],
    } for entry in entries if entry['stage'] == stage and (
        location is None or entry['flaw_location'] == location)]
    if not rows:
        return table
    not_assessed = pd.DataFrame(rows)
    if 'component' not in table.columns:
        not_assessed = not_assessed.drop(columns=['component'])
    if len(table) == 0:
        return not_assessed.reindex(
            columns=list(dict.fromkeys([*table.columns,
                                        *not_assessed.columns])))
    return pd.concat([table, not_assessed], ignore_index=True, sort=False)


def _stamp_basis(df, basis, qualified, demand_basis=None):
    """Record the stress-intensity and demand basis on every row (A74, A77)."""
    df[BASIS_COLUMNS[0]] = basis
    df[BASIS_COLUMNS[1]] = qualified
    if demand_basis is not None:
        df[DEMAND_BASIS_COLUMN] = demand_basis
    return df


def _growth_seed_depth(initial_depths, flaw_length):
    """Seed depth of the detailed growth: 0.75 x approximate depth, 0.1 mm step.

    ``initial_depths`` holds the approximate result's initial flaw depth for
    one flaw length. It must give one finite, positive depth whose seed is
    positive after rounding. A missing row, None, NaN, non-numeric or
    ambiguous depth used to become a 0.8 mm seed with no record (#3279 A78);
    the length is now not assessed, with the reason.
    """
    where = "initial flaw depth for flaw length {}".format(flaw_length)
    try:
        depths = {positive(where, depth) for depth in initial_depths}
    except (TypeError, ValueError) as exc:
        raise FlawApplicabilityError(
            "no valid approximate {}: {}".format(where, exc)) from exc
    if len(depths) != 1:
        raise FlawApplicabilityError(
            "no single approximate {}: got {}".format(where, sorted(depths)))
    # Preserve the approximate solver's NumPy rounding at half steps.
    seed = float(np.round(depths.pop() * 0.75, 1))
    if seed <= 0:
        raise FlawApplicabilityError(
            "approximate {} gives a zero seed after rounding".format(where))
    return seed


def _require_assessed_length(stage, assessed_count, entries):
    """Raise when no length of a sweep is assessable (#3279 A72 review)."""
    if assessed_count == 0:
        raise FlawApplicabilityError(
            "No flaw length in the {} sweep is within code limits: {}".format(
                stage, "; ".join(entry['reason'] for entry in entries)))


def _depth_grid(settings):
    """Count inclusive depth increments without losing a decimal endpoint."""
    grid = settings['a_array']
    start = positive('a_array.start', grid['start'])
    end = positive('a_array.end', grid['end'])
    step = positive('a_array.step', grid['step'])
    if end < start:
        raise ValueError("a_array.end must be at least a_array.start")
    intervals = (end - start) / step
    if math.isclose(intervals, round(intervals), rel_tol=1e-12):
        intervals = round(intervals)
    return int(intervals) + 1, start, step


def _fad_row_fails(K_r, K_r_allowable):
    """True when a FAD row ends a depth sweep (#8721 after-merge read).

    A row ends the sweep when it fails (K_r above K_r_allowable, or a zero
    allowance at plastic collapse) or cannot be compared (non-finite).
    Deeper depths are then not evaluated: their geometry can leave the
    solution's limits, and that must not discard the limit already found.
    """
    K_r = float(K_r)
    K_r_allowable = float(K_r_allowable)
    if not (math.isfinite(K_r) and math.isfinite(K_r_allowable)):
        return True
    return K_r_allowable == 0 or not within_limit(K_r, K_r_allowable)


def _last_passing_fad_row(fad_df, depth_column):
    """Index of the last row before the first FAD failure (#3279 A76).

    Rows are in increasing flaw depth. A row passes when K_r <= K_r_allowable
    with a positive allowance (zero denotes plastic collapse).
    A non-finite comparison before the first failure raises, as
    does a failing first row: no swept depth is allowable then. Returns
    ``(last_passing_index, first_failing_index_or_None)``.
    """
    if len(fad_df) == 0:
        raise ValueError("No FAD rows evaluated; no allowable flaw")
    K_r = pd.to_numeric(fad_df['K_r'], errors='coerce').to_numpy(dtype=float)
    K_r_allowable = pd.to_numeric(fad_df['K_r_allowable'],
                                  errors='coerce').to_numpy(dtype=float)
    depths = fad_df[depth_column].tolist()
    last_passing = None
    for index in range(len(fad_df)):
        if not (math.isfinite(K_r[index]) and math.isfinite(K_r_allowable[index])):
            raise ValueError(
                "FAD comparison not evaluated at {}={}: non-finite K_r={} or "
                "K_r_allowable={}".format(depth_column, depths[index],
                                          K_r[index], K_r_allowable[index]))
        if K_r_allowable[index] == 0 or not within_limit(K_r[index], K_r_allowable[index]):
            if last_passing is None:
                raise ValueError(
                    "Smallest swept flaw ({}={}) fails the FAD (K_r={}, "
                    "K_r_allowable={}); no allowable flaw in the sweep".format(
                        depth_column, depths[index], K_r[index],
                        K_r_allowable[index]))
            return last_passing, index
        last_passing = index
    return last_passing, None


def _service_lives(settings):
    """Validate every requested life before taking the maximum."""
    try:
        lives = [positive('service life', value)
                 for value in settings['service_life']['values']]
    except TypeError as exc:
        raise ValueError(f"Invalid service life values: {exc}") from exc
    if not lives:
        raise ValueError("At least one service life is required")
    return lives


def _count_column(histograms, index):
    """The stress-range axis cannot supply half-cycle counts."""
    if (isinstance(index, (int, np.integer)) and
            not isinstance(index, (bool, np.timedelta64)) and
            -len(histograms.columns) <= int(index) < len(histograms.columns)):
        column = histograms.columns[index]
        if column != 'bins':
            return column
    raise ValueError(f"component_index must select a cycle count column, got {index!r}")


def _histogram_components(cfg, histograms):
    indices = cfg.loading['histograms']['from_xlsx'][0]['component_index']
    try:
        components = [(index, _count_column(histograms, index)) for index in indices]
    except TypeError as exc:
        raise ValueError("component_index must be a sequence of column indices") from exc
    if not components:
        raise ValueError("component_index must contain at least one column index")
    return components


def _validate_histogram_demand(histograms, component_index, f_o_s, duration,
                               duration_label):
    """Reject fatigue demand that would silently become zero (#3279 A77).

    ``number_of_cycles > 0`` is False for NaN, negative or missing counts and
    for a zero, negative or NaN factor of safety or duration, so those inputs
    used to apply no growth. Counts must be finite and nonnegative; an
    explicit zero count stays a confirmed zero-demand bin.
    """
    # Domain: factor of safety and duration are finite positive real
    # scalars; counts are finite and nonnegative. Booleans, NumPy booleans,
    # timedelta64, datetime, complex, None, NaN and text are refused
    # (#8721 after-merge read: np.timedelta64 passed numbers.Real).
    positive('Fatigue factor of safety', f_o_s)
    positive('Fatigue {}'.format(duration_label), duration)
    column = _count_column(histograms, component_index)
    counts = non_negative_values(
        'Histogram cycle counts for {}'.format(column),
        histograms[column].to_numpy())
    # Every count explicitly zero: no growth, recorded as confirmed zero
    # demand rather than as an ordinary histogram result (#3279 A77).
    if len(counts) > 0 and all(count == 0 for count in counts):
        return DEMAND_BASIS_CONFIRMED_ZERO
    return DEMAND_BASIS_HISTOGRAM


class BS7910_2013():

    def __init__(self, cfg, fad):
        self.cfg = cfg
        self.flaw = AttributeDict(self.cfg.flaw)
        self.fad = fad
        self.init_assign_key_properties()
        self.init_read_stress_intensity_solution_tables()

    def init_read_stress_intensity_solution_tables(self):
        read_data = ReadData()
        cfg_temp = {
            'files': self.cfg.default['stress_intensity_factor_solution_tables']
        }
        cfg_temp = self.update_cfg_with_library_file(cfg_temp=cfg_temp)
        self.stress_intensity_solution_tables = read_data.from_xlsx(cfg_temp)

    def update_cfg_with_library_file(self, cfg_temp):
        for i in range(0, len(cfg_temp['files']['from_xlsx'])):
            cfg_temp['files']['from_xlsx'][i]['io']
            ww_yaml_cfg = {'filename': cfg_temp['files']['from_xlsx'][i]['io']}
            cfg_temp['files']['from_xlsx'][i][
                'io'] = ww_yaml.get_library_filename(ww_yaml_cfg)

        return cfg_temp

    def get_critical_allowable_flaw(self):
        logging.info("Input Flaw ...")
        self.get_flaw_fad_properties()
        self.get_K_r_allowable()
        self.result = AttributeDict()
        for location_item in self.cfg.default['settings']['location_array']:
            self.flaw.location = location_item
            print(
                "Performing Unstable Fracture Limit Analysis for flaw location: {} ..."
                .format(location_item))
            self.iterate_flaw_length_for_unstable_limits()
            logging.info(self.critical_allowable_flaw_df)
            self.result.update({
                location_item: {
                    'fracture_limit': self.critical_allowable_flaw_df
                }
            })
            print(
                "Unstable Fracture Limit Analysis for flaw location: {} ... COMPLETE \n"
                .format(location_item))

    def get_minimum_allowable_initial_flaw(self):
        pass

    def get_K_r_allowable(self):
        """Allowable Kr at the current L_r on the BS 7910:2013 Option 1 curve.

        Delegates to the canonical
        :func:`digitalmodel.asset_integrity.assessment.crack_fad.fad_curve_option1`
        (#2160).  Before the consolidation this linearly interpolated the
        201-point ``FAD.option_1`` table; the exact curve agrees with that to
        interpolation accuracy and is 0.0 beyond Lr_max as before.
        """
        from digitalmodel.asset_integrity.assessment.crack_fad import (
            fad_curve_option1,
        )

        self.K_r_allowable = fad_curve_option1(
            float(self.L_r),
            self.material_grade_properties['SMYS'],
            self.material_grade_properties['SMUS'],
            self.material_properties['E'],
        )

    def iterate_flaw_length_for_unstable_limits(self):

        self.critical_allowable_flaw_df = pd.DataFrame(
            columns=self.cfg.default['settings']['fad_properties_columns'])
        a_nsteps, a_start, a_step = _depth_grid(self.cfg.default['settings'])
        for flaw_orientation in self.cfg.default['settings'][
                'orientation_array']:
            self.flaw.orientation = flaw_orientation

            # A length outside the code limits is recorded as not assessed
            # and the other lengths are still computed (#3279 A72 review).
            entries, assessed = [], 0
            for c in self.cfg.default['settings']['c_array']:
                rows_before = len(self.critical_allowable_flaw_df)
                self._reset_solution_basis()
                try:
                    self.iterate_flaw_length_for_unstable_limits_for_single_c_value(
                        a_nsteps, a_start, a_step, c)
                    assessed += 1
                    # The basis of each saved row is kept with the row (A74).
                    new_rows = self.critical_allowable_flaw_df.index[rows_before:]
                    for column, value in zip(BASIS_COLUMNS,
                                             self._solution_basis()):
                        if column not in self.critical_allowable_flaw_df:
                            self.critical_allowable_flaw_df[column] = None
                        self.critical_allowable_flaw_df.loc[new_rows,
                                                            column] = value
                except FlawApplicabilityError as exc:
                    self.critical_allowable_flaw_df = \
                        self.critical_allowable_flaw_df.iloc[:rows_before]
                    entries.append(
                        _not_assessed('fracture_limit', self.flaw, c, exc))
            self.not_assessed_flaws = getattr(self, 'not_assessed_flaws',
                                              []) + entries
            _require_assessed_length('fracture_limit', assessed, entries)

    def iterate_flaw_length_for_unstable_limits_for_single_c_value(
            self, a_nsteps, a_start, a_step, c):
        """Fracture limit of one flaw length at every theta.

        Domain: a_nsteps is a whole number of at least 1; a_start, a_step and
        c are finite positive real scalars. Each theta sweep stops at its
        first FAD failure (#8721 after-merge read).
        """
        a_nsteps = positive('a_nsteps', a_nsteps)
        if not a_nsteps.is_integer():
            raise ValueError(
                "a_nsteps must be a whole number, got {!r}".format(a_nsteps))
        a_nsteps = int(a_nsteps)
        a_start = positive('a_start', a_start)
        a_step = positive('a_step', a_step)
        c = _flaw_length(c)
        self.flaw.dimensions['c'] = c
        for flaw_theta in self.cfg.default['settings']['theta_array']:
            self.flaw.theta = flaw_theta
            self.fad_properties_df = pd.DataFrame(
                columns=self.cfg.default['settings']['fad_properties_columns'])
            for a_index in range(0, a_nsteps):
                a = a_start + a_index * a_step
                self.flaw.dimensions['a'] = a
                try:
                    self.get_flaw_fad_properties()
                except _WallReached:
                    if a_index == 0:
                        raise
                    # No part-wall FAD exists here. Select from earlier rows.
                    break
                self.get_K_r_allowable()
                self.fad_properties_df.loc[len(self.fad_properties_df)] = [
                    self.flaw.geometry, self.flaw.orientation,
                    self.flaw.location, self.flaw.theta, a, c, self.K_r,
                    self.L_r, self.K_r_allowable
                ]
                # The limit is known at the first failure. A deeper flaw
                # outside the code limits used to discard it.
                if _fad_row_fails(self.K_r, self.K_r_allowable):
                    break
            # The selector used to wrap to the deepest row when the first
            # row failed and skipped NaN and the last row (#3279 A76).
            last_passing, _ = _last_passing_fad_row(
                self.fad_properties_df, 'flaw_depth')

            if self.cfg.default['settings']['save_detailed_results']:
                file_name = self.cfg['Analysis']['result_folder'] + self.cfg[
                    'Analysis']['file_name'] + '_' + 'len_{0}.csv'
                self.fad_properties_df.to_csv(file_name.format(c))

            self.critical_allowable_flaw_df.loc[len(
                self.critical_allowable_flaw_df)] = self.fad_properties_df.iloc[
                    last_passing]

    def _reset_solution_basis(self):
        """Clear the stress-intensity basis before a new flaw length (A74)."""
        self.stress_intensity_solution_basis = None
        self.stress_intensity_solution_qualified = None

    def _solution_basis(self):
        """(basis, qualified) of the latest solution; qualified only if True.

        Annexes without a selection (equation solutions) leave the basis
        unrecorded (None); only an explicit 'table' selection is qualified.
        """
        basis = getattr(self, 'stress_intensity_solution_basis', None)
        qualified = getattr(self, 'stress_intensity_solution_qualified', None)
        return basis, (True if qualified is True and basis == 'table' else
                       (False if qualified is False else None))

    def get_flaw_fad_properties(self):

        # TODO implement crack face pressure for pressurized components
        logging.info("Flaw analysis ...")
        self.a = self.flaw.dimensions['a']
        self.c = self.flaw.dimensions['c']
        self.get_reference_annexes()
        self.get_stress_intensity_factor_solution_by_annex(
            self.stress_intensity_annex)
        self.get_stress_intensity_factor_at_discontinuities()

        # Every tabulated crack-front point is evaluated and the largest K_r
        # governs; only 'deep' used to be considered (#3279 A75). The
        # stress-intensity range used for growth is the largest over the
        # points. A point that cannot be evaluated raises.
        points = self._crack_front_points()
        K_r_by_point = {}
        delta_K_I_by_point = {}
        for point in points:
            self._evaluate_fad_point(point)
            if not (math.isfinite(self.K_r) and math.isfinite(self.delta_K_I)):
                raise ValueError(
                    "FAD point not evaluated at crack-front point {!r}: "
                    "K_r={}, delta_K_I={}".format(point, self.K_r,
                                                  self.delta_K_I))
            K_r_by_point[point] = self.K_r
            delta_K_I_by_point[point] = self.delta_K_I
        governing = max(points, key=lambda point: K_r_by_point[point])
        if governing != points[-1]:
            self._evaluate_fad_point(governing)
        self.governing_crack_front_point = governing
        self.delta_K_I = max(delta_K_I_by_point.values())

        logging.info("Flaw properties  ... COMPLETED")

    def _crack_front_points(self):
        """Crack-front points the stress-intensity solution tabulates."""
        if ((self.flaw.location in ['external_surface', 'internal_surface'] and
             self.flaw.orientation in ['axial']) or
                (self.flaw.location in ['internal_surface'] and
                 self.flaw.orientation in ['circumferential'])):
            return list(self.stress_intensity.keys())
        # Embedded and external circumferential flaws carry one solution
        # (self.M_m, self.M_b); the key is not read on that path.
        return ['deep']

    def _evaluate_fad_point(self, stress_intensity_key):
        self.get_stress_intensity_factor_solution(
            stress_intensity_key=stress_intensity_key)
        K_mat = self.get_critical_stress_intensity_factor()
        self.get_reference_stress_by_annex(self.reference_stress_annex)
        self.L_r = self.reference_stress / (
            self.material_grade_properties['SMYS'])
        self.get_plasticity_correction()
        self.K_r = self.K_I / K_mat + self.plasticity_correction

    def get_reference_annexes(self):
        if self.flaw.geometry == 'thin_pipe':
            if self.flaw.orientation == 'axial':
                if self.flaw.location == 'internal_surface':
                    stress_intensity_annex = 'Annex_M_7_2_2'
                    reference_stress_annex = 'Annex_P_9_2'
                elif self.flaw.location == 'external_surface':
                    stress_intensity_annex = 'Annex_M_7_2_4'
                    reference_stress_annex = 'Annex_P_9_4'
                elif self.flaw.location == 'embedded':
                    stress_intensity_annex = 'Annex_M_7_3_6'
                    reference_stress_annex = 'Annex_P_10_6'
                else:
                    raise ValueError(
                        f"No calculation found for flaw geometry: {self.flaw.geometry}, "
                        f"flaw orientation: {self.flaw.orientation} and flaw location: "
                        f"{self.flaw.location}"
                    )
            elif self.flaw.orientation == 'circumferential':
                if self.flaw.location == 'internal_surface':
                    stress_intensity_annex = 'Annex_M_7_3_2'
                    reference_stress_annex = 'Annex_P_10_2'
                elif self.flaw.location == 'external_surface':
                    stress_intensity_annex = 'Annex_M_7_3_4'
                    reference_stress_annex = 'Annex_P_10_4'
                elif self.flaw.location == 'embedded':
                    stress_intensity_annex = 'Annex_M_7_3_6'
                    reference_stress_annex = 'Annex_P_10_6'
                else:
                    raise ValueError(
                        f"No calculation found for flaw geometry: {self.flaw.geometry}, "
                        f"flaw orientation: {self.flaw.orientation} and flaw location: "
                        f"{self.flaw.location}"
                    )

            else:
                raise ValueError(f"Unsupported flaw orientation: {self.flaw.orientation!r}")
        else:
            raise ValueError(f"Unsupported flaw geometry: {self.flaw.geometry!r}")

        self.stress_intensity_annex = stress_intensity_annex
        self.reference_stress_annex = reference_stress_annex

    def get_stress_intensity_factor_solution(self, stress_intensity_key):
        M = self.M
        fw = self.fw
        if ((self.flaw.location in ['external_surface', 'internal_surface']) and
                self.flaw.orientation in ['axial']) or (
                    (self.flaw.location in ['internal_surface']) and
                    self.flaw.orientation in ['circumferential']):
            M_m = self.stress_intensity[stress_intensity_key]['M_m']
            M_km = self.stress_intensity[stress_intensity_key]['M_km']
            M_b = self.stress_intensity[stress_intensity_key]['M_b']
            M_kb = self.stress_intensity[stress_intensity_key]['M_kb']
        elif (self.flaw.location in [
                'embedded'
        ]) or (self.flaw.location in ['external_surface'] and
               self.flaw.orientation in ['circumferential']):
            M_m = self.M_m
            M_b = self.M_b
            M_km = 1.0
            M_kb = self.cfg.default['settings']['scf_bending']
        else:
            print("No stress intensity factor solution found in program")

        # Calculated based on BS7910, Part 6.4 and Annex D
        primary = self.cfg.loading['primary_membrane_stress']
        stress = finite('primary stress value', primary['value']) * Q_(1, 'psi').to('MPa').magnitude
        self.P_m = P_m = stress * finite('membrane_factor', primary['membrane_factor'])
        self.P_b = P_b = stress * finite('bending_factor', primary['bending_factor'])

        # init_assign_key_properties already converted SMYS to MPa.
        secondary = self.cfg.loading['secondary_membrane_stress']
        ratio = finite('stress_to_yield', secondary['stress_to_yield'][self.flaw.orientation])
        Q_m = ratio * self.material_grade_properties['SMYS']
        Q_b = Q_m * finite('secondary bending_factor', secondary['bending_factor'])
        M_kb = positive('scf_bending', M_kb)

        k_tm = self.k_tm
        k_tb = self.k_tb
        k_m = self.k_m

        self.Y_sigma_primary = M * fw * (k_tm * M_km * M_m * P_m +
                                         k_tb * M_kb * M_b * (P_b +
                                                              (k_m - 1) * P_m))
        self.Y_sigma_secondary = M_m * Q_m + M_b * Q_b

        self.Y_delta_sigma_primary = M * fw * (
            k_tm * M_km * M_m * self.delta_P_m + k_tb * M_kb * M_b *
            (self.delta_P_b + (k_m - 1) * self.delta_P_m))

        if self.Y_sigma_secondary > 0:
            Y_sigma = self.Y_sigma_primary + self.Y_sigma_secondary
        else:
            Y_sigma = self.Y_sigma_primary

        self.K_I = Y_sigma * math.sqrt(math.pi * self.flaw.dimensions['a'])
        self.delta_K_I = self.Y_delta_sigma_primary * math.sqrt(
            math.pi * self.flaw.dimensions['a'])

    def get_finite_width_correction_factor(self):
        if self.stress_intensity_annex in [
                'Annex_M_7_2_2', 'Annex_M_7_2_4', 'Annex_M_7_3_2'
        ]:
            fw = 1
        elif self.stress_intensity_annex in ['Annex_M_7_3_4', 'Annex_M_4_1']:
            fw = _finite_width_secant(self.a, self.c, self.W, self.B)
        elif self.stress_intensity_annex in ['Annex_M_7_3_6', 'Annex_M_4_3']:
            fw = _finite_width_secant(self.a, self.c, self.W,
                                     self.B_dash)
        else:
            raise ValueError(
                "No finite-width correction defined for stress intensity "
                "annex {}".format(self.stress_intensity_annex))

        self.fw = fw

    def get_stress_intensity_factor_solution_by_annex(self, reference_section):
        reference_function = getattr(
            self, 'get_stress_intensity_factor_solution_' + reference_section)
        reference_function()

    def get_stress_intensity_factor_solution_Annex_M_4_1(self):

        self.assign_key_flaw_dimensions_for_calculations()
        # Only the in-wall half of the ellipse has a real sin(theta)**q.
        if not 0 <= self.theta <= math.pi:
            raise FlawApplicabilityError("Surface flaw theta must be in [0, 180] degrees")
        self.perform_flaw_dimension_acceptance_check()

        self.get_f_theta_value(self.theta)
        self.get_phi_value()

        self.M = 1
        self.get_finite_width_correction_factor()

        if (self.a / (2 * self.c)) <= 0.5:
            M_1 = 1.13 - 0.09 * self.a / self.c
            M_2 = 0.89 / (0.2 + self.a / self.c) - 0.54
            M_3 = 0.5 - (
                1 / (0.65 + self.a / self.c)) + 14 * (1 - self.a / self.c)**24
            g = 1 + (0.1 + 0.35 *
                     (self.a / self.B)**2) * (1 - math.sin(self.theta))**2
        else:
            M_1 = math.sqrt(self.c / self.a) * (1 + 0.04 * self.c / self.a)
            M_2 = 0.2 * (self.c / self.a)**4
            M_3 = -0.11 * (self.c / self.a)**4
            g = 1 + (0.1 + 0.35 * (self.c / self.a) *
                     (self.a / self.B)**2) * (1 - math.sin(self.theta))**2

        self.M_m = (M_1 + M_2 * (self.a / self.B)**2 + M_3 *
                    (self.a / self.B)**4) * g * self.f_theta / self.phi

        if (self.a / (2 * self.c)) <= 0.5:
            G_1 = -1.22 - 0.12 * self.a / self.c
            G_2 = 0.55 - 1.05 * (self.a / self.c)**0.75 + 0.47 * (self.a /
                                                                  self.c)**1.5
            q = 0.2 + self.a / self.c + 0.6 * (self.a / self.B)
            H_1 = 1 - 0.34 * (self.a / self.B) - 0.11 * (self.a / self.c) * (
                self.a / self.B)
        else:
            G_1 = -2.11 + 0.75 * self.c / self.a
            G_2 = 0.55 - 0.72 * (self.a / self.c)**0.75 + 0.14 * (self.a /
                                                                  self.c)**1.5
            q = 0.2 + self.c / self.a + 0.6 * (self.a / self.B)
            H_1 = 1 - (0.04 + 0.41 * (self.c / self.a) * (self.a / self.B)
                      ) + (0.55 - 1.93 * (self.c / self.a)**0.75 + 1.38 *
                           (self.c / self.a)**1.5) * (self.a / self.B)**2

        H_2 = 1 + G_1 * (self.a / self.B) + G_2 * (self.a / self.B)**2
        H = H_1 + (H_2 - H_1) * (math.sin(self.theta))**q
        self.M_b = H * self.M_m

    def get_stress_intensity_factor_solution_Annex_M_4_3(self):

        self.assign_key_flaw_dimensions_for_calculations()
        self.perform_flaw_dimension_acceptance_check()

        self.get_f_theta_value(self.theta)
        self.get_phi_value()

        self.M = 1
        self.get_finite_width_correction_factor()

        if (self.a / (2 * self.c)) <= 0.5:
            M_1 = 1
        else:
            M_1 = (self.c / self.a)**0.5
        M_2 = 0.05 / (0.11 + (self.a / self.c)**1.5)
        M_3 = 0.29 / (0.23 + (self.a / self.c)**1.5)
        g = 1 - (((2 * self.a / self.B_dash)**4) *
                 (2.6 - (4 * self.a / self.B_dash)**0.5) /
                 (1 + 4 * self.a / self.c)) * math.fabs(math.cos(self.theta))
        self.M_m = (M_1 + M_2 * (2 * self.a / self.B_dash)**2 + M_3 *
                    (2 * self.a / self.B_dash)**4) * g * self.f_theta / self.phi

        if self.p / self.B <= 0.1841:
            lamda_1 = 1.044
            lamda_2 = -2.44
            lamda_3 = 0
            lamda_4 = -3.166
        else:
            if self.a / self.B <= 0.125:
                lamda_1 = 0.94
                lamda_2 = -1.875
                lamda_3 = -0.1146
                lamda_4 = -1.844
            else:
                lamda_1 = 1.06
                lamda_2 = -2.2
                lamda_3 = -0.6666
                lamda_4 = -0.6666

        M_b_numerator = lamda_1 + lamda_2 * (self.p / self.B) + lamda_3 * (
            self.a / self.B) + lamda_4 * (self.p * self.a / (self.B**2))
        self.M_b = M_b_numerator / self.phi

    def get_stress_intensity_factor_solution_Annex_M_7_2_2(self):

        self.assign_key_flaw_dimensions_for_calculations()
        self.perform_flaw_dimension_acceptance_check()

        self.M = 1
        self.get_finite_width_correction_factor()
        stress_intensity_solution_table = 'Table_M_2'

        selection = self._select_stress_intensity_solution(
            table_available=True)
        if selection == 'constant_values':
            self.stress_intensity = {
                'deep': {
                    'M_m': 0.932,
                    'M_b': 0.698,
                    'M_km': 1.0,
                    'M_kb': self.cfg.default['settings']['scf_bending']
                },
                'free_surface': {
                    'M_m': 0.676,
                    'M_b': 0.632,
                    'M_km': 1.0,
                    'M_kb': self.cfg.default['settings']['scf_bending']
                }
            }
        else:
            self.stress_intensity = self.get_stress_intensity_solution_by_table_data(
                stress_intensity_solution_table)

    def _select_stress_intensity_solution(self, table_available):
        """Return the explicit solution selection and record its basis.

        A missing selection used to fall back to the fixed coefficients, and
        the external axial and internal circumferential annexes used them for
        a requested table solution too (#3279 A74). The selection is now
        required, a table request without table data raises, and the fixed
        coefficients are marked as an approximate, nonqualifying basis.
        """
        settings = self.cfg.default['settings']
        selection = settings.get('stress_intensity_factor_solution')
        if selection not in ('constant_values', 'table'):
            raise ValueError(
                "default.settings.stress_intensity_factor_solution must be "
                "'table' or 'constant_values' for {}, got {!r}".format(
                    self.stress_intensity_annex, selection))
        if selection == 'table' and not table_available:
            raise ValueError(
                "stress_intensity_factor_solution 'table' requested but no "
                "table solution is implemented for {}; only approximate "
                "'constant_values' coefficients exist".format(
                    self.stress_intensity_annex))
        self.stress_intensity_solution_basis = selection
        self.stress_intensity_solution_qualified = selection == 'table'
        return selection

    def get_stress_intensity_factor_solution_Annex_M_7_2_4(self):

        self.assign_key_flaw_dimensions_for_calculations()
        self.perform_flaw_dimension_acceptance_check()

        self.M = 1
        self.get_finite_width_correction_factor()
        # TODO Convert Table M.4 into a xlsx
        self._select_stress_intensity_solution(table_available=False)
        self.stress_intensity = {
            'deep': {
                'M_m': 0.953,
                'M_b': 0.716,
                'M_km': 1.0,
                'M_kb': self.cfg.default['settings']['scf_bending']
            },
            'free_surface': {
                'M_m': 0.685,
                'M_b': 0.641,
                'M_km': 1.0,
                'M_kb': self.cfg.default['settings']['scf_bending']
            }
        }

    def get_stress_intensity_factor_solution_Annex_M_7_3_2(self):

        self.assign_key_flaw_dimensions_for_calculations()
        self.perform_flaw_dimension_acceptance_check()

        self.M = 1
        self.fw = 1
        # TODO Add contribution to global bending moment on cylinder at later date

        # TODO Convert Table M.7 into a xlsx
        self._select_stress_intensity_solution(table_available=False)
        self.stress_intensity = {
            'deep': {
                'M_m': 0.999,
                'M_b': 0.731,
                'M_km': 1.0,
                'M_kb': self.cfg.default['settings']['scf_bending']
            },
            'free_surface': {
                'M_m': 0.731,
                'M_b': 0.628,
                'M_km': 1.0,
                'M_kb': self.cfg.default['settings']['scf_bending']
            }
        }

    def get_stress_intensity_factor_solution_Annex_M_7_3_4(self):
        self.get_stress_intensity_factor_solution_Annex_M_4_1()

    def get_stress_intensity_factor_solution_Annex_M_7_3_6(self):
        self.get_stress_intensity_factor_solution_Annex_M_4_3()

    def get_stress_intensity_solution_by_table_data(
            self, stress_intensity_solution_table):
        a_over_B = self.a / self.B
        a_over_c = self.a / self.c
        if stress_intensity_solution_table in [
                'Table_M_2', 'Table_M_4', 'Table_M_7'
        ]:
            B_over_ri = self.B / self.ri
            df = self.stress_intensity_solution_tables[
                stress_intensity_solution_table]
            theta = 90
            theta_location = 'Depth'
            M_m_deep, M_b_deep = self.dataframe_manual_interpolation_using_filters(
                B_over_ri, a_over_B, a_over_c, df, theta, theta_location)
            theta = 0
            theta_location = 'Surface'
            M_m_free_surface, M_b_free_surface = self.dataframe_manual_interpolation_using_filters(
                B_over_ri, a_over_B, a_over_c, df, theta, theta_location)

        self.stress_intensity = {
            'deep': {
                'M_m': M_m_deep,
                'M_b': M_b_deep,
                'M_km': 1.0,
                'M_kb': self.cfg.default['settings']['scf_bending']
            },
            'free_surface': {
                'M_m': M_m_free_surface,
                'M_b': M_b_free_surface,
                'M_km': 1.0,
                'M_kb': self.cfg.default['settings']['scf_bending']
            }
        }

        return self.stress_intensity

    def dataframe_manual_interpolation_using_scipy(self, B_over_ri, a_over_B,
                                                   a_over_c, df, theta,
                                                   theta_location):
        # Approximate method. Still with high computational cost. Not used
        scipy_interp = Scipy_Interpolation()
        a_over_B_list = df[df['theta'] == theta].a_over_B.to_list()
        a_over_c_list = df[df['theta'] == theta].a_over_c.to_list()
        B_over_ri_list = df[df['theta'] == theta].B_over_ri.to_list()

        X = [[
            a_over_B_list[index], a_over_c_list[index], B_over_ri_list[index]
        ] for index in range(0, len(a_over_B_list))]
        Mm_list = df[df['theta'] == theta].Mm
        Mb_list = df[df['theta'] == theta].Mb
        n_neighbors = 8
        M_m = scipy_interp.solve_y_for_X(X, Mm_list, n_neighbors,
                                         [a_over_B, a_over_c, B_over_ri])
        M_b = scipy_interp.solve_y_for_X(X, Mb_list, n_neighbors,
                                         [a_over_B, a_over_c, B_over_ri])
        return M_m, M_b

    def dataframe_manual_interpolation_using_filters(self, B_over_ri, a_over_B,
                                                     a_over_c, df, theta,
                                                     theta_location):
        """Interpolate the surrounding cell at the specified crack-front angle."""
        from itertools import product

        axes = ['a_over_B', 'a_over_c', 'B_over_ri']
        rows = df.loc[df['theta'] == theta].set_index(axes)
        weights = []
        for axis, value in zip(axes, (a_over_B, a_over_c, B_over_ri)):
            value = finite(axis, value)
            grid = rows.index.get_level_values(axis).unique().sort_values()
            if grid.empty or value < grid[0] or value > grid[-1]:
                raise FlawApplicabilityError(
                    f"{axis}={value} outside solution table at {theta_location}")
            i = grid.searchsorted(value)
            if grid[i] == value:
                weights.append([(grid[i], 1.0)])
            else:
                lo, hi = grid[i - 1], grid[i]
                fraction = (value - lo) / (hi - lo)
                weights.append([(lo, 1 - fraction), (hi, fraction)])

        M_m = M_b = 0.0
        for corner in product(*weights):
            point, factors = zip(*corner)
            if point not in rows.index or not rows.index.is_unique:
                raise FlawApplicabilityError(
                    f"Missing or ambiguous solution at {point}, {theta_location}")
            weight = math.prod(factors)
            M_m += weight * finite('Mm', rows.at[point, 'Mm'])
            M_b += weight * finite('Mb', rows.at[point, 'Mb'])
        return M_m, M_b

    def perform_flaw_dimension_acceptance_check(self):
        a_over_B_flag = False
        a_over_c_flag = False
        B_over_ri_flag = False
        c_x_2_over_w_flag = False
        a_over_B_dash_flag = False

        if self.stress_intensity_annex in ['Annex_M_7_2_2', 'Annex_M_7_2_4']:
            a_over_B_flag = True
            a_over_B_range = [0, 0.8]
            a_over_c_flag = True
            a_over_c_range = [0.05, 1.0]
            B_over_ri_flag = True
            B_over_ri_range = [0.1, 0.25]
            c_x_2_over_w_flag = True
            c_x_2_over_w_range = [None, 0.15]

        if self.stress_intensity_annex in ['Annex_M_7_3_2']:
            a_over_B_flag = True
            a_over_B_range = [0, 0.8]
            a_over_c_flag = True
            a_over_c_range = [0.1, 1.0]
            B_over_ri_flag = True
            B_over_ri_range = [0.1, 0.20]

        if self.stress_intensity_annex in ['Annex_M_4_3']:
            a_over_c_flag = True
            a_over_c_range = [0.0, 2.0]
            c_x_2_over_w_flag = True
            c_x_2_over_w_range = [None, 0.5]
            a_over_B_dash_flag = True

        a_over_B = self.a / self.B
        B_over_ri = self.B / self.ri
        a_over_c = self.a / self.c
        c_x_2_over_w = 2 * self.c / self.W
        if self.flaw.location == 'embedded':
            a_over_B_dash = self.a / self.B_dash

        # Every failed check is collected and raised before any stress
        # intensity is evaluated; NaN ratios fail the comparisons (#3279 A72).
        violations = []
        if a_over_B_flag:
            if (a_over_B >= a_over_B_range[0]) and (a_over_B <=
                                                    a_over_B_range[1]):
                logging.info("a/B check acceptable")
            else:
                violations.append("a/B = {} outside {}".format(
                    a_over_B, a_over_B_range))

        if a_over_c_flag:
            if (a_over_c >= a_over_c_range[0]) and (a_over_c <=
                                                    a_over_c_range[1]):
                logging.info("a/c check acceptable")
            else:
                violations.append("a/c = {} outside {}".format(
                    a_over_c, a_over_c_range))

        if B_over_ri_flag:
            if B_over_ri >= B_over_ri_range[0] and B_over_ri <= B_over_ri_range[
                    1]:
                logging.info("B/ri check acceptable")
            else:
                violations.append("B/ri = {} outside {}".format(
                    B_over_ri, B_over_ri_range))
        if c_x_2_over_w_flag:
            if (c_x_2_over_w <= c_x_2_over_w_range[1]):
                logging.info("2c/W check acceptable")
            else:
                violations.append("2c/W = {} above {}".format(
                    c_x_2_over_w, c_x_2_over_w_range[1]))

        if a_over_B_dash_flag:
            if self.stress_intensity_annex in ['Annex_M_4_3']:
                if a_over_B_dash <= (0.625 * (a_over_c) + 0.6):
                    logging.info("2c/B_dash check acceptable")
                else:
                    violations.append(
                        "a/B_dash = {} above 0.625 * a/c + 0.6 = {}".format(
                            a_over_B_dash, 0.625 * a_over_c + 0.6))

        if violations:
            raise FlawApplicabilityError(
                "Flaw dimensions beyond code limits of {}; the flaw is not "
                "assessed: {}".format(self.stress_intensity_annex,
                                      "; ".join(violations)))

    def get_reference_stress_by_annex(self, reference_section):
        reference_function = getattr(
            self, 'get_reference_stress_' + reference_section)
        reference_function()

    def get_reference_stress_Annex_P_9_2(self):
        reference_stress_equation = 'Equation_P_18'
        self.get_reference_stress_by_equation(reference_stress_equation)

    def get_reference_stress_Annex_P_9_4(self):
        reference_stress_equation = 'Equation_P_18'
        self.get_reference_stress_by_equation(reference_stress_equation)

    def get_reference_stress_Annex_P_10_2(self):
        reference_stress_equation = 'Equation_P_23'
        self.get_reference_stress_by_equation(reference_stress_equation)

    def get_reference_stress_Annex_P_10_4(self):
        reference_stress_equation = 'Equation_P_23'
        self.get_reference_stress_by_equation(reference_stress_equation)

    def get_reference_stress_Annex_P_10_6(self):
        reference_stress_equation = 'Equation_P_11'
        self.get_reference_stress_by_equation(reference_stress_equation)

    def get_reference_stress_by_equation(self, reference_equation):
        reference_function = getattr(
            self, 'get_reference_stress_' + reference_equation)
        self.reference_stress = reference_function()

    def get_reference_stress_Equation_P_23(self):

        if (math.pi * self.radius) >= (self.c + self.B):
            alpha_double_dash = (self.a / self.B) / (1 + self.B / self.c)
        else:
            alpha_double_dash = (self.a / self.B) * (self.c /
                                                     (math.pi * self.radius))

        sigma_reference_term1 = self.P_m * (
            math.pi * (1 - self.a / self.B) + 2 *
            (self.a / self.B) * math.sin(self.c / self.radius)) / (
                (1 - self.a / self.B) * (math.pi - (self.c / self.radius) *
                                         (self.a / self.B)))
        sigma_reference_term2 = 2 * self.P_b / (3 * (1 - alpha_double_dash)**2)
        sigma_reference = sigma_reference_term1 + sigma_reference_term2

        return sigma_reference

    def get_reference_stress_Equation_P_18(self):

        if self.W >= 2 * (self.c + self.B):
            alpha_double_dash = (self.a / self.B) / (1 + self.B / self.c)
        else:
            alpha_double_dash = (self.a / self.B) * (2 * self.c / self.W)

        M_T = math.sqrt(1 + 1.6 * (self.c**2) / self.radius / self.B)
        M_s = (1 - self.a / self.B / M_T) / (1 - self.a / self.B)

        sigma_ref_term1 = 1.2 * M_s * self.P_m
        sigma_ref_term2 = 2 * self.P_b / (3 * (1 - alpha_double_dash)**2)
        sigma_ref = sigma_ref_term1 + sigma_ref_term2

        return sigma_ref

    def get_reference_stress_Equation_P_11(self):

        if self.W >= 2 * (self.c + self.B):
            self.alpha_double_dash = (2 * self.a / self.B) / (1 +
                                                              self.B / self.c)
        else:
            self.alpha_double_dash = (2 * self.a / self.B) / (2 * self.c /
                                                              self.W)

        sigma_reference_denominator = 3 * (
            (1 - self.alpha_double_dash)**2 +
            4 * self.p * self.alpha_double_dash / self.B)
        sigma_reference_numerator_term1 = self.P_b + 3 * self.P_m * self.alpha_double_dash
        sigma_reference_numerator_term2 = math.sqrt(
            sigma_reference_numerator_term1**2 +
            3 * self.P_m**2 * sigma_reference_denominator)

        sigma_reference = (
            sigma_reference_numerator_term1 +
            sigma_reference_numerator_term2) / sigma_reference_denominator

        return sigma_reference

    def get_stress_intensity_factor_at_discontinuities(self):
        self.k_tm = 1
        self.k_tb = 1
        self.k_m = 1

    def init_assign_key_properties(self):
        self.material_grade = self.cfg['Outer_Pipe']['Material'][
            'Material_Grade']
        self.material = self.cfg['Outer_Pipe']['Material']['Material']
        self.material_properties = self.cfg['Material'][self.material].copy()
        psi_to_mpa = Q_(1, 'psi').to('MPa').magnitude
        self.material_properties['E'] = positive('E', self.material_properties['E']) * psi_to_mpa
        self.material_grade_properties = self.material_properties['Grades'][self.material_grade].copy()
        for name in ('SMYS', 'SMUS'):
            self.material_grade_properties[name] = positive(
                name, self.material_grade_properties[name]) * psi_to_mpa
        self.pipe_properties = None
        self.delta_P_m = 0
        self.delta_P_b = 0

    def get_critical_stress_intensity_factor(self):
        import math
        #     TODO implement J-Integral method using section 7.1.4.6
        ratio_of_yield_to_tensile = self.material_grade_properties[
            'SMYS'] / self.material_grade_properties['SMUS']
        if ratio_of_yield_to_tensile < 0.98 and ratio_of_yield_to_tensile > 0.3:
            m = 1.517 * (ratio_of_yield_to_tensile**-0.3188)
        else:
            m = 1.5
        delta_mat = positive('ctod', self.cfg.default['settings']['ctod'])
        nu = in_range('Poissionsratio', self.material_properties['Poissionsratio'],
                      -1, 0.5, low_inclusive=False, high_inclusive=False)
        K_mat = math.sqrt(m * self.material_grade_properties['SMYS'] *
                          delta_mat * self.material_properties['E'] / (1 - nu**2))

        return K_mat

    def get_plasticity_correction(self):
        if (self.Y_sigma_secondary < 0) or (self.Y_sigma_primary <= 0):
            rho = 0
            V = 1
        else:
            # Keep the zero-load limit defined when primary stresses cancel.
            validation_ratio = (self.Y_sigma_secondary * non_negative('L_r', self.L_r)
                                / self.Y_sigma_primary)
            if validation_ratio < 5.2:
                rho_1 = 0.1 * (validation_ratio**0.714) - 0.007 * (
                    validation_ratio**2) + 0.00003 * (validation_ratio**5)
            else:
                rho_1 = 0.25

            if 0 < rho_1 <= 0.25:
                if self.L_r <= 0.8:
                    rho = rho_1
                elif self.L_r < 1.05:
                    rho = 4 * rho_1 * (1.05 - self.L_r)
                else:
                    rho = 0
            else:
                rho = 0

            if self.L_r < 1.05:
                V_choice_1 = 1 + 0.2 * self.L_r + 0.02 * validation_ratio * (
                    1 + 2 * self.L_r)
                V_choice_2 = 3.1 - 2 * self.L_r
                V = min(V_choice_1, V_choice_2)
            else:
                V = 1

        self.plasticity_correction = rho
        self.V = V

    def get_phi_value(self):
        if (self.a / 2 / self.c >= 0) and (self.a / 2 / self.c <= 0.5):
            self.phi = math.sqrt(1 + 1.464 * (self.a / self.c)**1.65)
        else:
            self.phi = math.sqrt(1 + 1.464 * (self.c / self.a)**1.65)

    def get_f_theta_value(self, theta):
        if (self.a / 2 / self.c >= 0) and (self.a / 2 / self.c <= 0.5):
            self.f_theta = ((self.a / self.c)**2 * (math.cos(theta))**2 +
                            (math.sin(theta))**2)**0.25
        else:
            self.f_theta = ((self.c / self.a)**2 * (math.sin(theta))**2 +
                            (math.cos(theta))**2)**0.25

    def assign_key_flaw_dimensions_for_calculations(self):
        geometry = self.cfg.pipe_properties['geometry']
        try:
            self.ri = positive('Nominal_ID', geometry['Nominal_ID']) / 2 * 25.4
            self.B = positive('Design_WT', self.cfg.Outer_Pipe['Geometry']['Design_WT']) * 25.4
            self.a = positive('a', self.a)
            self.c = positive('c', self.c)
            self.theta = math.radians(finite('theta', self.flaw.theta))
            self.W = 2 * self.ri
            if self.flaw.location == 'external_surface':
                self.radius = positive('Nominal_OD', geometry['Nominal_OD']) / 2 * 25.4
            elif self.flaw.location == 'internal_surface':
                self.radius = self.ri
            elif self.flaw.location == 'embedded':
                self.p = positive('p', self.flaw.dimensions['p'])
                self.B_dash = 2 * self.a + 2 * self.p
            extent = 2 * self.a + self.p if self.flaw.location == 'embedded' else self.a
        except (ValueError, TypeError) as exc:
            raise FlawApplicabilityError(f"Invalid flaw geometry: {exc}") from exc
        if extent >= self.B:
            raise _WallReached(
                f"Invalid flaw geometry: extent {extent} mm reaches wall thickness {self.B} mm"
            )

    # TODO combine approximate and actual flaw growth functions (get_approximate_flaw_growth_due_to_histograms, get_flaw_growth_due_to_histograms)
    def get_approximate_flaw_growth_due_to_histograms(self, histograms,
                                                      bending_factor):
        # The approximate step uses the fixed coefficients; the user's
        # selection is restored afterwards so the detailed growth step keeps
        # it (#3279 A74 review). The detailed step used to overwrite it with
        # 'table', which A74 rejects for Annex M.7.2.4 and M.7.3.2.
        settings = self.cfg.default['settings']
        key = 'stress_intensity_factor_solution'
        missing = object()
        user_selection = settings.get(key, missing)
        settings[key] = 'constant_values'
        try:
            self._get_approximate_flaw_growth_due_to_histograms(
                histograms, bending_factor)
        finally:
            if user_selection is missing:
                settings.pop(key, None)
            else:
                settings[key] = user_selection

    def _get_approximate_flaw_growth_due_to_histograms(self, histograms,
                                                       bending_factor):
        if self.cfg.default['settings']['multi_process']:
            pp = ParallelProcessComponents(cfg=None)
            number_of_workers = pp.get_number_of_workers(50)

        # Validate the bins and log an inferred top edge once, before any
        # Pool dispatch (#4349).
        self._histogram_bin_midpoints(histograms, warn=True)
        self.approximate_flaw_growth_df = pd.DataFrame(
            columns=self.cfg.default['settings']
            ['flaw_growth_properties_columns'])
        f_o_s = self.cfg.default['settings']['factor_of_safety']
        service_life = max(_service_lives(self.cfg.default['settings']))
        for component_index, component_name in _histogram_components(self.cfg, histograms):
            print("Performing approximate initial flaw analysis for {0} ...".
                  format(component_name))

            if self.cfg.default['settings']['multi_process']:
                pool = Pool(number_of_workers)
                print("Performing Multi-process python using Pool workers {}".
                      format(number_of_workers))
                function_args = ((bending_factor, component_index, f_o_s,
                                  histograms, location_item, service_life,
                                  flaw_orientation)
                                 for location_item in
                                 self.cfg.default['settings']['location_array']
                                 for flaw_orientation in self.cfg.
                                 default['settings']['orientation_array'])
                flaw_growth_for_single_flaw_location_df_array = pool.starmap(
                    self.
                    get_approximate_flaw_growth_solution_for_single_flaw_location,
                    function_args)
                pool.close()
                for df in flaw_growth_for_single_flaw_location_df_array:
                    self._collect_not_assessed(df)
                    if not (len(df) == 0):
                        self.approximate_flaw_growth_df = pd.concat(
                            [self.approximate_flaw_growth_df, df], sort=True)
            else:
                for location_item in self.cfg.default['settings'][
                        'location_array']:
                    for flaw_orientation in self.cfg.default['settings'][
                            'orientation_array']:
                        allowable_initial_flaw_for_single_flaw_location_df = self.get_approximate_flaw_growth_solution_for_single_flaw_location(
                            bending_factor, component_index, f_o_s, histograms,
                            location_item, service_life, flaw_orientation)
                        self._collect_not_assessed(
                            allowable_initial_flaw_for_single_flaw_location_df)
                        if not (len(
                                allowable_initial_flaw_for_single_flaw_location_df
                        ) == 0):
                            self.approximate_flaw_growth_df = pd.concat([
                                self.approximate_flaw_growth_df,
                                allowable_initial_flaw_for_single_flaw_location_df
                            ],
                                                                        sort=True
                                                                       )

            print("...... for {0} ... COMPLETE \n".format(component_name))

    def get_flaw_growth_due_to_histograms(self, histograms, bending_factor):

        # The user's stress_intensity_factor_solution applies unchanged.
        if self.cfg.default['settings']['multi_process']:
            pp = ParallelProcessComponents(cfg=None)
            number_of_workers = pp.get_number_of_workers(50)

        # Validate the bins and log an inferred top edge once, before any
        # Pool dispatch (#4349).
        self._histogram_bin_midpoints(histograms, warn=True)
        self.flaw_growth_df = pd.DataFrame(columns=self.cfg.default['settings']
                                           ['flaw_growth_properties_columns'])
        f_o_s = self.cfg.default['settings']['factor_of_safety']
        for component_index, component_name in _histogram_components(self.cfg, histograms):
            print("Performing time marching initial flaw analysis for {0} ...".
                  format(component_name))

            if self.cfg.default['settings']['multi_process']:
                pool = Pool(number_of_workers)
                print("Performing Multi-process python using Pool workers {}".
                      format(number_of_workers))
                function_args = ((bending_factor, component_index, f_o_s,
                                  histograms, location_item, flaw_orientation)
                                 for location_item in
                                 self.cfg.default['settings']['location_array']
                                 for flaw_orientation in self.cfg.
                                 default['settings']['orientation_array'])
                flaw_growth_for_single_flaw_location_df_array = pool.starmap(
                    self.get_flaw_growth_for_single_flaw_location,
                    function_args)
                pool.close()
                for df in flaw_growth_for_single_flaw_location_df_array:
                    self._collect_not_assessed(df)
                    if not (len(df) == 0):
                        self.flaw_growth_df = pd.concat(
                            [self.flaw_growth_df, df], sort=True)
            else:
                for location_item in self.cfg.default['settings'][
                        'location_array']:
                    for flaw_orientation in self.cfg.default['settings'][
                            'orientation_array']:
                        allowable_initial_flaw_for_single_flaw_location_df = self.get_flaw_growth_for_single_flaw_location(
                            bending_factor, component_index, f_o_s, histograms,
                            location_item, flaw_orientation)
                        self._collect_not_assessed(
                            allowable_initial_flaw_for_single_flaw_location_df)
                        if not (len(
                                allowable_initial_flaw_for_single_flaw_location_df
                        ) == 0):
                            self.flaw_growth_df = pd.concat([
                                self.flaw_growth_df,
                                allowable_initial_flaw_for_single_flaw_location_df
                            ],
                                                            sort=True)

            print("...... for {0} ... COMPLETE \n".format(component_name))

    def _sweep_flaw_lengths(self, stage, solve, *args):
        """Solve each c_array length alone; record inapplicable ones.

        A length outside the code limits used to stop the whole sweep and
        lose the valid lengths (#3279 A72 review). It is now recorded in
        ``attrs['not_assessed']`` of the result, with no allowable flaw.
        """
        frames, entries = [], []
        # One unit lookup per sweep, not per length (#4349).
        bin_unit_per_mpa = self._histogram_bin_unit_per_mpa()
        # Both solvers take (bending_factor, component_index, f_o_s,
        # histograms, ...); the component names a not-assessed record.
        non_negative('bending_factor', args[0])
        component = _count_column(args[3], args[1])
        for c in self.cfg.default['settings']['c_array']:
            self._reset_solution_basis()
            self.demand_basis = None
            try:
                frame = solve(*args, c_values=[c],
                              bin_unit_per_mpa=bin_unit_per_mpa)
            except FlawApplicabilityError as exc:
                entry = _not_assessed(stage, self.flaw, c, exc)
                entry['component'] = component
                entries.append(entry)
                continue
            # Stress-intensity basis (A74) and demand basis (A77) are saved
            # with each row, not only held on the instance.
            frames.append(_stamp_basis(frame, *self._solution_basis(),
                                       demand_basis=self.demand_basis))
        _require_assessed_length(stage, len(frames), entries)
        result = pd.concat(frames, ignore_index=True)
        result.attrs['not_assessed'] = entries
        return result

    def _collect_not_assessed(self, df):
        self.not_assessed_flaws = getattr(self, 'not_assessed_flaws', []) + \
            list(df.attrs.get('not_assessed', []))

    def get_flaw_growth_for_single_flaw_location(self, *args):
        self.flaw_growth_for_single_flaw_location_df = self._sweep_flaw_lengths(
            'flaw_growth', self._flaw_growth_for_flaw_lengths, *args)
        return self.flaw_growth_for_single_flaw_location_df

    def _grow_and_assess(self, counts, midpoints, duration, f_o_s,
                         bin_unit_per_mpa, bending_factor):
        """Assess each active bin's starting flaw and the final grown flaw."""
        for count, midpoint in zip(counts, midpoints, strict=True):
            number_of_cycles = (count / 2) * duration * f_o_s
            if number_of_cycles > 0:
                self.delta_P_m = 0
                self.delta_P_b = midpoint / bin_unit_per_mpa * bending_factor
                self.get_flaw_growth_from_one_cycle()
                self.flaw.dimensions['a'] += self.delta_a_per_cycle_stress * number_of_cycles

        self.get_flaw_fad_properties()
        self.get_K_r_allowable()

    def _flaw_growth_for_flaw_lengths(self, bending_factor, component_index,
                                      f_o_s, histograms, location_item,
                                      flaw_orientation, c_values,
                                      bin_unit_per_mpa):
        self.flaw_growth_for_single_flaw_location_df = pd.DataFrame(
            columns=self.cfg.default['settings']
            ['flaw_growth_properties_columns'])
        self.flaw.location = location_item
        self.flaw.orientation = flaw_orientation
        component_name = histograms.columns[component_index]
        print(
            "            ..... for component flaw location: {1}, flaw orientation: {2} ..."
            .format(component_name, location_item, flaw_orientation))
        midpoints = self._histogram_bin_midpoints(histograms)
        self.demand_basis = _validate_histogram_demand(
            histograms, component_index, f_o_s,
            self.cfg.default['settings']['service_life']['solution_step'],
            'service_life.solution_step')
        solution_end_life = max(_service_lives(self.cfg.default['settings']))
        for c in c_values:
            self.flaw.dimensions['c'] = c
            df_temp = self.approximate_flaw_growth_df[
                (self.approximate_flaw_growth_df.component == component_name) &
                (self.approximate_flaw_growth_df.flaw_location == location_item)
                & (self.approximate_flaw_growth_df.flaw_orientation
                   == flaw_orientation) &
                (self.approximate_flaw_growth_df.initial_flaw_length
                 == self.flaw.dimensions['c'])].copy()
            self.flaw.dimensions['a'] = _growth_seed_depth(
                df_temp.initial_flaw_depth, c)
            service_life = 0
            solution_step = self.cfg.default['settings']['service_life'][
                'solution_step']
            life_nsteps = int((solution_end_life * 4) / solution_step)
            self.get_flaw_fad_properties()
            self.get_K_r_allowable()
            # The detailed solution may differ from the approximate seed basis.
            if not (math.isfinite(self.K_r) and math.isfinite(self.K_r_allowable)):
                raise FlawApplicabilityError("Detailed seed has a non-finite FAD comparison")
            if _fad_row_fails(self.K_r, self.K_r_allowable):
                raise FlawApplicabilityError(
                    f"Detailed seed fails the FAD at year zero: "
                    f"K_r={self.K_r}, K_r_allowable={self.K_r_allowable}")
            self.flaw_growth_for_single_flaw_location_df.loc[len(
                self.flaw_growth_for_single_flaw_location_df)] = [
                    histograms.columns[component_index], service_life,
                    self.flaw.geometry, self.flaw.orientation,
                    self.flaw.location, self.flaw.theta,
                    self.flaw.dimensions['a'], self.flaw.dimensions['c'],
                    self.K_r, self.L_r, self.K_r_allowable
                ]

            for life_index in range(0, life_nsteps):
                if service_life >= 2 * solution_end_life:
                    solution_step = 4 * self.cfg.default['settings'][
                        'service_life']['solution_step']
                elif service_life >= solution_end_life:
                    solution_step = 2 * self.cfg.default['settings'][
                        'service_life']['solution_step']
                else:
                    solution_step = self.cfg.default['settings'][
                        'service_life']['solution_step']

                service_life = service_life + solution_step
                try:
                    self._grow_and_assess(
                        histograms[component_name], midpoints, solution_step, f_o_s,
                        bin_unit_per_mpa, bending_factor)
                except _WallReached:
                    break

                if not (math.isfinite(self.K_r) and
                        math.isfinite(self.K_r_allowable)):
                    # NaN >= x is False, so a NaN K_r used to be saved as a
                    # grown flaw (#3279 A76).
                    raise ValueError(
                        "FAD comparison not evaluated after {} years of "
                        "growth: non-finite K_r={} or K_r_allowable={}".format(
                            service_life, self.K_r, self.K_r_allowable))
                if self.K_r_allowable == 0 or self.K_r >= self.K_r_allowable:
                    break
                else:
                    self.flaw_growth_for_single_flaw_location_df.loc[len(
                        self.flaw_growth_for_single_flaw_location_df)] = [
                            histograms.columns[component_index], service_life,
                            self.flaw.geometry, self.flaw.orientation,
                            self.flaw.location, self.flaw.theta,
                            self.flaw.dimensions['a'],
                            self.flaw.dimensions['c'], self.K_r, self.L_r,
                            self.K_r_allowable
                        ]

        print(
            "            ..... for component flaw location: {1}, flaw orientation: {2} ... COMPLETE"
            .format(component_name, location_item, flaw_orientation))
        return self.flaw_growth_for_single_flaw_location_df

    def _histogram_bin_midpoints(self, histograms, warn=False):
        """Return the stress-range midpoint of every histogram row (#4428).

        The combined fatigue sheet holds bin starts only, so the top row needs
        an upper edge. ``loading.histograms.from_xlsx[0].bins_upper_edge``
        declares it (the writer's ``histogram.<source>.range[1]``). Without it,
        uniform bins take the last start plus one step. The writer builds
        starts with ``range(range[0], range[1], step)``, so its true upper edge
        is at most that value and the inferred top midpoint is never lower.

        Bin starts must be finite, nonnegative and strictly increasing. ``warn=True`` logs
        the inferred edge once per instance; the per-location solvers, which
        also run in Pool workers, call this silently (#4349).
        """
        try:
            starts = non_negative_values(
                'Histogram bin starts', histograms['bins'].to_numpy()).tolist()
        except TypeError as exc:
            raise ValueError("Histogram bin starts must be numbers") from exc
        if not starts:
            raise ValueError("Histogram has no bins")
        steps = np.diff(starts)
        if (steps <= 0).any():
            raise ValueError(
                f"Histogram bin starts must be strictly increasing, got {starts}")
        histogram_cfg = self.cfg.loading['histograms']['from_xlsx'][0]
        upper = histogram_cfg.get('bins_upper_edge')
        if upper is None:
            if len(starts) == 1:
                raise ValueError(
                    "A single histogram bin has no width; declare "
                    "loading.histograms.from_xlsx[0].bins_upper_edge")
            if not np.allclose(steps, steps[0], rtol=0,
                               atol=1e-9 * abs(steps[0])):
                raise ValueError(
                    "Histogram bins are not uniform; declare "
                    "loading.histograms.from_xlsx[0].bins_upper_edge")
            upper = starts[-1] + steps[0]
            if warn and not getattr(self, '_bins_upper_edge_warned', False):
                self._bins_upper_edge_warned = True
                logging.warning(
                    "bins_upper_edge not declared; top histogram bin closed at "
                    "%s (last start plus one uniform step)", upper)
        elif (isinstance(upper, bool) or not isinstance(upper, (int, float))
              or not math.isfinite(upper) or upper <= starts[-1]):
            raise ValueError(
                f"bins_upper_edge must be a finite number above the last bin "
                f"start {starts[-1]}, got {upper!r}")
        edges = [*starts, float(upper)]
        return [(edges[i] + edges[i + 1]) / 2 for i in range(len(starts))]

    def _histogram_bin_unit_per_mpa(self):
        """Divisor from histogram bin values to MPa: 1000 for kPa bins (#4349).

        A ``stress_unit`` declared on loading.histograms.from_xlsx[0] other
        than kPa raises here instead of being read as kPa. Each flaw-growth
        run calls this once, at its start, before any growth step.
        """
        from digitalmodel.common.histogram_stress_unit import (
            bin_unit_per_mpa,
            stress_unit_of,
        )

        where = "loading.histograms.from_xlsx[0]"
        block = self.cfg.loading['histograms']['from_xlsx'][0]
        return bin_unit_per_mpa(stress_unit_of(block, where), where)

    def get_flaw_growth_from_one_cycle(self):
        self.get_flaw_fad_properties()
        curve = self.cfg.paris_curve
        transition = positive('transfer_delta_K', curve['transfer_delta_K'])
        branch = '1' if self.delta_K_I <= transition else '2'
        A = positive('A_' + branch, curve['A_' + branch])
        m = positive('m_' + branch, curve['m_' + branch])
        self.delta_a_per_cycle_stress = A * non_negative('delta_K_I', self.delta_K_I)**m

        logging.info(
            "crack size_growth_ per cycle for stress range {0}  MPa is : {1} mm"
            .format(self.delta_P_b, self.delta_a_per_cycle_stress))

    def get_initial_allowable_flaw_for_life(self, histograms):
        self.initial_allowable_flaw_df = self.flaw_growth_df.iloc[:0].copy()
        lives = _service_lives(self.cfg.default['settings'])

        for _, component_name in _histogram_components(self.cfg, histograms):
            for location_item in self.cfg.default['settings']['location_array']:
                for orientation_item in self.cfg.default['settings'][
                        'orientation_array']:
                    c_array = self.flaw_growth_df.final_flaw_length.unique()
                    for flaw_length in c_array:
                        df_temp = self.flaw_growth_df[
                            (self.flaw_growth_df.component == component_name) &
                            (self.flaw_growth_df.flaw_location == location_item)
                            & (self.flaw_growth_df.flaw_orientation
                               == orientation_item) &
                            (self.flaw_growth_df.final_flaw_length
                             == flaw_length)]
                        end = df_temp.service_life.max()
                        for service_life in lives:
                            if within_limit(service_life, end):
                                df_temp_service_life = df_temp[
                                    within_limit_each(df_temp.service_life + service_life, end)
                                ].tail(1).copy()
                                df_temp_service_life.service_life = service_life
                                self.initial_allowable_flaw_df = pd.concat(
                                    [
                                        self.initial_allowable_flaw_df,
                                        df_temp_service_life
                                    ],
                                    sort=True)

    def get_approximate_flaw_growth_solution_for_single_flaw_location(
            self, *args):
        self.approximate_allowable_initial_flaw_analysis_single_flaw_location_df = \
            self._sweep_flaw_lengths(
                'approximate_flaw_growth',
                self._approximate_flaw_growth_for_flaw_lengths, *args)
        return self.approximate_allowable_initial_flaw_analysis_single_flaw_location_df

    def _approximate_flaw_growth_for_flaw_lengths(
            self, bending_factor, component_index, f_o_s, histograms,
            location_item, service_life, flaw_orientation, c_values,
            bin_unit_per_mpa):
        self.approximate_allowable_initial_flaw_analysis_single_flaw_location_df = pd.DataFrame(
            columns=self.cfg.default['settings']
            ['approximate_initial_flaw_properties_columns'])

        component_name = histograms.columns[component_index]
        self.flaw.location = location_item
        self.flaw.orientation = flaw_orientation
        print(
            "            ..... for component flaw location: {1}, flaw orientation: {2} ..."
            .format(component_name, location_item, flaw_orientation))
        # Domain: bending_factor finite and nonnegative; f_o_s, service_life
        # and each c finite and positive; histogram counts finite and
        # nonnegative. The depth sweep of each c stops at its first FAD
        # failure (#8721 after-merge read).
        non_negative('bending_factor', bending_factor)
        c_values = [_flaw_length(c) for c in c_values]
        a_nsteps, a_start, a_step = _depth_grid(self.cfg.default['settings'])
        midpoints = self._histogram_bin_midpoints(histograms)
        self.demand_basis = _validate_histogram_demand(
            histograms, component_index, f_o_s, service_life, 'service life')
        for c in c_values:
            self.approximate_flaw_growth_for_single_flaw_location_and_length_df = pd.DataFrame(
                columns=self.cfg.default['settings']
                ['approximate_initial_flaw_properties_columns'])
            self.flaw.dimensions['c'] = c
            for a_index in range(0, a_nsteps):
                a = a_start + a_index * a_step
                self.flaw.dimensions['a'] = a
                try:
                    self._grow_and_assess(
                        histograms[component_name], midpoints, service_life, f_o_s,
                        bin_unit_per_mpa, bending_factor)
                except _WallReached:
                    if a_index == 0:
                        raise
                    break
                self.approximate_flaw_growth_for_single_flaw_location_and_length_df.loc[
                    len(self.
                        approximate_flaw_growth_for_single_flaw_location_and_length_df
                       )] = [
                           histograms.columns[component_index], service_life,
                           self.flaw.geometry, self.flaw.orientation,
                           self.flaw.location, self.flaw.theta, a, c,
                           self.flaw.dimensions['a'], self.flaw.dimensions['c'],
                           self.K_r, self.L_r, self.K_r_allowable
                       ]
                # A deeper initial flaw can give a negative range or leave
                # the code limits; that used to abort after the governing
                # failure was already known.
                if _fad_row_fails(self.K_r, self.K_r_allowable):
                    break

            # Same selection as the unstable-limit sweep (#3279 A76): no
            # wrap to the deepest row, no unchecked or NaN row, no swallowed
            # IndexError.
            last_passing, _ = _last_passing_fad_row(
                self.approximate_flaw_growth_for_single_flaw_location_and_length_df,
                'initial_flaw_depth')

            if self.cfg.default['settings']['save_detailed_results']:
                self.approximate_flaw_growth_for_single_flaw_location_and_length_df.to_csv(
                    'results/len_{}.csv'.format(c))

            self.approximate_allowable_initial_flaw_analysis_single_flaw_location_df.loc[
                len(self.approximate_allowable_initial_flaw_analysis_single_flaw_location_df)] = \
                self.approximate_flaw_growth_for_single_flaw_location_and_length_df.iloc[last_passing]

        print(
            "            ..... for component flaw location: {1}, flaw orientation: {2} ... COMPLETE"
            .format(component_name, location_item, flaw_orientation))
        return self.approximate_allowable_initial_flaw_analysis_single_flaw_location_df
