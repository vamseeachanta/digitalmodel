"""Single-case instability diagnostic: keep the evidence a failed campaign run discards.

The campaign run path raises on an unstable state before anything is saved. This tool runs one
prepared model outside that path. Whatever happens, it retains what can be captured:
- the (partial) simulation;
- the final state and simulation time;
- solver warnings;
- line-end effective-tension histories up to the stop;
- model-view images at the stop.

Each capture stage is independent and a failure is recorded, not propagated, so
``diagnostic.json`` is always written. The outputs feed a physical-realism review. Nothing here
is a finding, and engineering acceptance remains NOT EVALUATED.
"""
from __future__ import annotations

import argparse
from hashlib import sha256
import json
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import non_negative, positive

# Orcina, OrcaFlex online help (unversioned, accessed 2026-10-19), General data: Implicit integration: the
# constant time step is read only by the implicit time-domain method with "Use variable time step" off (#2132).
IMPLICIT = 'Implicit time domain'
VIEWS = {'elevation': (0, 0), 'plan': (0, 90), 'perspective': (315, 30)}


def _state(model):
    from digitalmodel.solvers.orcaflex.run_state import state_name
    return state_name(model)


def _pin(cpus):
    import psutil
    process = psutil.Process()
    process.cpu_affinity(list(cpus))
    observed = process.cpu_affinity()
    if set(observed) != set(cpus):
        raise RuntimeError('Requested CPU affinity was not applied')
    return observed


def _outcome(state, stop, end):
    if state == 'SimulationStoppedUnstable':
        return 'unstable'
    if state == 'SimulationStopped' and stop is not None and end is not None and stop >= end - 1e-6:
        return 'completed'
    if state is None:
        return 'unknown'
    return 'incomplete'


def _stage(record, name, action):
    try:
        return action()
    except Exception as error:  # evidence capture is best effort; the manifest records every gap
        record['stage_errors'][name] = f'{type(error).__name__}: {error}'
        return None


def _views(api, model, out, view_size):
    saved, errors = {}, {}
    png = getattr(getattr(api, 'BitmapFileFormat', None), 'PNG', None)
    for name, (azimuth, elevation) in VIEWS.items():
        path = out / f'view-{name}.png'
        try:
            vp = model.defaultViewParameters
            vp.ViewSize, vp.Width, vp.Height = view_size, 1280, 960
            vp.ViewAzimuth, vp.ViewElevation = azimuth, elevation
            if png is None:
                raise RuntimeError('PNG bitmap format not available in this API')
            vp.FileFormat = png
            model.SaveModelView(str(path), vp)
            saved[name] = path.name
        except Exception as error:
            errors[name] = f'{type(error).__name__}: {error}'
    return saved, errors


def _active_step(general):
    """The constant step the solver reads, or None when the selected mode ignores it."""
    if general.DynamicsSolutionMethod == IMPLICIT and general.ImplicitUseVariableTimeStep in ('No', False):
        return float(general.ImplicitConstantTimeStep)
    return None


def _cpus(cpus):
    if not cpus:
        raise ValueError('Explicit CPU set required')
    for cpu in cpus:
        if not isinstance(cpu, (int, np.integer)) or isinstance(cpu, bool):
            raise TypeError(f'CPU IDs must be integers, got {cpu!r}')
        non_negative('CPU ID', cpu)
    return [int(cpu) for cpu in cpus]


def _period(api, model, stop):
    """Whole-simulation periods are rejected on incomplete runs; read from build-up start to the stop."""
    stages = list(model.general.StageDuration)
    if stop is None or not stages:
        return api.pnWholeSimulation
    return api.SpecifiedPeriod(-float(stages[0]), float(stop))


def _line_ends(api, model, out, record, period=None):
    period = api.pnWholeSimulation if period is None else period
    times = np.asarray(model.SampleTimes(period), dtype=float)
    arrays, summary = {'time': times}, {}
    for obj in model.objects:
        if getattr(obj, 'typeName', None) != 'Line':
            continue
        for label, extra in (('End A', api.oeEndA), ('End B', api.oeEndB)):
            key = f'{obj.name}|{label}'
            try:
                values = np.asarray(obj.TimeHistory('Effective tension', period, objectExtra=extra), dtype=float)
                if not len(values) or len(values) != len(times):
                    raise ValueError(f'history has {len(values)} samples for {len(times)} sample times')
            except Exception as error:
                record['stage_errors'][f'history {key}'] = f'{type(error).__name__}: {error}'
                continue
            arrays[key] = values
            peak = int(np.argmax(values))
            summary.setdefault(obj.name, {})[label] = dict(
                maximum=float(values[peak]), time_of_maximum_s=float(times[peak]),
                minimum=float(values.min()), final=float(values[-1]), samples=len(values))
    np.savez_compressed(out / 'line_end_tension.npz', **arrays)
    return summary


def run_case(model_path, output_dir, *, cpus, api=None, time_step=None, view_size=60.0):
    """Run one prepared model on the given CPUs and retain its evidence in diagnostic.json.

    ``time_step`` (s, real, finite, positive) overrides the implicit constant step: the variable step is
    switched off before the step is written. A model whose method is not implicit time domain does not
    read that step, so the override is refused. ``view_size`` is real, finite and positive; ``cpus`` are
    non-negative integers. ``time_step_s`` records the constant step only where the solver reads it.
    """
    model_path, out = Path(model_path).resolve(), Path(output_dir).resolve()
    if out.exists():
        raise FileExistsError('Diagnostic output must be new')
    if time_step is not None:
        time_step = positive('time_step', time_step)
    view_size = positive('view_size', view_size)
    cpus = _cpus(cpus)
    observed = _pin(cpus)
    if api is None:
        import OrcFxAPI as api  # noqa: N813 - licensed solver, imported only for a real run
    model_sha = sha256(model_path.read_bytes()).hexdigest()
    out.mkdir(parents=True)
    record = dict(schema_version=1, model=str(model_path), model_sha256=model_sha, cpu_affinity=list(observed),
                  engineering_acceptance='NOT EVALUATED', stage_errors={},
                  purpose='Evidence for a physical-realism review; not a finding.')
    try:
        try:
            model = api.Model(threadCount=1)
            model.LoadData(str(model_path))
            if time_step is not None:
                method = model.general.DynamicsSolutionMethod
                if method != IMPLICIT:
                    raise ValueError(f'time_step would have no effect under DynamicsSolutionMethod {method!r}')
                model.general.ImplicitUseVariableTimeStep = 'No'
                model.general.ImplicitConstantTimeStep = time_step
        except Exception as error:
            record['stage_errors']['setup'] = f'{type(error).__name__}: {error}'
            raise
        record['dynamics_solution_method'] = _stage(record, 'method', lambda: model.general.DynamicsSolutionMethod)
        record['implicit_variable_time_step'] = _stage(
            record, 'step_mode', lambda: model.general.ImplicitUseVariableTimeStep)
        record['time_step_s'] = _stage(record, 'time_step', lambda: _active_step(model.general))
        stages = _stage(record, 'stage_duration', lambda: list(model.general.StageDuration)) or []
        record['end_time_s'] = float(sum(stages[1:])) if len(stages) > 1 else None
        _stage(record, 'run', model.RunSimulation)
        record['state'] = _stage(record, 'state', lambda: _state(model))
        record['stop_time_s'] = _stage(record, 'stop_time', lambda: float(model.simulationTimeStatus.CurrentTime))
        record['outcome'] = _outcome(record['state'], record['stop_time_s'], record['end_time_s'])
        record['warnings'] = _stage(record, 'warnings', lambda: list(model.warnings)) or []
        name = 'complete.sim' if record['outcome'] == 'completed' else f"{record['outcome']}.sim"
        if _stage(record, 'save_simulation', lambda: model.SaveSimulation(str(out / name))) is None \
                and 'save_simulation' not in record['stage_errors']:
            record['simulation'] = name
        views = _stage(record, 'views', lambda: _views(api, model, out, view_size)) or ({}, {})
        record['views'], record['view_errors'] = views
        period = None if record['outcome'] == 'completed' else _stage(
            record, 'period', lambda: _period(api, model, record['stop_time_s']))
        record['line_ends'] = _stage(record, 'line_ends', lambda: _line_ends(api, model, out, record, period)) or {}
    finally:
        try:
            if sha256(model_path.read_bytes()).hexdigest() != model_sha:
                record['stage_errors']['model_integrity'] = 'Model file changed during the diagnostic'
        except Exception as error:
            record['stage_errors']['model_integrity'] = f'{type(error).__name__}: {error}'
        (out / 'diagnostic.json').write_text(json.dumps(record, indent=2), encoding='utf-8')
    return record


def extract_histories(simulation, output_dir, *, cpus, api=None):
    """Read line-end tension histories from an existing (possibly partial) simulation file."""
    simulation, out = Path(simulation).resolve(), Path(output_dir).resolve()
    if out.exists():
        raise FileExistsError('Extraction output must be new')
    cpus = _cpus(cpus)
    observed = _pin(cpus)
    if api is None:
        import OrcFxAPI as api  # noqa: N813
    digest = sha256(simulation.read_bytes()).hexdigest()
    out.mkdir(parents=True)
    record = dict(schema_version=1, source_simulation=str(simulation), source_simulation_sha256=digest,
                  cpu_affinity=list(observed), stage_errors={}, engineering_acceptance='NOT EVALUATED')
    try:
        try:
            model = api.Model(threadCount=1)
            model.LoadSimulation(str(simulation))
        except Exception as error:
            record['stage_errors']['setup'] = f'{type(error).__name__}: {error}'
            raise
        record['state'] = _stage(record, 'state', lambda: _state(model))
        record['stop_time_s'] = _stage(record, 'stop_time', lambda: float(model.simulationTimeStatus.CurrentTime))
        period = _stage(record, 'period', lambda: _period(api, model, record['stop_time_s']))
        record['line_ends'] = _stage(record, 'line_ends', lambda: _line_ends(api, model, out, record, period)) or {}
    finally:
        (out / 'histories.json').write_text(json.dumps(record, indent=2), encoding='utf-8')
    return record


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--model', required=True, type=Path)
    parser.add_argument('--output', required=True, type=Path, help='Parent directory; one subdirectory per run')
    parser.add_argument('--cpus', required=True, help='Explicit comma-separated CPU IDs, e.g. 60')
    parser.add_argument('--time-step', type=float, action='append',
                        help='Override; repeat for several runs. Omit to run the model unchanged.')
    args = parser.parse_args()
    cpus = [int(c) for c in args.cpus.split(',')]
    for step in args.time_step or [None]:
        name = 'as-prepared' if step is None else f'dt-{step:g}'
        record = run_case(args.model, args.output / name, cpus=cpus, time_step=step)
        print(json.dumps({k: record.get(k) for k in ('time_step_s', 'state', 'outcome', 'stop_time_s', 'views', 'stage_errors')}))


if __name__ == '__main__':
    main()
