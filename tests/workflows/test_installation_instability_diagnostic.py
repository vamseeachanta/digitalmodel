"""Single-case instability diagnostic with a fake OrcFxAPI; no licensed solver calls."""
import json
from types import SimpleNamespace as NS

import numpy as np
import pytest

from digitalmodel.workflows import installation_instability_diagnostic as diag

PNG = object()


class General(NS):
    """Records the order of General data writes."""
    def __setattr__(self, name, value):
        self.__dict__.setdefault('writes', []).append(name)
        super().__setattr__(name, value)


class Line(NS):
    def TimeHistory(self, variable, period=None, objectExtra=None):
        self.model.calls.append((self.name, variable, period, objectExtra))
        values = self.model.series[(self.name, objectExtra)]
        return np.asarray(values[:self.model.samples])


class Model:
    def __init__(self, state, stop, raise_run=False):
        self.general = General(DynamicsSolutionMethod='Implicit time domain', ImplicitUseVariableTimeStep='No',
                               ImplicitConstantTimeStep=0.05, StageDuration=[80.0, 600.0])
        self.state_name, self.raise_run = state, raise_run
        self.samples = int(stop / 0.5) + 1
        self.simulationTimeStatus = NS(CurrentTime=stop)
        self.warnings = ('Line Sling2 compression',)
        self.series = {('Sling2', 'A'): list(range(2000)), ('Sling2', 'B'): [5] * 2000,
                       ('Crane', 'A'): [100.0] * 2000, ('Crane', 'B'): []}
        self.objects = [NS(name='Environment', typeName='Environment'),
                        Line(name='Sling2', typeName='Line', model=self),
                        Line(name='Crane', typeName='Line', model=self)]
        self.calls, self.views = [], []
        self.defaultViewParameters = NS(ViewSize=0, Width=0, Height=0, ViewAzimuth=0, ViewElevation=0, FileFormat=None)

    def LoadData(self, path): pass
    def LoadSimulation(self, path): pass
    def RunSimulation(self):
        if self.raise_run: raise RuntimeError('solver error')
    def SaveSimulation(self, path): open(path, 'wb').write(b'sim')
    def SaveModelView(self, path, vp):
        assert vp.FileFormat is PNG and (vp.Width, vp.Height) == (1280, 960)
        self.views.append(vp.ViewAzimuth); open(path, 'wb').write(b'img')
    def SampleTimes(self, period=None): return np.arange(self.samples) * 0.5


@pytest.fixture
def fake(monkeypatch, tmp_path):
    made, kwargs = [], []
    def factory(state='SimulationStoppedUnstable', stop=4.0, raise_run=False, general=None):
        def model(**kw):
            kwargs.append(kw); made.append(Model(state, stop, raise_run))
            vars(made[-1].general).update(general or {}, writes=[])
            return made[-1]
        return NS(Model=model, oeEndA='A', oeEndB='B', pnWholeSimulation='whole', BitmapFileFormat=NS(PNG=PNG),
                  SpecifiedPeriod=lambda start, end: ('period', start, end))
    monkeypatch.setattr(diag, '_state', lambda model: model.state_name)
    monkeypatch.setattr(diag, '_pin', lambda cpus: list(cpus))
    model = tmp_path / 'model.yml'
    model.write_text('General: {}\n')
    return factory, made, kwargs, model


def test_unstable_run_keeps_partial_simulation_views_and_histories(fake, tmp_path):
    factory, made, kwargs, model = fake
    out = tmp_path / 'run'
    record = diag.run_case(model, out, cpus=[60], api=factory(), time_step=0.025)
    assert kwargs == [{'threadCount': 1}] and record['cpu_affinity'] == [60]
    assert made[0].general.ImplicitConstantTimeStep == 0.025 and record['time_step_s'] == 0.025
    assert record['outcome'] == 'unstable' and record['stop_time_s'] == 4.0 and record['end_time_s'] == 600.0
    assert record['simulation'] == 'unstable.sim' and (out / 'unstable.sim').exists()
    assert set(record['views']) == {'elevation', 'plan', 'perspective'}
    sling = record['line_ends']['Sling2']['End A']
    assert sling['maximum'] == 8 and sling['time_of_maximum_s'] == 4.0 and sling['samples'] == 9
    assert ('Sling2', 'Effective tension', ('period', -80.0, 4.0), 'A') in made[0].calls
    assert 'history Crane|End B' in record['stage_errors']
    arrays = np.load(out / 'line_end_tension.npz')
    assert 'Crane|End B' not in arrays and list(arrays['time']) == list(np.arange(9) * 0.5)
    assert json.loads((out / 'diagnostic.json').read_text()) == record


@pytest.mark.parametrize('state,stop,outcome', [('SimulationStopped', 600.0, 'completed'),
                                                ('SimulationStopped', 300.0, 'incomplete'),
                                                (None, 300.0, 'unknown'), ('Reset', 0.0, 'incomplete')])
def test_outcome_distinguishes_completed_incomplete_and_unknown(fake, tmp_path, state, stop, outcome):
    factory, _, _, model = fake
    record = diag.run_case(model, tmp_path / 'r', cpus=[60], api=factory(state, stop))
    assert record['outcome'] == outcome
    assert (tmp_path / 'r' / ('complete.sim' if outcome == 'completed' else f'{outcome}.sim')).exists()


def test_solver_exception_still_writes_manifest_with_available_evidence(fake, tmp_path):
    factory, _, _, model = fake
    record = diag.run_case(model, tmp_path / 'x', cpus=[60], api=factory(raise_run=True))
    assert 'solver error' in record['stage_errors']['run']
    assert json.loads((tmp_path / 'x' / 'diagnostic.json').read_text())['stage_errors']['run']


def test_view_failure_is_recorded_not_fatal(fake, tmp_path, monkeypatch):
    factory, _, _, model = fake
    monkeypatch.setattr(Model, 'SaveModelView', lambda self, p, vp: (_ for _ in ()).throw(RuntimeError('no graphics')))
    record = diag.run_case(model, tmp_path / 'nv', cpus=[60], api=factory())
    assert record['views'] == {} and 'no graphics' in record['view_errors']['elevation']
    assert record['line_ends']['Sling2']


def test_inputs_rejected_before_output(fake, tmp_path):
    factory, _, _, model = fake
    (tmp_path / 'exists').mkdir()
    with pytest.raises(FileExistsError):
        diag.run_case(model, tmp_path / 'exists', cpus=[60], api=factory())
    for step in (0, -1, float('nan')):
        with pytest.raises(ValueError):
            diag.run_case(model, tmp_path / f'bad{step}', cpus=[60], api=factory(), time_step=step)
    with pytest.raises(ValueError):
        diag.run_case(model, tmp_path / 'nocpu', cpus=[], api=factory())
    assert not (tmp_path / 'nocpu').exists()


def test_setup_failure_is_recorded_in_manifest(fake, tmp_path, monkeypatch):
    factory, _, _, model = fake
    monkeypatch.setattr(Model, 'LoadData', lambda self, p: (_ for _ in ()).throw(RuntimeError('licence')))
    with pytest.raises(RuntimeError):
        diag.run_case(model, tmp_path / 's', cpus=[60], api=factory())
    manifest = json.loads((tmp_path / 's' / 'diagnostic.json').read_text())
    assert 'licence' in manifest['stage_errors']['setup']


def test_model_removed_during_run_still_writes_manifest(fake, tmp_path, monkeypatch):
    factory, _, _, model = fake
    def vanish(self): model.unlink()
    monkeypatch.setattr(Model, 'RunSimulation', vanish)
    record = diag.run_case(model, tmp_path / 'g', cpus=[60], api=factory())
    assert 'model_integrity' in record['stage_errors']
    assert (tmp_path / 'g' / 'diagnostic.json').exists()


def test_incomplete_run_uses_period_up_to_stop(fake, tmp_path):
    factory, made, _, model = fake
    api = factory()
    api.SpecifiedPeriod = lambda start, end: ('period', start, end)
    record = diag.run_case(model, tmp_path / 'p', cpus=[60], api=api)
    assert ('Sling2', 'Effective tension', ('period', -80.0, 4.0), 'A') in made[0].calls
    assert 'line_ends' not in record['stage_errors'] and record['line_ends']['Sling2']


def test_extract_histories_from_saved_partial_simulation(fake, tmp_path):
    factory, made, _, _ = fake
    api = factory()
    api.SpecifiedPeriod = lambda start, end: ('period', start, end)
    sim = tmp_path / 'unstable.sim'
    sim.write_bytes(b'sim')
    record = diag.extract_histories(sim, tmp_path / 'hx', cpus=[60], api=api)
    assert record['source_simulation_sha256'] and record['stop_time_s'] == 4.0
    assert (tmp_path / 'hx' / 'line_end_tension.npz').exists()
    assert json.loads((tmp_path / 'hx' / 'histories.json').read_text()) == record


def test_extract_setup_failure_recorded(fake, tmp_path, monkeypatch):
    factory, _, _, _ = fake
    monkeypatch.setattr(Model, 'LoadSimulation', lambda self, p: (_ for _ in ()).throw(RuntimeError('corrupt')))
    sim = tmp_path / 'bad.sim'; sim.write_bytes(b'x')
    with pytest.raises(RuntimeError):
        diag.extract_histories(sim, tmp_path / 'e', cpus=[60], api=factory())
    assert 'corrupt' in json.loads((tmp_path / 'e' / 'histories.json').read_text())['stage_errors']['setup']


# Orcina, OrcaFlex online help (unversioned, accessed 2026-10-19), General data: Implicit integration: the
# constant time step is read only by the implicit time-domain method with "Use variable time step" off (#2132).
IMPLICIT = 'Implicit time domain'


@pytest.mark.parametrize('variable', ['Yes', 'No'])
def test_time_step_override_selects_the_constant_step_mode_first(fake, tmp_path, variable):
    factory, made, _, model = fake
    api = factory(general={'ImplicitUseVariableTimeStep': variable})
    record = diag.run_case(model, tmp_path / variable, cpus=[60], api=api, time_step=15 * 0.002)
    general = made[0].general
    assert general.writes == ['ImplicitUseVariableTimeStep', 'ImplicitConstantTimeStep']
    # 15 x 0.002 = 0.030000000000000002 s, written and recorded unrounded
    assert general.ImplicitConstantTimeStep == record['time_step_s'] == 15 * 0.002
    assert general.ImplicitUseVariableTimeStep == record['implicit_variable_time_step'] == 'No'
    assert not hasattr(general, 'ImplicitVariableMaxTimeStep')


@pytest.mark.parametrize('method', ['Explicit time domain', 'Frequency domain'])
def test_time_step_override_refused_when_the_method_ignores_it(fake, tmp_path, method):
    factory, made, _, model = fake
    with pytest.raises(ValueError, match='no effect'):
        diag.run_case(model, tmp_path / 'm', cpus=[60], api=factory(general={'DynamicsSolutionMethod': method}),
                      time_step=0.025)
    assert made[0].general.writes == [] and made[0].general.ImplicitConstantTimeStep == 0.05
    assert 'no effect' in json.loads((tmp_path / 'm' / 'diagnostic.json').read_text())['stage_errors']['setup']


@pytest.mark.parametrize('variable,method,expected', [('No', IMPLICIT, 0.05), (False, IMPLICIT, 0.05),
                                                      ('Yes', IMPLICIT, None), (True, IMPLICIT, None),
                                                      ('No', 'Explicit time domain', None),
                                                      ('No', 'Frequency domain', None)])
def test_unchanged_model_records_only_an_active_constant_step(fake, tmp_path, variable, method, expected):
    factory, made, _, model = fake
    api = factory(general={'ImplicitUseVariableTimeStep': variable, 'DynamicsSolutionMethod': method})
    record = diag.run_case(model, tmp_path / 'u', cpus=[60], api=api)
    assert record['time_step_s'] == expected and made[0].general.writes == []
    assert record['dynamics_solution_method'] == method and record['implicit_variable_time_step'] == variable


@pytest.mark.parametrize('name,value', [
    ('time_step', True), ('time_step', np.bool_(True)), ('time_step', '0.1'), ('time_step', 0.1j),
    ('time_step', float('inf')), ('time_step', np.ma.masked), ('view_size', 0.0), ('view_size', -1.0),
    ('view_size', float('nan')), ('view_size', True), ('view_size', None), ('view_size', '60'),
    ('cpus', [True]), ('cpus', [-1]), ('cpus', [1.0]), ('cpus', ['1']), ('cpus', [None]), ('cpus', [60, np.nan])])
def test_malformed_inputs_refused_before_output(fake, tmp_path, name, value):
    factory, made, _, model = fake
    kwargs = dict(cpus=[60], time_step=0.025, view_size=60.0)
    kwargs[name] = value
    with pytest.raises((TypeError, ValueError)):
        diag.run_case(model, tmp_path / 'bad', api=factory(), **kwargs)
    assert not (tmp_path / 'bad').exists() and not made


def test_numpy_scalar_inputs_accepted(fake, tmp_path):
    factory, made, _, model = fake
    record = diag.run_case(model, tmp_path / 'np', cpus=[np.int32(0), np.int64(60)], api=factory(),
                           time_step=np.float32(0.025), view_size=np.int32(60))
    assert record['cpu_affinity'] == [0, 60] and record['time_step_s'] == float(np.float32(0.025))
    assert made[0].defaultViewParameters.ViewSize == 60.0
