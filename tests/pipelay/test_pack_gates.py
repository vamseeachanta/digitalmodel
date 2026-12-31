"""Executable pack gates assert package outputs, not documentation alone."""
import json
from pathlib import Path

import pytest
import yaml

from digitalmodel.pipelay.workflow import router, run_jlay, run_reel_lay

ROOT = Path(__file__).resolve().parents[2]
PACK = ROOT / 'src/digitalmodel/pipelay/docs/agent-pack.md'


def settings(method):
    source = ROOT / 'examples/workflows' / f'{method}-pipelay/input.yml'
    return yaml.safe_load(source.read_text(encoding='utf-8'))


def test_c01_router_rejects_unsupported_method():
    with pytest.raises(ValueError, match='Unknown pipelay method'):
        router({'pipelay': {'method': 'Tow-Lay'}})


def test_c02_router_rejects_unknown_key(tmp_path):
    cfg = settings('jlay')
    cfg['pipelay']['pipe']['outer_diameter_m'] = 0.508
    cfg['pipelay']['outputs']['directory'] = str(tmp_path)
    with pytest.raises(ValueError, match='outer_diameter_m'):
        router(cfg)
    assert not list(tmp_path.iterdir())


def test_c03_jlay_hand_check():
    result = run_jlay(settings('jlay')['pipelay'])
    assert result['sagbend']['catenary_parameter_m'] == pytest.approx(82.8394, rel=1e-3)
    assert result['sagbend']['sagbend_bending_strain'] == pytest.approx(0.00195438, rel=1e-3)
    assert result['top_tension_kN'] == pytest.approx(2624.872, rel=1e-3)


def test_c04_reel_residual_hand_check():
    cfg = settings('reel-lay')['pipelay']
    result = run_reel_lay(cfg)
    assert result['residual_curvature_1_per_m'] == pytest.approx(0.00614511, rel=1e-3)
    assert result['residual_radius_m'] == pytest.approx(162.7, rel=1e-3)
    assert result['residual_bending_strain'] == pytest.approx(0.000839, rel=1e-3)
    assert result['residual_out_of_straightness_m'] == pytest.approx(0.11061, rel=1e-3)
    cfg['config']['reel_core_radius_m'] = 3.0
    assert run_reel_lay(cfg)['screening_status'] == 'fail'


def test_c05_feasible_tension_trend():
    cfg = settings('jlay')['pipelay']
    low = run_jlay(cfg)
    cfg['config'].update(top_tension_kN=3000.0, tower_angle_deg=9.8362)
    high = run_jlay(cfg)
    assert high['sagbend']['sagbend_bending_strain'] < low['sagbend']['sagbend_bending_strain']
    assert abs(high['sagbend']['tension_closure_relative_error']) <= 0.001


@pytest.mark.parametrize('method, expected', [('jlay', 'J-Lay'), ('reel-lay', 'Reel-Lay')])
def test_c06_summary_matches_router(method, expected, tmp_path):
    cfg = settings(method)
    cfg['pipelay']['outputs']['directory'] = str(tmp_path)
    result = router(cfg)['pipelay']
    summary = json.loads(Path(result['summary_json']).read_text(encoding='utf-8'))
    assert summary['method'] == result['method'] == expected
    assert summary['screening_status'] == result['screening_status'] == 'pass'
    assert 'native_model' not in summary
    assert 'time_history' not in summary


def test_pack_tracking_and_attributed_defaults():
    text = PACK.read_text(encoding='utf-8')
    assert 'issue pending' not in text
    for key in ('config.allowable_sagbend_strain', 'config.allowable_overbend_strain', 'pipe.smys'):
        row = next(line for line in text.splitlines() if line.startswith('|') and f'`{key}`' in line)
        assert 'code default at the cited symbol; no standard allowable asserted' in row
        assert not any(char.isdigit() for char in row.split('|')[4])


HISTORICAL = '### Historical implementation-map inventory'


def _current_pack():
    """Pack text above the historical inventory (pinned to an old revision)."""
    return PACK.read_text(encoding='utf-8').split(HISTORICAL)[0]


LINE_ANCHOR = r'[^\s\[(]+\.(?:py|ya?ml|md)[:#]L\d+'


@pytest.mark.parametrize('text', [
    '`validation.JLAY_DEFAULTS` [src/digitalmodel/pipelay/validation.py:L10]',
    '[validation.py](../validation.py#L12)',
    '[config.yaml:L12]',
    '[defaults.yml#L3]',
    '[notes.md:L40]',
])
def test_line_anchor_pattern_catches_every_locator_form(text):
    import re
    assert re.findall(LINE_ANCHOR, text)


@pytest.mark.parametrize('text', [
    '[reeling-cycle-scope.md](reeling-cycle-scope.md), #5870',
    '`validation.JLAY_DEFAULTS`; `PipelayPipeProperties.smys`',
    '[workflow.py](../workflow.py)',
])
def test_line_anchor_pattern_passes_symbol_and_file_links(text):
    import re
    assert re.findall(LINE_ANCHOR, text) == []


def test_current_pack_cites_symbols_not_line_numbers():
    # #6891 added two import lines to validation.py and left L9/L10 anchors stale;
    # a symbol citation cannot drift when lines move.
    import re
    # Bracket locators, markdown #L links and yaml/md anchors all drift alike.
    stale = re.findall(LINE_ANCHOR, _current_pack())
    assert stale == [], f'line anchors in current pack text: {stale}'


@pytest.mark.parametrize('key, symbol', [
    ('config.allowable_sagbend_strain', 'validation.JLAY_DEFAULTS'),
    ('config.allowable_overbend_strain', 'validation.COMMON_DEFAULTS'),
    ('config.allowable_reeling_strain', 'validation.REEL_DEFAULTS'),
    ('pipe.smys', 'PipelayPipeProperties.smys'),
    ('pipe.youngs_modulus', 'PipelayPipeProperties.youngs_modulus'),
    ('pipe.poissons_ratio', 'PipelayPipeProperties.poissons_ratio'),
])
def test_attributed_default_cites_the_symbol_that_holds_it(key, symbol):
    from digitalmodel.orcaflex.pipelay_analysis import PipelayPipeProperties
    from digitalmodel.pipelay import validation
    row = next(line for line in _current_pack().splitlines()
               if line.startswith('|') and f'`{key}`' in line)
    assert f'`{symbol}`' in row.split('|')[5]
    owner, attr = symbol.split('.')
    field = key.split('.')[1]
    if owner == 'validation':
        assert field in getattr(validation, attr)
    else:
        assert attr == field
        assert PipelayPipeProperties.model_fields[field].default is not None


def test_pack_states_moment_curvature_is_wired_through_cycle_block():
    from digitalmodel.pipelay import moment_curvature, workflow
    assert workflow.TubeSection is moment_curvature.TubeSection
    text = _current_pack()
    assert 'not yet wired into `run_reel_lay`' not in text
    line = next(l for l in text.splitlines() if l.startswith('`moment_curvature.py`'))
    assert '`reeling_cycle`' in line and '`run_reel_lay`' in line
