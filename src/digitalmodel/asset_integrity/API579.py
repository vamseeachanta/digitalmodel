"""API 579 fitness-for-service assessment entry point."""

from .common.API579_components import API579_components
from .common.run_status import check_record
from .common.run_status import input_digest as _input_digest


def API579(cfg):
    from datetime import datetime
    t_start = datetime.now()

    input_digest = _input_digest(cfg)
    # Outcomes from an earlier execution are never carried into this one.
    cfg['Result'] = {}
    analysis = cfg['default']['Analysis']
    checks = {
        'GML': ('Analysis.GML.Circumference', analysis['GML']['Circumference']),
        'LML': ('Analysis.LML', analysis['LML']),
        'B31G': ('Analysis.B31G', analysis['B31G']),
    }

    api579_components = API579_components(cfg)

    if checks['GML'][1]:
        cfg = api579_components.gml()

    if checks['LML'][1]:
        cfg = api579_components.lml()

    if checks['B31G'][1]:
        cfg = api579_components.b31g()

    check_status = {
        name: check_record(flag, name, enabled, input_digest)
        for name, (flag, enabled) in checks.items()
    }
    cfg.setdefault('Result', {})['API579_check_status'] = check_status

    t_end = datetime.now()
    print("Time taken to process: {0} seconds".format(
        (t_end - t_start).seconds))

    return cfg
