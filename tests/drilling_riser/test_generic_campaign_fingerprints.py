"""Fast pin: the committed screen basis binds the current calculation sources (#7400).

The campaign, preparation-report and report-builder tests compare the same
fingerprints, but they are slow files the pull-request gate leaves to the
nightly run. This file is quick, so a change to any fingerprinted module
(section.py, stackup.py, ...) fails before merge, not after it.

Rebuild after an intended source change:
    python -m digitalmodel.drilling_riser.generic_campaign --root .
then commit only screens/basis.json if the screen CSV and case table are unchanged.
"""
import json
from pathlib import Path

from digitalmodel.drilling_riser import generic_campaign

ROOT = Path(__file__).resolve().parents[2]
BASIS = ROOT / generic_campaign.DEST / 'screens/basis.json'


def test_basis_fingerprints_match_current_sources():
    basis = json.loads(BASIS.read_text(encoding='utf-8'))
    assert basis['calculation_fingerprints'] == generic_campaign.calculation_fingerprints()


def test_basis_binds_committed_screen_and_case_table():
    basis = json.loads(BASIS.read_text(encoding='utf-8'))
    folder = BASIS.parent.parent
    assert basis['case_table_sha256'] == generic_campaign.digest(folder / 'case-table.yml')
    assert basis['screen_csv_sha256'] == generic_campaign.digest(BASIS.parent / 'column-screen.csv')
