"""Read the public example output against independent reference-rig statics."""

import csv
import math
import os
from pathlib import Path
import subprocess
import sys


ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "examples/domains/geotechnical/jackup_storm_heading_sweep.py"
FIXTURE = ROOT / "examples/data/jackup_failure_sequence/storm-heading-sweep.csv"


def test_reference_storm_sweep(tmp_path):
    output = tmp_path / "storm-heading-sweep.csv"
    env = os.environ.copy()
    env["PYTHONPATH"] = os.pathsep.join((str(ROOT / "src"), env.get("PYTHONPATH", "")))
    run = subprocess.run(
        [sys.executable, "-B", str(EXAMPLE), str(output)],
        cwd=tmp_path, env=env, check=True, capture_output=True, text=True,
        creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0),
    )
    headline = run.stdout.splitlines()
    assert "Elevated storm at 0 deg, intact thresholds (load factor limit 8.000)" in headline
    for threshold in ("spudcan_punch_through: 0.959", "chord_buckling: 1.567",
                      "leg_hull_holding: 3.979", "overturning: 4.152",
                      "leg_penetration: Not reached", "hull_swell: n/a"):
        assert threshold in headline

    actual = output.read_text(encoding="utf-8")
    assert actual == FIXTURE.read_text(encoding="utf-8")
    rows = list(csv.DictReader(actual.splitlines()))
    assert [int(r["heading_deg"]) for r in rows] == list(range(0, 360, 30))

    # Nominal resultants in MN and MN m. For the 20 m radius tripod the
    # change in each reaction is M cos(heading - leg angle) / 30 m.
    peak, gravity, dry_moment = 17.541397, 12.0, 173.390782
    dry_horizontal, wet_horizontal = 2.957293, 3.167416
    wet_moment, swell = 164.830173, 4.524862
    wet_weight = 36.0 - 1.025 * 9.81 * 2200 / 1000
    chord_yield = math.pi / 4 * (0.6**2 - 0.55**2) * 355
    for row in rows:
        heading = int(row["heading_deg"])
        directions = [math.cos(math.radians(heading - leg)) for leg in (0, 120, 240)]
        gain = max(directions) * dry_moment / 30
        punch = (peak - gravity) / gain
        chord = (chord_yield - gravity / 3) / (gain / 3 + 2 * dry_horizontal * 70 / 72)
        # Upward swell unloads the legs and reduces the available friction.
        overturn = (wet_weight / 3) / (swell / 3 - min(directions) * wet_moment / 30)
        sliding = 0.25 * wet_weight / (wet_horizontal + 0.25 * swell)
        assert row["elevated_punch_factor"] == f"{punch:.3f}"
        assert row["elevated_chord_factor"] == f"{chord:.3f}"
        assert row["elevated_mode"] == ("Punch-through" if punch < chord else "Chord yield")
        assert row["elevated_factor"] == f"{min(punch, chord):.3f}"
        assert row["in_water_mode"] == ("Overturning" if overturn < sliding else "Sliding")
        assert row["in_water_factor"] == f"{min(overturn, sliding):.3f}"
