# Riser-joint FFS demonstration

Run from the repository root in an environment with the project dependencies:

```bash
PYTHONPATH=src uv run python -c 'from digitalmodel.engine import engine; engine(inputfile="examples/workflows/riser-joint-ffs/input.yml")'
```

The registered offline workflow reads four SYNTHETIC C-scan grids in place,
plus the GML register and the fixture README. All are written by the seeded
generator `scripts/ffs/generate_synthetic_riser_scans.py`; no value is a field
measurement. It returns start/end
acceptance envelopes, measured-minimum-wall collapse limits, four scan placement
assessments and a life-based roll-up of 26 unique Line A (main tube) joints. The
two scan A grids do not add an inventory joint. No licensed tables are required
at runtime.

Outputs are `results/riser-joint-ffs.html` and `results/riser-joint-ffs.json`.
The HTML is rendered through the FFSReport shell and includes source SHA-256
digests, calculation basis and limitations. The committed [report.html](report.html)
is a generated example readback; regenerate it by copying the output HTML after
the run. JSON paths describe the current run's output location.

[Validation record](../../../docs/domains/asset-integrity/riser-joint-ffs-validation-2026-10-10.md)
defines composition criteria and links the supporting engine anchors. This
demonstration does not establish independent qualification for fleet operation.
Nominal-wall envelopes do not assess C-scan pit morphology; register life is
not a newly calculated fatigue life. Unmeasured stations remain a coverage limit.
