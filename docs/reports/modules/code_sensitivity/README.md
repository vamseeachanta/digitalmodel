# Code sensitivity module report

The [module report](index.html) reviews the entry point and the comparison
rules of `src/digitalmodel/code_sensitivity` and works eleven comparisons by hand: the towline (three
class rules at a 60 t bollard pull and a 150 t line, one verdict that changes),
the splash-zone corrosion allowance (NORSOK M-001 and the DNV-OS-J101 rate
bounds for a 25-year structure and an 8 mm allowance) and a tubular column
(API RP 2A-WSD 3.2.2 and EN 1993-1-1 6.3.1.2 for a 610 x 20.000 mm tube at
20 m and 4500 kN, one verdict that changes), and a lift-point member in tension
(DNVGL-ST-N001, DNV 2.7-3 and API RP 2A-WSD for a 40 t offshore lift on a
4000 mm2 net section, one verdict that changes), and the fender energy a berth
needs (six berthing methods for a 50,000 t bulk carrier and a 700 kNm fender,
one verdict that changes), and the Morison base shear on a vertical cylinder
(DNV-RP-C205, API RP 2A-WSD and ISO 19902 for a 1.5 m cylinder in 40 m with a
5 m, 9 s wave and 0.6 m/s current; spread 1.6185), and the net bracelet anode
mass on a coated pipeline (DNV-RP-F103 2010 and 2019 for a 10 km, 323.9 mm line
at 60 degC and 180 kg provided, one verdict that changes; spread 1.25), and an
unstiffened plate in compression (DNV-RP-C201 and the Classification Note 30.1
method for an 800 x 15.000 mm plate at 200 MPa, one verdict that changes; spread
1.1460), and the free-span VIV onset (DNV-RP-F105 and DNV-RP-C205 for a 25 m
323.9 mm span in 0.6 m/s current; in line both fail, cross flow both pass; spreads
1.1 and 1.2, the onset safety factors. F8 is fixed), and the corroded pipe allowable
pressure (original and modified B31G and DNV-RP-F101 Part B for a 508 x 12.700 mm
pipe with a defect at d/t 0.4; spread 1.0315; at MAOP 11.4 MPa only the DNV row
fails), and the mooring line tension fatigue (API RP 2SK and DNV-OS-E301 2008/2009
for one 76 mm stud-link chain at a 100 kN range, 2e7 cycles; API 0.608 passes, DNV
1.116 fails; spread 1.8355). The sweeps show how the results and their spread
change with pull, design life, effective length, gross mass, water depth, fluid temperature and plate thickness.
Section 8 covers wind and pipe input checks, comparison fixes and limits.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_code_sensitivity_module_report.py --output-dir docs/reports/modules/code_sensitivity
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_code_sensitivity_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
