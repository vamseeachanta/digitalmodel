# OCIMF Raw — digitised wind-coefficient curves (provenance notes)

All 13 CSV files in this folder are digitised curves (heading in degrees,
dimensionless coefficient). The originating document, edition, figure and
digitisation method are not recorded. Repository history before 2026-11-22 is
archived outside this checkout. No code in the repository reads these files.
Each file therefore opens with a `# SOURCE STATUS: UNSOURCED` comment header
(digitalmodel#4650). The header also gives the quantity, a probable parent
figure and any known defect.

The probable parent figures are inferred from file names, curve shape and the
comparison below. None is verified against the publication. The publications
are licensed. Their text and figures are not reproduced here. See
`docs/data/OCIMF_CORPUS_README.md` for where the licensed corpus is kept.

## Reading the files

The data rows have no column-header row. Skip the leading `#` lines:
`numpy.loadtxt(path, delimiter=",", comments="#")` or
`pandas.read_csv(path, comment="#", header=None, names=["heading_deg", "coefficient"])`.

For the synthetic table, both `OCIMFDatabase` loaders support uncompressed
text paths. Their `read_coefficient_csv()` helpers also accept text streams.
Binary handles and compressed paths are not supported.

## Per-file status

| File | Quantity (from name and curve) | Status | Probable parent (not verified) |
|---|---|---|---|
| `LateralWindBall.csv` | Tanker Cyw, ballast | UNSOURCED | OCIMF 1994 VLCC tanker wind figures or their MEG reproduction |
| `LateralWindLoaded.csv` | Tanker Cyw, loaded | UNSOURCED | as above |
| `Long_lWiConvLoad.csv` | Tanker Cxw, conventional bow, loaded | UNSOURCED | as above |
| `Long_lWindConvBowBal.csv` | Tanker Cxw, conventional bow, ballast | UNSOURCED | as above |
| `Long_lWindCylBow.csv` | Tanker Cxw, cylindrical bow, condition not stated | UNSOURCED | as above |
| `WindYawBal.csv` | Tanker Cxyw, ballast | UNSOURCED | as above |
| `WindYawLoaded.csv` | Tanker Cxyw, loaded | UNSOURCED | as above |
| `LNGC-Long_lWindPris.csv` | Gas carrier Cxw, prismatic tanks | UNSOURCED | MEG3 (2008) Annex A Fig. A17 |
| `LNGC-LONG_LWINDSPHER.csv` | Gas carrier Cxw, spherical tanks | UNSOURCED | MEG3 (2008) Annex A Fig. A17 |
| `LNGC-LATWINDPRIS.csv` | Gas carrier Cyw, prismatic tanks | UNSOURCED; heading axis defective | MEG3 (2008) Annex A Fig. A18 |
| `LNGC-LATWINDSPHER.csv` | Gas carrier Cyw, spherical tanks | UNSOURCED; heading axis defective | MEG3 (2008) Annex A Fig. A18 |
| `LNGC-WINDWAYPRISM.csv` | Gas carrier Cxyw, prismatic tanks | UNSOURCED | MEG3 (2008) Annex A Fig. A19 |
| `LNGC-WINDYAWSPHER.csv` | Gas carrier Cxyw, spherical tanks | UNSOURCED | MEG3 (2008) Annex A Fig. A19 |

Table 1: Status of each file. Cxw is the longitudinal wind force coefficient,
Cyw the lateral wind force coefficient and Cxyw the wind yaw moment
coefficient. Signs are as digitised; tanker Cyw is positive and LNGC Cyw is
negative.

## Comparison with the explorer's A17–A19 digitisation

`docs/domains/charts/phase2/ocimf/ocimf_coefficient_explorer.html` carries a
separate digitisation of the MEG3 gas-carrier wind figures A17–A19. It was
built from the off-repo `OCIMF Coef.xlsx` by
`scripts/python/digitalmodel/ocimf/build_coefficient_explorer.py`. Each LNGC
file was linearly interpolated to the explorer's 10° stations inside its own
heading range.

| File | Figure | Max abs. difference | Note |
|---|---|---|---|
| `LNGC-WINDWAYPRISM.csv` | A19 prismatic | 0.025 | same curve within digitising scatter |
| `LNGC-WINDYAWSPHER.csv` | A19 spherical | 0.013 | same curve within digitising scatter |
| `LNGC-Long_lWindPris.csv` | A17 prismatic | 0.083 | same shape; offsets of 0.06–0.08 at 50° and 140–170° |
| `LNGC-LONG_LWINDSPHER.csv` | A17 spherical | 0.104 | same shape; offset largest at 50–60° and 150–170° |
| `LNGC-LATWINDPRIS.csv` | A18 prismatic | 0.885 as stored; RMS 0.005 after remap | heading ≈ 1.895 × stored − 160.5 |
| `LNGC-LATWINDSPHER.csv` | A18 spherical | 1.040 as stored; RMS 0.007 after remap | heading ≈ 1.896 × stored − 161.0 |

Table 2: LNGC files compared against the explorer digitisation. The remap is a
least-squares linear fit of the stored heading to the A18 curve.

The two LNGC lateral files store headings from 85° to 180°. Their values trace
the whole 0–180° A18 curve, with the peak near a stored 130°. The heading
column of these two files is therefore mis-calibrated. The stored angles are
not true headings. The data were not altered. The remap above is a fitted
diagnostic, not a correction.

The explorer is itself a digitisation. Agreement with it supports the
probable-parent attribution. It does not establish the source. Establishing
the source requires the digitisation record or a check against the licensed
figures.

The seven tanker files cannot be compared in the same way. The ecosystem has
no digitisation of the OCIMF tanker wind figures (see
`docs/data/OCIMF_CORPUS_README.md`, "Coverage gaps").

## Other observations

- `Long_lWindCylBow.csv` and `Long_lWindConvBowBal.csv` share their end
  value at 180° and their maximum. The cylindrical-bow file is
  therefore probably the ballast condition. This is not established.
- `WINDWAY` in `LNGC-WINDWAYPRISM.csv` is read as `WINDYAW`. The values are
  yaw-moment magnitudes, and the file matches A19.
- The regression test is
  `tests/marine_ops/marine_engineering/environmental_loading/test_ocimf_data_provenance.py`.
  It requires every CSV in this folder, and the synthetic
  `temp_ocimf_db.csv`, to carry a SYNTHETIC or UNSOURCED label. Citation-only
  headers are not accepted until a source is verified.
