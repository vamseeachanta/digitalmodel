# Open-source SolidWorks and DWG reader pilot (2026-12-19)

**Answer:** both open-source readers work and are kept. LibreDWG turns **87 % of the DWG estate** into usable DXF.
OpenSW converts SolidWorks to STEP **exactly where it converts**, but it reads only **about a quarter of this
estate**, which is mostly SolidWorks 2007/2009. The rest still needs a SolidWorks seat.

Pilot only. No full-estate conversion was run. Everything ran on one Linux workstation, and no files left it.
This summary is de-identified: it gives counts and rates only.

## Tools

| tool | version | licence | how installed |
|---|---|---|---|
| OpenSW (`sldprt`) | git 45b4bc6 (Nov 2026) | AGPL-3.0-only | editable pip install in an isolated conda env |
| LibreDWG | 0.14 | GPL-3.0-or-later | built from the release tarball into a user prefix (conda-forge only has 0.10.1) |
| pythonocc-core / OCCT | 7.9 | LGPL-2.1 | conda-forge |
| ezdxf | 1.4.2 | MIT | conda-forge |

## Pilot A: SolidWorks → STEP (OpenSW)

148 SolidWorks files plus 20 Parasolid files. The core test was 50 part/assembly pairs that also had a STEP exported by SolidWorks itself.

| SolidWorks release | parts converted | assemblies converted |
|---|---|---|
| 2001–2003 | 0 / 5 (no Parasolid partition) | 1 / 1 |
| 2006 | 5 / 5 | – |
| 2007 | 13 / 65 (20 %) | 0 / 14 |
| 2009 | 14 / 34 (41 %) | 0 / 7 |
| 2016–2019 | 12 / 12 | 4 / 4 |
| Parasolid `.x_t` | 15 / 17 (2 timeouts on large GAs) | – |

- **Accuracy:** 7 of the 9 compared parts match the SolidWorks STEP within 1 % on volume, area and bounding box
  (6 of them within 0.02 %). One mismatch is a part edited after its STEP was exported. The other (same bounding box,
  volume 7× lower) is unexplained.
- **Why 2007/2009 fail:** many parts were saved with no body (a ~0.4 kB Parasolid partition, no preview, no display
  list), or their body comes from an *Imported* feature stored where OpenSW does not read it. Assemblies older than 2015 lack the
  component tree OpenSW reads.
- Every STEP that converted opens in pythonocc.
- Speed: median 0.4 s per file. Assemblies take 1–4 min.

Estate projection (≈51k SolidWorks files, ≈96 % from 2007/2009): **≈25 % convert (range 20–33 %)**, ≈12 h on 8 workers,
≈25–50 GB of STEP.

## Pilot B: DWG → DXF (LibreDWG)

200 `.dwg` files, stratified across 14 AutoCAD versions and 28 projects.

| group | converted | opens in ezdxf | has entities |
|---|---|---|---|
| R13–R2018 (92 % of the estate) | 155 / 157 | 149 | 141 |
| R11/12 and older | 16 / 17 | 11 | 10 |
| not an AutoCAD file despite the `.dwg` name | 0 / 26 | – | – |

- 98 % of real DWGs convert, 92 % open, 87 % have entities. R9/R10 output uses entities ezdxf rejects.
- Title blocks: 38 % of drawings that open have block attributes. Tag matching found a drawing number in 25 of 160.
  Most title blocks are plain text, so a text-position parser comes next.
- Speed: median 0.2 s, mean 2.2 s per file.

Estate projection (≈17k DWG, 18 GB): **≈14.8k usable DXF**, ≈1.5 h on 8 workers, ≈90 GB of DXF (5× the DWG; ≈10–15 GB gzipped).

## Next

1. Run LibreDWG over all DWGs, then OpenSW over all SolidWorks and Parasolid files (both scripts skip finished files and log failures).
2. Fold the outputs into the private readability index and the glTF library. Send only OpenSW's failures to the seat-export batch.
3. Build a parts catalogue (name, mass, material, bounding box, drawing number, revision), then read-only MCP tools and a LAN viewer on top.
   About 2–2.5 weeks of agent work, excluding seat time.

Related: [pilot-tier0-results.md](./pilot-tier0-results.md) · [oss-cad-packages-research.md](./oss-cad-packages-research.md) ·
[cad-portability-plan.md](./cad-portability-plan.md)
