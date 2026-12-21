# Open-source SolidWorks and DWG reader pilot (2026-12-19)

**Answer:** both open-source readers convert files and are kept, but a converted file is not yet a usable one.
LibreDWG turns **87 % of the DWG estate** into DXF that has entities. OpenSW converts **about a quarter of this
SolidWorks estate**, which is mostly SolidWorks 2007/2009; the rest still needs a SolidWorks seat. Where OpenSW
converts, 7 of the 9 parts compared with a SolidWorks STEP agree within 1 % on volume, area and bounding box, and
one of the other two has a volume 7× lower with no explanation. Conversion is therefore not exact.

**Usable means checked.** A converted file counts as usable only after its volume (STEP) or its size, the bounding
box or drawing extents (STEP and DXF), agrees with the source within a stated tolerance. A file that converts,
opens or has entities but has not passed that check is listed as unvalidated, not usable. A file that fails it goes
to the seat-export batch with the conversion failures. No file in this pilot has yet passed such a check against
its source, apart from the 7 STEP comparisons above.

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
- Every STEP that converted opens in pythonocc. Opening shows that the file is readable, not that its geometry
  matches the source.
- Speed: median 0.4 s per file. Assemblies take 1–4 min.

Estate projection (≈51k SolidWorks files, ≈96 % from 2007/2009): **≈25 % convert (range 20–33 %)**, ≈12 h on 8 workers,
≈25–50 GB of STEP. These are converted files; the share that passes the volume or size check is not established.

## Pilot B: DWG → DXF (LibreDWG)

200 `.dwg` files, stratified across 14 AutoCAD versions and 28 projects.

| group | converted | opens in ezdxf | has entities |
|---|---|---|---|
| R13–R2018 (92 % of the estate) | 155 / 157 | 149 | 141 |
| R11/12 and older | 16 / 17 | 11 | 10 |
| not an AutoCAD file despite the `.dwg` name | 0 / 26 | – | – |

- 98 % of real DWGs convert, 92 % open, 87 % have entities. R9/R10 output uses entities ezdxf rejects. None of the
  DXF files has yet been compared with the extents of its source DWG, so none is counted as usable yet.
- Title blocks: 38 % of drawings that open have block attributes. Tag matching found a drawing number in 25 of 160.
  Most title blocks are plain text, so a text-position parser comes next.
- Speed: median 0.2 s, mean 2.2 s per file.

Estate projection (≈17k DWG, 18 GB): **≈14.8k DXF with entities**, usable after the extents check, ≈1.5 h on 8 workers, ≈90 GB of DXF (5× the DWG; ≈10–15 GB gzipped).

## Next

1. Run LibreDWG over all DWGs, then OpenSW over all SolidWorks and Parasolid files (both scripts skip finished files and log failures).
2. Check each converted file against its source (volume or size, as above). Fold only the files that pass into the
   private readability index and the glTF library, and mark the rest unvalidated. Send OpenSW's conversion failures
   and every file that fails the check to the seat-export batch.
3. Build a parts catalogue (name, mass, material, bounding box, drawing number, revision), then read-only MCP tools and a LAN viewer on top.
   About 2–2.5 weeks of agent work, excluding seat time.

Related: [pilot-tier0-results.md](./pilot-tier0-results.md) · [oss-cad-packages-research.md](./oss-cad-packages-research.md) ·
[cad-portability-plan.md](./cad-portability-plan.md)
