# Mooring academic references

This inventory covers 55 sources on station-keeping, line mechanics, anchor capacity and fatigue.
The topic table links to each publication, catalogue entry or free PDF. Search for the quoted
ID (for example, `"M13"`) to find the full citation here. The original 1968 presentation
(M34) is cited through M35.

## Topic-to-source cross-reference

| Topic | Primary | Supporting |
|---|---|---|
| Station-keeping and slow drift (API RP 2SK, 3rd ed., Appendix C) | [M3], [M44] | [M15], [M1] |
| Catenary equations and seabed contact | [M13], [M2] | [M10], [M17] |
| Line dynamics and mooring-induced damping | [M14], [M15], [M16] | [M17], [M4], [M1] |
| DNV training in mooring analysis | [M42] | [M43] |
| Polyester stiffness, creep and relaxation | [M45], [M46], [M19], [M22] | [M18], [M20], [M21], [M12] |
| Wire rope endurance and stress–life (S-N) curves | [M47], [M23] | [M11], [M54] |
| Site investigation for anchors | [M8], [M5] | [M9] |
| Embedded chain and inverse catenary | [M24], [M25] | [M6] |
| Anchor piles under axial and cyclic load | [M33], [M48] | [M24], [M9], [M6] |
| Drag embedment, installation and holding capacity | [M41], [M49], [M31] | [M7], [M9], [M6], [M5] |
| Suction caisson capacity | [M26], [M27], [M28], [M29] | [M6] |
| Plate anchors and vertical loading | [M30], [M50] | [M6], [M9] |
| Torpedo anchor installation and pull-out | [M51], [M52] | [M32], [M5] |
| Chain tension–life (T-N) curves and fatigue tests | [M53], [M54], [M37], [M38] | [M47], [M55] |
| Out-of-plane bending at fairleads | [M39], [M40] | [M1] |
| Rainflow cycle counting and spectral estimates | M34, [M35], [M36] | [M1] |
| Reliability and integrity management | [M1], [M55] | [M4] |

## Verified free PDFs

On 2026-12-17 each link below delivered a PDF without a sign-in. Verification included
the PDF signature, a title check against the citation and a page count including front matter.
For M47, select **Continue to publication** on the Canadian archive page.

| ID | Full text | PDF pages |
|---|---|---:|
| M9 | [NAVFAC handbook, DTIC public-release copy at Internet Archive][M9] | 457 |
| M13 | [Jonkman’s catenary model, University of North Texas][M13] | 233 |
| M17 | [Davidson and Ringwood’s model review, MDPI][M17] | 46 |
| M36 | [Dirlik’s thesis, University of Warwick][M36] | 242 |
| M41 | [Vryhof anchor manual, 8th edition][M41] | 170 |
| M43 | [Sesam feature description, DNV][M43] | 249 |
| M46 | [Polyester subrope creep and relaxation, Ifremer][M46] | 16 |
| M47 | [Mooring hardware and fatigue curves, Natural Resources Canada][M47] | 64 |
| M51 | [Torpedo anchor tests in silt, University of Western Australia][M51] | 14 |
| M52 | [Torpedo anchor pull-out in clay, University of Western Australia][M52] | 8 |

The [manufacturer’s manual page](https://delmarvryhof.com/vryhof/) also offers the Vryhof manual.
The download above identifies itself as the March 2018 edition. M7 records the older fifth edition.
The [Cambridge contents pages](https://assets.cambridge.org/97805214/58702/frontmatter/9780521458702_frontmatter.pdf) confirm the chapter locations for M3.
The Society for Underwater Technology’s [Offshore Site Investigations and Geotechnics committee](https://sut.org/specialist-interest-groups/osig-offshore-site-investigations-and-geotechnics/)
confirms the 2022 OSIG guidance (M8). The former link to the 2022 PDF returned HTTP 404.

## Standards and the research behind them

- **API RP 2SK.** The [third-edition contents in API’s addendum](https://www.api.org/~/media/files/news/hurricane/2sk_add.pdf#page=6)
  identify Appendix C (p. 63) as simplified methods for environmental forces and vessel motions.
  Read M44 on wave forces, M15 on damping and M3 on slow drift alongside it. For the line equations,
  start with M13 §2.5. Attribution of a specific paper to “Annex C” remains unverified.
- **Chain and wire fatigue.** M53 traces API’s chain T-N curves to saltwater tests. M54 proposes
  corrections for high tension ranges. M47 §2.6 compares API’s tension ranges with the stress
  ranges used in historical DNV-OS-E301 S-N curves. Check the range definition before comparing
  test results. M55 addresses fatigue reliability in [DNV’s NorMoor project](https://www.dnv.com/group/joint-industry-projects/normoor/).
  [DNV-RP-C203](https://www.dnv.com/energy/standards-guidelines/dnv-rp-c203-fatigue-design-of-offshore-steel-structures/)
  covers offshore steel fatigue. The sources here do not establish C203 as the basis for the chain T-N curves.
- **Anchor tests.** Vivatrat et al. (M24) address load transfer to a pile through buried chain.
  Taylor’s NCEL tests (M49) relate drag distance to penetration and holding capacity. M9 chapter 7
  provides a public design reference for readers without access to the test report.

## Reading the records

Each JSON block contains one citation, a stable ID and key, an access route and a use note.
M1–M40 retain their original IDs. New records appear with related works.
`[CR]` marks Crossref metadata, `[OL]` an Open Library record and `[source]` the publication
or its publisher or institutional catalogue. The marks refer to identifiers, independently of
full-text access. `unverified` flags the outstanding ISBN for M8. `no identifier` means no DOI
or ISBN is recorded, even where a report number or archive accession is available.
Only the PDFs in the index have verified free full text here.

## A. Textbooks, manuals, guidance and training

[M1]: <https://doi.org/10.1016/B978-0-12-818551-3.00004-1>

```json
{"id": "M1", "key": "ma2019",
 "citation": "Ma, K.-T., Luo, Y., Kwan, T. & Wu, Y. (2019). *Mooring System Engineering for Offshore Structures*. Gulf Professional Publishing (Elsevier).",
 "identifier": "ISBN 978-0-12-818551-3, chapter DOI 10.1016/B978-0-12-818551-3.00004-1 [CR]", "identifier_status": "[CR]",
 "access": "Mooring design chapter — https://doi.org/10.1016/B978-0-12-818551-3.00004-1",
 "pointers": "mooring design pp. 63–83; mooring analysis pp. 85–114; fatigue analysis pp. 115–137; anchor selection pp. 155–174; hardware pp. 175–213; inspection and monitoring pp. 233–253; reliability pp. 255–279; integrity management pp. 281–297; floating wind pp. 299–315", "use": "trace design decisions from mooring layout through inspection and integrity management."}
```

[M2]: <https://doi.org/10.1016/B978-0-08-044381-2.50015-1>

```json
{"id": "M2", "key": "chakrabarti2005moor",
 "citation": "Brown, D.T. (2005). \"Mooring Systems\". In Chakrabarti, S.K. (ed.), *Handbook of Offshore Engineering*, pp. 663–708. Elsevier.",
 "identifier": "DOI 10.1016/B978-0-08-044381-2.50015-1, ISBN 978-0-08-044381-2 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1016/B978-0-08-044381-2.50015-1",
 "pointers": null, "use": "catenary equations, line hardware, quasi-static and dynamic design procedure."}
```

[M3]: <https://assets.cambridge.org/97805214/58702/frontmatter/9780521458702_frontmatter.pdf>

```json
{"id": "M3", "key": "faltinsen1990",
 "citation": "Faltinsen, O.M. (1990). *Sea Loads on Ships and Offshore Structures*. Cambridge University Press.",
 "identifier": "ISBN 978-0-521-37285-5 (hardback) / 978-0-521-45870-2 (paperback, 1993) [OL]", "identifier_status": "[OL]",
 "access": "contents only — https://assets.cambridge.org/97805214/58702/frontmatter/9780521458702_frontmatter.pdf",
 "pointers": "ch. 5, mean drift p. 134 and slow drift p. 155, and ch. 8, moorings p. 257, thrusters p. 270 and dynamic positioning p. 276", "use": "relate low-frequency excitation to station-keeping forces."}
```

[M4]: <https://www.energyinst.org/industry/publications/topics/offshore-safety/floating-structures-a-guide-for-design-and-analysis>

```json
{"id": "M4", "key": "barltrop1998",
 "citation": "Barltrop, N.D.P. (ed.) (1998). *Floating Structures: A Guide for Design and Analysis* (2 vols), CMPT publication 101/98. Oilfield Publications Ltd.",
 "identifier": "ISBN 978-1-870553-35-3 [source]", "identifier_status": "[source]",
 "access": "Energy Institute catalogue, ref. 3068 — https://www.energyinst.org/industry/publications/topics/offshore-safety/floating-structures-a-guide-for-design-and-analysis",
 "pointers": null, "use": "mooring analysis methods, line dynamics and design checks in a JIP-derived guide."}
```

[M5]: <https://doi.org/10.1201/9781315272474-7>

```json
{"id": "M5", "key": "randolph2011",
 "citation": "Randolph, M. & Gourvenec, S. (2011). *Offshore Geotechnical Engineering*. Spon Press / CRC Press.",
 "identifier": "ISBN 978-0-415-47744-4 [OL, LCCN 2010016934], e-book ISBN 978-1-315-27247-4, chapter DOI 10.1201/9781315272474-7 [CR]", "identifier_status": "[OL, LCCN 2010016934]",
 "access": "Anchoring systems chapter — https://doi.org/10.1201/9781315272474-7",
 "pointers": "offshore site investigation pp. 29–112; piled foundations pp. 145–235; anchoring systems pp. 308–360", "use": "anchor types, capacity methods and site-investigation context."}
```

[M6]: <https://doi.org/10.1201/9781351237376>

```json
{"id": "M6", "key": "aubeny2017",
 "citation": "Aubeny, C. (2017). *Geomechanics of Marine Anchors*. CRC Press.",
 "identifier": "DOI 10.1201/9781351237376; ISBN 978-1-4987-2877-5 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1201/9781351237376",
 "pointers": "anchor line mechanics pp. 161–174; caisson and pile installation pp. 175–212; caisson and pile ultimate capacity pp. 213–242; drag embedded anchors pp. 281–332; direct embedment plate anchors pp. 333–366", "use": "plasticity-based models for anchor capacity and embedment trajectories."}
```

[M7]: <https://openlibrary.org/books/OL39221792M>

```json
{"id": "M7", "key": "vryhof2015",
 "citation": "Vryhof Anchors B.V. (2015). *Vryhof Manual: The Guide to Anchoring*, 5th ed. (earlier editions 1984–2010 as *Anchor Manual*).",
 "identifier": "ISBN 90-90-28801-5 [OL]", "identifier_status": "[OL]",
 "access": "fifth-edition catalogue record — https://openlibrary.org/books/OL39221792M (see M41 for the free eighth edition)",
 "pointers": null, "use": "drag-embedment anchor selection, holding-capacity charts, installation and proof-loading practice."}
```

[M8]: <https://sut.org/specialist-interest-groups/osig-offshore-site-investigations-and-geotechnics/>

```json
{"id": "M8", "key": "osig2022",
 "citation": "Society for Underwater Technology, OSIG Committee (2022). *Guidance Notes for the Planning and Execution of Geophysical and Geotechnical Ground Investigations for Offshore Renewable Energy Developments*. SUT, London.",
 "identifier": "ISBN 978-0-906940-59-4 unverified", "identifier_status": "unverified",
 "access": "committee overview — https://sut.org/specialist-interest-groups/osig-offshore-site-investigations-and-geotechnics/",
 "pointers": null, "use": "plan geophysical coverage and geotechnical sampling for anchor sites."}
```

[M9]: <https://archive.org/download/DTIC_ADA556807/DTIC_ADA556807.pdf>

```json
{"id": "M9", "key": "thompson2012",
 "citation": "Thompson, D. & Beasley, D.J. (eds.) (2012). *Handbook for Marine Geotechnical Engineering*, SP-2209-OCN. Naval Facilities Engineering Command, Engineering Service Center, Port Hueneme.",
 "identifier": "no identifier (DTIC accession ADA556807)", "identifier_status": "no identifier",
 "access": "verified PDF — https://archive.org/download/DTIC_ADA556807/DTIC_ADA556807.pdf",
 "pointers": "ch. 5 piles, ch. 6 direct embedment and ch. 7 drag anchors, especially §§7.4–7.5 on selection and sizing", "use": "compare anchor types and relate soil investigation results to drag anchor selection."}
```

[M10]: <https://openlibrary.org/books/OL4254905M>

```json
{"id": "M10", "key": "irvine1981",
 "citation": "Irvine, H.M. (1981). *Cable Structures*. MIT Press (Dover reprint 1992, ISBN 978-0-486-67127-7).",
 "identifier": "ISBN 978-0-262-09023-0 [OL]", "identifier_status": "[OL]",
 "access": "MIT Press edition — https://openlibrary.org/books/OL4254905M",
 "pointers": null, "use": "elastic catenary statics and linear cable dynamics."}
```

[M11]: <https://doi.org/10.1007/978-3-642-54996-0>

```json
{"id": "M11", "key": "feyrer2015",
 "citation": "Feyrer, K. (2015). *Wire Ropes: Tension, Endurance, Reliability*, 2nd ed. Springer.",
 "identifier": "DOI 10.1007/978-3-642-54996-0; ISBN 978-3-642-54995-3 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1007/978-3-642-54996-0",
 "pointers": null, "use": "wire rope stiffness, tension–tension and bending fatigue endurance formulae."}
```

[M12]: <https://doi.org/10.1533/9781855739932.141>

```json
{"id": "M12", "key": "mckenna2004",
 "citation": "McKenna, H.A., Hearle, J.W.S. & O'Hear, N. (2004). *Handbook of Fibre Rope Technology*. Woodhead Publishing.",
 "identifier": "ISBN 978-1-85573-606-1, chapter DOI 10.1533/9781855739932.141 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1533/9781855739932.141 (chapter \"Rope mechanics\", pp. 141–184)",
 "pointers": null, "use": "fibre rope constructions, stiffness, creep and failure mechanisms."}
```

[M41]: <https://3274142.fs1.hubspotusercontent-na2.net/hubfs/3274142/2020%20Brochures%20and%20Visuals/v.002_Vryhof%20Manual_for%20web.pdf>

```json
{"id": "M41", "key": "vryhof2018",
 "citation": "Vryhof (2018). *Vryhof Manual: The Guide to Anchoring*, 8th ed., March.",
 "identifier": "ISBN 978-90-9028801-7 [source]", "identifier_status": "[source]",
 "access": "verified PDF — https://3274142.fs1.hubspotusercontent-na2.net/hubfs/3274142/2020%20Brochures%20and%20Visuals/v.002_Vryhof%20Manual_for%20web.pdf",
 "pointers": "drag embedment p. 17, design criteria and soils pp. 30–31, drag anchors p. 41, mooring line catenary p. 142", "use": "compare anchor geometry, holding capacity and installation practice with the mechanics in M6 and M31."}
```

[M42]: <https://www.dnv.com/training/se-20-mooring-lines-analysis-17722/>

```json
{"id": "M42", "key": "dnvse20",
 "citation": "DNV (n.d.). *SE-20 Mooring lines analysis*. Sesam training course outline.",
 "identifier": "no identifier (course SE-20)", "identifier_status": "no identifier",
 "access": "public syllabus, training on request — https://www.dnv.com/training/se-20-mooring-lines-analysis-17722/",
 "pointers": "Mimosa modelling and frequency-domain analysis", "use": "identify the vessel, line and environmental inputs needed for static and dynamic tension analysis."}
```

[M43]: <https://sesam.dnv.com/download/documents/SesamFeatureDescription.pdf>

```json
{"id": "M43", "key": "dnv2023sesam",
 "citation": "DNV Digital Solutions (2023). *Sesam Feature Description*. September release.",
 "identifier": "no identifier (Sesam software documentation)", "identifier_status": "no identifier",
 "access": "verified PDF — https://sesam.dnv.com/download/documents/SesamFeatureDescription.pdf",
 "pointers": "Mimosa, PDF pp. 145–146", "use": "read alongside the SE-20 syllabus for the analysis options and outputs available in Mimosa."}
```

## B. Line mechanics and vessel motions

[M13]: <https://digital.library.unt.edu/ark:/67531/metadc896062/m2/1/high_res_d/921803.pdf>

```json
{"id": "M13", "key": "jonkman2007",
 "citation": "Jonkman, J.M. (2007). *Dynamics Modeling and Loads Analysis of an Offshore Floating Wind Turbine*, NREL/TP-500-41958. National Renewable Energy Laboratory.",
 "identifier": "DOI 10.2172/921803 [CR]", "identifier_status": "[CR]",
 "access": "verified PDF — https://digital.library.unt.edu/ark:/67531/metadc896062/m2/1/high_res_d/921803.pdf",
 "pointers": "§2.5, pp. 35–41 (starts on PDF page 59)", "use": "quasi-static catenary equations for suspended lines and lines in contact with the seabed."}
```

[M14]: <https://doi.org/10.1016/0951-8339(94)00019-O>

```json
{"id": "M14", "key": "mavrakos1996",
 "citation": "Mavrakos, S.A., Papazoglou, V.J., Triantafyllou, M.S. & Hatjigeorgiou, J. (1996). \"Deep water mooring dynamics\". *Marine Structures* 9(2), 181–209.",
 "identifier": "DOI 10.1016/0951-8339(94)00019-O [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1016/0951-8339(94)00019-O",
 "pointers": null, "use": "dynamic tension amplification, buoys and clump weights."}
```

[M15]: <https://doi.org/10.1016/0029-8018(94)00027-5>

```json
{"id": "M15", "key": "webster1995",
 "citation": "Webster, W.C. (1995). \"Mooring-induced damping\". *Ocean Engineering* 22(6), 571–591.",
 "identifier": "DOI 10.1016/0029-8018(94)00027-5 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1016/0029-8018(94)00027-5",
 "pointers": null, "use": "line drag damping of slow-drift motion."}
```

[M16]: <https://doi.org/10.1016/j.oceaneng.2015.05.035>

```json
{"id": "M16", "key": "hall2015",
 "citation": "Hall, M. & Goupee, A. (2015). \"Validation of a lumped-mass mooring line model with DeepCwind semisubmersible model test data\". *Ocean Engineering* 104, 590–603.",
 "identifier": "DOI 10.1016/j.oceaneng.2015.05.035 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1016/j.oceaneng.2015.05.035",
 "pointers": null, "use": "lumped-mass dynamic line formulation and its validation."}
```

[M17]: <https://mdpi-res.com/d_attachment/energies/energies-10-00666/article_deploy/energies-10-00666.pdf>

```json
{"id": "M17", "key": "davidson2017",
 "citation": "Davidson, J. & Ringwood, J.V. (2017). \"Mathematical modelling of mooring systems for wave energy converters — a review\". *Energies* 10(5), 666.",
 "identifier": "DOI 10.3390/en10050666 [CR]", "identifier_status": "[CR]",
 "access": "verified PDF — https://mdpi-res.com/d_attachment/energies/energies-10-00666/article_deploy/energies-10-00666.pdf",
 "pointers": "§3 on system variables and physical effects, §4 on model types", "use": "compare assumptions in static, quasi-static and dynamic mooring models."}
```

[M44]: <https://doi.org/10.2118/10941-PA>

```json
{"id": "M44", "key": "pinkster1982",
 "citation": "Pinkster, J.A. (1982). \"Mean- and low-frequency wave forces on semisubmersibles\". *Society of Petroleum Engineers Journal* 22(4), 563–572.",
 "identifier": "DOI 10.2118/10941-PA [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.2118/10941-PA",
 "pointers": null, "use": "connect wave-drift excitation to the low-frequency motions considered in station-keeping analysis."}
```

## C. Synthetic (polyester) rope behaviour

[M18]: <https://doi.org/10.4043/6965-MS>

```json
{"id": "M18", "key": "chaplin1992",
 "citation": "Chaplin, C.R. & Del Vecchio, C.J.M. (1992). \"Appraisal of lightweight moorings for deep water\". Offshore Technology Conference, OTC-6965-MS.",
 "identifier": "DOI 10.4043/6965-MS [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.4043/6965-MS",
 "pointers": null, "use": "early taut-leg polyester concept and stiffness characterisation."}
```

[M19]: <https://doi.org/10.4043/12176-MS>

```json
{"id": "M19", "key": "davies2000",
 "citation": "Davies, P., Huard, G., Grosjean, F. & François, M. (2000). \"Creep and relaxation of polyester mooring lines\". Offshore Technology Conference, OTC-12176-MS.",
 "identifier": "DOI 10.4043/12176-MS [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.4043/12176-MS",
 "pointers": null, "use": "polyester creep and relaxation test data."}
```

[M20]: <https://doi.org/10.4043/16151-MS>

```json
{"id": "M20", "key": "flory2004",
 "citation": "Flory, J.F., Banfield, S.J. & Petruska, D.J. (2004). \"Defining, measuring, and calculating the properties of fiber rope deepwater mooring lines\". Offshore Technology Conference, OTC-16151-MS.",
 "identifier": "DOI 10.4043/16151-MS [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.4043/16151-MS",
 "pointers": null, "use": "definitions of static, dynamic and quasi-static stiffness."}
```

[M21]: <https://doi.org/10.1115/OMAE2008-57136>

```json
{"id": "M21", "key": "francois2008",
 "citation": "François, M. & Davies, P. (2008). \"Characterization of polyester mooring lines\". ASME OMAE2008, Vol. 1, pp. 169–177.",
 "identifier": "DOI 10.1115/OMAE2008-57136 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1115/OMAE2008-57136",
 "pointers": null, "use": "quasi-static/dynamic stiffness model used in class guidance."}
```

[M22]: <https://doi.org/10.1016/j.apor.2012.10.004>

```json
{"id": "M22", "key": "huang2013",
 "citation": "Huang, W., Liu, H., Lian, Y. & Li, L. (2013). \"Modeling nonlinear creep and recovery behaviors of synthetic fiber ropes for deepwater moorings\". *Applied Ocean Research* 39, 113–120.",
 "identifier": "DOI 10.1016/j.apor.2012.10.004 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1016/j.apor.2012.10.004",
 "pointers": null, "use": "viscoelastic–viscoplastic creep model for polyester and HMPE."}
```

[M45]: <https://doi.org/10.1016/j.oceaneng.2025.122774>

```json
{"id": "M45", "key": "ma2025",
 "citation": "Ma, J., Shi, J., Lian, Y., Zheng, J., Zhang, J., Liu, T. & Chen, W. (2025). \"Experimental study on creep and abrasion properties of polyester yarns for deep-sea mooring applications\". *Ocean Engineering* 341, 122774.",
 "identifier": "DOI 10.1016/j.oceaneng.2025.122774 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1016/j.oceaneng.2025.122774",
 "pointers": null, "use": "compare creep and abrasion measurements at yarn scale. Whole-rope response also depends on construction."}
```

[M46]: <https://archimer.ifremer.fr/doc/01012/112388/126740.pdf>

```json
{"id": "M46", "key": "viezpichonnier2026",
 "citation": "Viez-Pichonnier, Q., Davies, P. & Cartraud, P. (2026). \"Characterization and modeling of the viscoelastoplastic behavior of polyester mooring lines\". *Applied Ocean Research* 169, 104976.",
 "identifier": "DOI 10.1016/j.apor.2026.104976 [CR]", "identifier_status": "[CR]",
 "access": "verified PDF — https://archimer.ifremer.fr/doc/01012/112388/126740.pdf",
 "pointers": "§§2–5 on test material and constitutive models, §9 on loading history", "use": "use creep and relaxation tests on dry polyester subropes to distinguish recoverable and permanent strain."}
```

## D. Wire rope endurance

[M23]: <https://trid.trb.org/View/443616>

```json
{"id": "M23", "key": "chaplin1991",
 "citation": "Chaplin, C.R. & Potts, A.E. (1991). *Wire Rope Offshore — A Critical Review of Wire Rope Endurance Research Affecting Offshore Applications*, Offshore Technology Report OTH 91 341. HMSO for the Health and Safety Executive, 335 pp.",
 "identifier": "ISBN 0-11-885662-6 [source]", "identifier_status": "[source]",
 "access": "TRID catalogue — https://trid.trb.org/View/443616",
 "pointers": null, "use": "tension–tension and bending-over-sheave fatigue data behind wire rope design curves."}
```

[M47]: <https://publications.gc.ca/collections/collection_2011/rncan-nrcan/M154-42-2010-eng.pdf>

```json
{"id": "M47", "key": "rawlings2010",
 "citation": "Rawlings, B. & Klaptocz, V. (2010). *Mooring Hardware Specification for Marine Energy Converters*. Natural Resources Canada, M154-42/2010E-PDF.",
 "identifier": "ISBN 978-1-100-17745-8 [source]", "identifier_status": "[source]",
 "access": "verified PDF — https://publications.gc.ca/collections/collection_2011/rncan-nrcan/M154-42-2010-eng.pdf",
 "pointers": "§2.6.2 and Fig. 3, pp. 17–18 (PDF pp. 25–26), citing DNV-OS-E301 (2008)", "use": "compare historical stress–life curves for corrosion-protected wire rope and chain with API tension–life conventions."}
```

## E. Anchors and embedded chain

[M24]: <https://doi.org/10.4043/4178-MS>

```json
{"id": "M24", "key": "vivatrat1982",
 "citation": "Vivatrat, V., Valent, P.J. & Ponterio, A.A. (1982). \"The influence of chain friction on anchor pile design\". Offshore Technology Conference, OTC-4178-MS.",
 "identifier": "DOI 10.4043/4178-MS [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.4043/4178-MS",
 "pointers": null, "use": "inverse-catenary profile and load attenuation of embedded chain."}
```

[M25]: <https://doi.org/10.1061/(ASCE)0733-9410(1995)121:11(797)>

```json
{"id": "M25", "key": "neubecker1995",
 "citation": "Neubecker, S.R. & Randolph, M.F. (1995). \"Profile and frictional capacity of embedded anchor chains\". *Journal of Geotechnical Engineering* 121(11), 797–803.",
 "identifier": "DOI 10.1061/(ASCE)0733-9410(1995)121:11(797) [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1061/(ASCE)0733-9410(1995)121:11(797)",
 "pointers": null, "use": "solve for the chain profile and frictional resistance below the mudline."}
```

[M26]: <https://doi.org/10.4043/10824-MS>

```json
{"id": "M26", "key": "andersen1999",
 "citation": "Andersen, K.H. & Jostad, H.P. (1999). \"Foundation design of skirted foundations and anchors in clay\". Offshore Technology Conference, OTC-10824-MS.",
 "identifier": "DOI 10.4043/10824-MS [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.4043/10824-MS",
 "pointers": null, "use": "suction anchor capacity, cyclic strength, set-up."}
```

[M27]: <https://doi.org/10.1201/NOE0415390637.ch1>

```json
{"id": "M27", "key": "andersen2005",
 "citation": "Andersen, K.H., Murff, J.D., Randolph, M.F., et al. (2005). \"Suction anchors for deepwater applications\". In *Frontiers in Offshore Geotechnics* (ISFOG 2005), Taylor & Francis.",
 "identifier": "DOI 10.1201/NOE0415390637.ch1; ISBN 978-0-415-39063-7 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1201/NOE0415390637.ch1",
 "pointers": null, "use": "industry benchmark of installation and capacity prediction methods."}
```

[M28]: <https://doi.org/10.1002/nag.319>

```json
{"id": "M28", "key": "aubeny2003",
 "citation": "Aubeny, C.P., Han, S.W. & Murff, J.D. (2003). \"Inclined load capacity of suction caissons\". *International Journal for Numerical and Analytical Methods in Geomechanics* 27(14), 1235–1254.",
 "identifier": "DOI 10.1002/nag.319 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1002/nag.319",
 "pointers": null, "use": "upper-bound model for inclined loading and optimal padeye depth."}
```

[M29]: <https://doi.org/10.4043/14236-MS>

```json
{"id": "M29", "key": "randolph2002",
 "citation": "Randolph, M.F. & House, A.R. (2002). \"Analysis of suction caisson capacity in clay\". Offshore Technology Conference, OTC-14236-MS.",
 "identifier": "DOI 10.4043/14236-MS [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.4043/14236-MS",
 "pointers": null, "use": "failure mechanisms and interaction of vertical and horizontal capacity."}
```

[M30]: <https://doi.org/10.1201/NOE0415390637.ch2>

```json
{"id": "M30", "key": "murff2005",
 "citation": "Murff, J.D., Randolph, M.F., Elkhatib, S., et al. (2005). \"Vertically loaded plate anchors for deepwater applications\". In *Frontiers in Offshore Geotechnics* (ISFOG 2005), Taylor & Francis.",
 "identifier": "DOI 10.1201/NOE0415390637.ch2; ISBN 978-0-415-39063-7 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1201/NOE0415390637.ch2",
 "pointers": null, "use": "VLA/plate anchor capacity and installation prediction."}
```

[M31]: <https://doi.org/10.1061/(ASCE)GT.1943-5606.0000198>

```json
{"id": "M31", "key": "aubeny2010",
 "citation": "Aubeny, C.P. & Chi, C. (2010). \"Mechanics of drag embedment anchors in a soft seabed\". *Journal of Geotechnical and Geoenvironmental Engineering* 136(1), 57–68.",
 "identifier": "DOI 10.1061/(ASCE)GT.1943-5606.0000198 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1061/(ASCE)GT.1943-5606.0000198",
 "pointers": null, "use": "drag anchor trajectory and capacity prediction."}
```

[M32]: <https://doi.org/10.4043/14151-MS>

```json
{"id": "M32", "key": "medeiros2002",
 "citation": "Medeiros, C.J. (2002). \"Low cost anchor system for flexible risers in deep waters\". Offshore Technology Conference, OTC-14151-MS.",
 "identifier": "DOI 10.4043/14151-MS [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.4043/14151-MS",
 "pointers": null, "use": "torpedo (dynamically installed) pile concept and field experience."}
```

[M33]: <https://doi.org/10.1061/(ASCE)0733-9410(1992)118:1(34)>

```json
{"id": "M33", "key": "bea1992",
 "citation": "Bea, R.G. (1992). \"Pile capacity for axial cyclic loading\". *Journal of Geotechnical Engineering* 118(1), 34–50.",
 "identifier": "DOI 10.1061/(ASCE)0733-9410(1992)118:1(34) [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1061/(ASCE)0733-9410(1992)118:1(34)",
 "pointers": null, "use": "assess axial cyclic loading of offshore piles in cohesive soils when considering anchor pile resistance."}
```

[M48]: <https://doi.org/10.4043/2307-MS>

```json
{"id": "M48", "key": "bea1975",
 "citation": "Bea, R.G. (1975). \"Parameters affecting axial capacity of piles in clays\". Offshore Technology Conference, OTC-2307-MS.",
 "identifier": "DOI 10.4043/2307-MS [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.4043/2307-MS",
 "pointers": null, "use": "identify parameters governing axial capacity in clay before considering cyclic loading in M33."}
```

[M49]: <https://trid.trb.org/View/393284>

```json
{"id": "M49", "key": "taylor1982",
 "citation": "Taylor, R.J. (1982). *Drag Embedment Anchor Tests in Sand and Mud*. Naval Civil Engineering Laboratory, Technical Note N-1635, DTIC ADB068224.",
 "identifier": "DOI 10.21236/ADB068224 [CR]", "identifier_status": "[CR]",
 "access": "restricted distribution per TRID — https://trid.trb.org/View/393284",
 "pointers": null, "use": "compare measured penetration and holding capacity versus drag distance in sand and silty clay."}
```

[M50]: <https://doi.org/10.1061/(ASCE)GT.1943-5606.0000343>

```json
{"id": "M50", "key": "yang2010",
 "citation": "Yang, M., Murff, J.D. & Aubeny, C.P. (2010). \"Undrained capacity of plate anchors under general loading\". *Journal of Geotechnical and Geoenvironmental Engineering* 136(10), 1383–1393.",
 "identifier": "DOI 10.1061/(ASCE)GT.1943-5606.0000343 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1061/(ASCE)GT.1943-5606.0000343",
 "pointers": null, "use": "examine how combined loads affect the undrained capacity of a plate anchor."}
```

[M51]: <https://api.research-repository.uwa.edu.au/ws/portalfiles/portal/8235203/geot.13.P.pdf>

```json
{"id": "M51", "key": "hossain2015",
 "citation": "Hossain, M.S., O’Loughlin, C.D. & Kim, Y. (2015). \"Dynamic installation and monotonic pullout of a torpedo anchor in calcareous silt\". *Géotechnique* 65(2), 77–90.",
 "identifier": "DOI 10.1680/geot.13.P.153 [CR]", "identifier_status": "[CR]",
 "access": "verified PDF — https://api.research-repository.uwa.edu.au/ws/portalfiles/portal/8235203/geot.13.P.pdf",
 "pointers": null, "use": "use centrifuge data to relate impact velocity, embedment, consolidation time and pull-out inclination."}
```

[M52]: <https://api.research-repository.uwa.edu.au/ws/portalfiles/portal/22214280/Kim_and_Hossain_2016_Numerical_study_on_pull_out_capacity_of_torpedo_anchors_in_clay_.pdf>

```json
{"id": "M52", "key": "kim2016",
 "citation": "Kim, Y.H. & Hossain, M.S. (2016). \"Numerical study on pull-out capacity of torpedo anchors in clay\". *Géotechnique Letters* 6, 275–282.",
 "identifier": "DOI 10.1680/jgele.16.00106 [CR]", "identifier_status": "[CR]",
 "access": "verified PDF — https://api.research-repository.uwa.edu.au/ws/portalfiles/portal/22214280/Kim_and_Hossain_2016_Numerical_study_on_pull_out_capacity_of_torpedo_anchors_in_clay_.pdf",
 "pointers": null, "use": "compare installation effects, padeye location and pull-out direction in a finite-element study of clay."}
```

## F. Cycle counting, chain fatigue and out-of-plane bending

```json
{"id": "M34", "key": "matsuishi1968",
 "citation": "Matsuishi, M. & Endo, T. (1968). \"Fatigue of metals subjected to varying stress\". Presented to the Japan Society of Mechanical Engineers, Fukuoka, March 1968.",
 "identifier": "no identifier (conference presentation)", "identifier_status": "no identifier",
 "access": "historical presentation cited by M35, no original PDF verified",
 "pointers": null, "use": "origin of rainflow counting."}
```

[M35]: <https://doi.org/10.1016/0142-1123(82)90018-4>

```json
{"id": "M35", "key": "downing1982",
 "citation": "Downing, S.D. & Socie, D.F. (1982). \"Simple rainflow counting algorithms\". *International Journal of Fatigue* 4(1), 31–40.",
 "identifier": "DOI 10.1016/0142-1123(82)90018-4 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1016/0142-1123(82)90018-4",
 "pointers": null, "use": "convert load reversals into rainflow cycle counts using two time-domain algorithms."}
```

[M36]: <https://wrap.warwick.ac.uk/id/eprint/2949/1/WRAP_THESIS_Dirlik_1985.pdf>

```json
{"id": "M36", "key": "dirlik1985",
 "citation": "Dirlik, T. (1985). *Application of Computers in Fatigue Analysis*. PhD thesis, University of Warwick.",
 "identifier": "no identifier (repository record 2949)", "identifier_status": "no identifier",
 "access": "verified PDF — https://wrap.warwick.ac.uk/id/eprint/2949/1/WRAP_THESIS_Dirlik_1985.pdf",
 "pointers": "§2.5 on rainflow counting, p. 26", "use": "compare time-domain cycle counting with a spectral estimate of the rainflow range distribution."}
```

[M37]: <https://doi.org/10.4043/8147-MS>

```json
{"id": "M37", "key": "stiff1996",
 "citation": "Stiff, J.J., Smith, D.W. & Casey, N.F. (1996). \"Fatigue of mooring chain in air and water — results and analysis\". Offshore Technology Conference, OTC-8147-MS.",
 "identifier": "DOI 10.4043/8147-MS [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.4043/8147-MS",
 "pointers": null, "use": "compare tension–tension fatigue test results for chain in air and water."}
```

[M38]: <https://doi.org/10.1115/OMAE2014-23491>

```json
{"id": "M38", "key": "fernandez2014",
 "citation": "Fernández, J., Storesund, W. & Navas, J. (2014). \"Fatigue performance of grade R4 and R5 mooring chains in seawater\". ASME OMAE2014, Vol. 1A.",
 "identifier": "DOI 10.1115/OMAE2014-23491 [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.1115/OMAE2014-23491",
 "pointers": null, "use": "full-scale fatigue data for high-grade chain."}
```

[M39]: <https://doi.org/10.4043/17238-MS>

```json
{"id": "M39", "key": "jean2005",
 "citation": "Jean, P., Goessens, K. & L'Hostis, D. (2005). \"Failure of chains by bending on deepwater mooring systems\". Offshore Technology Conference, OTC-17238-MS.",
 "identifier": "DOI 10.4043/17238-MS [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.4043/17238-MS",
 "pointers": null, "use": "investigate bending fatigue at constrained links near fairleads."}
```

[M40]: <https://doi.org/10.4043/25779-MS>

```json
{"id": "M40", "key": "rampi2015",
 "citation": "Rampi, L., Dewi, F. & Vargas, P. (2015). \"Chain out of plane bending (OPB) joint industry project (JIP) summary and main results\". Offshore Technology Conference, OTC-25779-MS.",
 "identifier": "DOI 10.4043/25779-MS [CR]", "identifier_status": "[CR]",
 "access": "publisher record — https://doi.org/10.4043/25779-MS",
 "pointers": null, "use": "OPB interlink stiffness, stress model and fatigue design method."}
```

[M53]: <https://www.api.org/-/media/files/publications/2025-catalog/02_exploration-and-production_2025.pdf#page=4>

```json
{"id": "M53", "key": "api2020fc1",
 "citation": "American Petroleum Institute (2020). *Studlink and Studless Fatigue Curves for Mooring Lines*. API TR 2FC-1, 1st ed., 32 pp.",
 "identifier": "no identifier (API product G02FC101)", "identifier_status": "no identifier",
 "access": "API catalogue only — https://www.api.org/-/media/files/publications/2025-catalog/02_exploration-and-production_2025.pdf#page=4",
 "pointers": "API 2025 Exploration and Production catalogue, PDF p. 4", "use": "trace the separate studlink and studless curves for API RP 2SK, 3rd ed., to saltwater tension–tension tests."}
```

[M54]: <https://www.api.org/-/media/files/publications/2025-catalog/02_exploration-and-production_2025.pdf#page=4>

```json
{"id": "M54", "key": "api2020fc2",
 "citation": "American Petroleum Institute (2020). *Fatigue TN Curves for Chain, Wire, and Polyester Mooring Lines (Including Corrections for High-tension Ranges)*. API TR 2FC-2, 1st ed., 26 pp.",
 "identifier": "no identifier (API product G02FC201)", "identifier_status": "no identifier",
 "access": "API catalogue only — https://www.api.org/-/media/files/publications/2025-catalog/02_exploration-and-production_2025.pdf#page=4",
 "pointers": "API 2025 Exploration and Production catalogue, PDF p. 4", "use": "identify proposed high-range corrections for chain and wire rope and the comparison with polyester fatigue data."}
```

[M55]: <https://www.dnv.com/publications/summary-and-recommendations-from-phase-3/>

```json
{"id": "M55", "key": "dnv2022normoor",
 "citation": "DNV (2022). *Summary and recommendations from phase 3 – FLS*. NorMoor joint industry project.",
 "identifier": "no identifier (NorMoor phase 3 report)", "identifier_status": "no identifier",
 "access": "report overview — https://www.dnv.com/publications/summary-and-recommendations-from-phase-3/",
 "pointers": null, "use": "examine the reliability basis of fatigue limit state checks for mooring systems under tension–tension loading."}
```

## Further reading

For standards and operating guidance, see the [mooring industry practice inventory](mooring-industry-practice.md).
Related references include API RP 2SM and 2I, DNV-OS-E301/E302/E303, DNV-RP-E301/E302/E303,
ISO 19901-7, ABS guidance on fibre ropes, BV NI 604 on chain bending and ASTM E1049 on cycle counting.

The ISFOG chapters M27 and M30 use the commonly cited author order. Crossref lists the authors
in a different order.
