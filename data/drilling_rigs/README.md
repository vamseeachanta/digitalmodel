# External ultra-deepwater rig records

- Other contractors: zero verified rig rows in the research note. `other_contractor_floaters` lists Valaris floaters from S7, with no BOP pressure rating or water depth.
- Semisubmersibles: zero verified rows in the research note. No semisubmersible specification or contract was verified in this pass. `other_contractor_floaters` lists one Valaris semisubmersible (S7) with no rating.
- "Only two 20K rigs worldwide" is not proven by this note: it verifies that these two have 20K stacks, not that no other rig does. Other contractors' rigs were not verified (see Coverage).
- 15K coverage is partial by construction. Most modern ultra-deepwater floaters carry 15,000 psi stacks; this note verifies nine Transocean drillships only. It must not be read as a census of the 15K fleet.
- The gap between the first 20K-era contract (Titan, 463,000) and the latest 20K fixtures (Atlas, 635,000-650,000) is as published; no trend or forecast is implied.

This REAL-EXTERNAL file is a transcription of the [research note on the issue](https://github.com/vamseeachanta/digitalmodel/issues/899#issuecomment-6113191084), checked 2026-10-11. It retains the note's 9 rig rows and 18 contract rows separately from other holdings. The file uses `data/drilling_rigs/` because the proposed `config/...` folder was unspecified. No model consumes this file.

For S5 fields, `as_published_on` carries the rig's own file date or `undated`, while record-level `source_date_remark` preserves the shared source's combined date remark.

| Block | Layout |
|---|---|
| Header and limits | Schema version, data class, entry source, checked date and coverage limits |
| Sources | S1–S10: type, title, printed URL, published wording and checked date |
| Rigs | Each sourced field wraps `value`, `source_key`, `as_published_on`, optional `unit` and quoted `as_published` wording; `generation` is null |
| Fleet statistics | S8 ultra-deepwater floater utilization, average daily revenue and revenue efficiency for three quarters, with footnote definitions |
| Other contractor operating statistics | S9 Noble floater average rig utilization, operating days and average dayrate for three quarters, with definitions |
| Other contractor contract revenue statistics | S10 Seadrill average rigs on contract, average contractual dayrate ($ thousands) and economic utilization for two quarters, with footnote definitions |
| Noble floaters | S11 Noble 10-K fleet table, 25 floater rows: rig, type, make, year built as printed, water depth rating, drilling depth capacity, location and status; no BOP rating |
| Other contractor floaters | S7 Valaris floater rows: rig, type, design, year delivered, report section, stacked location and printed status; no ratings |
| Other contractor contracts | S7 Valaris floater contract rows: rig, location, start and end month as printed, day rate or `not_disclosed`, letter-of-award marker |
| Contracts | Printed rig, customer, location, status and date strings; dayrate, source keys, report date, footnote marker and earlier-report values |
| Secondary reports | S6 deployment account, marked secondary |
| Narrative items | S7 award account, outside the rig rows |
| Not verified | Coverage gaps and secondary generation labels; no record references these statements |

Table: record layout.

Rig values retain the source's published-date wording; spec-sheet dates are file dates, not printed revision dates. Hookload carries S1 and S2. Contract `as_published_on` is the ISO report date of the first source key (S1 when present, S2 for S2-only rows). Earlier values have their own S2 date. `not_disclosed` preserves the note's undisclosed dayrate; null contract values preserve printed hyphens. The Conqueror drilling depth remains null with `not extracted (unverified)` status. Atlas's printed metric figure remains in `as_published`, with `sic: true`; no conversion is applied. Same-wording cells carry the note's attribution to Poseidon.

| Key | Type | Title | Published | URL |
|---|---|---|---|---|
| S1 | Primary, securities filing (8-K Ex. 99.2) | Transocean Ltd. Provides Quarterly Fleet Status Report | 2026-08-05 | https://www.sec.gov/Archives/edgar/data/0001451505/000145150526000058/rig-20260805xex99d2.htm |
| S2 | Primary, securities filing (8-K Ex. 99.2) | Transocean Ltd. Provides Quarterly Fleet Status Report | 2026-05-04 | https://www.sec.gov/Archives/edgar/data/0001451505/000145150526000041/rig-20260504xex99d2.htm |
| S3 | Primary, contractor spec sheet | Deepwater Atlas rig specification | file dated 2024-07-12 | https://deepwater.com/documents/rigspecs/deepwater%20atlas.pdf |
| S4 | Primary, contractor spec sheet | Deepwater Titan rig specification | file dated 2023-12-14 | https://deepwater.com/documents/rigspecs/deepwater%20titan.pdf |
| S5 | Primary, contractor spec sheets | Deepwater Poseidon / Pontus / Conqueror / Proteus / Thalassa / Invictus / Asgard rig specifications | Conqueror file dated 2026-02-02; Invictus 2024-07-12; others undated | https://deepwater.com/documents/rigspecs/deepwater%20poseidon.pdf |
| S6 | Secondary, trade press | Transocean Deploys World's First Subsea 20,000 psi Blowout Preventer (Ocean News) | 2024-07-10 | https://oceannews.com/news/energy/transocean-deploys-world-s-first-subsea-20-000-psi-blowout-preventer |
| S7 | Primary, contractor report | Valaris Fleet Status Report | 2026-08-05 | https://s23.q4cdn.com/956522167/files/doc_financials/2026/q2/08052026-Fleet-Status-Report_FINAL.pdf |
| S8 | Primary, securities filing (8-K Ex. 99.1) | Transocean Ltd. Reports Second Quarter 2026 Results | 2026-08-05 | https://www.sec.gov/Archives/edgar/data/1451505/000145150526000058/rig-20260805xex99d1.htm |
| S9 | Primary, securities filing (8-K Ex. 99.1) | Noble Corporation plc Announces Third Quarter 2026 Results | 2026-10-26 | https://www.sec.gov/Archives/edgar/data/1895262/000189526226000147/exhibit991-q32026pressrele.htm |
| S10 | Primary, securities filing (8-K Ex. 99.1) | Seadrill Announces Third Quarter 2026 Results | 2026-11-03 | https://www.sec.gov/Archives/edgar/data/1737706/000173770626000029/seadrillpressreleaseq32026.htm |
| S11 | Primary, securities filing (Form 10-K) | Noble Corporation plc Annual Report on Form 10-K for the fiscal year ended December 31, 2025 | 2026-02-12 | https://www.sec.gov/Archives/edgar/data/1895262/000189526226000076/ne-20251231.htm |

Table: source list. S1–S7 are as recorded in the research note; S8 was read from the filing on 2026-12-24, S9 and S10 on 2026-12-26, and S11 on 2027-01-01.

`fleet_operating_statistics` holds Transocean's own ultra-deepwater floater figures from S8, as printed. They are not a market-wide figure, and the release does not state which rigs are counted.

| Quarter ended | Utilization (%) | Average daily revenue (USD) | Revenue efficiency (%) |
|---|---|---|---|
| 2026-06-30 | 72.6 | 455,500 | 95.7 |
| 2026-03-31 | 82.1 | 480,700 | 97.6 |
| 2025-06-30 | 64.7 | 457,200 | 96.7 |

Table: S8 ultra-deepwater floaters, Fleet Operating Statistics.

`other_contractor_operating_statistics` holds Noble's Floaters rows from the Operational Information table of S9, as printed, in print order. Footnote (1) states that average rig utilization includes all marketed and cold stacked rigs. S9 does not split floaters into drillships and semisubmersibles or list the rigs counted, so these rows are not a market-wide or ultra-deepwater-only figure.

| Quarter ended | Average rig utilization (%) | Operating days | Average dayrate (USD) |
|---|---|---|---|
| 2026-09-30 | 63 | 1,398 | 403,113 |
| 2025-09-30 | 65 | 1,488 | 423,489 |
| 2026-06-30 | 59 | 1,335 | 412,650 |

Table: S9 Noble floaters, Operational Information.

`other_contractor_contract_revenue_statistics` holds Appendix II (Contract Revenues Supporting Information) of S10, Seadrill's third quarter 2026 results, as printed, in print order. Footnote (1) excludes three drillships managed on behalf of Sonadrill. Economic utilization (footnote 4) is dayrate revenue earned over contractual dayrate times days on contract, so it measures earning efficiency on contracted days, not the share of the fleet on contract. S10 does not split rig types or list the rigs counted, so these rows are not a market-wide or ultra-deepwater-only figure.

| Quarter ended | Average rigs on contract | Average contractual dayrate ($ thousands) | Economic utilization (%) |
|---|---|---|---|
| 2026-09-30 | 9 | 376 | 94.5 |
| 2026-06-30 | 10 | 360 | 95.5 |

Table: S10 Seadrill, Contract Revenues Supporting Information.

`noble_floaters` holds the 25 floater rows (17 drillships, 8 semisubmersibles) of the fleet table in Item 1 of Noble's 2025 annual report (S11, printed page 9, at 2026-02-12), as printed, in print order. Footnote (1) defines the water depth rating as the maximum water depth for which the rig was designed for drilling operations. Year built is kept as printed text, because two rows print two years (Ocean Apex 1976/2014, Noble Endeavor 1975/2006) and the report does not say what the second year is. S11 prints no BOP pressure rating, so these rows say nothing about 15K or 20K capability. The six jackup rows and rigs under bareboat charter are not included.

| Section | Rigs | Water depth rating (ft) | Drilling depth capacity (ft) |
|---|---|---|---|
| Drillships | 15 | 12,000 | 40,000 |
| Drillships | 2 (Globetrotter I and II) | 10,000 | 30,000 |
| Semisubmersibles | 4 (Deliverer, Developer, Discoverer, Courage) | 10,000 | 40,000 |
| Semisubmersibles | 2 (Endeavor, GreatWhite) | 10,000 | 35,000 |
| Semisubmersibles | 1 (Ocean Apex) | 6,000 | 30,000 |
| Semisubmersibles | 1 (Patriot) | 1,500 | 20,000 |

Table: S11 Noble floaters by rating.

`other_contractor_floaters` holds the 14 floater rows of the Valaris fleet status report (S7, printed page 3), as printed: 10 drillships under Drillships, 3 under Stacked (all Spain) and VALARIS MS-1 under Semisubmersible (Malaysia, warm stacked). VALARIS DS-15 is listed under Drillships with the comment "Rig is warm stacked in Las Palmas, Spain" and a later contract. S7 gives no BOP pressure rating, water depth rating or generation, so these rows say nothing about 15K or 20K capability.

| Design | Rigs | Year delivered |
|---|---|---|
| GustoMSC P10000 | DS-15, DS-16, DS-17, DS-18 | 2014–2015 |
| Samsung GF12000 | DS-8, DS-9, DS-10 | 2015–2017 |
| Samsung 96K | DS-4, DS-7 | 2010–2013 |
| DSME 12000 | DS-11, DS-12, DS-13, DS-14 | 2013–2023 |
| F&G ExD Millennium, Moored | MS-1 | 2011 |

Table: S7 Valaris floaters by design.

`other_contractor_contracts` holds the 16 contract rows printed against the Valaris drillships on S7 page 3, in print order. S7 footnote 2 omits a day rate where confidentiality provisions restrict disclosure; only the first VALARIS DS-8 row (Brazil, Dec 23 to Dec 26) carries one, $428,000. The other 15 rows are `not_disclosed`. The first VALARIS DS-18 row is a letter of award, which S7 excludes from contract backlog. Two-digit years are read as 20YY. Customer names, total contract values and comments are not transcribed, and no average or trend is derived from one disclosed rate.

Utilization (operating days over rig calendar days) and revenue efficiency (revenue over maximum revenue) are different measures. The issue's 93–97% utilization range is not reproduced by S8 utilization, which spans 64.7–82.1% in these quarters; S8 revenue efficiency spans 95.7–97.6%.

Footnote 1 in both reports covers dayrate changes from cost escalation or de-escalation; that explains the small S2-to-S1 movements. The Atlas gap between Jul-27 and Jun-28 has no published contract in S1.

S5 prints only the Poseidon URL and remarks “same path pattern, rig name substituted”; no additional URL is constructed. Pages S1–S7 were not opened for the research-note transcription; S8 was opened, and S7 was opened on 2026-12-25 for `other_contractor_floaters` and on 2026-12-26 for `other_contractor_contracts`.

| Issue task or gap | Disposition |
|---|---|
| Marketed supply by year | Not delivered; not researched in this pass |
| Fleet-level utilization | Three contractors only: `fleet_operating_statistics` (S8, Transocean), `other_contractor_operating_statistics` (S9, Noble floaters) and `other_contractor_contract_revenue_statistics` (S10, Seadrill economic utilization). Market-wide utilization not delivered |
| Drilling-versus-intervention split and intervention-vessel counts | Not delivered; intervention-vessel counts were not researched in this pass |
| Other contractors and semisubmersibles | Valaris floaters: `other_contractor_floaters` and `other_contractor_contracts` (S7), without ratings. Noble floaters: `noble_floaters` (S11), with water depth and drilling depth ratings but no BOP rating. Noble contracts, Seadrill rig rows and other contractors not delivered |
| Unverified items | Retained only in `not_verified`; not model inputs |
| Model integration | Left for later |

Table: remaining issue scope.

`udw_rig_riser_systems.yml` holds the marine riser and riser tensioner rows of the same nine rigs, read from the S3 to S5 spec sheets on 2026-12-26 (HTTP Last-Modified 2026-03-13 for every sheet). Each row keeps the sheet's text beside its numbers; `src/digitalmodel/riser_database/drilling_rig_interface.py` reads it into the rig-interface rows.
