# Project Natick: public data used for the recreation

The undersea data center test is Microsoft Project Natick. No Google undersea
data center test was found in public sources. Google's related work is a land
data center at Hamina, Finland, cooled with seawater from the Gulf of Finland,
and a 2009 patent for a floating, seawater-cooled "water-based data center".
Neither is a submerged test. The 2013 Google barges were described by Google
as an interactive technology space.

Sources were retrieved on 16 Dec 2026. Quoted values are verbatim.

## Phase 2 (Northern Isles, Orkney, June 2018 to July 2020)

| Item | Published value | Source |
|---|---|---|
| Vessel | "12.2 m long and 2.8 m in diameter"; steel pressure vessel, about the size of a 40 ft ISO container | [Natick facts and figures](https://www.microsoft.com/en-us/research/project/natick/facts-and-figures/) |
| Subsea base | "14.3 m long and 12.7 m wide"; ballast-filled triangular base | facts and figures; [Microsoft news, 2018](https://news.microsoft.com/en-au/features/under-the-sea-microsoft-tests-a-datacenter-thats-quick-to-deploy-could-provide-internet-connectivity-for-years/) |
| IT load | "240 kW" ("just under a quarter of a megawatt ... at full capacity") | facts and figures; Microsoft news, 2018 |
| Payload | "12 racks containing 864 standard Microsoft datacenter servers with FPGA acceleration and 27.6 petabytes of disk" | facts and figures |
| Atmosphere | "One atmosphere of dry nitrogen" | facts and figures |
| Design life | Up to five years without maintenance | facts and figures |
| Power and data | One cable from the Orkney grid (stated as 100 % renewable), power and fibre | Microsoft news, 2018 |
| Cooling | Seawater piped "through radiators on the back of each rack" and back to the sea; submarine heat exchange method adapted by Naval Group; no water consumed | Microsoft news, 2018; [Data Center Knowledge, 2018](https://www.datacenterknowledge.com/hyperscalers/why-microsoft-thinks-underwater-data-centers-may-cost-less) |
| Cold aisle | "The cold-aisle temperature is currently 12C" (at deployment, June 2018) | Data Center Knowledge, 2018 |
| Depth | "117 feet" (35.7 m), rock slab seafloor | Microsoft news, 2018; [Microsoft Source, 2020](https://news.microsoft.com/source/features/sustainability/project-natick-underwater-datacenter/) |
| Site | European Marine Energy Centre (EMEC), off Stromness, Orkney | [Phase 2 timeline](https://www.microsoft.com/en-us/research/project/natick/phase-2-timeline/) |
| Tidal current | "up to nine miles per hour at peak intensity" (about 4 m/s, peak, surface) | Microsoft news, 2018 |
| Seawater temperature | Not given by Microsoft ("consistently cold"). Third-party surface climatology for Orkney: about 7 C (February) to 13 C (August) | [seatemperature.info](https://seatemperature.info/orkney-water-temperature.html) |
| Discharge warming | Discharge "a fraction of a degree warmer than ambient"; "undetectable" a few metres downstream | [The Register, 2020](https://www.theregister.com/2020/09/14/natick_back/) |
| Retrieval | 9 July 2020 | Phase 2 timeline |
| End of project | Microsoft confirmed in 2024 that Natick was inactive | [Tom's Hardware, 2024](https://www.tomshardware.com/desktops/servers/microsoft-shelves-its-underwater-data-center) |

Table 1. Phase 2 published values.

## Reliability result

- Microsoft: the failure rate was "one-eighth that of the land-based control
  group" ([Microsoft Source, 2020](https://news.microsoft.com/source/features/sustainability/project-natick-underwater-datacenter/);
  [Natick project page](https://www.microsoft.com/en-us/research/project/natick/)).
- Counts reported in the press: 6 of 855 servers failed in the sea (0.7 %),
  against 8 of 135 in the land control (5.9 %)
  ([Tom's Hardware, 2024](https://www.tomshardware.com/desktops/servers/microsoft-shelves-its-underwater-data-center)).
  Early coverage said 8 failed in the sea; later reports corrected this to 6.
  The land control size (135) is not confirmed by a Microsoft source. The
  land control location is not named; Microsoft calls it "a replica datacenter
  on land" running the same workloads.
- Reasons given are hypotheses, not confirmed results: the dry nitrogen
  atmosphere is less corrosive than oxygen; no people "bumping and jostling"
  components; stable cold temperature. Failed servers and cables were sent to
  Redmond for analysis. No analysis has been published.

## Phase 1 (Leona Philpot, off California, August to December 2015)

| Item | Published value | Source |
|---|---|---|
| Size and mass | "10 feet by 7 feet"; "38,000-pound container" | [Microsoft news, 2016](https://news.microsoft.com/features/microsoft-research-project-puts-cloud-in-ocean-for-the-first-time/) |
| Duration | 105 days | [Natick Phase 1](https://www.microsoft.com/en-us/research/project/natick/project-natick-phase-1/) |
| Depth | 11 m (IEEE Spectrum); 30 ft in other reports | [IEEE Spectrum](https://spectrum.ieee.org/want-an-energyefficient-data-center-build-it-underwater) |
| Water temperature | 14 to 18 C | IEEE Spectrum |
| PUE | 1.07, against 1.125 for Microsoft's newest land data centers | Data Center Knowledge |
| Cooling loop | Rack air-to-liquid heat exchangers, pumped to external exchangers | IEEE Spectrum |
| Warming estimate | "a few thousandths of a degree warmer at most" a few metres downstream (an estimate, not a measurement) | IEEE Spectrum |

Table 2. Phase 1 published values.

## Patents

- United States patent 9,801,313 B2, "Underwater container cooling via integrated heat
  exchanger": heat-exchange passages in the pressure shell wall
  ([Google Patents](https://patents.google.com/patent/US9801313)).
- United States patent 9,844,167 B2, cooling via an external heat exchanger
  ([Google Patents](https://patents.google.com/patent/US9844167)).
- United States patent 9,913,409 B2, "Intrusion detection for submerged datacenters"; the
  description covers coils, radiators, pumps and the hull as a heat path
  ([Google Patents](https://patents.google.com/patent/US9913409B2/en)).

## Not public

Hull wall thickness, steel grade and mass; heat exchanger and pump
specifications; seawater flow and inlet and outlet temperatures; internal air
and component temperatures over time (only the 12 C cold aisle at deployment);
humidity and nitrogen purity; Phase 2 PUE; actual IT load over time (240 kW is
the rating); measured site seawater temperature and near-bed current; the land
control site; and the failure analysis.
