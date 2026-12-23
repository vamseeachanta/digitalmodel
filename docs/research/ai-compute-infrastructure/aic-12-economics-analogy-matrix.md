# AIC-12 Economics ladder and analogy matrix, unit to mega-project

Issue: #5855. Work package AIC-12 of `PROGRAM.md`. Checked 22 Dec 2026. Levels: L0 to L7.

## Executive summary

An AI campus costs about USD 35,000 to 60,000 per kW of IT load all-in, and the IT equipment is most of it. Bernstein puts it at about USD 35 billion per GW [S5], Epoch AI at USD 37.9 billion per GW of IT capacity [S6] and USD 44 billion per GW of server power [S7], and NVIDIA at USD 50 to 60 billion per GW [S5].

The facility costs USD 11,400 to 17,600 per kW of IT [S6, S8]. That covers the building, power chain and cooling, and it is 30 % of up-front capital in the Epoch model (computed). Mechanical and electrical plant together are close to one third of capex [S5]. Thermal management alone is about 4 % [S5], and the cooling inside a liquid-cooled rack is about 1 % of the rack price (computed from [S3]).

Spread over the asset lives, the levelized cost of compute is about USD 1.6 per GPU-hour available. Per GPU-hour used at 71 % utilisation, it is about USD 2.3. These are computed from the Epoch total cost of ownership of USD 8.5 million per MW-year [S6] and 600 GB200 GPUs per MW [S4]. Electricity is only about 7 % of that cost [S6]. Servers, recovered over a five-year life, are 59 % of it [S6].

So power and cooling decide whether a site can be built and how fast. IT refresh and utilisation decide the unit cost. For the alternative sites, land sites with air or direct liquid cooling are at TRL 9. The underwater pod reached about TRL 7 with Natick [S14]. A single orbital GPU flew in November 2025 [S13], but a megawatt in orbit is still TRL 3 to 4.

In the analogy matrix, the closest economic analogue is a long-life hull with short-life topsides. The facility lasts 14 years and the IT 5 [S6], so the IT is bought about three times over the facility's life. The digitalmodel thermal, power-campus, field-development and floating-wind economics modules already cover most of the screening.

Tables with full inputs are in `aic-12-economics-analogy-matrix.records.yaml`.

## Basis

- Money is USD, nominal, in the year of each source. There is no currency conversion and no escalation between years.
- "Per kW" means per kW of IT load unless stated. Epoch states its campus as 1 GW of IT capacity [S6]. Bernstein's per-GW basis is not stated in the article [S5].
- A value marked *computed* is arithmetic on cited inputs, and the inputs are shown. A value marked *claim* is a vendor or analyst statement that has not been checked against an independent source.
- Sources with `status: located_not_read` in the sources file were seen only as search results. Their values are flagged where used.

## Findings: the economics ladder

### L0 chip and package

- An H100 SXM sells for about USD 27,000 and costs about USD 3,320 to make, an 88 % gross margin [S1] (claim, an analyst consensus estimate with stated accuracy of ±15 to 20 %).
- The H100 SXM has a TDP of up to 700 W [S2]. That makes the purchase price USD 38,600 per kW of chip power and the manufacturing cost USD 4,740 per kW. Both are *computed*: 27,000 / 0.7 and 3,320 / 0.7.
- HBM is 30 to 64 % of the manufacturing cost of an accelerator, and advanced packaging adds USD 300 to 2,000 per chip [S1] (claim).
- A GB200 superchip is estimated at USD 14,200 to make and USD 65,000 to sell [S1] (claim). HSBC put it at USD 60,000 to 70,000 [S4].
- At chip level, the cost is set by margin and memory, not by heat. The chip's own cooling hardware is a small part of its price; the AIC-01 and AIC-03 notes give the thermal side.

### L1 server and tray

- In 2023, SemiAnalysis put an HGX H100 server bought with 13 % debt at an all-in cost of USD 1.525 per GPU-hour [S9].
- In the stylized Epoch campus, servers are 56 % of up-front capital (USD 21,188 million of 37,883 million) and 59 % of annualized cost [S6]. The shares are *computed* from the Epoch table.

### L2 rack

- HSBC put a GB200 NVL72 rack at about USD 3 million in May 2024 [S4] (claim). At about 120 kW per rack [S4], that is USD 25,000 per kW (*computed*: 3,000,000 / 120).
- Purchase orders put a GB300 NVL72 rack at just under USD 5.0 million without an in-rack CDU, and about USD 5.68 million deployed [S3] (claim). At 132 to 140 kW [S3], the deployed rack is about USD 41,800 per kW (*computed*: 5.68 million / 136 kW, the mid-point).
- Bernstein splits a GB200 NVL72 rack-equivalent of USD 5.9 million into USD 3.4 million of compute hardware and USD 2.5 million of physical infrastructure [S5] (claim).
- In-rack liquid-cooling content was about USD 42,000 per rack on GB200, USD 50,000 on GB300 and about USD 56,000 on Vera Rubin [S3], as estimated by Morgan Stanley. That is 1.0 % of a USD 5.0 million GB300 rack and 1.4 % of a USD 3 million GB200 rack (*computed*).

### L3 row and pod, L4 hall and building

- Cushman & Wakefield gives an average greenfield development cost of USD 17.6 million per MW for the most modern facilities in the United States. This is 21 % higher than in its previous guide [S8]. Trade press reports the United States range as USD 8.9 to 23.3 million per MW, excluding the chips and GPUs [S25] (located, not read).
- In APAC, the 2026 range is USD 7.9 to 19.2 million per MW [S24] (located, not read).
- The Epoch facility cost is USD 11,433 million per GW of IT, or USD 11,400 per kW [S6].
- Colocation for a GB300 rack was quoted at USD 196 per kW-month in the second half of 2025 [S3]. That is USD 2,352 per kW-year (*computed*: 196 × 12).

### L5 campus

- Up-front capital for the Epoch 1 GW campus is USD 37,883 million [S6]. The breakdown is servers 21,188, facility 11,433, network 4,925, land 172 and utility works 164 (USD million). The components sum to 37,882; the published total is used.
- Epoch's data-centre hub gives USD 44 billion per GW of server power, and about USD 30 billion per GW of total facility power [S7].
- Bernstein gives about USD 35 billion per GW. NVIDIA's own figure is USD 50 to 60 billion [S5] (claim).
- Annual operating cost for the Epoch campus is USD 907 million [S6]. Energy is USD 594 million of it (65 %, *computed*), then taxes 143, maintenance 120, labour 40 and water 6.
- The energy line can be checked. 1 GW × PUE 1.14 × 8,760 h × 71 % utilisation × USD 0.0834 per kWh gives USD 591 million (*computed* from the Epoch inputs [S6]).
- Bernstein's USD 1.3 billion per year at USD 0.15 per kWh [S5] corresponds to 8.7 TWh per year (*computed*: 1.3 billion / 0.15). That is about 1 GW running continuously.
- The United States average industrial electricity price was 9.16 cents per kWh in October 2026, and the commercial price was 14.06 cents [S11].

### L7 levelized cost of compute

The levelized cost of compute (LCOC) here is the annualized cost of ownership divided by GPU-hours.

- The Epoch annualized cost is USD 8.5 million per MW-year [S6]: capital recovered with factors of 0.24 for IT over 5 years and 0.13 for the facility over 14 years, plus operating cost.
- A GB200 NVL72 rack has 72 GPUs at about 120 kW [S4], so 1 MW holds 600 GPUs (*computed*: 1,000 / 120 × 72).
- LCOC is USD 1.62 per GPU-hour available. *Computed*: 8.5 million / (600 × 8,760).
- At 71 % utilisation [S6], it is USD 2.28 per GPU-hour used (*computed*).
- The energy part of that is USD 0.16 per GPU-hour. *Computed*: 120 / 72 × 1.14 = 1.9 kW per GPU, at USD 0.0834 per kWh. That is about 10 % of the LCOC.
- For comparison, fal lists GB200 rental at USD 5.89 to 9.99 per GPU-hour [S4] (claim). Market H100 indices read USD 2.93 to 3.65 per GPU-hour in December 2026 [S21] (located, not read).
- Rental above LCOC is margin and utilisation risk. The size of the gap is not established, because the rental and cost figures come from different chips and sources.
- The Epoch sensitivity: an IT life of 3 years raises the annual cost to about USD 12 billion per GW, and 7 years lowers it to about USD 7 billion [S6].

LCOC is most sensitive to IT price, IT life and utilisation. It is least sensitive to the electricity price.

### Shares of capex and opex taken by power and cooling

| Basis | Power chain | Cooling | Source |
|---|---|---|---|
| Campus capex, Bernstein | generators and turbines ~6 %, transformers ~5 %, UPS ~4 %; mechanical and electrical "close to one-third" in total | thermal management (air and liquid) ~4 % | [S5] |
| Campus capex, Epoch | facility (power, cooling, shell) 30 % of up-front capex; not split further | included in facility | [S6], computed |
| Rack price | power shelves not separated | in-rack liquid cooling 1.0 to 1.4 % | [S3], computed |
| Annualized cost, Epoch | energy 7.0 % of annualized cost; 65 % of opex | water 0.1 %; cooling energy is inside the PUE of 1.14 | [S6], computed |

*Table 1. Shares of capex and opex for power and cooling. Percentages are of the stated basis.*

A cooling cost does not mean the same thing in each row. In-rack cooling is a small price item, while the facility heat-rejection plant sits inside the "facility" or "mechanical and electrical" figure. No public source read here splits the facility figure into power and cooling for an AI campus. That is an open question below.

## Findings: siting options compared

| Option | Level | TRL (assessed) | Evidence for the TRL | Economic position |
|---|---|---|---|---|
| Land hall, air cooled | L4 | 9 | Industry standard. The 2024 surveyed average PUE was about 1.56 [S10] (located, not read) | Facility USD 7,900 to 23,300 per kW [S24, S25] (located); United States average USD 17,600 [S8] |
| Land hall, direct liquid cooling | L2 to L4 | 9 | GB200 and GB300 NVL72 racks ship liquid cooled at 120 to 140 kW [S3, S4]. GPU-cloud PUE about 1.25 [S9] | In-rack cooling ~1 % of rack [S3] |
| Land, seawater or lake cooling | L5 | 9 (assessed) | Operating sites are covered in AIC-07 | Saves chiller energy; energy is 7 % of LCOC [S6] |
| Underwater pod | L6 | 7 | Natick Phase 2: 864 servers, 117 ft deep, two years; failure rate one eighth of land [S14]. Chinese commercial units in AIC-08 | No public cost per kW found |
| Floating barge or hull | L6 | 7 to 8 (assessed) | Projects are covered in AIC-09 | No public cost per kW found |
| Orbital, single node | L6 | 7 | Starcloud-1: 60 kg, one H100, launched 2 Nov 2025 [S13] | Not a cost case |
| Orbital, MW-scale constellation | L6, L7 | 3 to 4 | Google Suncatcher is a design study with an 81-satellite illustrative cluster. TPU radiation test: no hard failure to 15 krad(Si) [S12] | Parity is claimed at launch below USD 200 per kg by the mid-2030s [S12] |

*Table 2. Siting options with assessed TRL. TRL scale per NASA [S15]: 7 is a prototype in the operating environment, 9 is proven in operation.*

The orbital break-even can be checked with simple arithmetic. Terrestrial energy for 1 kW of IT is USD 833 per kW-year (*computed*: 8,760 h × 1.14 × USD 0.0834 per kWh, the Epoch inputs [S6]). Over a 5-year IT life, that is USD 4,164 per kW.

At USD 200 per kg [S12], launch alone matches that energy bill only if the orbital system weighs 20.8 kg per kW of IT or less, that is at least 48 W per kg (*computed*). The figure covers launch only. It ignores the radiator, array and spacecraft cost, and it ignores the IT itself, which costs about USD 26,000 per kW on the ground and must be bought anyway [S6] (*computed*: (21,188 + 4,925) / 1,000).

So orbital siting attacks the cheapest line of the LCOC, which is energy at 7 %. AIC-10 holds the full mass budget.

## Analogy matrix

The matrix maps each AI compute level to an engineering analogue in offshore, subsea, process or space work. It gives the shared physics, the shared economic pattern, and the digitalmodel modules and CFD cases that apply. Rows with sources are in the records file.

| AI compute item | Analogue | Engineering parallel | Economic parallel | digitalmodel modules | CFD case |
|---|---|---|---|---|---|
| Cold plate on a 700 to 1,200 W chip (L0, L1) | Process plate-fin and printed-circuit heat exchangers | Laminar channel flow, fin efficiency, spreading resistance | Small hardware cost against a high-value heat source: in-rack cooling ~1 % of rack [S3] | `thermal.cold_plate`, `thermal.lumped_network` | HT-03, HT-05, HT-06 |
| Rack with CDU and manifold (L2) | Subsea manifold and jumper system | Flow balance, quick-disconnect leaks, pressure drop | Standard skids bought in volume | `subsea` (manifolds, jumper_tools), `process_piping.line_sizing` | HT-06 |
| Hall air path and containment (L4) | Machinery space and module HVAC on an FPSO | Recirculation, bypass, inlet temperature limits | Shell and fit-out are a minority of capex [S5] | `thermal.datacenter` (rack air flow, RCI, RTI) | HT-07 to HT-10 |
| Immersion tank (L1, L2) | Transformer oil cooling and process vessels | Natural and forced convection in a dielectric liquid | Fluid cost and the PFAS exit (AIC-03) | `thermal.lumped_network` | HT-11 |
| Campus power chain (L5) | Offshore platform power and electrical system | Load steps, islanding, BESS ride-through | Mechanical and electrical plant ~1/3 of capex [S5]; equipment lead time sets schedule | `power.datacenter`, `power.microgrid` | none |
| Gigawatt campus (L5, L7) | LNG train | Process plant on a utility-scale energy supply | Liquefaction USD 500 to 2,114 per t/yr; conversions cheapest, Prelude dearest [S16] | `economics.lng_terminal_cost`, `power.datacenter.campus_cost` | none |
| Gigawatt campus (L5, L7) | Nuclear plant | GW-scale grid connection | Vogtle 3 and 4 about USD 15,200 per kW (*computed*: USD 34 billion / 2,234 MW [S18], located) against an AI facility of USD 11,400 to 17,600 per kW [S6, S8] | `power.datacenter.campus_economics` | none |
| Gigawatt campus (L5, L7) | Offshore wind farm | Grid export, cable and substation | Fixed-bottom USD 5,411 per kW, floating USD 7,349 per kW (2024 edition [S17], located) | `wind_energy.costing`, `floating_wind.economics` | none |
| Campus with 5-year IT on a 14-year facility (L7) | FPSO: long-life hull with topsides and wells renewed | Life-extension and refit of a fixed asset | The IT is bought about three times in a facility life [S6] (computed: 14 / 5) | `field_development.economics`, `field_development.capex_estimator`, `power.datacenter.campus_economics` | none |
| Underwater pod (L6) | Subsea pressure vessel and manifold | External pressure, cathodic protection, heat loss to seawater | Retrieval cost set by vessel day rates | `thermal.natick`, `cathodic_protection`, `subsea`, `weather_window` | HT-14 |
| Seawater intake pipe (L5, L6) | Riser or OTEC cold-water pipe | VIV, collapse, installation | Pipe is a large share of SWAC capex (AIC-07) | `viv_screening`, `riser`, `installation` | none |
| Floating data centre (L6) | FPSO, FLNG, accommodation barge | Motions and IT shock limits, moorings, fire | FLNG conversions USD 500 to 640 per t/yr against newbuild USD 1,054 [S16] | `hydrodynamics`, `naval_architecture`, `dynmoor_mooring`, `technical_safety.fire_heat_load` | none |
| Orbital cluster (L6, L7) | Spacecraft thermal and power | Radiator view factors, Stefan-Boltzmann rejection, radiation | Launch USD per kg learning curve [S12] | `thermal.lumped_network` (radiation term) | none |
| Mega-project delivery (L7) | Any megaproject | Schedule-driven by long-lead equipment | 9 in 10 megaprojects overrun cost [S19] (located) | `uncertainty`, `parametrics`, `field_development.timeline` | none |

*Table 3. Analogy matrix. A module listed applies to the screening of the engineering parallel; none of them has been validated against an AI compute data set.*

## Engineering view

- Heat is cheap to remove and expensive to fail to remove. In-rack cooling is about 1 % of the rack price [S3]. One hour of a 72-GPU rack lost to a cooling trip forgoes about USD 117 of cost of ownership (*computed*: USD 1.62 per GPU-hour × 72), or USD 2,800 per rack-day. About 18 rack-days of lost time equal the USD 50,000 in-rack cooling content of one GB300 rack [S3] (*computed*: 50,000 / 2,800). Ride-through is covered in AIC-04.
- The facility, at USD 11,400 to 17,600 per kW [S6, S8], is in the same range as a nuclear plant per kW (about USD 15,200, located [S18]) and above offshore wind at USD 5,400 to 7,300 [S17] (located). Its life is shorter.
- The offshore analogues are strongest for the fluid systems: manifolds, quick disconnects, seawater intakes and subsea housings. digitalmodel already covers these at screening level.

## Economic view

- Depreciation of IT equipment is the largest line: servers 59 % and network 14 % of annualized cost [S6] (*computed*). So the economics behave like short-life drilling or well capex, not like the long-life plant around them.
- Power is a gate, not a cost. Energy is 7 % of annualized cost [S6], but a campus without power earns nothing. The campus economics module in digitalmodel models this as a delay of the power date.
- Siting options that save energy or cooling capital, such as seawater, subsea or orbit, act on 7 % (energy) plus part of 16 % (facility) of annualized cost [S6] (*computed*). They pay only if they do not raise IT failure, refresh or utilisation costs. Natick's one-eighth failure rate [S14] is the only public evidence that they might lower them.
- Mega-project base rates apply to the facility and power. The IT is a supply-chain purchase with its own lead times.

## Open questions

1. What is the split of AI-campus facility capex between the power chain, heat rejection and the shell? Bernstein gives line items [S5]. The McKinsey report "Beyond compute" [S26] was located but could not be read (timeout); it is the next source to read.
2. What is the cost per kW of an underwater or floating data centre? No public figure was found for Natick, Highlander or Nautilus.
3. FPSO capex per barrel per day from recent awards: the search found contract values without capacities. It is needed to put a number on the FPSO row of Table 3.
4. What GPU-hour rental index fits a single basis? The sources mix on-demand, spot, H100 and GB200 rates.
5. Bernstein's per-GW basis is not stated (IT or facility power). It changes the per-kW figure by about 1.3 times, the facility-to-IT power ratio given by Epoch [S7].

## Continual improvement

- **Check next.**
  - Read the Cushman & Wakefield full guide and the Turner & Townsend 2025-26 index for an electrical and mechanical split.
  - Confirm the located-only values: NREL [S17], Vogtle [S18], Flyvbjerg [S19], H100 index [S21] and Uptime PUE [S10].
  - Match the per-kW rack figures with AIC-04 and AIC-05, and the campus figures with AIC-11, in the digest pass.
- **What would change the conclusions.**
  - An IT life of 7 years or more, accepted by auditors, would cut LCOC by about 18 % [S6] (*computed*: 7 / 8.5 = 0.82). That would raise the weight of energy and facility in the cost.
  - Electricity above about USD 0.30 per kWh would make energy more than a quarter of LCOC. *Computed*: at 0.30, energy is 0.57 per GPU-hour against a LCOC of about 2.0.
  - Launch below USD 200 per kg with an orbital system lighter than about 21 kg per kW would make orbit match terrestrial energy cost (computed above), but not the IT cost.
  - A published facility cost for a subsea or floating unit would place the L6 rows on the ladder.
