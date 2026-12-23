# AIC-12 Economics ladder and analogy matrix, unit to mega-project

Issue: #5855. Work package AIC-12 of `PROGRAM.md`. Checked 22 Dec 2026, revised after the second reader's review. Levels: L0 to L7.

## Executive summary

An AI campus costs about USD 37,900 per kW of IT load all-in in the Epoch model, and the IT equipment is most of it [S6]. The other benchmarks use different power bases, so they are reported separately. Epoch's hub gives USD 44 billion per GW of server power and about USD 30 billion per GW of facility power [S7]. Bernstein's USD 35 billion per GW and NVIDIA's USD 50 to 60 billion per GW [S5] do not state whether the GW is IT or facility power. If Bernstein's GW is facility power at Epoch's illustrative 1.3 facility-to-IT ratio [S7], its figure is USD 45,500 per kW of IT, not 35,000 (*computed*: 35,000 × 1.3).

The facility costs about USD 11,400 per kW of IT in the Epoch model [S6]. Cushman & Wakefield's average for the United States and Canada is USD 17.6 million per MW, or USD 17,600 per kW, excluding chips and GPUs, but the release does not say whether the MW is IT or facility power [S28]. That covers the building, power chain and cooling, and it is 30 % of up-front capital in the Epoch model (computed). Mechanical and electrical plant together are close to one third of capex [S5]. Thermal management alone is about 4 % [S5], and the cooling inside a liquid-cooled rack is about 1 % of the rack price (computed from [S3]).

Spread over the asset lives, the levelized cost of compute is about USD 1.6 per GPU-hour available. Per GPU-hour used at 71 % utilisation, it is about USD 2.3. These are computed from the Epoch total cost of ownership of USD 8.5 million per MW-year [S6] and 600 GB200 GPUs per MW [S4]. Energy is about 7 % of that cost on either basis (*computed*: USD 0.158 of 2.28 per GPU-hour used, or 0.113 of 1.62 per GPU-hour available) [S6]. Servers, recovered over a five-year life, are 59 % of it [S6].

So power and cooling decide whether a site can be built and how fast. IT refresh and utilisation decide the unit cost. For the alternative sites, land sites with air or direct liquid cooling are at TRL 9. The underwater pod reached about TRL 7 with Natick [S14]. A single orbital GPU flew in November 2025 [S13], but a megawatt in orbit is still TRL 3 to 4.

In the analogy matrix, the closest economic analogue is a long-life hull with short-life topsides. The facility lasts 14 years and the IT 5 [S6], so the IT is bought about three times over the facility's life. The digitalmodel thermal, power-campus, field-development and floating-wind economics modules already cover most of the screening.

Tables with full inputs are in `aic-12-economics-analogy-matrix.records.yaml`.

## Basis

- Money is USD, nominal, in the dollar year each source states. Where a source states none, its publication year is used. The NREL wind values [S17] are 2023 USD. There is no currency conversion and no escalation between years.
- Each benchmark keeps its source's geographic scope.
- "Per kW" means per kW of IT load unless stated. Epoch states its campus as 1 GW of IT capacity [S6]. Epoch's hub reports per GW of server power and per GW of facility power [S7]. Bernstein's and NVIDIA's per-GW basis is not stated in the article [S5]. Cushman & Wakefield's per-MW basis is not stated in its release or landing page [S28, S8]; the full guide was not read.
- LCOC is given per GPU-hour *available* (all installed hours) or per GPU-hour *used* (at 71 % utilisation). Every share of LCOC uses the same denominator for the part and the whole.
- A value marked *computed* is arithmetic on cited inputs, and the inputs are shown. A value marked *claim* is a vendor or analyst statement that has not been checked against an independent source.
- Sources with `status: located_not_read` in the sources file were seen only as search results. Their values are flagged where used.

## Findings: the economics ladder

### L0 chip and package

- An H100 SXM sells for about USD 27,000 and costs about USD 3,320 to make, an 88 % gross margin [S1] (claim, an analyst consensus estimate with stated accuracy of ±15 to 20 %).
- The H100 SXM has a TDP of up to 700 W [S2]. That makes the purchase price USD 38,600 per kW of chip power and the manufacturing cost USD 4,740 per kW. Both are *computed*: 27,000 / 0.7 and 3,320 / 0.7.
- HBM is 30 to 64 % of the manufacturing cost of an accelerator, and advanced packaging adds USD 300 to 2,000 per chip [S1] (claim). The same source's GB200 table gives USD 2,200 for packaging, and its listed parts do not sum to its totals, so these remain estimates.
- A GB200 superchip is estimated at USD 14,200 to make and USD 65,000 to sell [S1] (claim). HSBC put it at USD 60,000 to 70,000 [S4].
- At chip level, the cost is set by margin and memory, not by heat. The chip's own cooling hardware is a small part of its price; the AIC-01 and AIC-03 notes give the thermal side.

### L1 server and tray

- In 2023, SemiAnalysis put an HGX H100 server financed at a 13 % interest rate at an all-in cost of USD 1.525 per GPU-hour [S9].
- In the stylized Epoch campus, servers are 56 % of up-front capital (USD 21,188 million of 37,883 million) and 59 % of annualized cost [S6]. The shares are *computed* from the Epoch table.

### L2 rack

- HSBC put a GB200 NVL72 rack at about USD 3 million in May 2024 [S4] (claim). At about 120 kW per rack [S4], that is USD 25,000 per kW (*computed*: 3,000,000 / 120).
- Purchase orders put a GB300 NVL72 rack at just under USD 5.0 million without an in-rack CDU, and about USD 5.68 million deployed [S3] (claim). At 132 to 140 kW [S3], the deployed rack is about USD 41,800 per kW (*computed*: 5.68 million / 136 kW, the mid-point).
- Bernstein splits a GB200 NVL72 rack-equivalent of USD 5.9 million into USD 3.4 million of compute hardware and USD 2.5 million of physical infrastructure [S5] (claim).
- In-rack liquid-cooling content was about USD 42,000 per rack on GB200, USD 50,000 on GB300 and about USD 56,000 on Vera Rubin [S3], as estimated by Morgan Stanley. That is 1.0 % of a USD 5.0 million GB300 rack and 1.4 % of a USD 3 million GB200 rack (*computed*).

### L3 row and pod, L4 hall and building

- Cushman & Wakefield gives an all-in greenfield development cost averaging USD 17.6 million per MW across the United States and Canada for the most modern facilities, excluding chips and GPUs [S28]. That is USD 17,600 per kW (*computed*: 17.6 × 10⁶ / 1,000). The release does not define the MW (IT or facility power), so the per-kW basis is not established.
- Separately, construction cost per MW rose by an average of 21 % across the guide's markets since the previous edition (fourth quarter of 2024) [S28, S8]. The release does not give this as the growth of the 17.6 average.
- Trade press reports a range of USD 8.9 to 23.3 million per MW for the two countries combined [S27] (located, not read; the second reader confirmed the excerpt). None of these figures is an air-cooled-only sample.
- In APAC, the 2026 range is USD 7.9 to 19.2 million per MW, all cooling types [S24] (located, not read).
- The Epoch facility cost is USD 11,433 million per GW of IT, or USD 11,400 per kW [S6].
- Wing VC applies a North American wholesale colocation benchmark of USD 196 per kW-month (second half of 2025) to a GB300 rack [S3]. That is USD 2,352 per kW-year (*computed*: 196 × 12). It is a market benchmark; no GB300-specific colocation quote is established.

### L5 campus

- Up-front capital for the Epoch 1 GW campus is USD 37,883 million [S6]. The breakdown is servers 21,188, facility 11,433, network 4,925, land 172 and utility works 164 (USD million). The components sum to 37,882; the published total is used.
- On an IT basis this is USD 37,883 per kW of IT (*computed*: 37,883 × 10⁶ USD / 10⁶ kW) [S6].
- Epoch's data-centre hub gives USD 44 billion per GW of server power, and about USD 30 billion per GW of total facility power [S7]. These are two bases, not a range.
- Bernstein gives about USD 35 billion per GW. NVIDIA's own figure is USD 50 to 60 billion per GW [S5] (claim). Neither states whether the GW is IT or facility power. At 1.3 facility-to-IT [S7], USD 35 billion per GW of facility power is USD 45,500 per kW of IT (*computed*: 35,000 × 1.3); if the GW is IT, it is USD 35,000.
- Annual operating cost for the Epoch campus is USD 907 million [S6]. Energy is USD 594 million of it (65 %, *computed*), then taxes 143, maintenance 120, labour 40 and water 6.
- The energy line can be checked. 1 GW × PUE 1.14 × 8,760 h × 71 % utilisation × USD 0.0834 per kWh gives USD 591 million (*computed* from the Epoch inputs [S6]).
- Bernstein's USD 1.3 billion per year at USD 0.15 per kWh [S5] corresponds to 8.7 TWh per year (*computed*: 1.3 billion / 0.15). That is about 1 GW running continuously.
- The average United States industrial electricity price was 9.16 cents per kWh in October 2026, and the commercial price was 14.06 cents [S11].

### L7 levelized cost of compute

The levelized cost of compute (LCOC) here is the annualized cost of ownership divided by GPU-hours.

- The Epoch annualized cost is USD 8.5 million per MW-year [S6]: capital recovered with factors of 0.24 for IT over 5 years and 0.13 for the facility over 14 years, plus operating cost. Epoch's table implies 0.237 and 0.121 (*computed*: 5,021 / 21,188 and 1,387 / 11,433), so the reconciliation is approximate.
- A GB200 NVL72 rack has 72 GPUs at about 120 kW [S4], so 1 MW holds 600 GPUs (*computed*: 1,000 / 120 × 72).
- LCOC is USD 1.62 per GPU-hour available. *Computed*: 8.5 million / (600 × 8,760) = 1.6172.
- At 71 % utilisation [S6], it is USD 2.28 per GPU-hour used. *Computed*: 1.6172 / 0.71 = 2.2777.
- The energy part is USD 0.158 per GPU-hour used. *Computed*: 120 / 72 × 1.14 = 1.9 kW per GPU, × USD 0.0834 per kWh = 0.15846. Per GPU-hour available it is USD 0.113 (*computed*: 0.15846 × 0.71). On either basis energy is 7.0 % of LCOC (*computed*: 0.15846 / 2.27775 = 0.11251 / 1.61720 = 6.96 %).
- For comparison, fal's GB200 price table lists USD 9.99 per GPU-hour, with USD 5.89 as the lowest offer [S4] (claim). Only 9.99 is a list price. Market H100 indices read USD 2.93 to 3.65 per GPU-hour in December 2026 [S21] (located, not read).
- Rental above LCOC is margin and utilisation risk. The size of the gap is not established, because the rental and cost figures come from different chips and sources.
- The Epoch sensitivity: an IT life of 3 years raises the annual cost to about USD 12 to 13 billion per GW (the source gives both figures), and 7 years lowers it to about USD 7 billion [S6].

LCOC is most sensitive to IT price, IT life and utilisation. Among its main inputs it is least sensitive to the electricity price, because energy is 7 % of it; energy is nonetheless the largest operating cost item (USD 594 million of 907 million a year [S6]).

### Shares of capex and opex taken by power and cooling

| Basis | Power chain | Cooling | Source |
|---|---|---|---|
| Campus capex, Bernstein | generators and turbines ~6 %, transformers ~5 %, UPS ~4 %; mechanical and electrical "close to one-third" in total | thermal management (air and liquid) ~4 % | [S5] |
| Campus capex, Epoch | facility (power, cooling, shell) 30 % of up-front capex; not split further | included in facility | [S6], computed |
| Rack price | power shelves not separated | in-rack liquid cooling 1.0 to 1.4 % | [S3], computed |
| Annualized cost, Epoch | energy 7.0 % of annualized cost (594 / 8,511, USD million per year); 65 % of opex (594 / 907) | water 0.07 % (6 / 8,511); cooling energy is inside the PUE of 1.14 | [S6], computed |

*Table 1. Shares of capex and opex for power and cooling. Percentages are of the stated basis.*

A cooling cost does not mean the same thing in each row. In-rack cooling is a small price item, while the facility heat-rejection plant sits inside the "facility" or "mechanical and electrical" figure. No public source read here splits the facility figure into power and cooling for an AI campus. That is an open question below.

## Findings: siting options compared

| Option | Level | TRL (assessed) | Evidence for the TRL | Economic position |
|---|---|---|---|---|
| Land hall, air cooled | L4 | 9 | Industry standard. The 2024 surveyed average PUE was about 1.56 [S10] (located, not read) | All-type facility benchmarks, not air-only samples, in USD thousand per MW of an unstated basis (equal to USD per kW if the MW is IT): United States and Canada 8,900 to 23,300 [S27] (located), APAC 7,900 to 19,200 [S24] (located), United States and Canada average 17,600, excluding chips and GPUs [S28] |
| Land hall, direct liquid cooling | L2 to L4 | 9 | GB200 and GB300 NVL72 racks ship liquid cooled at 120 to 140 kW [S3, S4]. GPU-cloud PUE about 1.25 [S9] | In-rack cooling ~1 % of rack [S3] |
| Land, seawater or lake cooling | L5 | 9 (assessed) | Operating sites are covered in AIC-07 | Saves chiller energy; energy is 7 % of LCOC [S6] |
| Underwater pod | L6 | 7 | Natick Phase 2: 864 servers, 117 ft deep, two years; failure rate one eighth of land [S14]. Chinese commercial units in AIC-08 | No public cost per kW found |
| Floating barge or hull | L6 | 7 to 8 (assessed) | Projects are covered in AIC-09 | No public cost per kW found |
| Orbital, single node | L6 | 7 | Starcloud-1: 60 kg, one H100, launched 2 Nov 2025 [S13] | Not a cost case |
| Orbital, MW-scale constellation | L6, L7 | 3 to 4 | Google Suncatcher is a design study with an 81-satellite illustrative cluster. TPU radiation test: no hard failure to 15 krad(Si) [S12] | Parity is claimed at launch below USD 200 per kg by the mid-2030s [S12] |

*Table 2. Siting options with assessed TRL. TRL scale per NASA [S15]: 7 is a prototype in the operating environment, 9 is proven in operation.*

The orbital break-even can be checked with simple arithmetic, and the answer depends on the load assumed. Terrestrial energy for 1 kW of IT at continuous full load is USD 833 per kW-year (*computed*: 8,760 h × 1.14 × USD 0.0834 per kWh = 832.87, the Epoch inputs [S6]), or USD 4,164 per installed kW over a 5-year IT life. At the campus's 71 % utilisation [S6], the 5-year bill is USD 2,957 per installed kW (*computed*: 4,164.33 × 0.71).

At USD 200 per kg [S12], launch alone matches that energy bill only if the orbital system weighs at most 20.82 kg per kW of IT (48.03 W per kg) at full load, or 14.78 kg per kW (67.64 W per kg) at 71 % utilisation (*computed*: 4,164.33 / 200 and 2,956.67 / 200). The parity is an energy comparison only, as in [S12], which compares launch and operations with terrestrial electricity. It ignores the radiator, array and spacecraft cost, and it ignores the IT itself, which costs about USD 26,113 per kW on the ground and must be bought anyway [S6] (*computed*: (21,188 + 4,925) × 10⁶ USD / 10⁶ kW).

So orbital siting attacks the energy line, which is the largest operating cost item but only 7 % of the LCOC. AIC-10 holds the full mass budget.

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
| Gigawatt campus (L5, L7) | Nuclear plant | GW-scale grid connection | Vogtle 3 and 4 about USD 15,200 per kW (*computed*: USD 34 billion / 2,234 MW [S18], located; a 2023 estimate made while construction continued) against an AI facility of USD 11,400 per kW of IT [S6] or USD 17,600 per kW if Cushman & Wakefield's MW is IT power, which is not stated [S28] | `power.datacenter.campus_economics` | none |
| Gigawatt campus (L5, L7) | Offshore wind farm | Grid export, cable and substation | Fixed-bottom USD 5,411 per kW, floating USD 7,349 per kW, 2023 USD (NREL 2024 edition [S17]) | `wind_energy.costing`, `floating_wind.economics` | none |
| Campus with 5-year IT on a 14-year facility (L7) | FPSO: long-life hull with topsides and wells renewed | Life-extension and refit of a fixed asset | The IT is bought about three times in a facility life [S6] (computed: 14 / 5) | `field_development.economics`, `field_development.capex_estimator`, `power.datacenter.campus_economics` | none |
| Underwater pod (L6) | Subsea pressure vessel and manifold | External pressure, cathodic protection, heat loss to seawater | Retrieval cost set by vessel day rates | `thermal.natick`, `cathodic_protection`, `subsea`, `weather_window` | HT-14 |
| Seawater intake pipe (L5, L6) | Riser or OTEC cold-water pipe | VIV, collapse, installation | Pipe is a large share of SWAC capex (AIC-07) | `viv_screening`, `riser`, `installation` | none |
| Floating data centre (L6) | FPSO, FLNG, accommodation barge | Motions and IT shock limits, moorings, fire | FLNG conversions USD 500 to 640 per t/yr; the average for proposed United States Gulf Coast projects is USD 1,054 [S16] | `hydrodynamics`, `naval_architecture`, `dynmoor_mooring`, `technical_safety.fire_heat_load` | none |
| Orbital cluster (L6, L7) | Spacecraft thermal and power | Radiator view factors, Stefan-Boltzmann rejection, radiation | Launch USD per kg learning curve [S12] | none for orbital radiators: no standalone radiator calculation was found. `ansys.thermal_analysis.ThermalAnalysisGenerator.generate_radiation_bcs` writes radiation boundary conditions for an external APDL solver, and `thermal.lumped_network.node_temperature` takes an externally supplied resistance. For one idealized sink at steady state, Q_internal,max = ε σ A F (T⁴ − T_sink⁴) − Q_absorbed, with T in kelvin, σ = 5.670374419 × 10⁻⁸ W m⁻² K⁻⁴ [S29] and Q_absorbed the absorbed solar, albedo and planetary heating [S30, §7.1 Eq. (1)]. Example: 1 m², ε = F = 1, 300 K, 3 K sink radiates 459.30 W, leaving 359.30 W for internal heat when 100 W is absorbed (*computed*) | none |
| Mega-project delivery (L7) | Any megaproject | Schedule-driven by long-lead equipment | 9 in 10 megaprojects overrun cost [S19] (located) | `uncertainty`, `parametrics`, `field_development.timeline` | none |

*Table 3. Analogy matrix. A module listed applies to the screening of the engineering parallel; none of them has been validated against an AI compute data set.*

## Engineering view

- Heat is cheap to remove and expensive to fail to remove. In-rack cooling is about 1 % of the rack price [S3]. One hour of a 72-GPU rack lost to a cooling trip carries about USD 117 of allocated GB200 ownership cost (*computed*: USD 1.62 per GPU-hour × 72 = 116.64), or USD 2,799 per rack-day. About 18 rack-days of lost time equal the USD 50,000 in-rack cooling content of one GB300 rack [S3] (*computed*: 50,000 / 2,799.36 = 17.86). This compares allocated cost with cooling content; lost revenue or avoided cost is not established. Ride-through is covered in AIC-04.
- The facility, at USD 11,400 per kW of IT [S6] or USD 17,600 per kW for the United States and Canada if the MW is IT power, which is not stated [S28], is in the same range as a nuclear plant per kW (about USD 15,200, located [S18]) and above offshore wind at USD 5,400 to 7,300 (2023 USD) [S17]. Its life is shorter.
- The offshore analogues are strongest for the fluid systems: manifolds, quick disconnects, seawater intakes and subsea housings. digitalmodel already covers these at screening level.

## Economic view

- Capital recovery (depreciation plus financing) of IT equipment is the largest line: servers 59 % and network 14 % of annualized cost [S6] (*computed*). So the economics behave like short-life drilling or well capex, not like the long-life plant around them.
- Power is a gate, not a cost. Energy is 7 % of annualized cost [S6], but a campus without power earns nothing. The campus economics module in digitalmodel models this as a delay of the power date.
- Siting options that save energy or cooling capital, such as seawater, subsea or orbit, act on 7 % (energy) plus part of 16 % (facility) of annualized cost [S6] (*computed*). Judge them on total annualized cost per useful GPU-hour, counting every added cost and any loss of output; a higher IT failure, refresh or utilisation cost does not by itself rule a site out. Example, in USD million per year from the Epoch figures [S6], with useful output and all other costs held fixed: saving 10 % of the 594 energy bill while adding 20 of IT replacement gives 8,511 − 59.4 + 20 = 8,471.6, a saving of 39.4 a year (*computed*). The same site loses its unit-cost advantage if it also cuts useful output by more than about 0.46 % (*computed*: 1 − 8,471.6 / 8,511 = 0.463 %); whether it makes money depends on revenue. Natick's one-eighth failure rate [S14] is the only public evidence this study found that such sites might lower IT failure costs.
- Mega-project base rates apply to the facility and power. The IT is a supply-chain purchase with its own lead times.

## Open questions

1. What is the split of AI-campus facility capex between the power chain, heat rejection and the shell? Bernstein gives line items [S5]. The McKinsey report "Beyond compute" [S26] was located but could not be read (timeout); it is the next source to read.
2. What is the cost per kW of an underwater or floating data centre? No public figure was found for Natick, Highlander or Nautilus.
3. FPSO capex per barrel per day from recent awards: the search found contract values without capacities. It is needed to put a number on the FPSO row of Table 3.
4. What GPU-hour rental index fits a single basis? The sources mix on-demand, spot, H100 and GB200 rates.
5. Bernstein's and NVIDIA's per-GW basis is not stated (IT or facility power) [S5]. It changes the per-kW figure by about 1.3 times, Epoch's illustrative facility-to-IT power ratio [S7]: USD 35,000 or 45,500 per kW of IT for Bernstein.

## Continual improvement

- **Check next.**
  - Read the Cushman & Wakefield full guide and the Turner & Townsend 2025-26 index for an electrical and mechanical split.
  - Confirm the located-only values: Vogtle [S18], Flyvbjerg [S19], H100 index [S21], Uptime PUE [S10] and the United States and Canada range [S27]. Read the full Cushman & Wakefield guide for its MW definition [S28]. The second reader confirmed NREL [S17] pages 7, 65 and 68 (2023 USD).
  - Match the per-kW rack figures with AIC-04 and AIC-05, and the campus figures with AIC-11, in the digest pass.
- **What would change the conclusions.**
  - An IT life of 7 years or more, accepted by auditors, would cut LCOC by about 18 % [S6] (*computed*: 7 / 8.5 = 0.82). That would raise the weight of energy and facility in the cost.
  - Electricity above about USD 0.37 per kWh would make energy more than a quarter of LCOC, holding other costs fixed. *Computed*: the non-energy cost is 2.27775 − 0.15846 = 2.11929 per GPU-hour used, and energy reaches a quarter at 2.11929 / (3 × 1.9) = USD 0.3718 per kWh. At USD 0.30, energy is 0.57 per GPU-hour used against a LCOC of 2.69, or 21.2 %.
  - Orbit matches terrestrial energy cost (not the IT cost) when launch price × system mass per kW is at most USD 2,957 per kW at 71 % utilisation, or USD 4,164 per kW at full load (computed above). A 20 kg per kW system at USD 190 per kg costs USD 3,800 per kW to launch, so it meets the full-load figure but not the 71 % one.
  - A published facility cost for a subsea or floating unit would place the L6 rows on the ladder.
