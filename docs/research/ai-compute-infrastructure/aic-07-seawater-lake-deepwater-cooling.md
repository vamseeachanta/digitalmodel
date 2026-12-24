# AIC-07 Seawater, lake and deep-water cooling on land

Issue #5855, work package AIC-07. Scale levels L5 (campus) and L6 (alternative site: seawater). Sources were checked on 22 Dec 2026, and again on 23 Dec 2026 for the third review round, and all of them are public. Source ids in square brackets refer to `aic-07-seawater-lake-deepwater-cooling.sources.yaml`. A number marked "computed" shows its inputs. A number marked "assumed" is an engineering input that no source in this note gives.

## Executive summary

Cold water from a deep lake, a fjord or the sea can replace most of the chiller electricity of a large, steady cooling load. Four kinds of system have been in long service:

- a data centre that uses a reused paper-mill seawater tunnel (Google, Hamina, since 2011);
- data centres cooled by fjord water in Norway;
- lake-source district cooling (Cornell since 2000, Toronto since 2004);
- seawater air conditioning (SWAC) for resorts in French Polynesia (since 2006).

Operators of Toronto, Cornell and Bora Bora report electricity savings of 80 to 90 per cent against chillers [S9, S13, S14, S18]. Google publishes no chiller-saving figure for Hamina. In 2026 these systems have run for 22 (Toronto), 26 (Cornell), 20 (Bora Bora) and 15 (Hamina) years (computed from the start years). The lake intakes are high-density polyethylene (HDPE) pipes laid on the bed, 3.2 to 5 km long and 1.6 m in diameter [S11, S12, S14]. The Bora Bora SWAC intake is much smaller: 0.40 m in diameter, about 2.0 to 2.4 km long by source, to about 900 m [S61, S62], with part of it suspended off a steep seabed [S62]. They draw water at 4 to 8 °C from depths of 70 to 915 m.

Capital cost per MW of cooling was computed from the public totals:

- the two North American lake systems built around 2000 cost about 0.8 to 0.9 million dollars per MW of design capacity (US$0.82 million for Cornell, C$0.87 million for Toronto at its 75,000-ton maximum);
- three recent Caribbean seawater projects of 3 to 25 MW are estimated at US$2.8 to 5.5 million per MW.

The lake systems are larger and cheaper per MW, but currencies, years and scope differ, so scale alone does not explain the difference. The one large seawater district project, in Honolulu, stopped in 2020 after its cost estimate rose from US$275 million to US$400 million.

The engineering risk sits in the intake pipe:

- Pipes laid on the bed, weighted with concrete collars and sunk under control, have worked for decades.
- Cold-water pipes for ocean thermal energy conversion (OTEC) have a long record of failures [S27], which S27 does not break down by phase; the OTEC-1 losses occurred while salvaged pipe was being placed, not in service.
- Suction collapse, vortex-induced vibration (VIV) at free spans, and installation loads govern the design.
- In the 1981-1987 heat-exchanger tests at Keahole Point, seawater from about 600 m fouled negligibly [S29]; that result is specific to those tests. Warm surface water and lakes with mussels need fouling control.

The permit is set by the discharge rather than the intake. Three limits recur:

- return temperature: Hawaii's marine criteria allow no more than 1 °C of deviation from ambient, warmer or colder, outside a zone of mixing; inside a zone, within 1 m of the bottom, a new or increased source must not exceed ambient + 3 °C or 30 °C, whichever is less, unless the director allows more;
- nutrients: Cornell holds a phosphorus limit of 6.4 lb/day, which the Cayuga Lake TMDL keeps, and must offset the added phosphorus load of a net expansion 2:1;
- intake velocity: US existing facilities covered by 40 CFR 125 subpart J may choose a 0.5 ft/s through-screen velocity as one of seven impingement options; Cornell's permit accepts its screen below 0.5 ft/s as the site's best technology.

For AI campuses the fit is mixed. The load is large and flat, which suits base-load cold water. However, liquid-cooled racks accept warm facility water, which shrinks the chiller energy that cold water can save. Cold water pays best where power is expensive, where a large air-cooled load remains, or where water for evaporative cooling is scarce. A 1 GW campus would need about 30 m3/s of seawater at an 8 K rise, which is about four times Toronto's expanded flow (computed).

The full project table is in `aic-07-seawater-lake-deepwater-cooling.records.yaml`.

## 1. Reference systems

| System | Water body and intake | Duty | In service | Main source ids |
|---|---|---|---|---|
| Google Hamina, Finland | Gulf of Finland, through a 1950s paper-mill tunnel | Data-centre cooling; return water mixed to near the temperature of the receiving water | 2011 | S1, S2, S3 |
| Toronto Deep Lake Water Cooling (Enwave) | Lake Ontario: 3 HDPE pipes, 1.6 m, 5 km, 83 m, 4 °C, water then to drinking supply; a 4th intake, 1.60 m and 3.3 km to 70 m as installed (the 2019 proposal gave 1.45 m and 3 km), added 2021-2024, its warmed raw water discharged to the inner harbour | District cooling, 75,000 tons maximum (264 MW, computed) | 2004 | S9, S10, S11, S48, S49, S60, S63 |
| Cornell Lake Source Cooling | Cayuga Lake: 63 in HDPE, 10,400 ft, 250 ft deep, 39-40 °F | Campus district cooling, 20,000 tons (70 MW, computed) | 2000 | S12-S16 |
| InterContinental Bora Bora (SWAC) | Pacific: 0.40 m intake to 900-915 m, 2.0-2.4 km long by source; part suspended off a seabed sloping up to 60° | Resort cooling, 450 tons (1.6 MW, computed) | 2006 | S17, S18, S61, S62 |
| Honolulu SWAC (not built) | Pacific: 63 in intake, about 25,000 ft (7.62 km), to 1,755 ft (534.9 m), 44 °F; return diffuser at 326-423 ft | Downtown district cooling, 25,000 tons design (87.9 MW, computed) | Stopped 2020 | S19, S20, S50, S51 |
| Natural Energy Laboratory of Hawaii (NELHA), Keahole | Pacific: HDPE 1.4 m, 2.8 km, 900 m | Aquaculture, OTEC tests and cooling | 2001 | S27, S28 |

Tons are refrigeration tons (1 ton = 3.517 kW, by definition).

### 1.1 Google Hamina [L5, L6]

- Google bought a former paper mill and runs seawater from the Bay of Finland through the mill's existing tunnels and heat exchangers [S1, S2, S4]. The tunnels date from the 1950s [S2, S3].
- Warm return water is mixed with cold seawater so that the discharge is close to the temperature of the receiving water [S2]. Hamina is the only reference system here whose stated rule for return temperature is to match ambient.
- One column states that the intake is about 25 ft deep. This is an opinion piece, and Google has not published the figures, so the depth is treated as a claim [S3]. A search snippet gives the tunnel as about a quarter-mile long; the page itself was not read [S41].
- Google built the site in 2009, opened it in 2011, and announced a seventh data centre there in 2024. It reports €3.5 billion invested in the region to date [S1]. This is total investment, not the cost of the cooling system.
- Google's 2024 announcement says that recovered heat will represent 80 per cent of the annual demand of the local district-heating network, according to the utility, starting the following year. This is a forecast, not a measured delivery. The blog reports 97 per cent carbon-free energy for the site [S5]; Google's location page gives 98 per cent for Finland in 2023 [S1]. Cooling and heat export may therefore share one water and heat system, but no measured heat delivery was found.
- No public source gives a chiller-energy saving for Hamina.
- No public source gives the seawater flow, the temperatures, the heat-exchanger material or the permit's limit on discharge temperature. These are open questions.

### 1.2 Norwegian fjord-cooled data centres [L5, L6]

- Green Mountain (SVG1, Rennesøy) brings fjord water by gravity through pipes from 100 m. Below 75 m the water stays at 8 °C, and it passes through a titanium heat exchanger before it returns to the fjord [S6].
- Green Mountain claims a design PUE of 1.2 or less, with values close to 1.10 in operation. It also claims that 3 kW of power gives 1,000 kW of cooling. Both are vendor claims [S6].
- At Lefdal Mine, seawater from the fjord at a steady 8 °C cools a freshwater loop [S7, S8]. The site is planned for up to 200 MW [S7, S8]. The cooling designer claims a PUE of 1.08 to 1.1 for a 5 kW rack [S7]. No read source gives the intake depth.

### 1.3 Toronto Deep Lake Water Cooling [L5, L6]

- Three intake pipes draw 4 °C water from 83 m depth, 5 km offshore. The water passes the City's Island Filtration Plant to the John Street Pumping Station, where heat exchangers transfer cold to Enwave's closed loop. The water then continues into the drinking-water supply [S9]. On this original potable route the cooling water becomes drinking water, so it has no thermal discharge to the lake. The expansion route is different (below).
- City-side water enters the heat exchangers at 4.4 °C and leaves at 12.5 °C, a rise of 8.1 K [S9]. The 2000 design basis capped the water returned to the City at no more than 13 °C [S10].
- The energy transfer station has 36 heat exchangers [S9].
- The pipes are HDPE, 1,600 mm (63 in) in diameter [S11]. The design maximum raw-water flow is 453 million litres per day, and the potable maximum is 440 million litres per day [S11]. The raw flow sizes the pipes: 5.24 m3/s, or about 1.75 m3/s per pipe (computed: 453,000 m3/day ÷ 86,400 s, then ÷ 3).
- Capacity. The system maximum is 75,000 tons, 263.8 MW (computed: 75,000 × 3.517 kW) [S9, S63]. This note uses it for unit cost. Other figures are smaller:
  - the City's 2007 report gives the 75,000-ton capacity and says 59,000 tons "has already been sold" [S63];
  - 59,000 tons (207 MW as quoted; 207.5 MW at 3.517 kW per ton, computed) [S24] matches the tonnage sold by 2007, and 58,000 tons [S17] is close to it. Both probably describe contracted load, not capacity (assumed).
- Check (computed). The 4.4 to 12.5 °C rise applies to the filtered water that passes the heat exchangers [S9], so the potable flow is used: 440,000 m3/day ÷ 86,400 s = 5.09 m3/s; 5.09 m3/s × 4.19 MJ/m3K × 8.1 K = 172.8 MW, about 49,100 tons. The raw maximum of 5.24 m3/s would give 177.9 MW; that is only a hypothetical raw-flow bound, 5.1 MW higher, since the filtered maximum is 13 million litres per day lower. Neither figure is a measured simultaneous peak duty. The gap to 75,000 tons probably reflects customer-side chillers or a diversified load (assumed).
- Before construction, daily temperature monitoring at 70 m between May and October found excursions of a few degrees above 4 °C that lasted up to several days. The excursions were smaller at greater depth. Because of this, the intake moved deeper and a large-diameter PE pipe was assessed in place of a tunnel as the lower-cost option [S10]. Intake depth sets the guaranteed temperature, and therefore the firm capacity.
- The fourth intake (construction 2021-2024) adds a 3.3 km pipe to 70 m, plus a 3 km tunnel and shaft 90 m below ground. It raises capacity by 251 million litres per day, to 704 million litres per day [S11]. 704 million litres per day is 8.15 m3/s (computed). The installed fourth intake is 1,600 mm (1.60 m) in diameter [S11]; the second reader found the same 3.3 km, 70 m and 1,600 mm in a June 2025 project account [S60], which this note could not retrieve. The City's 2019 report proposed a 1,450 mm HDPE pipe about 3 km long [S48]; 1.45 m is kept only as that 2019 proposal figure. Whether either diameter is inside or outside was not established.
- The expansion water follows a second path. Raw water from the new intake bypasses the filtration plant in a tunnel separate from the drinking water, passes Enwave's new raw-water heat exchangers at John Street, then gives further cooling at Enwave's Simcoe Street Cooling Plant. It is then discharged by permit through the City's Simcoe Street sewer to the inner harbour [S48, S49]. The expansion therefore has a permitted warm-water discharge. The environmental assessment expects it to be colder than the harbour-water cooling it replaces [S49]. Its permit limits were not found.

### 1.4 Cornell Lake Source Cooling [L5, L6]

- The intake is a 63 in HDPE pipe with a 3 in wall, 10,400 ft long, ending 10 ft above the bed in 250 ft of water. The water there is about 39-40 °F all year [S12, S14]. The wall ratio gives an SDR of 21 (computed: 63 ÷ 3).
- The intake screen is an octagonal 2 mm wedge-wire screen with a through-slot velocity below 0.5 ft/s. The regulator found that it achieves at least a 95 per cent reduction in fish entrainment and impingement mortality [S16]. Lights deter Mysis shrimp, and high-frequency sound repels alewives [S14].
- Three lake-water pumps are rated 13,000 gpm at 80 ft of head [S12, S14]. There are seven counterflow plate-and-frame heat exchangers with 665 plates each [S12, S14].
- Lake water warms from 40 °F to 52 °F. Campus water is cooled from 60 °F to 45 °F [S14]. The plant can deliver up to 20,000 tons [S13, S14].
- The outfall is a 48 in HDPE pipe about 750 ft long, with 38 six-inch nozzles in 14 ft of water [S12, S14].
- Check (computed): the permit's 2.0 m3/s maximum flow [S16] × 4.19 MJ/m3K × 6.7 K (12 °F) = 56 MW, against the rated 70 MW (20,000 tons). Wikipedia gives a cooled load of 14,500 tons (51 MW) [S24].
- The project cost $58 million and was expected to pay back in 10 to 12 years [S14]. Construction began in spring 1999, and the plant started in summer 2000 [S14].
- Reported energy savings: 86 per cent and more than 20 million kWh a year [S13]; about 85 per cent [S12]; 80 per cent [S14].

### 1.5 Seawater air conditioning in Bora Bora, Tahiti and Hawaii [L6]

- At the InterContinental Bora Bora, Makai's system supplies 450 tons from a 2,300 m intake pipe that reaches 900 m depth, at 1,200 gpm. It has run since 2006 [S17].
- The AFD's 2014 Pacific profile gives 1,500-1,600 kW of cooling, a 400 mm (0.40 m) intake, 915 m depth and 2,412 m length, and more than 40 per cent lower hotel electricity [S61, sec. 5.3.1]. Makai's 2015 brochure gives a 2,000 m (6,600 ft) pipe to 900 m (2,950 ft) on a seabed with slopes up to 60 degrees, and says the design "has a portion of the pipeline suspended off of the seabed" [S62, example 8]. The published length (2.0 to 2.4 km) and depth (900 to 915 m) differ by source.
- The hotel operator says seawater from 3,000 ft is pumped through a 2,400 m pipe to a titanium heat exchanger. It reports about 90 per cent energy savings and a return on investment after seven years against ten budgeted [S18].
- Implied seawater temperature rise at Bora Bora (computed): 1.58 MW ÷ (0.0757 m3/s × 4.09 MJ/m3K) = 5.1 K. The inputs are 450 tons = 1.58 MW and 1,200 gpm = 0.0757 m3/s; the volumetric heat capacity of seawater is assumed.
- A search snippet describes a 6,000 kW SWAC at the Tahiti hospital (CHPF), built in 2022 with a 3,800 m intake from 900 m. That page was not read [S42].
- Honolulu SWAC was planned to use a 4.7 mile (7.6 km) pipe drawing 44 °F seawater from more than 1,700 ft (518 m) [S19].
  - The 2014 federal final EIS gives the design of the preferred Alternative 4: a 63 in intake about 25,000 ft (7.62 km) long to 1,755 ft (534.9 m), drawing from 14 ft above the bottom at 1,741 ft (530.7 m), with a maximum flow of 44,000 gpm. A 54 in return pipe ends in a 25-port diffuser between 326 and 423 ft (99.4 to 128.9 m) [S50]. These are design values, not permit conditions.
  - The 120-150 ft return depth in the 2012 Sea Grant report [S20] is the diffuser depth of Alternative 1, the applicant's earlier preferred design in the draft EIS [S50]. Return water was to be warmed to 53-58 °F (11.7-14.4 °C) [S20].
  - The 2009 state final EIS gives a design capacity of 25,000 tons [S51], which is 87.9 MW (computed: 25,000 × 3.517 kW).
  - It stopped in December 2020 after 16 years and $25 million spent, when the construction estimate rose from $275 million to $400 million [S19].
  - The Sea Grant report, citing the final EIS, gives expected savings of 77.5 million kWh a year [S20].
- NELHA at Keahole Point has the largest OTEC-type cold-water conduit: HDPE, 1.4 m by 2.8 km, to 900 m, laid in 2001 [S27]. A 100 kW OTEC plant there was connected to the grid in 2015 [S28].

### 1.6 OTEC cold-water pipes [L6]

- An OTEC plant needs about 2.5 to 3 m3/s of cold seawater per net megawatt, and works across a temperature difference of about 20 °C [S27].
- The OTEC literature describes the history of cold-water pipes as "rife with CWP failures" [S27]. The OTEC-1 record [S26] is an installation record, not a service record:
  - OTEC-1 (1980-81) hung three 2,200 ft, 4 ft pipes (670.6 m by 1.22 m each, computed), and their installation proved harder than expected. Operations ended in April 1981 [S26].
  - In 1983 the three salvaged lengths were welded end to end at Kawaihae, to be placed off Keahole Point. During placement in September 1983 a joint failed, and in October a flotation-bag rupture sank the pipe; one 2,200 ft section was lost [S26]. These failures occurred during installation and do not show how a hanging riser fails in service.
- Kumejima, Okinawa, pumps 13,000 t/day from 612 m [S33, search snippet]. That is about 0.15 m3/s (computed: 13,000 t ÷ 1,025 kg/m3 ÷ 86,400 s). The water serves a 100 kW OTEC demonstration plant, for which a 1 MW expansion by 2026 is planned, as well as aquaculture and other uses [S32]. Completion of the expansion was not confirmed. At 2.5 to 3 m3/s per net MW [S27], a 1 MW plant would need far more cold water than the quoted 0.15 m3/s, so the expansion's water supply should be confirmed before the plan is taken as feasible.
- A thesis on a typical OTEC cold-water pipe, about 1,000 m long and 2.5 m in diameter [S25]. The points below are from its abstract; the full thesis was not read:
  - Among steel, FRP and HDPE, it found that HDPE had the best fatigue resistance.
  - Maximum cross-flow displacement was 0.6 to 1.0 diameters. The abstract calls the yearly fatigue damage, of the order of 10^-15, insignificant.
  - In-line bending reached dangerously high levels in a 0.8 m/s current, against a 0.4 m/s base case.
  - The modelled pipe carried a ballast mass of about 350 t.

## 2. Intake pipes treated as risers [L6]

### 2.1 Two types of pipe

- **Bed-laid intake.** Cornell, Toronto, NELHA and the planned Honolulu pipe run down the slope on the bed. The pipe is supported along its length, so it does not carry its own weight as a hanging column.
  - Bora Bora is a partial exception: part of its pipe is suspended off a seabed sloping up to 60 degrees [S62]. That section is not supported along its length, so its span carries self-weight bending and current loads. Its span length and supports are not published, so span loads cannot be checked here.
  - The governing loads are the differential pressure from suction, bending at spans over uneven ground, and the loads of installation.
  - Cornell holds its pipe down with concrete collars and steel shear plates coupled to concrete anchors [S12, S14]. Ductile iron stiffener rings on the outside give ballast and stiffness [S15].
- **Free-hanging cold-water pipe.** A floating OTEC plant or offshore platform hangs a vertical pipe from the hull. This is a true riser. It carries top tension, VIV, in-line drag bending and the motions of the hull. S27 reports many cold-water-pipe failures without separating hanging from bed-laid pipes, and the OTEC-1 losses in S26 occurred while the joined pipe was being placed off Keahole Point. No read source documents a hanging riser failing in service.

### 2.2 Suction and collapse

- Pumping lowers the pressure inside the pipe below the pressure outside it. The deficit is largest at the pump end and grows with the friction loss along the pipe [S31].
- With a cold intake column in warmer water, the density difference adds to the deficit. One public design note gives a buckling safety factor of typically 2 for HDPE pipe [S31].
- Worked example for Cornell (computed). The inputs are:
  - flow 2.0 m3/s [S16];
  - outside diameter 63 in and wall 3 in, so bore 1.448 m [S14];
  - length 3,170 m [S12].

  Velocity: 1.21 m/s. Reynolds number: 1.1 × 10^6, using an assumed kinematic viscosity of 1.57 × 10^-6 m2/s at 4 °C. Smooth-pipe friction factor (Haaland): 0.0114.

  Friction loss: h = 0.0114 × (3,170 ÷ 1.448) × 1.21² ÷ (2 × 9.81) = 1.87 m of water, about 18.4 kPa. The entry and screen loss (assumed K = 1) adds 0.075 m, for a total of about 1.95 m.
- Collapse of an SDR 21 ring (computed). This uses the elastic ring formula Pc = 2E ÷ (1 − ν²) × (1 ÷ (SDR − 1))³ with these assumed values:
  - short-term modulus E = 800 MPa;
  - long-term modulus E = 200 MPa;
  - Poisson's ratio ν = 0.45.

  | Case | Collapse head Pc | Allowable at a safety factor of 2 |
  |---|---|---|
  | Short-term | 25.6 m of water | 12.8 m |
  | Long-term | 6.4 m of water | 3.2 m |

  The sustained suction of about 1.95 m leaves a nominal margin of about 1.25 m to the long-term allowable (computed: 3.20 − 1.95), before any allowance for ovality or transients. The material properties are assumed, so the actual site margin is not established. That is consistent with Cornell fitting stiffener rings [S15]. A suction surge when a pump trips or starts can briefly exceed the steady value. The moduli are assumed, so the Plastics Pipe Institute handbook values must be checked before this is used.
- Seawater intakes from 900 m add a density head. With assumed densities of 1,027.5 kg/m3 inside the pipe and a mean of 1,025 kg/m3 outside, over 900 m, the deficit is about 22 kPa (2.2 m) (computed). For deep SWAC, density head and friction are of the same order.

### 2.3 VIV and currents

- For bed-laid pipes, VIV matters only where the pipe spans gaps in the bed or crosses the surf zone, or where part of it is suspended, as at Bora Bora [S62]. The usual answer is to trench the pipe or tunnel under the shore crossing. Toronto's fourth intake uses a 3 km tunnel and a shaft 90 m below ground [S11].
- No public measured data on spans or currents for the reference intakes were found. This is an open question.
- For free-hanging pipes, VIV fatigue in HDPE appears small, but in-line bending in strong currents governs [S25, abstract]. The design current and the top connection therefore drive the riser design.
- The DOE and Naval Research Laboratory reports on vortex-excited oscillation of OTEC pipes, and NOAA's 1980 review of the cold-water pipe programme, were found but could not be read as text [S45, S46].

### 2.4 Installation

- Cornell fused its HDPE pipe into lengths of 1,200 to 2,000 ft [S15] by heat-fusion welding [S14]. A pull barge was needed for more than 5,000 ft of it [S15].
- Cornell sank the pipe in a controlled way: water was pumped in at the shallow end while air was released at the far end [S12].
- Toronto placed its intakes in the lake in 2003, a year after construction began in 2002 [S9].
- The OTEC-1 losses show that towing, joining and placing long pipes are where pipes are lost: the 1983 joint failure and flotation-bag rupture both occurred during placement [S26].

## 3. Heat exchangers, biofouling and corrosion [L6]

- **Titanium for seawater.** Titanium heat exchangers are standard where seawater is used:
  - Bora Bora [S18];
  - Green Mountain fjord water [S6];
  - the generic SWAC plant [S23].
- **Freshwater lakes.** Cornell uses stainless steel plate-and-frame units [S13, S14], and Toronto uses 36 heat exchangers on potable water [S9].
- **Deep seawater fouled negligibly in the reported tests.** The Argonne test facility at Keahole Point ran from June 1981 to September 1987 and drew cold water from about 600 m. Those tests found biofouling from deep water negligible, and judged that "for all practical purposes no routine biofouling control method is required" [S29, p. 3]. This is a finding for those tests, not a general rule for other sites or depths.
- **Warm surface seawater fouls.** In the same tests, intermittent chlorination at 50-100 ppb for 1 hour a day kept fouling within limits on titanium, stainless steel and aluminium [S29, p. 3]. An earlier study also found that biofouling in deep cold seawater was much slower than in warm surface water [S30].
- **Aluminium.** In those tests, uniform corrosion was about 0.02 mm a year in both warm and cold seawater, and the authors judged service lives of 15-20 years possible [S29, p. 5].
  - In cold water, a corrosion-fouling layer was first noticed on aluminium after 12-18 months and eventually reached about 3 fouling-resistance (Rf) units, at which point cleaning was required [S29, p. 4]. One unit is 0.0001 h ft2 °F/Btu = 0.0176 m2K/kW, so this is about 0.053 m2K/kW (computed).
  - One hour's recirculation of 20 per cent acetic acid removed three years of this buildup from an Al 5052 tube [S29, p. 4].
  - Titanium and stainless steel showed excellent corrosion resistance [S29].
- **Lakes.** The Cornell permit bans biocides and any chemical control of zebra or quagga mussels without the regulator's express permission [S16]. Cornell tracks fouling through the pressure drop across its heat exchangers [S12].
- **Heat-exchanger cost.** Heat exchangers were initially estimated at up to half the total capital cost of an OTEC plant [S29, p. 3]. Makai's figure is about a third [S28], which is a vendor statement. In SWAC the heat exchangers are a smaller share, because the pipe dominates. No read source quantifies that split.

## 4. Discharge, permits and temperature limits [L5, L6]

### 4.1 What the reference systems were required to do

- **Cornell.** The State Pollutant Discharge Elimination System (SPDES) permit NY0244741, as modified on 1 Jun 2020, covers non-contact cooling water to the southern basin of Cayuga Lake [S16]. It sets:
  - flow: 2.0 m3/s daily maximum;
  - effluent temperature: 21.1 °C daily maximum, measured continuously;
  - pH: 6.5 to 8.5;
  - total phosphorus: 6.4 lb/day monthly average. Footnote 1 requires the Department to propose a permit modification only if the approved Cayuga Lake TMDL gives a different wasteload allocation [S16]. The TMDL keeps the existing 6.4 lb/day for Lake Source Cooling [S53], so no change follows from it.
  - The permit face gives an expiry date of 30 Apr 2023 [S16]; its current renewal status was not checked.
- **Cornell's phosphorus offset.** The same modification sets up a phosphorus offset programme [S16]:
  - It covers expansions to serve buildings not connected by 1 Jun 2020. Facilities that already held a building permit before the modification took effect need no offset.
  - Flow removed by disconnecting buildings is deducted, and only the net increase in flow must be offset.
  - At least 90 days before an expansion, Cornell must submit for Department approval offset measures whose expected annual total-phosphorus mass reduction is at least twice the expected increase from the expansion (2:1). The expansion is authorized once the measures and schedule are approved.
  - Deep water carries nutrients, and returning it to a shallow, sunlit zone is what the regulator controls.
- **Honolulu.** The 2014 final EIS design returns water through a diffuser at 326-423 ft (Alternative 4). The earlier Alternative 1 design returned it at 120-150 ft [S50], the depth studied in S20. Mesocosm tests with added phosphate gave about twice the phytoplankton biomass of the test without phosphate, and about four times the control. The study concluded that an algal bloom is likely if nutrient-rich effluent enters the euphotic zone, and that "the deeper and more diffuse the effluent the better" [S20].
- **Toronto, original route.** The water joins the drinking-water supply, so the City limit is a supply temperature of no more than 13 °C [S10]. This route has no thermal outfall to the lake.
- **Toronto, expansion route.** Warmed raw water from the fourth intake goes through the Simcoe Street Cooling Plant and is discharged by permit through the Simcoe Street sewer to the inner harbour [S48, S49]. That permit's temperature limits were not found.
- **Hamina.** Return water is mixed to near the temperature of the receiving water [S2], which can differ from the intake temperature. The permit conditions were not found.

### 4.2 Provisions (values and clause numbers only)

Under PROGRAM rule 4, a provision is marked "confirmed" when two or more independent sources agree, and "assumed" otherwise. "Primary text read" means the regulation itself was read but no second independent source was found, so the provision stays "assumed" under that rule.

| Jurisdiction | Provision | Value | Clause | Status | Source ids |
|---|---|---|---|---|---|
| USA (federal) | Existing facilities covered by subpart J | All of: a point source; cumulative design intake flow above 2 MGD withdrawn from waters of the United States; 25 % or more of the actual intake flow used exclusively for cooling | 40 CFR 125.91(a)(1)-(3); 125.94(a)(1) | Assumed (primary text read) | S54, S34 |
| USA (federal) | Impingement mortality standard for covered existing facilities | One of seven alternatives; (c)(2) is a 0.5 ft/s maximum design through-screen velocity and (c)(3) a 0.5 ft/s maximum actual through-screen velocity | 40 CFR 125.94(c)(1)-(7) | Assumed (primary text read) | S34 |
| USA (federal) | New facilities | Separate rules: a point source with an intake using at least 25 % of its withdrawal for cooling and a design intake flow above 2 MGD | 40 CFR 125.81(a), subpart I | Assumed (primary text read) | S55 |
| USA (federal) | Alternative thermal limits under CWA section 316(a) | No numeric rise; the discharger must demonstrate that the alternative limit assures protection and propagation of a balanced indigenous community | 40 CFR 125.73(a) | Assumed (primary text read) | S56 |
| New York (Cornell permit) | Intake screen accepted as best technology available at this site | 2 mm wedge wire, below 0.5 ft/s, at 250 ft depth, at least 95 % reduction in mortality | Permit special condition, 6 NYCRR 704.5 and DEC policy CP-52 | Site finding, permit read | S16 |
| Hawaii | Temperature in marine waters (embayments, open coastal, oceanic, Kona coast) | Shall not vary more than 1 °C from ambient, in either direction | HAR 11-54-6(a)(3), (b)(3), (c)(3), (d)(3); (d)(1) defines the Kona coast | Assumed (primary text read) | S58, S35 |
| Hawaii | New or increased source, within 1 m of the bottom inside a zone of mixing | No more than ambient + 3 °C or 30 °C, whichever is less; the director may allow more on a demonstration of no damage to the local aquatic community | HAR 11-55-41(c)(5)(D) (2024); the former HAR 11-54-9 [S36] is repealed | Assumed (primary text read) | S59, S58 |
| UK (from EU 78/659/EEC), historical | Rise at the edge of the mixing zone | 1.5 °C salmonid, 3 °C cyprinid | SI 1997/1331 Schedule Part I, parameter 1, revoked 6 Apr 2015 by SI 2015/524 reg 2(f) | Historical, not in force | S37, S57 |
| UK (from EU 78/659/EEC), historical | Maximum downstream temperature | 21.5 °C salmonid, 28 °C cyprinid; 10 °C in the breeding season for cold-water spawners; may be exceeded 2 % of the time | Same, revoked | Historical, not in force | S37, S57 |
| EU | Directive 2006/44/EC (the codified fish-water directive) | Repealed 21 Dec 2013, under the Water Framework Directive | n/a | Assumed (search snippet only) | S47 |

Three notes on the table:

- **Test absolute deviation in Hawaii.** Outside a zone of mixing the criterion is a deviation of no more than 1 °C either way, so a cold return can fail it. At an ambient of 25 °C, a 23 °C value at the zone edge passes a rise-only check but fails the criterion by 1 °C (computed: |23 − 25| − 1). Within 1 m of the bottom inside the zone, the default upper bound is min(ambient + 3 °C, 30 °C), subject to the limited exception.
- **The US intake rules are not a blanket limit.** The 0.5 ft/s velocity is one of seven impingement options, and only for facilities that meet all of the 125.91(a) coverage tests. For example, an existing 3 MGD intake that uses 10 % of its actual intake for cooling fails the 25 % test and is not covered by subpart J. Cornell's screen should be used as a case-specific target, and a new facility should be checked against subpart I separately. EPA's rule page [S38] links to these rules but does not state the thresholds.
- **Section 316(a)** gives no universal numeric limit. Alternative thermal limits rest on a site demonstration [S56].

## 5. Engineering view [L5, L6]

1. **Firm capacity follows depth.** Toronto moved its intake deeper because excursions at 70 m would have needed backup chillers [S10]. Take the design temperature from at least a year of monitoring at the intake depth.
2. **Flow and pipe count scale linearly.** At an 8.1 K rise (Toronto [S9]), 1 MW of heat needs 0.0295 m3/s of fresh water (computed: 1 ÷ (4.19 × 8.1)).
   - For seawater at an 8 K rise, with assumed density 1,025 kg/m3 and heat capacity 3,990 J/kgK, 1 GW needs 30.6 m3/s (computed).
   - That is 3.75 times Toronto's expanded 8.15 m3/s [S11], or about 18 pipes the size of Toronto's at its original flow per pipe of about 1.75 m3/s (computed).
3. **The pipe is a structure, not a utility.** Collapse under suction governs bed-laid HDPE intakes (section 2.2). Drag, VIV and the top connection govern free-hanging pipes [S25].
4. **Warm-water liquid cooling changes the case.** Liquid-cooled AI racks accept warm facility water (AIC-03 and AIC-04 cover the water classes). Most of the heat can then be rejected with dry coolers and no chillers. Cold water then saves mainly fan power and peak-day chiller energy, plus the air-cooled share. A fair comparison sets cold water against dry coolers, not against chillers.
5. **Heat reuse may be compatible.** Hamina's recovered heat is forecast to cover 80 per cent of a local district-heating demand while the site rejects heat to the sea [S5]. No measured delivery was found.
6. **Discharge design is the critical path.** The return depth, the diffuser and the nutrient load set the permit (section 4). Placing the return below the euphotic zone adds cost [S20]; at Honolulu the preferred design extended the return pipe by about 1,909 ft to reach 423 ft [S50]. No read source gives the cost ratio of return pipe to intake.

## 6. Economic view [L5, L6]

### 6.1 Capital cost per MW of cooling (computed)

| System | Capex (as published) | Capacity | Capex per MW (computed) | Basis and source ids |
|---|---|---|---|---|
| Cornell LSC (2000) | US$58 million | 20,000 tons = 70.3 MW | US$0.82 million/MW | Built cost [S14] |
| Toronto DLWC (2004) | C$230 million | 75,000 tons = 263.8 MW | C$0.87 million/MW | System cost [S11, S52]; system capacity [S9, S63] |
| Toronto DLWC (2000 estimate) | C$120 million | 40,000 tons = 141 MW | C$0.85 million/MW | Pre-design estimate [S10] |
| Pedernales, Dominican Republic (proposed) | US$70 million | 7,100 tons = 25.0 MW | US$2.8 million/MW | Project estimate [S21] |
| Grenada district SWAC (proposed) | US$50 million | 3,500 tons = 12.3 MW | US$4.1 million/MW | Project estimate [S21] |
| Sandals Runaway Bay, Jamaica (proposed) | US$16.5 million | 854 tons = 3.0 MW | US$5.5 million/MW | Project estimate [S21, S22]; 4,418 m pipe [S39, snippet] |

- Costs are in the money of their year and have not been escalated. Lake systems at 70-264 MW cost roughly 15 to 31 per cent as much per MW as island SWAC at 3-25 MW (computed: 0.82 ÷ 5.49 = 0.15 and 0.87 ÷ 2.80 = 0.31), in nominal terms and mixed currencies. Currencies, years and scope differ, so scale alone cannot explain the unit cost.
- Toronto's unit cost uses the 75,000-ton system capacity, because C$230 million is the cost of the system at launch [S52]. On the 59,000 tons sold by 2007 [S63] it would be C$1.11 million/MW (computed: 230 ÷ 207.5), 27 per cent higher; that is a cost per sold ton, not per MW of capacity.
- S9 attaches C$200 million to the Metro Hall retrofit sentence, while its 75,000 tons is system-wide. The scopes do not match, so that pair is not used.
- Honolulu's design capacity was 25,000 tons (87.9 MW) [S51], but the scope of the 2020 US$400 million estimate [S19] is not stated, so no unit cost is computed.

### 6.2 Savings against chillers

- **Electricity.** Reported savings against conventional chillers are:
  - 90 per cent for Toronto, freeing more than 61 MW and saving 85 million kWh a year [S9];
  - 86 per cent and more than 20 million kWh a year for Cornell [S13];
  - 80 to 90 per cent as Makai's claim [S17];
  - operation at about 15 per cent of chiller power for SWAC generally [S23].
- **Toronto peak demand avoided (computed).** 61 MW freed ÷ 264 MW maximum capacity = 0.23 kW of electricity per kW of cooling.
- **Total cost.**
  - The Caribbean estimates report lower all-in costs than chillers, on different bases: Jamaica 25.4 per cent on air-conditioning cost, Pedernales 30 per cent overall, and Grenada more than 40 per cent in annual savings [S21, S22].
  - Paybacks are 10-12 years at Cornell [S14] and 7 years at Bora Bora [S18], against Makai's claim of 3-7 years [S17].
  - Honolulu failed on cost escalation [S19].
- **Illustration for a 100 MW steady heat load (computed, assumed inputs).** The assumptions are a chiller plant at 0.2 kW per kW of cooling, an 85 per cent saving, and 8,760 hours a year.
  - The saving is about 149 GWh a year.
  - At 0.04 per kWh, the Lefdal figure of 4 cents for Norway in 2021 [S8], that is about 6.0 million a year (computed: 148,920 MWh × 40 per MWh). S8 does not name the currency; US dollars are assumed. Against a capex scenario of US$80-110 million (lake-class cost per MW), simple payback is 13.4-18.5 years.
  - At an assumed US$0.16 per kWh, the saving is about US$23.8 million a year and payback is 3.4-4.6 years. Both prices and the capex range are scenarios.
  - If the alternative is dry coolers for liquid-cooled racks, the chiller energy avoided may be a small fraction of this. Payback then lengthens a great deal.
- **Financing and structure.** Toronto's feasibility and engineering cost C$3.5 million, with a C$1 million federal grant (half repayable) and a C$10 million loan from the Federation of Canadian Municipalities at market rates [S9]. The City earns about C$1 million a year as an energy transfer fee [S9]. A shared-utility model (water utility and cooling company) spread the pipe cost over two uses.

## 7. CFD cross-references

These items point to `docs/domains/cfd/cfd-programme-2026-12-cases.yaml` and to AIC-14. They are proposals for AIC-14 to take up, and no case ids are created here.

- **HT-07 to HT-10 (rooms and halls).** Unchanged. The air side of a seawater-cooled hall is the same as for any other chilled-water source.
- **HT-14 (subsea vessel).** No direct link. The conjugate heat-transfer method carries over to outfall-pipe heat pick-up.
- **Proposal P07-1: outfall plume.** A negatively buoyant cold jet with nutrients, discharged from a multiport diffuser into a stratified ambient. The plume at the edge of the zone of mixing is checked for absolute deviation from ambient, |T − T_ambient| ≤ 1 °C (Hawaii), because a cold plume fails by being too cold; within 1 m of the bottom inside the zone the upper bound min(T_ambient + 3 °C, 30 °C) applies [S58, S59]. The revoked UK 1.5/3 °C rises are historical only [S57]. The geometry template is Cornell's 38 six-inch nozzles in 14 ft of water [S12]. Proposed solution: OpenFOAM buoyant RANS with a Boussinesq density model, then a near-field integral-model check.
- **Proposal P07-2: intake screen approach flow.** Velocity uniformity through an octagonal 2 mm wedge-wire screen against Cornell's site target of below 0.5 ft/s [S16], numerically the same as the (c)(2) design-velocity option [S34]. Proposed solution: a porous-media model of the screen, with refined resolution near the slots.
- **Proposal P07-3: VIV of a free-hanging cold-water pipe.** A 2D strip method (pimpleFoam strips coupled to a beam model), compared with the published HDPE amplitude of 0.6-1.0 diameters and the in-line bending results [S25, abstract]. This is validation-limited, and open measured data are needed.
- **Proposal P07-4: return-water mixing chamber (Hamina type).** Mixing of warm return water with cold bypass seawater to meet a return temperature tied to the receiving water [S2]. Proposed solution: a steady-state RANS mixing case with conjugate heat transfer.

## 8. Open questions

1. Hamina: seawater flow, temperatures, heat-exchanger material, filtration, and the discharge-temperature conditions in its environmental permit (Finnish permit decisions were not found).
2. Toronto: whether the 59,000 and 58,000 tons [S24, S17] are contracted load (the City's 2007 report gives 59,000 tons sold of a 75,000-ton capacity [S63]), whether the 1.45 m (2019 proposal) and 1.60 m (installed) fourth-intake diameters are inside or outside diameters, the cost of the fourth intake, and the temperature limits of the expansion's harbour discharge permit.
3. Honolulu SWAC: the cost split between pipe and plant, the scope of the 2020 estimate, and whether any permit made the 326-423 ft diffuser depth of the EIS design a condition.
4. Finnish, Norwegian and Ontario limits on discharge temperature. (40 CFR 125 subpart H was read: it sets no numeric limit [S56].)
5. Measured suction-surge pressures and ovality of large HDPE intakes, to replace the assumed moduli in section 2.2.
6. Full text of the 2017 TU Delft VIV thesis (more than 10 MB, not fetched) and of the DOE/NRL OTEC VIV reports (scanned, unreadable) [S25, S45].
7. The ESMAP Caribbean SWAC pre-feasibility report (403 response): capex per ton and the pipeline share of capex [S40].
8. Whether any AI-scale campus (above 100 MW) plans deep-water cooling. None was found in this pass.

## Continual improvement

- **What to check next.**
  - Get the Hamina permit from the Southern Finland Regional State Administrative Agency.
  - Get the Enwave fourth-intake cost and the harbour discharge permit for the expansion.
  - Get any Honolulu permit conditions on diffuser depth (the 2014 EIS gives design values only).
  - Read the PPI handbook chapter on marine installations, for the collapse and ballast values.
  - Ask AIC-04 for chiller and dry-cooler electricity per kW for liquid-cooled racks, so that section 6.2 can use sourced values instead of assumed ones.
- **What would change the conclusions.**
  - A published capex for a large (100 MW or more) seawater system under US$1.5 million per MW would make deep seawater competitive for AI campuses on coastal sites.
  - Evidence that warm-water liquid cooling removes almost all chiller energy would reduce the value of deep water to fan savings and water savings.
  - A regulatory decision that sets return depth below the euphotic zone as the norm would raise SWAC capex. The Honolulu record suggests that this is the main cost risk.
- **Digest-pass items.** Use the same ton-to-MW conversion (3.517 kW per ton) in every note. Cross-check any capacity figures that AIC-08 and AIC-09 cite for seawater cooling against this note.
