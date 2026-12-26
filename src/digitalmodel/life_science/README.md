# Life-science screening gates

Educational screens for study design and triage. They are not medical, clinical
or regulatory advice and they select no dose for any person. No patient or
client data belongs here; the caller supplies published or own parameters.

This slice of issue #8067 covers parts 2 and 3. Part 1, the compound property
screen, needs RDKit, a new dependency, so it is not included.

## Worked example: rat NOAEL to a first-in-human starting dose

A 100 mg/kg/day NOAEL in the rat converts on body surface area to a human
equivalent dose of 100 x 6/37 = 16.216 mg/kg/day (US FDA CDER, *Estimating the
Maximum Safe Starting Dose in Initial Clinical Trials for Therapeutics in Adult
Healthy Volunteers*, July 2005, Table 1; the table's divisor of 6.2 gives
16.129 mg/kg/day). The guidance's default safety factor of 10 puts the maximum
recommended starting dose at 1.622 mg/kg/day, or 97.3 mg in a 60 kg adult.

```pycon
>>> from digitalmodel.life_science import safety_margin_screen
>>> r = safety_margin_screen(100.0, "rat", 1.62)
>>> round(r["hed_mg_per_kg_per_day"], 3), round(r["mrsd_mg_per_60_kg_adult"], 1)
(16.216, 97.3)
>>> round(r["safety_margin"], 2), r["margin_at_or_above_10"]
(10.01, True)
```

The screen reports one species. The guidance takes the human equivalent dose of
the most sensitive relevant species, so every species of the package goes
through the screen and the lowest result governs. The pharmacologically active
dose is not computed here and is returned as `not established`.

## Worked example: steady-state exposure

For 100 mg every 12 h with clearance 10 L/h, volume 70 L and 50 %
bioavailability, k = CL/V = 0.1429 1/h, the half-life is 4.852 h, the
accumulation ratio is 1/(1 - exp(-k tau)) = 1.220, and the AUC over one interval
at steady state is F D/CL = 5.0 mg h/L.

```pycon
>>> from digitalmodel.life_science import pk_one_compartment_screen
>>> r = pk_one_compartment_screen(
...     dose_mg=100.0, clearance_l_per_h=10.0, volume_l=70.0, bioavailability=0.5,
...     interval_h=12.0, body_weight_kg=70.0, species="human")
>>> round(r["half_life_h"], 3), round(r["accumulation_ratio"], 3)
(4.852, 1.22)
>>> round(r["cmax_ss_mg_per_l"], 3), round(r["auc_tau_ss_mg_h_per_l"], 3)
(0.871, 5.0)
```

Input is treated as instantaneous, so Cmax of a slowly absorbed oral dose is
overstated; a first-order absorption rate constant is not modelled.

Table 1. Worked examples for the two screens of this slice.
