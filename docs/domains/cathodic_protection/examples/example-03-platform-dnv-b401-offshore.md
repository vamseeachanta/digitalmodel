# Fixed Offshore Jacket CP Design — DNV-RP-B401 (`DNV_RP_B401_offshore` route)

**Standard:** DNV-RP-B401 Cathodic Protection Design, May 2021 edition (Section 8 tables)
**Structure type:** Fixed jacket, submerged zone, temperate seawater, 0–30 m
**Anode type:** Aluminium stand-off anodes

---

## Standard and Scope

DNV-RP-B401 covers galvanic and impressed-current CP of offshore structures: fixed jackets,
gravity-based structures, subsea equipment. The `DNV_RP_B401_offshore` route implements the
Sec. 7 galvanic design loop for one or more zones:

- initial / mean / final design current densities for bare steel by climatic region and depth
  band (Tables 10-1 and 10-2); buried surfaces at 0.020 A/m² (Sec. 6.3)
- coating breakdown f_c(t) = a + b × t by paint category and depth band (Table 10-4), clamped
  at 1.0
- initial, mean and final current demand per zone, I = A × i × f_c
- anode mass M = I_mean × t_f × 8760 / (ε × u) and count N = ceil(M / m_a) (Table 10-6
  capacity, Table 10-8 utilisation)
- mounting-specific anode resistance and current-output checks using fresh geometry at installation
  and depleted geometry at end of life (May 2021 §4.9.2 and Table 8-7)

The edition is selected with `design_data.edition` (`"2005"`, `"2010"`, `"2017"`, `"2021"`;
requires #2207 or later). The result carries `standard`, `edition`, `provenance` and the
`citations` of every table value used.

---

## Design Inputs

| Parameter | Value | Unit |
|-----------|-------|------|
| Submerged surface area (one zone) | 12,000 | m² |
| Water depth band | 0–30 | m |
| Climatic region / seawater temperature | temperate / 10 | °C |
| Seawater resistivity | 0.30 | Ω·m |
| Coating category | III | — |
| Design life | 25 | years |
| Anode material | aluminium (Al-Zn-In) | — |
| Anode geometry | stand-off | — |
| Anode length / equivalent radius | 1.5 / 0.08 | m |
| Individual anode net mass | 200 | kg |
| Utilisation factor | 0.90 | — |

---

## Calculation Steps (as the route computes them on this branch)

### Step 1: Current densities (Tables 10-1 / 10-2, temperate, 0–30 m)

```
i_initial = 0.200 A/m²
i_mean    = 0.100 A/m²
i_final   = 0.130 A/m²
```

### Step 2: Coating breakdown (Table 10-4, Category III, 0–30 m: a = 0.02, b = 0.012 per year)

```
f_ci = 0.02
f_cm = 0.02 + 0.012 × 25 / 2 = 0.17
f_cf = 0.02 + 0.012 × 25     = 0.32
```

### Step 3: Current demand

```
I_initial = 12,000 × 0.200 × 0.02 =  48.0 A
I_mean    = 12,000 × 0.100 × 0.17 = 204.0 A
I_final   = 12,000 × 0.130 × 0.32 = 499.2 A
```

### Step 4: Anode mass and count (ε = 2000 Ah/kg, u = 0.90, m_a = 200 kg)

```
M = 204.0 × 25 × 8760 / (2000 × 0.90) = 24,820 kg
N = ceil(24,820 / 200) = 125 anodes   (mass basis)
```

### Step 5: Anode resistance (Dwight, L = 1.5 m, r = 0.08 m, ρ = 0.30 Ω·m)

```
R_a = ρ / (2πL) × (ln(4L / r) − 1) = 0.30 / (2π × 1.5) × (ln(75) − 1) = 0.1056 Ω
```

### Step 6: Current-output checks (E_structure −0.80 V, E_anode −1.05 V)

```
ΔE       = 0.25 V
I_anode  = 0.25 / 0.1056 = 2.367 A
125 anodes: I_total = 125 × 2.367 = 295.9 A
   initial check: 295.9 A ≥  48.0 A  → pass   (count by initial current = 21)
   final check:   Not Evaluated (depleted dimensions unavailable)
```

The 125 anodes provide 295.9 A at installation against the initial demand of 48.0 A.
The final demand is 499.2 A. Checking that demand and determining the governing count
requires the stand-off length and equivalent radius at design utilisation.

---

## Results Summary (code output on this branch)

| Output | Value | Unit |
|--------|-------|------|
| Current density i_initial / i_mean / i_final | 0.200 / 0.100 / 0.130 | A/m² |
| Coating factor f_ci / f_cm / f_cf | 0.02 / 0.17 / 0.32 | — |
| Initial current demand I_initial | 48.0 | A |
| Mean current demand I_mean | 204.0 | A |
| Final current demand I_final | 499.2 | A |
| Total anode mass required (mass basis) | 24,820 | kg |
| Anode count (mass basis) | 125 | — |
| Fresh anode resistance R_a | 0.1056 | Ω |
| Driving voltage ΔE | 0.25 | V |
| Initial output per anode | 2.367 | A |
| Initial output with 125 anodes | 295.9 | A |
| Count by initial / final current | 21 / Not Evaluated | — |
| Governing case | Not Evaluated | — |
| Recommended anode count | Not Evaluated | — |
| Provenance (2021 edition) | verified-2021-tables | — |

This example returns May 2021 Tables 8-1, 8-2, 8-4, 8-6 and 8-7 and §2.4.2
(design protective potential).

---

## Python Example

```python
from digitalmodel.infrastructure.base_solvers.hydrodynamics.cathodic_protection import CathodicProtection

cfg = {
    "inputs": {
        "calculation_type": "DNV_RP_B401_offshore",
        "design_data": {
            "design_life": 25.0,
            "edition": "2021",      # requires #2207 or later
        },
        "structure": {
            "zones": [
                # depth_m selects the Table 10-1 / 10-2 depth band (default 0 -> "0-30")
                {"zone": "submerged", "area_m2": 12000.0, "coating_category": "III", "depth_m": 20},
            ],
        },
        "environment": {
            "seawater_temperature_C": 10.0,      # temperate band
            "seawater_resistivity_ohm_m": 0.30,
        },
        "anode": {
            "type": "stand_off",
            "length_m": 1.5,
            "radius_m": 0.08,
            "material": "aluminium",
            "utilization_factor": 0.90,
            "individual_anode_mass_kg": 200.0,
        },
    }
}

r = CathodicProtection().router(cfg)["results"]
zone = r["current_demand_A"]["submerged"]
print("Standard / edition / provenance:", r["standard"], r["edition"], r["provenance"])
print("i initial/mean/final (A/m2): {:.3f} / {:.3f} / {:.3f}".format(
    zone["i_initial_A_m2"], zone["i_mean_A_m2"], zone["i_final_A_m2"]))
print("f_ci / f_cm / f_cf:          {:.3f} / {:.3f} / {:.3f}".format(
    zone["f_ci"], zone["f_cm"], zone["f_cf"]))
print("I initial/mean/final (A):    {:.1f} / {:.1f} / {:.1f}".format(
    r["current_demand_A"]["total_initial_A"], r["current_demand_A"]["total_mean_A"],
    r["current_demand_A"]["total_final_A"]))
print("Anode mass (kg):             {:.0f}".format(r["anode_requirements"]["total_mass_kg"]))
print("Anode count (mass basis):    {}".format(r["anode_requirements"]["anode_count"]))
print("Anode resistance (ohm):      {:.4f}".format(r["anode_resistance_ohm"]))
v = r["current_output_verification"]
print("Output per anode (A):        {:.3f}".format(v["anode_current_output_per_anode_A"]))
print("Governing case:              {}".format(v["governing_case"]))
print("Recommended anode count:     {}".format(v["recommended_anode_count"]))
print("Citations:", r["citations"])
```

---

## Notes

1. **Depleted geometry.** For a stand-off anode, supply `anode.final_length_m` and
   `anode.final_radius_m`. For flush mounting, supply `final_length_m`, `final_width_m`
   and `final_thickness_m`, plus `final_exposed_area_m2` for a short flush anode.
   For a bracelet, supply `final_exposed_area_m2` or the final outer radius and length
   of the exposed cylinder. The resistance formula is selected from the final dimensions.
2. **Incomplete checks.** With no depleted geometry, the route returns `None` for
   final output, final count, governing case and recommended count. The mass count
   and initial-current count remain available.
3. **Multi-zone models:** add further entries to `structure.zones` with distinct `zone` IDs and
   `base_zone` set to `submerged`, `buried`, `splash` or `atmospheric` when one physical zone
   carries several coating categories; `depth_m` sets each zone's depth band.
4. **ABS comparison:** the same structure type under the ABS GN Offshore 2018 method is in
   `example-03-platform-abs-offshore-2018.md`; the two methods use different current-density
   and coating-breakdown tables and should not be mixed.
