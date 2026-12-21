# GPU cold plate: conjugate heat transfer against a thermal resistance network

For a 700 W bare-die GPU on a copper straight-fin cold plate with 1.5 L/min of
30 C water, CFD gives a mean junction (die active face) temperature of
80.0 C and a junction-to-inlet resistance of 0.0714 K/W. The hand
calculation gives 80.9 C and 0.0727 K/W, a difference of 1.7 % in the rise. The
water outlet temperature matches the energy balance exactly (36.74 C). The
pressure drop is 17 % below the Shah and London value. The likely cause is the
coarse channel mesh (4 cells across a 0.6 mm channel). The hottest die point
is 4.4 K cooler in CFD than the Lee et al. maximum spreading estimate.

## Basis

| Item | Value | Basis |
|---|---|---|
| GPU | 700 W | NVIDIA H100 SXM5 maximum TDP "up to 700 W" (NVIDIA H100 datasheet). The B200 class is about 1,000 W; resistances are independent of power at constant properties, so temperatures scale linearly |
| Die | 26 x 31 x 0.75 mm silicon (806 mm2), k = 130 W/(m K); heat into the bottom (active) face; substrate side adiabatic | GH100 die is 814 mm2 (NVIDIA); thickness and k assumed |
| TIM | 0.10 mm, k = 5 W/(m K) | Assumed, high-performance pad or paste |
| Cold plate | Copper, k = 390 W/(m K); 2.0 mm base over 50 x 40 mm; 40 straight channels 0.6 mm wide, 3.0 mm tall, 0.4 mm fins; adiabatic lid | Assumed. Production skived plates use about 0.1 to 0.3 mm fins; the coarser pitch keeps the mesh near 0.24 million cells |
| Coolant | Water, 30 C inlet, 1.5 L/min, constant properties at about 33 C | Warm-water inlet assumed; flow typical for this power |
| Model | Half plate with a symmetry plane, laminar water (Re 461), plug inlet in each channel | |

Table 1. Case basis.

Hand calculation (`src/digitalmodel/thermal/cold_plate.py`):

- Channel: D_h = 1.0 mm, v = 0.347 m/s, Re = 461, Pr = 5.05, Graetz number 46.6.
- Friction: f Re = 19.07 (Shah and London, aspect ratio 0.2), plus the
  entrance term K(inf) = 0.99: dp = 556 Pa (497 Pa fully developed).
- Heat: Nu = 5.74 fully developed (H1) and 7.79 with the Hausen entrance
  correction. h = 4,828 W/(m2 K); fin efficiency 0.85; effective h on the
  footprint is 27,465 W/(m2 K).
- Resistances (K/W): die 0.0072; TIM 0.0248; base 1-D 0.0026; spreading
  0.0151 (average), Lee et al.; convection 0.0182; caloric (half) 0.0048.
  Junction to inlet 0.0727.

## Results

| Quantity | CFD | Hand calculation | Difference | Cause of differences over 10 % |
|---|---|---|---|---|
| Junction mean, die active face (C) | 80.00 | 80.86 | -1.7 % of rise | |
| Junction maximum (C) | 85.60 | 90.02 | -7.4 % of rise | |
| Case mean, die top face (C) | 74.99 | 75.85 | -1.9 % of rise | |
| Water outlet (C) | 36.74 | 36.74 | 0.0 % | |
| R junction to inlet (K/W) | 0.0714 | 0.0727 | -1.7 % | |
| R case to inlet (K/W) | 0.0643 | 0.0655 | -1.9 % | |
| Pressure drop, channels only (Pa) | 462 | 556 (497 fully developed) | -16.9 % | Coarse wall resolution (4 x 12 cells per channel) underestimates wall shear. A mesh study is the next step. Manifolds and fittings are not modelled; a real plate drop is set mainly by them |

Table 2. GPU cold plate CHT against the thermal resistance network.
chtMultiRegionSimpleFoam, four regions (water 96,000, copper 120,000, die
14,508, TIM 9,672 cells), 4,000 iterations, 6 ranks, 3.3 minutes. Energy
check: water heat pick-up 700.0 W against 700 W input.

![Die temperature and comparison](results/700W_1p5lpm/gpu_cold_plate.png)

The TIM is the largest resistance (34 % of the total), then convection
(25 %) and base spreading (21 %). A thinner bond line or a liquid-metal TIM
would give the largest gain. Finer fins would come next: the convection term
of 0.018 K/W falls roughly in proportion to the fin pitch.

## Reproduce

```sh
NP=6 ./Allrun <run_dir> 700 1.5 4000
python analyze.py <run_dir> results/700W_1p5lpm
```
