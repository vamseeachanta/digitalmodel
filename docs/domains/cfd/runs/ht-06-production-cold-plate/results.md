# HT-06 results: resolved against porous cold plate

All values are for the whole plate (1000 W), from [results.json](results.json). Resistance is the mean heater temperature minus the inlet temperature, divided by the power. Pressure drop is port to port. The heater, port and pressure monitors are averaged over the last 200 iterations. Wall flux and flow split use the last available output.

## 1. Porous model against resolved model

| Flow (L/min) | R mean, resolved (K/kW) | R mean, porous (K/kW) | Difference | R max, resolved (K/kW) | R max, porous (K/kW) | Difference | Δp, resolved (Pa) | Δp, porous (Pa) | Difference |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 1.0 | 28.24 | 28.04 | -0.7 % | 36.32 | 35.44 | -2.4 % | 1080 | 1124 | +4.2 % |
| 1.5 | 25.19 | 25.06 | -0.5 % | 31.86 | 30.99 | -2.7 % | 1708 | 1757 | +2.9 % |
| 2.0 | 23.55 | 23.48 | -0.3 % | 29.56 | 28.74 | -2.8 % | 2387 | 2440 | +2.2 % |

Table 1. Fine grids of both models: resolved 2.22 million cells, porous 0.29 million cells. The limit is 5 %.

| Flow (L/min) | Resolved Δp, fine grid (Pa) | Resolved Δp, extrapolated (Pa) | Resolved GCI, fine grid | Porous against extrapolated |
|---:|---:|---:|---:|---:|
| 1.0 | 1080 | 1153 | 8.6 % | -2.5 % |
| 1.5 | 1708 | 1921 | 15.5 % | -8.5 % |
| 2.0 | 2387 | 2730 | 18.0 % | -10.6 % |

Table 2. The resolved pressure drop is not grid-converged. Against the extrapolated value the porous model is outside 5 % at 1.5 and 2.0 L/min.

## 2. Grid study

| Flow (L/min) | Quantity | Coarse | Medium | Fine | Behaviour | Uncertainty, fine grid |
|---:|---|---:|---:|---:|---|---:|
| 1.0 | R mean (K/kW), resolved | 28.336 | 28.242 | 28.237 | monotonic, order 7.2 | below 0.1 % (change medium to fine 0.02 %) |
| 1.5 | R mean (K/kW), resolved | 25.271 | 25.192 | 25.187 | monotonic, order 6.4 | below 0.1 % (change 0.02 %) |
| 2.0 | R mean (K/kW), resolved | 23.617 | 23.561 | 23.546 | monotonic, order 2.6 | 0.07 % |
| 1.0 | R max (K/kW), resolved | 36.362 | 36.316 | 36.318 | oscillatory | half-range 0.06 % |
| 1.5 | R max (K/kW), resolved | 31.874 | 31.872 | 31.864 | no order | range 0.03 % |
| 2.0 | R max (K/kW), resolved | 29.486 | 29.558 | 29.559 | monotonic, order 8.9 | below 0.1 % (change +0.006 %) |
| 1.0 | Δp ports (Pa), resolved | 979 | 1048 | 1080 | monotonic, order 1.2 | 8.6 % |
| 1.5 | Δp ports (Pa), resolved | 1551 | 1653 | 1708 | monotonic, order 0.8 | 15.5 % |
| 2.0 | Δp ports (Pa), resolved | 2179 | 2312 | 2387 | monotonic, order 0.7 | 18.0 % |
| 1.0 / 1.5 / 2.0 | Δp fin block (Pa), resolved | 933 / 1444 / 1985 | 985 / 1519 / 2079 | 1019 / 1574 / 2162 | rising; no order for these ratios at 1.5 and 2.0 | not established |
| 1.0 / 1.5 / 2.0 | R mean (K/kW), porous | 28.056 / 25.072 / 23.506 | 28.020 / 25.034 / 23.469 | 28.036 / 25.057 / 23.478 | no trend | half-range 0.06 to 0.08 % |
| 1.0 / 1.5 / 2.0 | Δp ports (Pa), porous | 1112 / 1740 / 2415 | 1119 / 1750 / 2429 | 1124 / 1757 / 2440 | rising slowly | half-range 0.5 % |

Table 3. Three grids refined by 1.5 and then 4/3 in every direction (resolved 0.28, 0.94 and 2.22 million cells; porous 0.04, 0.12 and 0.29 million, whose cells across the plate round to 20, 29 and 39, ratios 1.45 and 1.34, so porous GCIs are not used). Uncertainty is the GCI of `digitalmodel.verification` (Celik et al. 2008, unequal ratios, safety factor 1.25). An observed order above 2 makes the GCI too small to rely on, so the medium-to-fine change is quoted beside it.

| Run | R mean swing | Δp swing | Outlet temperature rise swing |
|---|---:|---:|---:|
| Resolved, fine, 1.0 / 1.5 / 2.0 L/min | 0.03 / 0.08 / 0.07 % | 0.3 / 1.0 / 1.6 % | 1.6 / 3.5 / 3.9 % |
| Porous, fine, 1.0 / 1.5 / 2.0 L/min | 0.01 / 0.06 / 0.08 % | 0.6 / 0.9 / 1.2 % | 0.2 / 0.3 / 0.6 % |

Table 4. Range over the last 200 iterations, as a share of the value. The resolved fine runs started from the medium solution and ran 500 to 600 iterations.

## 3. Manifold flow split

| Flow (L/min) | Model | Channel flow, max / mean | Channel flow, min / mean | Share of flow, channel centres 0 to 4.5 / 5 to 9.5 / 10 to 14.5 / 15 to 19.5 mm | Against uniform |
|---:|---|---:|---:|---|---|
| 1.0 | resolved | 1.066 | 0.948 | 0.254 / 0.256 / 0.247 / 0.243 | +5.4 / +1.2 / -2.3 / -4.1 % |
| 1.0 | porous | 1.039 | 0.938 | 0.250 / 0.257 / 0.249 / 0.244 | +3.9 / +1.4 / -1.6 / -3.5 % |
| 1.5 | resolved | 1.093 | 0.911 | 0.259 / 0.257 / 0.245 / 0.239 | +7.6 / +1.4 / -3.1 / -5.5 % |
| 1.5 | porous | 1.056 | 0.925 | 0.254 / 0.258 / 0.248 / 0.241 | +5.4 / +1.8 / -2.2 / -4.7 % |
| 2.0 | resolved | 1.111 | 0.892 | 0.263 / 0.259 / 0.242 / 0.236 | +9.5 / +2.1 / -4.3 / -6.9 % |
| 2.0 | porous | 1.074 | 0.912 | 0.257 / 0.259 / 0.246 / 0.238 | +7.0 / +2.3 / -3.0 / -6.0 % |

Table 5. Flow per channel at mid-length, fine grids, half plate (channel centres from the centre line). The first band holds the half central channel and nine more (9.5 of the 39.5 channels in the half plate), the others ten each, so uniform flow gives 0.2405 / 0.2532 / 0.2532 / 0.2532; the last column is each share against its own uniform value. The porous max / mean is normalised by 39.5 channel pitches against a porous width of 19.85 mm, which reads 0.5 % low for uniform flow; the porous min / mean is the last channel, set by the no-slip side wall and the interpolation, not by the manifold.

![Resistance and flow split](ht06_resistance_split.png)

Figure 1. Resistance against flow on all grids (left); channel flow across the half plate at 1.5 L/min (right).

## 4. Checks

| Check | Result |
|---|---|
| Heat into the water through the wetted walls, resolved, all runs | 500.0 W of 500 W (half plate) |
| Heat carried out of the outlet port, porous, all runs | +0.06 to +0.60 % of the power |
| Heat carried out of the outlet port, resolved, fine grid | +0.6, +1.8 and +4.2 % at 1.0, 1.5 and 2.0 L/min; water flows back in through part of the outlet port, which biases the flux-weighted outlet temperature; not used |
| Fin block Δp, resolved fine grid, against Shah and London with K(∞) for the channels alone (1024, 1552, 2092 Pa) | -0.4, +1.4 and +3.3 %; the CFD value also holds the entry and exit losses |
| Manifold share of the port-to-port Δp, resolved fine grid | 60, 134 and 225 Pa: 6 to 9 % |
| Mesh | 45 region checks reported as passed. Independent confirmation is not established without the logs |

Table 6. Balance and plausibility checks.
