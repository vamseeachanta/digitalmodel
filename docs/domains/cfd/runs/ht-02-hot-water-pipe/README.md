# HT-02: hot-water pipe in air, conjugate heat transfer

**Answer. Pass.** With OpenFOAM v2606 `chtMultiRegionFoam`, the mean Nusselt number round the pipe is **2.5 % above the reference in free convection and 4.7 % above it in forced convection** (limit 5 %). Heat flow agrees on the solid and fluid sides of each surface to better than 0.01 % (limit 1 %).

- **Grid.** Forced flow is grid-converged: the uncertainty on mean Nu is 0.03 %. In free flow the three grids differ by at most 0.6 %, which is the scatter from a slowly swaying plume and not a grid trend, so no order is claimed.
- **What it does not prove.** The air side carries almost all the thermal resistance, so this case tests the exchange of heat at the surface but hardly tests conduction in the solid. HT-03 does that.
- **A better total can be a worse answer.** The published mesh with its first-order scheme reads closer on forced mean Nu (+3.3 %), but its vortex shedding is wrong: Strouhal number 0.130 instead of 0.179 and a fifth of the lift.
- **Trap found.** `incompressiblePerfectGas` with `sutherland` transport silently gives air a conductivity 26 % too high. See Section 4.

## 1. Case

Copper pipe, outer diameter 44.2 mm, bore 30.94 mm, carrying water at 5 m/s, in air at 300 K. Geometry and operating points follow the open cases of Zenodo 7635861 (CC BY 4.0) [1].

| | Free | Forced |
|---|---|---|
| Water, K | 315 | 330 |
| Air | still, gravity on | 0.0489 m/s upward, gravity off |
| Ra or Re at film temperature | Ra 1.03 × 10⁵ | Re 124 (136 at inlet temperature) |
| Time simulated; averaged over | 45 s; last 15 s | 110 s (fine 85 s); last 50 s (fine 40 s) |
| Reference | Saitoh et al. 1993 [2] | data file in [1], labelled experimental |

Table 1. Operating points.

**The free-convection reference is not a measurement.** Saitoh et al. is a numerical benchmark solution; the programme and the archive both call it data. The forced-flow file does not name its experiment.

The air flow is two-dimensional, so the grids have one cell along the 80 mm pipe. Convection and time schemes are second order. Grids refine by 1.5 in each direction, and the time step with them:

| Grid | Cells | Cells round the pipe | Time step, forced / free (ms) |
|---|---:|---:|---|
| Coarse | 13 568 | 128 | 15 / 10 |
| Medium | 30 528 | 192 | 10 / 6.7 |
| Fine | 68 688 | 288 | 6.7 / 4.4 |
| Published mesh, one layer of its 16 | 34 165 | 139 | 10 / 6.7 |

Table 2. Grids. The programme listed two grids of 0.10 and 0.55 million cells; those counts include 16 identical layers along the pipe.

## 2. Results

| Run | Mean Nu | Reference | Difference | Nu front | Nu back | Solid against fluid heat flow, outer / inner surface |
|---|---:|---:|---:|---:|---:|---|
| Free, coarse | 8.09 | 7.88 | +2.6 % | 10.00 | 2.02 | < 0.01 % / < 0.01 % |
| Free, medium | 8.13 | 7.88 | +3.2 % | 10.08 | 2.01 | < 0.01 % / < 0.01 % |
| Free, fine | 8.08 | 7.88 | +2.5 % | 9.98 | 2.02 | < 0.01 % / < 0.01 % |
| Free, published mesh, first order | 8.12 | 7.88 | +3.1 % | 10.01 | 2.47 | < 0.01 % / < 0.01 % |
| Forced, coarse | 5.80 | 5.55 | +4.5 % | 10.53 | 3.36 | < 0.01 % / < 0.01 % |
| Forced, medium | 5.81 | 5.55 | +4.7 % | 10.51 | 3.34 | < 0.01 % / < 0.01 % |
| Forced, fine | 5.81 | 5.55 | +4.7 % | 10.50 | 3.32 | < 0.01 % / < 0.01 % |
| Forced, published mesh, first order | 5.73 | 5.55 | +3.3 % | 10.31 | 3.36 | < 0.01 % / < 0.01 % |

Table 3. Results. Nu uses the air conductivity at film temperature.

![Local Nusselt number](results/nusselt.png)

Figure 1. Local Nusselt number. The grids lie on top of each other.

- **Free.** Nu is 3 % high at the bottom and 2 % high at the side. The plume sways slowly above the pipe, which moves the heat flow by about 1.2 % peak to peak.
- **Forced.** Front, side and minimum agree well. The gap is at the back (150 to 170 degrees), where the computed values are up to 0.6 higher. All three grids agree there, so it is not a grid error. Candidates are the reference's own Reynolds number and free-stream conditions, which the file does not give.
- **First-order scheme.** On the published mesh it lowers forced mean Nu by 1.4 %, which happens to be towards the reference. It also damps the wake: Strouhal number 0.130, drag coefficient 1.16 and lift amplitude 0.10, against 0.179, 1.35 and 0.45 on the fine grid. The local profile is no closer to the reference (root-mean-square difference 0.31 against 0.30). Do not use it for shedding flows.
- **Independent checks.** The Strouhal number is 0.179 and the drag coefficient 1.35, both usual for a circular cylinder near Re 130. Churchill and Bernstein's correlation gives a mean Nu of 5.7 at film Re 124, 2 % below this work. Churchill and Chu's gives 7.8 for the free case, 3 % below.

![Temperature](results/temperature.png)

Figure 2. Air temperature rise at the final instant.

## 3. Grid and time-averaging uncertainty

| Quantity | Coarse | Medium | Fine | Behaviour | U, fine grid |
|---|---:|---:|---:|---|---:|
| Forced: mean Nu | 5.799 | 5.807 | 5.809 | monotonic | 0.03 % |
| Forced: Nu at front | 10.528 | 10.511 | 10.501 | monotonic, order 1.4 | 0.16 % |
| Forced: Nu at back | 3.365 | 3.341 | 3.325 | monotonic, order 1.0 | 1.2 % |
| Forced: drag coefficient | 1.339 | 1.349 | 1.352 | monotonic | 0.21 % |
| Forced: Strouhal number | 0.1737 | 0.1771 | 0.1785 | monotonic, order 2.2 | 0.79 % |
| Free: mean Nu | 8.085 | 8.128 | 8.079 | no trend | not claimed |
| Free: Nu at back | 2.022 | 2.012 | 2.015 | oscillatory | 0.26 % |

Table 4. Grid study by ITTC 7.5-03-01-01, with the fine-grid GCI at a safety factor of 1.25. Where the observed order exceeds 2, the uncertainty uses 2. Space and time are refined together, so U covers both.

For the free case the two halves of the averaging window differ by 0.3 to 0.8 %. That is as large as the differences between grids, so about 0.8 % is the honest uncertainty on its mean Nu.

## 4. What the port to v2606 needed

1. **Air conductivity.** `incompressiblePerfectGas` returns zero for c<sub>p</sub> - c<sub>v</sub>. The `sutherland` model uses that difference in its conductivity formula, so k came out at 0.0351 instead of 0.0278 W/m/K. The first runs read Nu about 18 % high with a perfect heat balance. Use `perfectGas`, or `const` transport with a stated Prandtl number. The generator test checks this.
2. `ideasUnvToFoam` has no `-region` option; each region is imported in its own folder.
3. `sutherland` with `hConst` is not offered by the transient solver. JANAF coefficients with a constant heat capacity replace it.
4. With air at 10⁵ Pa absolute, the pressure residual cannot fall below about 10⁻⁶. A tighter tolerance makes every step run to the 1 000-iteration limit.
5. The steady solver `chtMultiRegionSimpleFoam` diverged for free convection in the open air box, so the plume is marched in time.

The published water properties use a Prandtl number of 0.7; water is near 3.7. The port keeps it and the cases here correct it. The effect on Nu is negligible because the water side carries so little resistance.

## 5. Limits

- Two-dimensional air flow, no radiation, and smooth side walls 0.775 m from the pipe.
- The machine was shared with other work, so wall times are upper bounds.
- The full 16-layer published mesh was not run: at its Courant limit it needs several hundred thousand steps.

## 6. Reproduce

```sh
python make_case.py <runs>/forced_medium --mode forced --grid medium --run
python make_case.py <runs>/forced_fine --mode forced --grid fine --end 85 --average-from 45 --np 3 --run
python port_published.py <runs>/free_published --mode free --source <unpacked archive> --run
python reduce.py <runs> <unpacked archive> results && python plot.py <runs> <unpacked archive> results
```

Set-up and manifest of every run are in `results/runs.json`; local profiles are in `results/nu_*.csv`.

## References

1. OpenFOAM cases for the validation of the CHT model (2023), CC BY 4.0. https://doi.org/10.5281/zenodo.7635861. Reference values and published curves are used from this archive; its files are not copied here.
2. Saitoh, T., Sajiki, T., Maruhara, K. (1993). Bench mark solutions to natural convection heat transfer problem around a horizontal circular cylinder. Int. J. Heat Mass Transfer 36:1251-1259.
