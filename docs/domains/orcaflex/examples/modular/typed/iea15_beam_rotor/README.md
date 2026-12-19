# IEA 15 MW rotor with beam-model blades

**What it shows:** a public windIO v2 turbine file turned into an OrcaFlex 12.0
rotor with beam blades. The rotor stands alone, parked and feathered, so the
blade data can be checked before a tower is added.

**Status:** the YAML is generated and passes this repository's validators. It has
not been loaded in OrcaFlex; that needs a 12.0 licence. See the checks below.

## Convert another turbine

```
python -m digitalmodel.solvers.orcaflex.windio_orcaflex turbine.yaml rotor.yml
```

`rotor.yml` holds the `generic` part of a spec: the turbine with its typed
`beam_blade`, and its wing types. Add the position, generator control, pitch,
damping and wind. Version 1 files are refused; windIO ships a converter to
version 2.

## What to know about the data

- **Section axes.** The windIO 2.0 schema text says section x points to the
  trailing edge. The published IEA 15 MW and 22 MW files have x towards the suction
  side, so `K44` is edgewise. The reader follows the files, and refuses a file
  whose thin sections are stiffer flapwise than edgewise.
- **Lost data.** The OrcaFlex table has no place for couplings such as bend-twist.
  The converter refuses them unless `--accept-lost-coupling` is given. The IEA
  files have none.
- **Damping.** windIO gives damping ratios per mode, which need the mode
  frequencies to become coefficients. This example uses the stiffness-proportional
  coefficients of the published BeamDyn blade instead.
- **Not carried over:** unsteady aerofoil coefficients, so `UAEnabled` is off, and
  blade point masses.

## How it was checked without a licence

- Rebuilding the 6x6 stiffness and inertia from the converted table gives the
  windIO values back.
- The converted EI, GJ, twist, centre of mass, neutral axis and shear centre agree
  with the 15 MW blade of the K03 example in this repository.
- Blade mass: 66.9 te.

## Checks that need a licence

1. Load the model and confirm that every option text is accepted.
2. Run a modal analysis of one blade. A separate calculation for a straight blade,
   without shear, gives 0.52 Hz for the first flapwise mode and 0.71 Hz for the
   first edgewise mode. Flapwise must come first; if not, EIx and EIy are swapped.
3. Double the elements and the aerodynamic points and compare the root loads.
4. Check the hub centre of mass: windIO does not say which way along the shaft is
   positive. Downwind is assumed.

Turbine data: [windIO](https://github.com/IEAWindSystems/windIO) and
[IEA-15-240-RWT](https://github.com/IEAWindSystems/IEA-15-240-RWT), Apache
License 2.0. Units are converted to te, kN and m.
