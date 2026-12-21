# B01 drilling riser hand check

The isolated main pipe remains in tension at the initial positions. The lower
flex joint governs the positive-tension assumption. Its margin above zero is
3333.038 kN. Coupled equilibrium and the modes of the complete system still
need a versioned solver readback under [#3958](https://github.com/vamseeachanta/digitalmodel/issues/3958).

```text
Ring effective tension (kN) = 10074.053
Lower flex joint effective tension (kN) = 3333.038
Lateral periods (s), fundamental first = 30.1123, 14.9919, 9.9647, 7.4468, 5.9314
Agreement with coupled B01 statics and modes is not established.
```

<svg viewBox="0 0 360 185" width="360" role="img" aria-label="B01 elevation, schematic, two of four links shown">
  <path stroke="currentColor" fill="none" d="M65 12h70l-35 36-35-36M100 48v115M25 75h115M90 173l10-10 10 10Z"/>
  <g fill="currentColor" font-size="12">
    <circle cx="100" cy="48" r="3"/><circle cx="100" cy="163" r="3"/>
    <text x="150" y="16">Link anchors +25 m</text>
    <text x="150" y="52">Tensioner ring +20 m</text>
    <text x="150" y="79">Waterline 0 m</text>
    <text x="150" y="167">Lower flex joint −1000 m</text>
  </g>
</svg>

## Basis and limits

All deck readings below are cited from the [public B01 model](../../orcaflex/examples/modular/B01/B01%20Drilling%20riser/master.yml).
The include numbers refer to that file's list. The parser checks the model
digest before applying these assumptions.

| Source | Cited inputs |
|---|---|
| 01, 03 | SI deck units, water surface 0 m, density 1.025 t/m³ |
| 05, 07 | Riser length 1020 m, mesh 5 m, outside and inside diameters 0.65 and 0.60 m, steel 7.85 t/m³, contents 2.2 t/m³, E 212 GPa, normal added mass coefficient 1 |
| 06, 08 | Vessel at origin with zero rotation, ring at +20 m with mass 0.001 t, lower flex joint at −1000 m |
| 11 | Four anchors at radius 2.8 m and elevation +25 m, spring forces 2800 and 3000 kN at 4 and 8 m |

Table 1. Initial geometry, materials and tensioner inputs.

Assume a vertical, inextensible line pinned at both ends. The four springs
carry the main pipe and ring alone. This omits load sharing with the choke,
kill and slip lines, the drill string, end restraint moments and vessel motion.
The initial positions do not establish the solved ring height.

For link length L = √(5² + 2.8²) m, the ring tension in kN is
4 × [2800 + 50(L − 4)] × 5/L − 0.00980665. The last term is the ring weight
using standard gravity 9.80665 m/s² from the [hand checks](../../../../src/digitalmodel/drilling_riser/global_model/hand_checks.py).
The lower tension deducts steel and contents weight over 1020 m and adds
displaced water weight over 1000 m. Only submerged elements carry added mass.

The independent test integrates the beam energy in 40 sine functions,
splitting the integral at the waterline. All five periods agree within the
assumed numerical tolerance of 0.01 %. The separate assumed comparison
limits in #3958 are 5 % for periods and 2 % for tensions. No solver values
are available to assess them. Match lateral shapes in increasing frequency
order and retain outliers.

## Reproduce

From the repository root with the Python 3.12 test environment active, run

```sh
PYTHONPATH=src python -m digitalmodel.drilling_riser.global_model.b01 --check
PYTHONPATH=src python -m pytest tests/drilling_riser/global_model/test_b01.py -q
```

## Run-it-yourself prompt

Recompute the vertical link force and the weight below the ring. Compare the
first five pinned-beam periods with the sine-series test and identify which
assumptions need revisiting before comparing the full model.
