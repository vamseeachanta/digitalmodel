# Vessel radii of gyration

Model lightship, cargo and ballast as aligned uniform blocks. Use kg and m
with x longitudinal, y transverse and z up from one common datum. Give each
block its own centre and full dimensions. Zero dimensions allow a point or
plate. For ballast use the dimensions of the occupied volume.

```python
from digitalmodel.naval_architecture.gyradius import gyradius_from_mass_distribution
from digitalmodel.naval_architecture.mass_properties import BodyInput
from digitalmodel.naval_architecture.seakeeping import natural_pitch_period, natural_roll_period

rigid = gyradius_from_mass_distribution(
    lightship=[BodyInput(12000, (-1, 0, 1), 6, 4, 2)],
    cargo=[BodyInput(6000, (5, 2, 3), 4, 2, 2)],
    ballast=[BodyInput(6000, (1, -2, -1), 2, 2, 0)],
)
roll_s = natural_roll_period(10, 2, inertia=rigid)
pitch_s = natural_pitch_period(30, 8, 24, inertia=rigid)
```

This illustrative load has a mass of 24,000 kg and a centre at (1, 0, 1) m.
Each diagonal moment combines the block moments about their own centres
and the parallel-axis contributions about the loaded centre. The resulting
`ixx`, `iyy`, `izz` are 122,000, 244,000 and 258,000 kg m². Each of
`kxx`, `kyy`, `kzz` is the square root of the corresponding moment divided
by the total mass. The axes stay parallel to the input frame.

In the `hull_seakeeping` workflow, set `vessel.mass_distribution` to a mapping
with a `lightship` list and optional `cargo` and `ballast` lists. Each item
has the fields `mass_kg`, `centre_m`, `length_m`, `breadth_m` and `height_m`.
The mass must match `displacement_tonnes` after conversion. The workflow
reports `gyradii_m` and uses the rigid radii for roll and pitch. Supply GM
and GML for that loading condition, including any free-surface corrections.

## Comparing a ship with reference values

Compare `rigid.ratios(beam_m=..., lpp_m=...)` with a row such as
`TYPICAL_GYRADIUS_RATIOS["oil_tanker"]["full_load"]`.
Roll uses beam. Pitch and yaw use length between perpendiculars.
The roll ratios come from [ClassNK CSR-B&T, Part 1, Ch 4, Sec 3, Tables 1 and 2](https://www.classnk.or.jp/hp/pdf/rules/amendments/e-Amendments/15.02.27/393_part_csr-b-t%28establishment%29_e.pdf#page=149).
The longitudinal ratios use the generic estimate in
[ITTC 7.5-02-07-02.3, Rev 06, p. 5](https://www.ittc.info/media/9709/75-02-07-023.pdf#page=5).
These comparisons carry no pass/fail threshold. Without an inertia result or
explicit radius, the period functions retain 0.40 B and 0.25 LWL.

## Added rotational inertia

For known diagonal added moments, call `effective_rotational_inertia` with
the coefficients in kg m² at one frequency about the same centre and axes.
For a long, fully submerged circular or elliptical cylinder, the same module
offers `submerged_cylinder_inertia`. It integrates the sectional coefficients
in [DNV-RP-C205, October 2010, Table D-1](https://home.hvl.no/ansatte/gste/ftp/Marinlab_files/Litteratur/DNV/rp-c205.pdf#page=116)
along the cylinder. This approximation assumes unbounded ideal fluid and
neglects end effects, the free surface and nearby boundaries.

Pass either effective result explicitly as `inertia` to use
`sqrt((I + A) / M)`. The period equations assume hydrostatic equilibrium,
uncoupled motion and fixed added moments, following
[DNV-RP-C205 §§7.1.3.6 and 7.2.1.10–12](https://home.hvl.no/ansatte/gste/ftp/Marinlab_files/Litteratur/DNV/rp-c205.pdf#page=64).
The caller selects the frequency. The calculation does not solve for a
frequency-dependent mode.
