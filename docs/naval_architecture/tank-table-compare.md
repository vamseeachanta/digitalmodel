# Tank-table comparator

`digitalmodel.naval_architecture.tank_table_compare` compares the tank tables (compartment
capacities) of two stability models of one ship (issue #6133). Compartments are matched on
their centroids, because names often differ between models. The comparator reports the
differences in volume, weight, centroid and free-surface moment (FSM), and flags the
likely cause of each large difference.

## Inputs

Each table is a CSV file, a `pandas.DataFrame` or a list of row mappings with these columns:

| Column | Meaning |
|---|---|
| `name` | compartment name, unique within the table |
| `volume_m3` | capacity at 100 % full; net of permeability by default (`--a-basis gross` for moulded volume) |
| `permeability` | volume permeability, in (0, 1] |
| `spgr` | specific gravity of the contents (fresh water 1.000) |
| `weight_t` | weight of the contents at 100 % |
| `lcg_m`, `tcg_m`, `vcg_m` | centroid in the table's own frame |
| `fsm_tm` | maximum free-surface moment, t·m |

Table 1: tank-table columns. `name`, `volume_m3` and the three centroids are required.

Each table has its own frame: `common = origin + sign × value` per axis. For example, model
B below measures LCG from midship (50 m forward of the aft perpendicular) and TCG positive
to starboard, so its frame is `--b-origin 50 0 0 --b-signs 1 -1 1`.

## Method

1. Each centroid is converted to the common frame.
2. Matching runs in three passes. Pass 1 matches one tank to one tank, with each centroid
   component within the tolerance (default 1.0, 0.5, 0.5 m) and the gross volume within
   10 %. Pass 2 matches one tank to a group of two to four tanks on the other side. The
   group's centroid is the volume-weighted mean of its members, and its volume, weight
   and FSM are their sums. Pass 3 matches on centroid only, at three times the tolerance.
3. The differences are `(B − A) / A × 100`, both as reported and at equal permeability
   and SpGr (the "equal basis" columns). A permeability of 0.95 against 0.985 reads
   −3.55 % as reported and 0.00 % at equal basis, so the comparator does not report it as
   a geometry difference.
4. Unmatched compartments are listed by side. Rows with a non-finite or non-positive
   volume or a non-finite centroid are listed with their reason; they are not dropped
   silently.
5. Each match can carry these flags: *partial definition* (volume far below, TCG moved
   outboard), *un-deducted void* (volume high, centroid moved), *permeability or SpGr
   convention*, and *weight differs from volume × SpGr*. A flag is a screening indication
   for review, not a finding on the model.

A missing permeability, SpGr, weight or FSM leaves the affected difference as `n/e`
(not established). It is never taken as zero.

## Example

The synthetic box-barge tables in `examples/naval_architecture/tank_table_compare/` have
closed-form volumes `l·b·h`, centroids at the box centres, and FSM `μ·ρ·l·b³/12`, where `l`
is the length along the ship and `b` the breadth across it.

```bash
python -m digitalmodel.naval_architecture.tank_table_compare \
    examples/naval_architecture/tank_table_compare/model_a.csv \
    examples/naval_architecture/tank_table_compare/model_b.csv \
    --b-origin 50 0 0 --b-signs 1 -1 1 \
    --csv comparison.csv --markdown comparison.md
```

| A | B | Method | Volume % | Volume % equal basis | dTCG m | FSM % | Flag |
|---|---|---|---|---|---|---|---|
| WB1P | Water Ballast No.1 Port | one-to-one | −3.55 | +0.00 | +0.000 | −3.55 | permeability or SpGr convention |
| FO.C | FO 3P + FO 3S | group | +0.00 | +0.00 | +0.000 | −75.00 | — |
| FW | FW tank | centroid only | −50.00 | −50.00 | +1.250 | −87.50 | partial definition in B |
| DB2 | DB 2 | one-to-one | +8.00 | +8.00 | +0.000 | +8.00 | un-deducted void in B (dLCG +0.400 m) |

Table 2: part of the example comparison; the full output is `comparison.md` in the example folder.

The FO.C row shows a real difference in free-surface effect. A centre-line bulkhead halves
the breadth of each tank, so the two halves together have `2 × (1/2)³ = 1/4` of the FSM of
the undivided tank, which is −75 %. SLOP in A and Chain locker in B have no counterpart, so
they are listed as unmatched.
