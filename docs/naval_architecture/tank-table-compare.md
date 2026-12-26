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
   10 % of A's, `|B − A| / A`. Pass 2 matches one tank to a group of two to four tanks
   on the other side. The group's centroid is the volume-weighted mean of its members,
   and its volume, weight and FSM are their sums. The volume test is A-relative on both
   sides, as in pass 1. Pass 3 matches on centroid only, at three times the tolerance.
   Passes 1 and 3 pick the nearest centroids first. Pass 2 takes the single tanks from the
   largest down. Its candidates are the 8 nearest tanks on the other side, after
   dropping any tank whose pair with the smallest other tank already exceeds the upper
   volume limit. A pair below the lower limit is kept, since more members can add to it. It ranks candidate groups by volume error, then by centroid
   distance, then by the number of members.
3. The differences are `(B − A) / A × 100`, both as reported and at equal permeability
   and SpGr (the "equal basis" columns). A permeability of 0.95 against 0.985 reads
   −3.55 % as reported and 0.00 % at equal basis, so the comparator does not report it as
   a geometry difference.
4. Unmatched compartments are listed by side. Rows with a non-finite or non-positive
   volume, a non-finite centroid, or a gross volume (net volume / permeability) that
   overflows the floating-point range are listed with their reason; they are not dropped
   silently.
5. Each match can carry these flags: *partial definition* (volume far below, TCG moved
   outboard), *un-deducted void* (volume high, centroid moved), *permeability or SpGr
   convention*, and *weight differs from volume × SpGr*. A flag is a screening indication
   for review, not a finding on the model. In a group, each member's weight is checked
   on its own and named in the flag. The void flag uses the largest single-axis centroid
   change. "At least" and "within" include the limit (with a 1e-9 roundoff allowance), so
   exactly 20 % and 0.10 m flag a partial definition. A NaN difference is never "within"
   a limit, so it neither matches nor reads as agreement at equal basis.

The default thresholds are project choices, not values from a code or standard: matching
at 1.0, 0.5, 0.5 m and 10 %, groups of up to 4 from the 8 nearest candidates, the
centroid-only pass at 3.0, 1.5, 1.5 m, and flags at 20 % with 0.10 m, 3 % with 0.05 m,
and 0.5 %.

A missing SpGr, weight or FSM leaves the affected difference as `n/e` (not established).
It is never taken as zero. A missing permeability does the same in a gross-basis table.
In a net-basis table (the default) it is an exception. The gross volume, which every
pass matches on, is then not established, so the row is listed as one that cannot take
part. Use `--a-basis gross` when the table holds moulded volumes.

In a group, the equal-basis weight and FSM are the sums of each member's own normalised
value. A summed weight divided by a mean SpGr would hide differences between members.

The command line stops with an error, before writing anything, when `--csv` or
`--markdown` names an input table, or when both name the same file. On Windows it also
refuses an output name that ends in a dot or a space, because Windows drops those
characters, and it treats names that differ only in case as the same file. It also
refuses an output name with a colon after the drive, which names a file stream
(`same.out::$DATA` is the file `same.out`), and a `\\?\` or `\\.\` namespace prefix.
Microsoft documents both forms: [file streams](https://learn.microsoft.com/en-us/windows/win32/fileio/file-streams)
and [Win32 file namespaces](https://learn.microsoft.com/en-us/windows/win32/fileio/naming-a-file#win32-file-namespaces).
As a last check, the command stops with code 2 before writing the Markdown report if
that file turns out to be the CSV it has just written (for example, through an 8.3 short
name); the CSV is then kept.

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

## Basis

The free-surface moment of a tank with parallel vertical sides is `M_fs = l·b³·ρ/12`. The
free-surface correction sums the moments of the slack tanks and divides by displacement
(UK MCA, [MSIS 43 Rev 05.23, Part B, Annex 1, 2.1.1, p. 103](https://assets.publishing.service.gov.uk/government/uploads/system/uploads/attachment_data/file/1151745/MSIS43_Intact_Stability_R05.23.pdf#page=103)).
That formula has no permeability factor; the factor `μ` in the examples is the synthetic
model's assumption. Whether a source stability program scales FSM by volume permeability
is not established. The equal-basis FSM `FSM / (μ·SpGr)` compares like with like only
when both programs do. Otherwise the reported FSM % is the comparison to use.
