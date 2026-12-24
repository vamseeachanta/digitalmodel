# Weight-list reconciler

`digitalmodel.naval_architecture.weight_list_reconcile` compares two lists of the same
weights item by item: for example a source table and the items entered in a stability
program. It lists matched items, items in one list only, items counted twice, sign errors,
unit mismatches and datum differences. Each item also gets its effect on total weight and
on LCG, TCG and VCG. The effects are worked out by moments, so they add up to the total
difference between the two lists.

## Inputs

Each list is a `WeightList`, built from row mappings (`weight_list_from_rows`, which also
takes a `pandas.DataFrame`), from a CSV file (`read_weight_csv`) or from stability-program
`WEIGHT` lines (`read_weight_lines`).

| Column | Meaning |
|---|---|
| `name` | item name; case and spacing are ignored when names are matched |
| `weight` | weight; a negative value is a deduction |
| `lcg`, `tcg`, `vcg` | centre in the list's own frame |
| `weight_unit` | optional per row: `t`, `LT` (2240 lb), `ST` (2000 lb) or `kN` |
| `length_unit` | optional per row: `m` or `ft` |
| `datum` | optional per row: the name of a datum in the list's `datums` |
| `includes` | optional: names (separated by `;`) that this group total already contains |

Table 1: weight-list columns. `name`, `weight` and the three centres are required.

The unit factors are exact: 1 lb = 0.45359237 kg and 1 ft = 0.3048 m. kN is a weight
force; it is turned into mass with `gravity`, which by default is the standard
acceleration of gravity, 9.80665 m/s². A list made in kN with g = 9.81 m/s² differs by
0.034 %. Pass `gravity=9.81` to read such a list.

A `Datum` places a list in the common frame: `common = origin + sign × value` per axis
(x = LCG, y = TCG, z = VCG), with `origin` in the list's own length unit.

### WEIGHT lines

`read_weight_lines` reads lines of the form `WEIGHT w, lcg[a|f], tcg, vcg [, name]`; it
ignores other lines. An LCG suffix `a` means aft and `f` means forward. The caller states
which way an unsuffixed positive LCG runs (`longitudinal_positive="aft"` or `"fwd"`),
because the reader does not assume a program default. A TCG may carry `p` or `s` only when
`transverse_positive` is given. A WEIGHT line with fewer than four fields, or a field that
is not a number, raises an error rather than being skipped.

## Method

1. Every row is converted to the report units and the common frame.
2. **Counted twice:** a row whose name is in another row's `includes` (from either list),
   or in the `groups` argument, is counted twice if that group row is in the same list.
   A name repeated in one list more often than in the other is also counted twice.
   Names in B's `includes` and in `groups` go through `aliases`, like B's row names.
3. Rows are matched by name (`aliases` maps names in B to names in A). The rows left over
   are matched by value: equal weight and centre within the tolerances. Value matching
   takes the largest set of such pairs, and among those the one closest overall, so
   identical rows pair exactly whatever their order. A WEIGHT line
   without a name gets the label `WEIGHT line <n>` for display only; it is matched by
   value, never by that label.
4. Each matched pair is classified as `sign_error`, `unit_mismatch`, `datum`, `differs`
   or `matched`. A datum difference is an offset (or a reversed axis) shared by at least
   `datum_min_items` matched pairs, and by at least half of them. The `DatumFinding` for
   it gives the origin and sign that would remove it. Its value is the midpoint of the
   sorted window of offsets, spanning at most 2 × `length_abs`, that holds the most of
   them. A pair is counted, and classed `datum`, exactly when its offset is within
   `length_abs` of that value, even if the offset alone is within tolerance of zero, so
   applying the origin leaves every counted pair within tolerance. The value is in the
   report length unit. The origin and sign are B's whole datum on that axis, in B's own
   length unit, with B's present origin and sign already included: for an offset,
   origin = o_B − value / c and sign = s_B; for a reversal, origin = value / c − o_B and
   sign = −s_B, where c is B's length unit in report units (0.3048 for B in ft and a
   report in m). The report prints both in full (rounded to no coarser than
   `length_abs` / 1000 in each unit), so the origin and sign can be given as
   `--b-origin` and `--b-signs` as printed. This holds for B's rows on B's list datum and
   list length unit; a row with its own datum or length unit needs the same shift in its
   own terms. A weight unit finding prints the measured B/A and, separately, the
   unit factor it is close to: tonnes read as long tons gives B/A ≈ 1.016047, long tons
   read as tonnes gives B/A ≈ 0.984207.
5. **Effects by moments.** Each item holds some rows of A and of B. For item *i*, take
   dW_i = Σw_B − Σw_A and dM_i = Σw_B·x_B − Σw_A·x_A, with G_A the centre of list A and
   W_B the total weight of list B. Then

   effect_i = (dM_i − dW_i · G_A) / W_B

   Summed over all items, these give exactly G_B − G_A, and the dW_i give W_B − W_A.
   The result does not depend on the order of the items.

A centre is undefined when a list's total weight is zero (an empty list, or deductions that
cancel). The centre effects are then `None`. NaN, infinite values and booleans are refused.
NumPy integer and float scalars are accepted.

## Example

`examples/naval_architecture/weight_list_reconcile/` holds a synthetic lightship in long
tons and feet. `source.csv` is the source table, where "Deck machinery" includes the crane
and a temporary staging item is deducted (−20 LT). `entered.txt` holds the same items as
WEIGHT lines. There, the crane is entered again on its own, and the deduction is entered
as +20 LT.

```
python -m digitalmodel.naval_architecture.weight_list_reconcile \
    examples/naval_architecture/weight_list_reconcile/source.csv \
    examples/naval_architecture/weight_list_reconcile/entered.txt \
    --a-weight-unit LT --a-length-unit ft --b-weight-unit LT --b-length-unit ft \
    --b-longitudinal-positive fwd --weight-unit LT --length-unit ft
```

The VCG rises from 18.333 ft to 20.029 ft (+1.695 ft). The crane counted twice accounts for
+0.740 ft and the sign error for +0.955 ft. Those two effects add up to the whole
difference, as `reconciliation.md` shows.

## Limits

Matching is by name, then by value; it never pairs items on position alone.
A reversed axis is counted only on pairs that differ. A pair on the reflection plane
(x_A = value / 2) does not count, so A = [10, 20, 30] against B = [30, 20, 10] shows the
reversal on 2 pairs, below the default 3, and gives no datum finding.
The command line refuses an output path that names an input or the other output. Every finding
is a screening indication for the reviewer, not a verdict on either list.
