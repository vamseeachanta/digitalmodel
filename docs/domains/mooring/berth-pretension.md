# Pretension of a ship at a berth

**Hold the ship at its berth position and balance the pretension of each line inside a stated range of line strength.** Do not give every line the same pretension. Equal pretension only holds a ship where the line directions happen to cancel; anywhere else the model lets the ship slide along the berth, and every line angle and load is then taken at the wrong place.

The calculation is `balance_pretension` in `digitalmodel.subsea.mooring_analysis.berth_pretension`.

## What the guidelines say

| Source | Pretension |
|---|---|
| PIANC MarCom WG 153B (2022), chapter 7, p. 7-166 | 5 to 10 % of MBL is typical in a mooring analysis of ships at jetties. It lowers ship movement and dynamic peaks, shares load between lines of different length, and adds fender friction |
| OCIMF MEG4 (2018), 1.4.3 (p. 11) | No percentage. Opposing springs work against each other, so too much pretension weakens their hold. Springs at different vertical angles can make the ship surge along the jetty |
| OCIMF MEG4 (2018), 1.7.1 (p. 19) | No percentage. Pretension reduces movement and improves load sharing. Tend spring lines together and keep the ship from moving along the berth |
| OCIMF MEG4 (2018), 6.2.1.2 (p. 147) | Constant-tension winches should not be left in automatic mode with the cargo system connected, because the ship can move out of position |
| UFC 4-159-03 (2020) | No percentage found for ships at piers in a text search of the document |

Table 1. Paraphrased. Check the source before citing it. BS 6349-4 and PIANC WG 186 are not checked: `not established`.

The range is an input with no default. A project may set a narrower range than PIANC, for example 5 to 8 % of MBL.

## Method

1. Put the ship at its design position. Take each line from the point where it leaves the hull to its hook or bitt.
2. Find the pretensions inside the range that give zero net force along the berth and zero moment about the middle of the fenders. Of all such sets, use the one closest to the target.
3. Report the pull toward the berth. The fenders carry it; check their compression.
4. If no set exists, the ship will not stay there within that range. Change the line plan or the range.
5. In the mooring model, adjust line lengths to these tensions with no wind or current, confirm that the ship has not moved, then lock the lengths.

Lines are straight and weightless, with no friction at the fairlead. Repeat the balance for each draft and water level, because the angles change.

## Example

A made-up ship with six line pairs of 700 kN MBL. The lines are listed in `examples/mooring/berth-pretension.py`. Range 5 to 8 % of MBL, target 6.5 %.

| Line pair | Equal (% MBL) | Balanced (% MBL) |
|---|---:|---:|
| Head | 6.50 | 6.55 |
| Forward breast | 6.50 | 6.11 |
| Forward spring | 6.50 | 5.47 |
| Aft spring | 6.50 | 7.51 |
| Aft breast | 6.50 | 6.53 |
| Stern | 6.50 | 6.49 |
| **Net force along the berth (kN)** | **−26.5** | **0.0** |
| **Moment about the fenders (kN·m)** | **646** | **0** |
| **Pull toward the berth (kN)** | **360** | **357** |

Table 2. With equal pretension the ship would slide 3.1 m aft before the lines balanced.

## Next improvements

- Line weight and sag, and friction where a line bends round the hull.
- Unequal fender stiffness, so that yaw is held at zero and not only the moment.
- One set of line lengths checked over a full tide.
