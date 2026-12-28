# Pretension of a ship at a berth

**Hold the ship at its berth position and balance the pretension of each line inside a stated range of line strength.** Do not give every line the same pretension. Equal pretension only holds a ship where the line directions happen to cancel; anywhere else the model lets the ship slide along the berth, and every line angle and load is then taken at the wrong place.

The calculation is `balance_pretension` in `digitalmodel.subsea.mooring_analysis.berth_pretension`.

## What the guidelines say

| Source | Pretension |
|---|---|
| PIANC MarCom WG 153B (2022), chapter 7, p. 7-166, assumed | 5 to 10 % of MBL is typical in a mooring analysis of ships at jetties. It lowers ship movement and dynamic peaks, shares load between lines of different length, and adds fender friction |
| OCIMF MEG4 (2018), 1.4.3 (p. 11) | No percentage. Opposing springs work against each other, so too much pretension weakens their hold. Springs at different vertical angles can make the ship surge along the jetty |
| OCIMF MEG4 (2018), 1.7.1 (p. 19) | No percentage. Pretension reduces movement and improves load sharing. Tend spring lines together and keep the ship from moving along the berth |
| OCIMF MEG4 (2018), 6.2.1.2 (p. 147) | Constant-tension winches should not be left in automatic mode with the cargo system connected, because the ship can move out of position |
| UFC 4-159-03 (Digital UFC, version 12/04/2026) | No percentage found for ships at piers in a text search of the document, nor of the 12 March 2020 edition |

Table 1. Paraphrased. Check the source before citing it. BS 6349-4 and PIANC WG 186 are not checked: `not established`.

The range is an input with no default. A project may set a narrower range than the assumed PIANC range, for example 5 to 8 % of MBL.

## Method

1. Put the ship at its design position. Take each line from its chock to its hook or bitt. If a line lies against an upright hull side on the way, use the distance along the line; its slope stays the same.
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

## Line load limits, as a share of line strength

| Share of ship design MBL | What it is | Source |
|---:|---|---|
| 5 to 10 % | Typical pretension in a mooring analysis at jetties | PIANC MarCom WG 153B (2022), p. 7-166, assumed |
| 50 % | Working limit of a synthetic line, and the most a winch may pull before it renders | OCIMF MEG4 (2018), pp. 97 and 153 |
| 55 % | Working limit of a steel wire line | MEG4, p. 97 |
| 60 % | Winch brake setting. The brake holds up to here and then slips, with one layer of line on the drum | MEG4 6.3.4.1, p. 157; PIANC WG 153B 7.5, p. 7-171, assumed |
| 80 % | Load a new brake must be able to hold under ISO 3730, before it is turned down to 60 % | MEG4 6.3.4.1, p. 157 |

Table 3. Paraphrased. Check the source before citing it. ISO 3730 itself was not checked.

A second layer of line on the drum makes the brake slip at 11 % less, about 53 % of MBL. A fourth layer makes it slip at 25 % less, about 45 %. A spring-applied brake tested to 60 % can end up holding 70 to 80 %. PIANC does not treat brake slip as fully reliable, so do not design on it. The function on this page does not model the brake.

### Values for the rest of the mooring system

| Part | Share of ship design MBL |
|---|---|
| New line, line design break force | 100 to 105 % |
| Synthetic tail, line design break force | 125 to 130 % |
| Used line, replace when its strength falls to | 75 % |
| Joining shackle, SWL | 50 % synthetic, 55 % wire |
| Winch, highest rated pull | 33 % |
| Chock, bollard and winch foundation, SWL | 100 % |
| Shore point with 1 hook, SWL | 100 to 118 % |
| Shore point with 2 hooks | 120 to 210 % (United States example 160 %) |
| Shore point with 3 hooks | 180 to 280 % (220 %) |
| Shore point with 4 hooks | 240 to 350 % (280 %) |

Table 4. OCIMF MEG4 (2018), figure 1.3, pp. 8 and 9. SWL is the rated working load of the fitting. The shore values are examples that MEG4 takes from PIANC; the low end is a sheltered site and the high end an accidental load. Shore fittings follow the largest ship design MBL the berth is meant for.

### Choosing the breaking load when no certificate is held

IMO MSC.1/Circ.1175/Rev.2, annex, appendix A, 3.2.1 gives the ship design MBL of ships with an equipment number above 2,000 as 0.1 × A₁ + 350 kN. A₁ is the side area above water in m² at ballast draft. A 3,000 m² ship gives 650 kN. The rule assumes 25 m/s wind and a solid pier. `digitalmodel.subsea.mooring_analysis.line_strength` calculates it, and the number of lines.

The rope tables in `src/digitalmodel/data/marine_engineering/aqwa/rope.csv` list sizes and breaking loads by maker. Two ropes of equal strength can differ widely in stretch. HMPE stretches far less than polypropylene or polyester of the same strength, so changing the fibre changes line loads and the effect of tide even when the breaking load stays the same.

## Line lengths and angles at every tide and draft

`digitalmodel.subsea.mooring_analysis.berth_geometry` places each body (ship, barge, jetty) from its body-fixed fittings and sweeps water level and draft. A floating body is set by plan position, heading, draft and trim; a fixed body stays at its datum. For each line it returns the chock-to-hook length, the vertical angle (below horizontal at the chock) and the plan angle to the ship's bow direction, and picks the steepest case per line. `Sweep.berth_lines` returns `BerthLine` objects at those cases. Lines between two floating bodies do not change with tide; lines to a fixed body do. OCIMF MEG4 (2018), 3.4.2 takes the vertical angle at the lightest ballasted condition, so include that draft in the sweep.

## Checking each line against its limits

`digitalmodel.subsea.mooring_analysis.berth_limits.check_lines` takes the lines, the tension of each and a `Limits` object, and returns one row per line: tension, utilisation of the line (tension over fraction × the lesser of ship design MBL and the fitted line MBL for MEG4, or fraction × line MBL for UFC; MEG4 is cited for a line design break force of 100 to 105 % of ship design MBL, assumed until the clause is confirmed from the book, so a weaker fitted line is held to fraction × its own MBL), utilisation of the winch brake (tension over brake holding load, a fraction of the ship design MBL), the ratio of brake holding load to line MBL (must stay below 1.0 so the brake renders before the line parts), the vertical angle with its utilisation and cos(angle), and the governing check. Every limit is a `Limit(value, source)` with no default; a limit left out gives `not evaluated`. `MEG4_EXAMPLE_LIMITS` holds the values of tables 3 and 4 above for a user who has checked them against the book. The clause for the line limit by material is not confirmed from the book.

## Next improvements

- Line weight and sag, and friction where a line bends round the hull.
- Unequal fender stiffness, so that yaw is held at zero and not only the moment.
- One set of line lengths checked over a full tide.
