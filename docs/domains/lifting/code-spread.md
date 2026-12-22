# Lifting: how far the codes lie apart

`code_sensitivity("lifting_padeye", inputs, code)` and `code_sensitivity("lift_dynamic_factor", inputs, code)` run one lift through every code the module holds. The result gives each code's value, its ratio to the chosen code and the step that differs. It does not say which code to use.

## Worked case

40 t lift, one lift point, offshore, class R60. Padeye: plate 50.000 mm, pin 80 mm, hole 82 mm, radius 100 mm, yield 355 MPa. Values are hand-worked in `tests/code_sensitivity/test_lifting_codes.py`.

| Quantity | DNVGL-ST-N001 (2016-06) | DNV 2.7-3 (2011-05) | API RP 2A-WSD (21st ed.) |
|---|---|---|---|
| Dynamic factor | 1.395 (Table 16-1) | 2.294 (Table 3-4, R60, below 50 t) | 2.000 (2.4.2.c, offshore lift point) |
| Other load factors | 1.69 (1.30 consequence, Table 16-5; 1.30 load, 16.8.2.4) | 1.4 (3.5.4, lift point) | none |
| Design load | 925.29 kN | 1260.47 kN | not worked |
| Stress limit | 308.70 MPa (yield/1.15, 5.9.8.4) | 301.75 MPa (0.85 yield, 3.4.3) | 0.6 yield in tension (3.2.1) |
| Governing utilisation | 0.864, tear-out (P.2.8) | 1.436, bearing (A.3) | not worked |

Table: lifting code spread for the worked case. Utilisation is the squared stress ratio for bearing and the stress ratio for tear-out.

2.7-3 gives 1.66 times the N001 utilisation and fails where N001 passes.

## Where the spread comes from

- **Convention, load side.** The codes split the load differently. N001 uses a mass-dependent dynamic factor (1.395 at 40 t offshore) and then fixed consequence and load factors. 2.7-3 puts a larger, class-dependent design factor in front and a 1.4 lift point factor behind. API RP 2A-WSD gives one minimum factor that already contains the dynamic effect, and checks at working stress. Compare the product of the factors, not the dynamic factor alone: 2.358 for N001 (1.395 x 1.69) and 3.212 for 2.7-3 (2.294 x 1.4).
- **Convention, resistance side.** N001 reduces yield by 1.15; 2.7-3 allows 0.85 of yield. The limits differ by 2 %.
- **Physics, shared.** Both codes use a bearing stress that rises with the square root of load, so the utilisation (the squared stress ratio) rises linearly with load. The 1260.47/925.29 = 1.362 load ratio gives a tear-out ratio of 1.640 (1.416/0.864, load ratio times the 2.0/1.7 coefficient ratio, divided by the 301.75/308.70 limit ratio). Bearing differs by 4.46 (1.436/0.322) because the N001 beta of 0.5 (single lift, P.2.7.4) halves the stress-squared term and its coefficient is 0.036 against 0.045 of 2.7-3 (A.3).
- **Site vocabulary.** API RP 2A-WSD knows land, sheltered and offshore; the runner maps onshore to land and inshore to sheltered. 2.7-3 has no site input but a class (R60, R45, R30).

Not compared: AISC ASD (the lifting factors are inputs there), out-of-plane load, cheek-plate welds, combined stress below the hole.

## Mooring and wind, not registered

Candidate IMO MSC.1/Circ.1175 against OCIMF MEG4 line strength is not registered. `subsea/mooring_analysis/line_strength.py` holds the IMO rule only. No function on main holds a MEG4 line strength rule (`berth_pretension.py` quotes MEG4 guidance with no number), and MEG4 text is licensed. The module cannot show a spread until a MEG4 value with clause and page is supplied.

## Calculation report

The [40 t HTML example](code-spread-40t.html) places the inputs, chosen result, code comparison and blank sign-off on page 1, with full working in the appendix. See [report usage and input-coverage rules](code-spread-report.md) to reproduce it or supply a sourced size catalogue.
