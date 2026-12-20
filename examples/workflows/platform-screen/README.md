# Platform feasibility screen

This workflow screens a semisubmersible's hull, mooring, riser and sea state together. The input states each of them once. Four engines run in order, and each passes its result to the next:

1. **Mooring** (`spread_mooring_screen.screen`) gives the intact mean offset under the steady load, the largest offset with one line lost, the line safety factors, and the vertical pull of each line at its fairlead.
2. **Stability** (`semisub_stability`) treats that vertical pull (at the fairleads) and the riser top tension (at the tensioner) as added weights. It then gives the displacement at the draft, the ballast needed and the GM.
3. **Heave** (`heave_screen`) models the hull's boxes at the draft. The mass is the weight plus that ballast. The heave amplitude is the RAO at `sea_state.period_s` times half the design wave height: 1.86 Hs, capped at 0.78 times the water depth.
4. **Riser travel** (`riser_travel`) builds the travel budget from that heave amplitude. It is run with the intact offset and again with the worst-line-lost offset.

Two checks compare the draft with the weight. First, the weight plus the vertical loads must not exceed the displacement at the draft; otherwise the ballast would be negative. Second, the ballast needed must fit in the tanks with the largest tank unavailable.

The result is one table. Each check has its value, limit, margin, utilisation and verdict. The check with the largest utilisation governs. When an engine refuses its inputs, its checks show `NOT EVALUATED` with the reason, and so does every check that needs its result. The overall verdict is then not PASS.

Water depth, draft and riser stroke are each varied by 5 % up and down, one at a time. The governing margin is 1 minus the largest utilisation. `sensitivity.moves_governing_margin_most` names the input that changes it most.

**All inputs are invented**, and the criteria are example values. The governing standard sets the real criteria. In the example the ballast check governs, with utilisation 0.860, and the draft moves its margin most. The riser stroke does not enter that check.

Run with `uv run python -m digitalmodel examples/workflows/platform-screen/input.yml`.

Limits: this is a screen only. The mooring is quasi-static, with no transient after a line breaks. The heave is linear, read at one period. Travel peaks add arithmetically. The heave RAO does not include the riser and mooring stiffness.
