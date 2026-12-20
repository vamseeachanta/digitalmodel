"""Expected-value launch decision from section 8.3 of the warm-start design."""
from __future__ import annotations
import math

from dataclasses import dataclass

from digitalmodel.common.limits import within_limit

PRIORS = {"geometry": .40, "speed": .25, "potential": .15, "analytic": .15}


@dataclass(frozen=True)
class Decision:
    hop: str
    n_cold: int
    n_abort: int
    checkpoint: int
    f_prior: float
    successes: int
    failures: int
    n_warm_est: int
    saving: int
    probability: float
    ev: int
    margin: int
    decision: str
    # Full values behind ev and margin; the decision compares these (#5414).
    ev_full: float | None = None
    margin_full: float | None = None

    def block(self, target="-", source="-", level="default") -> str:
        return (
            f"warm_start plan  target={target} hop={self.hop} source={source} level={level}\n"
            f"  N_cold={self.n_cold} N_abort={self.n_abort} checkpoint={self.checkpoint} "
            f"f_prior={self.f_prior:.2f} record: ok={self.successes} fail={self.failures}\n"
            f"  N_warm_est={self.n_warm_est} S={self.saving} p={self.probability:.3f} "
            f"EV={self._shown('ev')} margin={self._shown('margin')} -> "
            f"{'WARM' if self.decision.startswith('WARM') else 'COLD'}"
        )


    def _shown(self, name: str) -> str:
        """The whole number, or one decimal more when EV and margin would read equal
        beside a decision that the full values made."""
        value, full = getattr(self, name), getattr(self, f"{name}_full")
        if self.ev == self.margin and self.ev_full is not None and self.margin_full is not None \
                and self.ev_full != self.margin_full:
            for digits in range(1, 7):
                if round(self.ev_full, digits) != round(self.margin_full, digits):
                    return f"{full:.{digits}f}"
        return str(value)


def decide(hop: str, n_cold: int, checkpoint: int, hops: list[dict], *,
           n_abort: int | None = None, margin_fraction: float = .10,
           calibrate: bool = False) -> Decision:
    # #5364: refuse NaN and values with no physical meaning.
    v = float(n_cold)
    if not (math.isfinite(v) and v >= 1 and float(v).is_integer()):
        raise ValueError(f"n_cold must be a whole number >= 1, got {n_cold!r}")
    v = float(checkpoint)
    if not (math.isfinite(v) and v >= 1 and float(v).is_integer()):
        raise ValueError(f"checkpoint must be a whole number >= 1, got {checkpoint!r}")
    v = float(margin_fraction)
    if not (math.isfinite(v) and v >= 0):
        raise ValueError(f"margin_fraction must be finite and >= 0, got {margin_fraction!r}")
    f = PRIORS[hop]
    usable = [h for h in hops if not str(h.get("decision", "")).startswith("NOT_ATTEMPTED")
              and "_INVALID_" not in str(h.get("decision", ""))
              and not str(h.get("outcome", "")).startswith("NOT_ATTEMPTED")]
    successes = [h for h in usable if h.get("outcome") == "WARM_OK" and
                 int(h.get("iterations", n_cold + 1)) <= .75 * n_cold]
    failures = [h for h in usable if h.get("outcome") in {"WARM_ABORTED", "WARM_FAILED_CAP"}]
    abort = n_abort if n_abort is not None else int((n_cold / 3) // checkpoint * checkpoint)
    estimate = round((2 * (1 - f) * n_cold + sum(int(h["iterations"]) for h in successes)) /
                     (2 + len(successes)))
    saving = n_cold - estimate
    probability = (2 + len(successes)) / (4 + len(successes) + len(failures))
    # Design section 8.3: the margin is 10 % of N_cold. Compare the full values; the whole
    # numbers are for the report. Before, EV 99.6 rounded to 100 cleared a margin of 100.
    ev_full = probability * saving - (1 - probability) * abort
    margin_full = margin_fraction * n_cold
    ev = round(ev_full)
    margin = round(margin_full)
    decision = "WARM" if within_limit(margin_full, ev_full) else "COLD_BY_EV"
    if calibrate:
        if any(h.get("decision") == "WARM_CALIBRATION" and
               h.get("outcome") in {"WARM_OK", "WARM_ABORTED", "WARM_FAILED_CAP"}
               for h in usable):
            raise ValueError(f"calibration already used for {hop}")
        decision = "WARM_CALIBRATION"
    return Decision(hop, n_cold, abort, checkpoint, f, len(successes), len(failures),
                    estimate, saving, probability, ev, margin, decision, ev_full, margin_full)
