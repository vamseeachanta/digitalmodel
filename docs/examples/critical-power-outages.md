# A 310 MW load fails the two-unit reserve check

The seven units total 460 MW. Losing the two largest removes 180 MW,
leaving 280 MW and a **30 MW shortfall**. Losing only one leaves at least
370 MW, a 60 MW margin. These capacity checks assume parallel operation
and full transfer of the load.

## Public teaching example

The [pwsyseng lesson 18 notebook](https://github.com/ShintaroNegishi/pwsyseng/blob/459d869f56da80d224e494ace5a969eb133f07a5/notebooks/18_adequacy.ipynb)
at revision `459d869f`, §§1–3, gives two checks on its capacity-outage
table. This electronic page has no printed pagination. Cells
`18_adequacy-004` and `18_adequacy-008` give the all-running probability
and the probability of at least 150 MW out. The
[WSCC9 inputs, lines 87–129](https://github.com/ShintaroNegishi/pwsyseng/blob/459d869f56da80d224e494ace5a969eb133f07a5/src/gridops/casedata/wscc9.yaml#L87-L129)
give three 60 MW units at 4% unavailability, two 90 MW at 5% and two
50 MW at 7%. These are teaching inputs. The fixed demands below are
assumed for this screen.

## Hand check

Let X be the unavailable MW. With independent two-state units,
P(X = 0) = 0.96³ × 0.95² × 0.93² = 0.690600370176.
This rounds to the published **69.1%**.

Condition on the number of 90 MW units out. With both out the threshold
is exceeded. With one out it takes at least one 60 MW unit or both 50 MW
units. With neither out it takes all three 60 MW units, two and at least
one 50 MW unit, or one and both 50 MW units.

```text
P(X ≥ 150) = 0.05²
           + 2 × 0.05 × 0.95 × [1 − 0.96³ × (1 − 0.07²)]
           + 0.95² × [0.04³ + 3 × 0.04² × 0.96 × (1 − 0.93²)
                      + 3 × 0.04 × 0.96² × 0.07²]
           = 0.014970593152
```

This rounds to the published **1.5%**. Exactly 150 MW out requires one
90 MW and one 60 MW unit out, with all others running. Its probability
is 2 × 0.05 × 0.95 × 3 × 0.04 × 0.96² × 0.93² = 0.009086846976.

At 310 MW the remaining 310 MW just carries the load. Loss of load
requires X > 150 MW, so the probability is 0.014970593152 − 0.009086846976
= **0.005883746176**. At 310.001 MW the same outage leaves 1 kW
unserved and the loss probability rises to **0.014970593152**.

## Reproduce the check

Run `python -m pytest tests/power/datacenter/test_critical_power_capacity_8057.py`
in the project test environment. The test converts MW to kW and checks
all 33 exact and cumulative probabilities against enumeration of 128
patterns with integer weights, relative tolerance 1e−13. Only the two
rounded values above come from the published discussion.

The method follows Billinton and Allan, *Reliability Evaluation of Power
Systems*, 1996, chapter 2, "Generating capacity — basic probability
methods", pp. 18–82 (doi:10.1007/978-1-4899-1860-4_2, by its Crossref
record); the 2nd edition is assumed. A paginated textbook table and
IEEE Std 493-2007 equipment failure-rate ranges and data clause are
**not established** here. Site unavailability is assumed unless separately
supported. Failures per year alone cannot establish the probability of
being down at an instant. Repair duration and the operating model matter.
This screen does not establish switching reliability, Tier status or
electrical code compliance.
