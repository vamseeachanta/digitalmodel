# DTMB 5415 model resistance against INSEAN 2340

At Fn 0.28 the bare-hull prediction exceeds the reported tank coefficient by
**3.47%** with Cstern assumed zero. The difference stays positive over the
stern sensitivity. Use this as a provisional CFD cross-check. Agreement with
the original tank report is **not established**.

Screening result. Verify with a qualified engineer before use.

| Fn on Lpp | Tank CT × 1000 | Predicted CT × 1000 | Difference |
| ---: | ---: | ---: | ---: |
| 0.10 | 4.020 | 4.074 | +1.33% |
| 0.20 | 3.950 | 3.707 | −6.16% |
| 0.25 | 4.070 | 3.995 | −1.83% |
| 0.28 | 4.230 | 4.377 | +3.47% |
| 0.30 | 4.440 | 4.365 | −1.69% |
| 0.35 | 4.840 | 4.691 | −3.07% |
| 0.40 | 6.335 | 6.069 | −4.20% |
| 0.41 | 6.670 | not evaluated | outside range |

Table 1. Selected runs at assumed Cstern zero. The prediction uses Holtrop
and Mennen (1982), pp. 166–168, with the repository's wave limit from
Holtrop (1984) §2. Fn on Lwl is 0.39976 and 0.40975 for the last two rows.
The limit is 0.4. No acceptance band applies to these differences.

## Evidence and assumptions

The [source manifest](../../tests/fixtures/test_vectors/marine/dtmb5415/sources.yml)
identifies a public transcription attributed to Olivieri et al. (2001),
IIHR Report 421. The original table, attitude and appendage condition
remain unconfirmed. Separate public notes on Gothenburg 2010 case 3.1a
also give CT 0.00423 at Fn 0.28. The multi-tank mean for a different model
is excluded. At Fn 0.30 the two runs give (4.45 + 4.43)/2 = 4.44 in
thousandths. At 0.40 the mean is (6.35 + 6.32)/2 = 6.335.

The SIMMAN 2008 INSEAN bare hull at even keel is assumed representative.
Lpp = 5.719 m, Lwl = 5.726 m, B = 0.768 m, T = 0.248 m, volume = 0.554 m³
and CM = 0.821. The integrated hull gives CWP = 0.7749, AT = 0.006801 m²,
ABT = 0 at the stem and wetted area S = 4.858012 m². The reference area
S0 = 4.786 m² is assumed from the large geosim in the public notes.
The model calculation omits the ship correlation allowance and appendages.
No bulb term applies at zero stem area.

## Hand checks

The following calculations use the resistance coefficients directly.
Density cancels. The CSV Fn and Re are assumed to use Lpp. Each CSV CF
is checked against ITTC 7.5-02-02-01 Rev. 05 (2021) §3.6.1 at the listed
Re to within 0.000006 absolute for the rounded columns.

1. At Fn 0.28, V = 0.28 √(9.80665 × 5.719) = 2.09690 m/s. The repeated
   SIMMAN PMM speed of 1.75 m/s would give Fn 0.234 on this model.
   With Re on Lwl = 11,900,000 × 5.726/5.719, CF = 0.002910748.
   CB = 0.554/(5.726 × 0.768 × 0.248) = 0.507979 and CP = CB/0.821
   = 0.618732. LCB forward in percent of Lwl is
   100 × (0.5 − (2.889743 + 0.002671)/5.726) = −0.513692.
   The 1982 form calculation gives 1+k1 = 1.105578, so the viscous
   coefficient is 1.105578 × CF × S/S0 = 0.003266479. The wave term
   (c1 = 0.818348, c5 = 0.965206, m1 = −1.914896) contributes
   0.001110354 and the transom term is zero. The sum is 0.004376833.
   The signed difference is 100 × (0.004376833/0.00423 − 1) = +3.471%.
   Scaling only the viscous term by 0.97 and 1.03 for assumed Cstern
   −10 and +10 gives +1.155% and +5.788%.
2. At Fn 0.10, V = 0.748894 m/s. The immersed transom adds
   (AT/S0) × 0.2 × (1 − 0.2 V √(B(1+CWP)/(2g AT))) = 0.000148126.
   Adding 0.003924592 viscous and 0.000000786 wave gives 0.004073504,
   or +1.33% against 0.00402. The tests use unrounded inputs and check
   the signed differences to 0.000001 percentage point for reproducibility.

## Reproduce from the checkout

The tests run offline. To refresh the selected records, pipe the exact
public file into the checksum-verified reader.

```sh
curl -fsSL 'https://raw.githubusercontent.com/shaner06/Michell-Method-for-DTMB-5415-Hull-Types/3e1ee8ae110d86052b01e991f4f60151e9b1bc4d/olivieri_ct.csv' | python scripts/validation/read_dtmb5415_tank.py
python -m pytest tests/naval_architecture/test_dtmb5415_tank_comparison_7715.py
```

```python
from digitalmodel.naval_architecture.dtmb5415_tank_comparison import dtmb5415_tank_comparison

for stern in (-10, 0, 10):
    result = dtmb5415_tank_comparison(cstern=stern)
    for point in result["points"]:
        print(stern, point["froude_lpp"], point["status"], point["percent_difference"])
```
