# nelapexa

The NELA parsimonious risk score (2023): predicted risk of death within 30 days of emergency laparotomy in adults. It is the model the National Emergency Laparotomy Audit has used since 1 April 2023, not the superseded 2016/2018 model. Packaged as a ModelsCloud service.

**Sources**
- Eugene N, Kuryba A, Martin P, et al. Development and validation of a prognostic model for death 30 days after adult emergency laparotomy. *Anaesthesia* 2023;78:1262–1271. [doi:10.1111/anae.16096](https://doi.org/10.1111/anae.16096)
- NELA, *Parsimonious risk score: overview and coefficients*, April 2023 (coefficients to 5 dp, Winsorisation limits, centring), and the simulated dataset v4 (2024-05-31) with its data dictionary (no-score rules), from [nela.org.uk](https://www.nela.org.uk/nela-risk-calculator-explainers).

## Model

Logistic model with 13 inputs: age (centred at 64, with an ASA interaction), ASA, lowest pre-operative albumin, pulse, systolic BP, urea, white cell count, GCS, anticipated malignancy, dyspnoea, NCEPOD urgency, indication group and anticipated peritoneal soiling.

- Albumin is Winsorised to 10–55 g/L. Pulse and systolic BP are Winsorised (55–145; 70–190), centred, and entered with squared terms. Urea and white cell count are log-transformed and clamped on the log scale (0.5–3.7; 0.8–3.6).
- Indications are grouped as NELA does: ischaemia > sepsis > obstruction > haemorrhage > other, with "other" alone counted as obstruction.
- **No score.** NELA gives no score when an input is outside the computation range (age 18–116, ASA 1–5, albumin 0–70, pulse 40–175, SBP 50–200, urea 1–90, WBC 1–80, GCS whole number 3–15), a category is not recognised, or no indication is given. The service then returns `scored: false`, the reasons, and NELA's advice that such patients be treated as high risk.
- Calibrated for England and Wales. NELA recommends checking calibration before use elsewhere.

## Validation

All 5,103 rows of NELA's simulated dataset v4 were run through `nela_prs()` on 4 December 2026:

| Check | Result |
|---|---|
| Score / no-score status | 5,103 / 5,103 agree |
| Linear predictor (4,099 scored rows) | largest difference 8.9e-16; sum of squared differences 4.0e-28 |
| Risk to 3 dp and to 1 dp | 0 differences |
| Indication group | 0 differences |

`tests/testthat` holds 13 of those rows, the [nela-api](https://github.com/scatauk/nela-api) README example (22.151%), and boundary checks.

## Service

`model_run()` takes `age`, `asa`, `albumin` (g/L), `pulse`, `sbp` (mmHg), `urea` (mmol/L), `wbc` (10^9/L), `gcs`, `malignancy` (`none`/`primary`/`nodal`/`distant`), `dyspnoea` (`none`/`mild`/`moderate`/`severe`), `urgency` (`>18h`/`6-18h`/`2-6h`/`<2h`), `indication` (one or more indications or groups) and `soiling` (`none`/`serous`/`localised pus`/`free`). NELA's own labels are also accepted.

It returns `risk_percent` (full precision), `risk_percent_1dp`, `linear_predictor`, `indication_group`, each term's contribution, the values used after Winsorisation, and `no_score_reasons`.

```r
model_run(age = 65, asa = 3, albumin = 30, pulse = 85, sbp = 130, urea = 7, wbc = 12, gcs = 14,
          malignancy = "nodal", dyspnoea = "severe", urgency = "2-6h", indication = "sepsis",
          soiling = "free")$risk_percent   # 22.15064
```

NELA publishes the coefficients and simulated data so that external developers can implement and test the model; it states no licence. This package is not endorsed by NELA.
