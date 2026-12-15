# OncoFinance: automated research handoff

Run: 2026-12-10 02:28:37 UTC
Fixed follow-up cutoff: 2026-12-09

**NOT SUBMISSION READY.** This report is a draft and does not establish novelty, complete regulatory histories, causal effects, net payer cost, or spending attributable to specific indications.

## Regulatory cohort
Indications: 205 ; products: 129
Converted: 128 ; withdrawn: 36 ; censored: 41

## Part D: observed linked financial cohort
| Year | Observed / eligible products | Observed gross spending | Any-pending product spending | Temporal lower | Temporal upper |
|---|---:|---:|---:|---:|---:|
| 2020 | 59 / 91 | $11,455,563,436 | $6,213,786,961 | $4,076,950,349 | $6,213,786,961 |
| 2021 | 67 / 105 | $12,576,648,134 | $6,737,024,040 | $6,037,595,611 | $6,737,024,040 |
| 2022 | 72 / 112 | $13,834,252,281 | $7,142,512,189 | $6,681,629,796 | $7,142,512,189 |
| 2023 | 77 / 120 | $14,851,150,858 | $7,420,532,477 | $4,886,070,850 | $7,420,532,477 |
| 2024 | 85 / 129 | $18,105,537,531 | $7,688,802,170 | $7,108,129,301 | $7,688,802,170 |

Bounds apply only to observed matched amounts, conditional on complete histories; they are not whole-program or indication-specific bounds. Uniform spending is a scenario, not an identified value.

## Part B (separate HCPCS analysis)
Retained HCPCS codes: 799
Candidate links: 57
Independently approved links: 0
Part B is not combined with Part D. Unreviewed billing-code candidates are not treated as product expenditure.

## Next paper-development step
1. Read stage_status.csv, submission_gates.csv, source_manifest.csv and all linkage/coverage audits.
2. Independently verify FDA counts, historical indication completeness and product links; adjudicate biomarker and Other records.
3. Check spending dictionary, missingness and coverage. Review manuscript scope and preregister the protocol before confirmatory interpretation.
4. Re-run on the same cache after review; compare runs and record protocol changes.
5. Share the compact handoff ZIP with the analysis reviewer. Raw source files remain local.

