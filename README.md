# OncoFinance V5 — research data and code

Frozen original V5 analysis snapshot. This repository supports the original analysis conducted in R for the oncology accelerated-approval and Medicare Part D expenditure project. It does not contain the separate coauthor-specific monetary decomposition or newly edited manuscript figures.

## Scope
- Regulatory cohort: accelerated oncology indications through 31 December 2024; follow-up cutoff 9 December 2026.
- Medicare Part D: 2020–2024 gross expenditure; not net payer cost or indication-specific spending.
- Provisional formulation-aware product linkage; original audit and review status preserved.
- Historical pre-2020 spending and independently reviewed Part B results were not generated. F26 and F27 remain conditional.
- Molecular annotation and linkage review gates are unchanged. No validation signatures were created.

## Repository layout
- data/master: frozen processed FDA, Medicare and ChEMBL tables.
- tables: original master, COVID, advanced and robustness tables.
- figures: original generated R figures (PDF, PNG, TIFF).
- models: original R model objects.
- audit: source provenance, input hashes, review records and missing-output inventories.
- comparison: formulation-aware versus exact-linkage comparisons and prior inputs if verified.
- scripts: exact V5 analysis source and offline frozen-output verification.
- reports: original handoff reports and R session information.

## Reproduction
From the repository root in RStudio run `source("scripts/Verify_Frozen_V5.R")`. This checks core annual spending, cohort counts, balanced-panel decomposition and the ibrutinib exclusion using the frozen data. It is not a full re-execution of all figures.
To rerun the original analysis, inspect `scripts/OncoFinance_Master_V5_Original.R` and use the documented project layout. Exact reruns require the original raw cache and review snapshot; a fresh download can differ. See `documentation/Full_Rerun.md`.

## Data sources
- FDA Project Confirm: https://www.fda.gov/about-fda/oncology-center-excellence/project-confirm
- CMS Medicare Part D Spending by Drug: https://data.cms.gov/summary-statistics-on-use-and-payments/medicare-medicaid-spending-by-drug/medicare-part-d-spending-by-drug
- CMS methodology: https://data.cms.gov/resources/medicare-part-d-spending-by-drug-methodology
- ChEMBL: https://www.ebi.ac.uk/chembl/
- RxNorm: https://rxnav.nlm.nih.gov/
- BLS CPI-U: https://data.bls.gov/timeseries/CUUR0000SA0
The detailed source URLs and recorded hashes are in `audit/master/source_manifest.csv`. Raw source files are not bundled in the public-ready ZIP. Original data retain their respective terms.

## Citation and reuse
Project authors: Bacem Saada, Dhekra Ben Amara and Ghazoua Ouerghi. Authorship and code licensing are subject to the authors' agreement. No open-source license is asserted by this builder. Cite the final paper and the archived release when available.
