# Full original R rerun

1. Install R 4.1+ (prefer the version in the original sessionInfo.txt).
2. Create the original project layout or explicitly change the V5_PROJECT variable in a working copy of the script. Do not overwrite the archival original.
3. Restore verified raw files under V5_validation/00_raw (or 00_raw) using the separate local raw snapshot if available and permitted.
4. Restore the original review snapshot files from audit/master/review_snapshot to V5_validation/07_review; do not mark unresolved records as reviewed.
5. If the verified prior exact-linkage inputs were included, copy their 01_data and 02_audit folders into a dedicated prior run under runs/; otherwise the prior-linkage comparison cannot be exactly rerun.
6. Source scripts/OncoFinance_Master_V5_Original.R in a separate working copy. It installs missing packages and may download uncached data.
7. Compare source hashes and numerical outputs with the frozen release. A rerun is not guaranteed to be byte-identical across package versions or changed upstream data.
8. Historical Part D and Part B remain gated; do not fabricate missing files.

Original project: D:/Papers/2027/OncoFinance_Q1
