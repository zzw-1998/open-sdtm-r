# OpenSDTM-R — AI & Contributor Engineering Guide

This repository is a **public, 100% synthetic, zero-SAS-dependency CDISC SDTMIG 3.4 / SDTM 2.0 conversion and automated QC studio** built in pure R + R Shiny (`bslib`, `DT`, `plotly`, `haven`, `labelled`, `openxlsx`).

## Non-Negotiable Red Lines

1. **Zero real clinical data or PII**: All data must be synthetic (`OPEN-SDTM-001` fictional trial). Never commit real study identifiers, sponsor names, hospital names, patient records, or personal names.
2. **Zero hardcoded local machine paths**: Resolve all paths dynamically via `get_project_root()` in `R/00_utils.R`. Never embed drive-letter or user-home paths.
3. **Clean Office metadata**: Always write Excel files with `write_clean_xlsx()` so `docProps/core.xml` sets `creator = "OpenSDTM-R"` and `lastModifiedBy = "OpenSDTM-R"`.
4. **Offline-first UI**: Do not introduce external CDN URLs (`cdn.*`, `fonts.googleapis.com`, etc.) in `app/` or HTML reports.
5. **CDISC SDTMIG 3.4 / SDTM 2.0 fidelity**:
   - Preserve English variable names (`<= 8` chars), English dataset/variable labels (`<= 40` chars for SAS Transport v5 `.xpt`), and CDISC CT submission values inside `.xpt` outputs regardless of Shiny UI language (`zh` / `en`). Every character value in an `.xpt` is ASCII. Chinese display text stays in the UI or in `metadata/ae_term_dictionary.csv`.
 - The de-identification audit uses generic patterns only. Do not commit project-specific names or study codes. An optional denylist belongs in gitignored `local/deid-denylist.txt` or `OPENSDTM_DEID_DENYLIST`.
   - Keep `DM.ARMNRS`, Findings `--LOBXFL` (no legacy `--BLFL`), `SV` 3.4 operational variables (`SVPRESP`, `SVOCCUR`, `SVREASOC`, `SVCNTMOD`, `SVUPDES`), `Record Qualifier` roles for `--DOSFRQ`/`SVUPDES`, `EC -> EX`, `EGALL`/`PEALL`, `SUPPxx` clinical significance routing, and `TS` (`SDTMVER = 2.0`, `SDTIGVER = 3.4`).

## Architecture Map

- `R/00_utils.R` — Root discovery, ISO 8601 date/datetime engine, SDTM study day, clean XLSX writer.
- `R/01_build_virtual_spec.R` — Programmatically builds all 5 virtual metadata workbooks in `metadata/` (29 datasets, 440 variables, 738 codelist entries).
- `R/02_generate_synthetic_edc.R` — Deterministic synthetic EDC generator (`demo_clean` + `demo_qc_stress` with 12 injectable fault classes).
- `R/03_common_sdtm_framework.R` & `R/04_domains/*.R` — Metadata-driven SDTMIG 3.4 / SDTM 2.0 conversion engine + XPT v5 / XLSX / CSV exporter.
- `R/05_run_sdtm_pipeline.R` — Orchestrator with isolated `RUN1 == RUN2` double-run parity check (29/29 PASS).
- `R/06_qc_engine.R` & `R/07_export_qc_reports.R` — Unified 9-family QC engine + Excel/JSON/offline HTML report exporter.
- `R/08_deid_audit.R` — Automated text + Excel `docProps/core.xml` de-identification scanner.
- `app/app.R`, `app/i18n.R`, `app/www/i18n.js`, `app/www/custom.css` — 6-tab bilingual (`中文 | EN`) R Shiny Web Studio (auto-bootstraps missing `output/` on fresh clone).
- `scripts/run_all_cli.R`, `scripts/launch_shiny.R`, `scripts/launch_shiny.ps1` — Portable CLI & Shiny launchers.
- `tests/verify_all.R` — End-to-end automated acceptance test suite.

## Mandatory Verification Commands Before Any Commit

```bash
Rscript tests/verify_all.R
Rscript R/08_deid_audit.R
```

Acceptance gates:
- `demo_clean`: `29/29` double-run PASS, `0` errors, `0` warnings.
- `demo_qc_stress`: `29/29` double-run PASS, `12/12` fault classes detected (`100%` coverage).
- `R/08_deid_audit.R`: `PASS` with `0` findings.
