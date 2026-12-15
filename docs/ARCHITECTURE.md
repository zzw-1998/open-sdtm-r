# OpenSDTM-R Studio — Architecture & Milestone Contract (SDTMIG 3.4 / SDTM 2.0)

## 1. Mission & Non-Negotiable Constraints

OpenSDTM-R is a **100% synthetic, fully de-identified, zero-SAS-dependency, metadata-driven CDISC SDTMIG 3.4 / SDTM 2.0 conversion and automated QC studio** built in pure **R** with a modern **R Shiny** web workbench (`bslib` + `DT` + `plotly` + `haven` + `labelled` + `openxlsx`).

### Hard Security & De-Identification Rules (ZERO TOLERANCE)
1. **Zero real study data or legacy identifiers**: Never reference any external study code, sponsor, hospital, statistician, colleague, or local machine path (drive-letter or user home paths). All paths must be relative to project root or passed as runtime parameters.
2. **Purely virtual protocol**: Use the fictional study `OPEN-SDTM-001` (*Oral Compound OS-101 vs. Placebo in Mild Essential Hypertension*).
3. **Clean Office metadata**: Every generated `.xlsx` workbook MUST sanitize `creator` and `lastModifiedBy` to `"OpenSDTM-R"` (zero personal names).
4. **Pure R stack**: No SAS runtime dependency, no Windows-only PowerShell/COM/WinForms dependency. Must run cleanly via `Rscript` and `shiny::runApp()`.

---

## 2. Virtual Clinical Study Design (`OPEN-SDTM-001`)

- **Protocol ID (`STUDYID`)**: `OPEN-SDTM-001`
- **Treatment Arms (`ARMCD` / `ARM`)**:
  - `OS101-LD` — `OS-101 50 mg Oral Tablet QD`
  - `OS101-HD` — `OS-101 100 mg Oral Tablet QD`
  - `PBO` — `Matching Placebo Oral Tablet QD`
  - *(Note: Screen failure subjects leave `ARMCD`/`ARM`/`ACTARMCD`/`ACTARM` and `RFSTDTC` blank, and populate SDTMIG 3.4 `ARMNRS = "SCREEN FAILURE"`.)*
- **Sites (`SITEID` / `SITENM`)**:
  - `101` — `Synthetic General Hospital A`
  - `102` — `Synthetic Clinical Center B`
  - `103` — `Synthetic Medical Institute C`
- **Planned Visits (`Visit_Epoch_Map`)**:
  | VISITNUM | VISIT | VISITDY | EPOCH |
  |---:|---|---:|---|
  | 10 | Screening | -14 | SCREENING |
  | 20 | Baseline (Day 1) | 1 | BASELINE |
  | 30 | Week 2 (Day 15) | 15 | TREATMENT |
  | 40 | Week 4 (Day 29) | 29 | TREATMENT |
  | 50 | End of Treatment (Day 57) | 57 | TREATMENT |
  | 60 | Safety Follow-Up (Day 71) | 71 | FOLLOW-UP |

---

## 3. Target Repository Structure

```text
open-sdtm-r/
├── README.md
├── docs/
│   └── ARCHITECTURE.md
├── R/
│   ├── 00_utils.R                     # Helpers, ISO-8601 DTC, Study Day, clean XLSX metadata
│   ├── 01_build_virtual_spec.R        # Generates metadata/*.xlsx (100% synthetic SDTMIG 3.4 / SDTM 2.0)
│   ├── 02_generate_synthetic_edc.R    # Generates demo_clean & demo_qc_stress synthetic EDC
│   ├── 03_common_sdtm_framework.R     # Spec loader, CT mapper, deterministic SEQ, Spec enforcer, XPT/XLSX/CSV & SUPP
│   ├── 04_domains/
│   │   ├── convert_td.R               # TA, TE, TV, TI, TS
│   │   ├── convert_dm_sv_se.R         # DM, SV, SE, SUPPDM
│   │   ├── convert_ec_ex.R            # EC -> EX (ECOCCUR=='Y'), SUPPEC, SUPPEX
│   │   ├── convert_ds_ie.R            # DS, IE
│   │   ├── convert_ae_cm_mh_su.R      # AE, CM, MH, SU, SUPPAE, SUPPCM, SUPPMH
│   │   └── convert_vs_eg_lb_pe.R      # VS, EG (EGALL), LB, PE (PEALL), SUPPEG, SUPPLB, SUPPPE
│   ├── 05_run_sdtm_pipeline.R         # Full pipeline + RUN1/RUN2 double-run deterministic check
│   ├── 06_qc_engine.R                 # Unified QC engine (Structure, CT, ISO8601, Logic, EC-EX, SUPP, Cross-Domain)
│   ├── 07_export_qc_reports.R         # Exports Excel workbooks, JSON summary, standalone HTML report
│   └── 08_deid_audit.R                # Scans repo text + XLSX docProps for PII/legacy/hardcoded paths
├── app/
│   ├── app.R                          # 6-tab R Shiny Web Studio (bslib + DT + plotly)
│   └── www/custom.css
├── metadata/                          # Generated virtual specs & codelists
├── data/
│   ├── demo_clean/                    # 24 synthetic subjects, 0 QC ERRORs expected
│   └── demo_qc_stress/                # Fault-injected dataset + fault_manifest.csv
├── output/
│   ├── demo_clean/
│   └── demo_qc_stress/
├── scripts/
│   ├── run_all_cli.R                  # CLI entrypoint for CI & DM Workbench integration
│   └── launch_shiny.ps1               # Windows one-click Shiny launcher
└── tests/
    └── verify_all.R                   # End-to-end automated acceptance test suite
```

---

## 4. SDTMIG 3.4 / SDTM 2.0 Domain & Modeling Contract

### Datasets (29 total)
- **Trial Design (5)**: `TA, TE, TV, TI, TS` (`TS` includes `SDTMVER = "2.0"` and `SDTIGVER = "3.4"`)
- **Clinical Main (15)**: `DM, SV, SE, DS, IE, EC, EX, AE, CM, MH, SU, VS, EG, LB, PE`
- **Supplemental Qualifiers (9)**: `SUPPDM, SUPPEC, SUPPEX, SUPPAE, SUPPCM, SUPPMH, SUPPEG, SUPPLB, SUPPPE`

### Key SDTMIG 3.4 / SDTM 2.0 Standard Alignments
1. **Single structural authority**: Every dataset's variable presence, order, type (`Char`/`Num`), length, Dataset Label, and English Variable Label MUST come strictly from `metadata/Virtual_SDTM_Spec.xlsx` (`Standard_Version = "SDTMIG 3.4 / SDTM 2.0"`).
2. **`DM.ARMNRS`**: Screen-failure / non-assigned subjects leave `ARMCD`, `ARM`, `ACTARMCD`, `ACTARM` blank and populate `ARMNRS = "SCREEN FAILURE"` (per SDTMIG 3.4).
3. **Findings `--LOBXFL` (replaces legacy `--BLFL`)**: `VS`, `EG`, `LB`, `PE` use `VSLOBXFL`, `EGLOBXFL`, `LBLOBXFL`, `PELOBXFL` (Last Observation Before Exposure Flag = `"Y"` for last non-missing observation on or before `DM.RFXSTDTC`, blank otherwise). Legacy `--BLFL` is NOT emitted in SDTMIG 3.4.
4. **`SV` SDTMIG 3.4 Operational Variables**: `SV` includes `SVPRESP`, `SVOCCUR`, `SVREASOC`, `SVCNTMOD` (e.g., `IN PERSON`, `TELEPHONE`), and `SVUPDES` (`Role = "Record Qualifier"`). Missed planned visits set `SVPRESP = "Y"`, `SVOCCUR = "N"`, `SVREASOC = <reason>` (rather than legacy `SVSTAT`/`SVREASND`).
5. **SDTM 2.0 Role Updates**: `--DOSFRQ` (`ECDOSFRQ`, `EXDOSFRQ`, `CMDOSFRQ`) and `SVUPDES` use `Role = "Record Qualifier"`.
6. **Strict Non-Standard Qualifier Routing (`SUPPxx`)**: Clinical significance (`PECLSIG`, `LBCLSIG`, `EGCLSIG`) is NOT placed as a non-standard parent variable on `PE`/`LB`/`EG`; it is cleanly routed to `SUPPPE` (`QNAM = "PECLSIG"`), `SUPPLB` (`QNAM = "LBCLSIG"`), and `SUPPEG` (`QNAM = "EGCLSIG"`). QC cross-checks `PE.PESTRESC == "NORMAL"` against `SUPPPE (QNAM = "PECLSIG", QVAL = "Y")`.
7. **Submission language**: Variable labels, dataset labels, CDISC Controlled Terminology submission values, and every character value inside an `.xpt` are ASCII. This synthetic study stores English `AETERM` text. Chinese glosses live only in `metadata/ae_term_dictionary.csv` and are not mapped to a transport variable. Raw verbatim fields (`AETERM`, `MHTERM`, `CMTRT`, `--REASND`, `--ORRES`) are copied without guessing MedDRA coding (`AEDECOD`/`MHDECOD`/`MHBODSYS` left blank unless coded input is supplied).
8. **ISO 8601 & Study Day**:
   - Combine date + time into `YYYY-MM-DDTHH:MM` (zero-padded hours).
   - Preserve valid partial dates (`YYYY-MM`, `YYYY`).
   - Time without date MUST yield blank target DTC + logged `DTC-TIMEONLY-001` error (never `T09:00`).
   - Study day (`--DY`) derived from `DM.RFSTDTC`: `event - ref + 1` if `event >= ref`, else `event - ref` (no Day 0).
9. **EC to EX Modeling**:
   - All collected administration records stay in `EC` (including `ECPRESP = "Y"`, `ECOCCUR = "Y"/"N"`, with not-administered reason routed to `SUPPEC` after `ECSEQ` is finalized).
   - `EX` contains strictly actual exposures (`ECOCCUR == "Y"`) without `EXOCCUR`.
10. **Group-Level Not-Done (`EGALL` / `PEALL`)**:
    - Page-level assessment not performed generates a single `EGALL` (`EGSTAT = "NOT DONE"`) or `PEALL` (`PESTAT = "NOT DONE"`) row with `--REASND`, suppressing per-test empty placeholders.
11. **Mutual Exclusivity & Ongoing Status**:
    - `CM`: Populate either numeric `CMDOSE` or free-text `CMDOSTXT`, never both.
    - `CM` / `SU`: Ongoing uses `CMENRTPT = "ONGOING"` + explicit anchor `CMENTPT` (never invalid `--ENRF = "ONGOING"`). `SU` duration uses ISO 8601 `P<n>Y` format (no `SUDURU`).
12. **Deterministic Sequencing & SUPP Integrity**:
    - Sort deterministically within `USUBJID` before assigning `--SEQ`.
    - Build `SUPPxx` only after parent `--SEQ` is final; never emit blank/dot `QVAL`, standard variables, or orphan keys.
13. **Output Formats**:
    - Export every dataset to **CDISC SAS Transport v5 (`.xpt`)** via `haven::write_xpt(version = 5)` with dataset & variable labels via `labelled`, plus `.xlsx` and `.csv`.
14. **Double-Run Reproducibility**:
    - Run full pipeline twice (`RUN1` and `RUN2`) into isolated folders and verify 100% identical row counts, column order, labels, types, sorting, and cell values across all 29 datasets.

---

## 5. Dual Synthetic Dataset Contract

### Dataset A: `data/demo_clean` (24 synthetic subjects)
- 3 sites (`101`, `102`, `103`), 24 subjects (`OPEN-SDTM-001-101-001` .. `103-008`):
  - 18 completed across `OS101-LD`, `OS101-HD`, `PBO`
  - 3 early terminations (adverse event / withdrawal by subject)
  - 3 screen failures (properly have `IE` failure criteria, `DS` screen failure, NO `EX` exposure!)
- Realistic clinical richness: partial dates, ongoing CM/AE with anchor, 1 non-administered EC record (`ECOCCUR=N` with reason in `SUPPEC`), 1 not-done ECG (`EGALL`), 1 not-done PE (`PEALL`), multiple AEs/CMs/MHs, 10 lab tests (RBC, WBC, HGB, ALT, AST, GLUC, CREAT, PH, SPGRAV, HCG), 6 vitals + BMI.
- **Expected QC Result**: **0 ERROR**, **0 WARNING** (clean submission-ready baseline!).

### Dataset B: `data/demo_qc_stress` (Fault-Injected Showcase)
Starts from `demo_clean` and deliberately injects **12 documented fault classes** (tracked in `data/demo_qc_stress/fault_manifest.csv`) so the QC engine demonstrates 100% precision:
1. `DTC-TIMEONLY-001`: Time populated without date in raw `LB` / `SV`.
2. `DTC-ORDER-001`: End date earlier than start date in `AE` and `CM`.
3. `LOGIC-FORM-ROUTE-001`: Clinically incompatible `TABLET` + `INTRAVENOUS` in `EC`.
4. `XDOM-SF-EX-001`: Screen failure subject receives active `EX` exposure.
5. `LOGIC-NORMAL-SIG-001`: `PE` record with `PESTRESC = "NORMAL"` linked to `SUPPPE (QNAM = "PECLSIG", QVAL = "Y")`.
6. `CT-UNMAPPED-001`: Unmapped raw CT code in `AE.AESEV` / `EC.ECADJ`.
7. `PLC-ORDINAL-001`: Ordinal placeholder leakage (`"19"` / `"53"`) in a character field.
8. `LOGIC-ND-RESULT-001`: `NOT DONE` status coexisting with a populated result value.
9. `LOGIC-DOSE-001`: Both `CMDOSE` and `CMDOSTXT` populated simultaneously (post-override test).
10. `TIME-ONGO-END-001`: `ONGOING` flag coexisting with a populated end date.
11. `SUPP-ORPHAN-001`: Orphan `SUPPAE` record pointing to a non-existent `AESEQ`.
12. `XDOM-SV-AE-001`: Adverse event occurring prior to informed consent (`RFICDTC`) without pre-existing MH flag / post-death date inconsistency.

---

## 6. Automated QC Engine & Shiny Studio Contract

### QC Check Families (`R/06_qc_engine.R`)
Unified 14-column finding schema:
`Check_ID, Domain, Severity, Category, USUBJID, Record_Key, Variable, Source_Value, Target_Value, Expected_Rule, Message, Suggested_Action, Program_Module, Status`

Families:
1. `STRUCTURE` (Master Spec completeness, missing/extra vars, order, type, labels)
2. `KEY` (Primary key & `--SEQ` uniqueness, continuity)
3. `PLACEHOLDER` (Ordinal/numeric leakage in char/term/date vars)
4. `DATETIME` (ISO 8601 syntax, time-only rejection, start <= end, ISO duration)
5. `CONTROLLED_TERMINOLOGY` (Y/N, STAT, EPOCH, FREQ, ROUTE, DOSFRM, unmapped CT)
6. `LOGIC` (NOT DONE vs result/reason, EGALL/PEALL group rule, DOSE vs DOSTXT, FORM vs ROUTE, NORMAL vs CLSIG, ONGOING vs ENDTC/anchor)
7. `EC_EX` (EC->EX row reconciliation, `ECOCCUR=Y` parity, not-administered `SUPPEC`)
8. `SUPP` (Spec structure, parent domain existence, orphan key, duplicate key, empty/dot QVAL, standard variable leakage)
9. `CROSS_DOMAIN` (DM vs EX/SV/DS/IE screen-failure exposure, DM RFSTDTC/RFENDTC alignment, AE/CM chronology vs RFICDTC)

### Shiny Web Application (`app/app.R`)
6 tabs under `bslib::page_navbar` (Bootstrap 5, clean clinical workbench styling):
1. **Workbench Overview**: Scenario selector, one-click pipeline runner with `withProgress`, KPI value boxes, Double-Run badge, ZIP export.
2. **Synthetic EDC Lab**: Interactive generator controls (seed, n_subjects, fault checkboxes), raw EDC table preview, raw Excel download.
3. **Virtual Spec Explorer**: Filterable Master Spec, Codelist, Finding Test Map, Visit/Epoch Map, Domain Rules + Excel export.
4. **SDTM 3.4 & XPT Explorer**: Browse all 29 datasets with English labels & attributes, Double-Run comparison evidence, `.xpt`/`.xlsx`/`.csv` download.
5. **Automated QC Dashboard**: `plotly` charts (Severity / Domain / Category), filterable `DT` findings table, Fault-Injection Detection Scorecard, downloadable Excel/JSON/HTML reports.
6. **CLI Runner, Export Center & De-ID Audit**: Live De-ID & Office metadata scanner, reproducible CLI command generator (`Rscript scripts/run_all_cli.R`), and full deliverables packager (`.zip`) for standalone deployment or open-source showcase.

---

## 7. Milestones & Verification Gates

- **M1**: `R/00_utils.R`, `R/01_build_virtual_spec.R` → Generates all 5 metadata workbooks in `metadata/`; verified zero missing metadata, zero author PII.
- **M2**: `R/02_generate_synthetic_edc.R` → Generates `data/demo_clean` & `data/demo_qc_stress`; verified schema completeness, seed reproducibility, clean XLSX metadata.
- **M3**: `R/03_common_sdtm_framework.R`, `R/04_domains/*.R`, `R/05_run_sdtm_pipeline.R` → Converts all 29 datasets to `.xpt`/`.xlsx`/`.csv`; verified `haven::read_xpt()` round-trip, labels, and **RUN1 == RUN2 100% PASS**.
- **M4**: `R/06_qc_engine.R`, `R/07_export_qc_reports.R`, `R/08_deid_audit.R`, `app/app.R`, `scripts/*`, `tests/verify_all.R`, `README.md` → Verified `demo_clean` = **0 ERROR**, `demo_qc_stress` = **12/12 fault classes detected**, Shiny app launches cleanly with HTTP 200 & zero server errors, De-ID audit = **0 findings**.
