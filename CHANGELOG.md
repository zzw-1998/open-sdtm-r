# Changelog

This file records changes in the tree. It does not publish a GitHub Release or a git tag.

## [Unreleased]

### Security

- The de-identification audit no longer keeps project-specific identifier fragments in the repository. Generic path and email checks remain. An optional private denylist loads from gitignored `local/deid-denylist.txt` or from `OPENSDTM_DEID_DENYLIST`.
- The audit no longer skips lines in its own source. A marker comment cannot exempt a line.

### Fixed

- Source installs name the Debian/Ubuntu libraries `fs` and `curl` need (`libuv1-dev`, `libcurl4-openssl-dev`, and the rest of the build list). `cmake` is an optional fallback. `USE_BUNDLED_LIBUV=1` is set only when `pkg-config` cannot find `libuv` and `cmake` is on `PATH`.
- The de-identification email check matches a real address. Acceptance probes four synthetic addresses and rejects URL and package-version text.
- The DataTables page-length control includes the table's page size, so the Domain Summary "Show" menu is not blank.
- Missing `strftime-min.js` and DataTables Bootstrap 5 CSS files from some Linux package builds are served from local copies, so those requests are not 404s.
- Every character value written to SAS Transport v5 is ASCII. Synthetic `AE.AETERM` values are English. Chinese glosses are display-only in `metadata/ae_term_dictionary.csv`.
- Screen-failure subjects leave `DM.RFSTDTC` blank. `DM.RFXSTDTC` stays blank because they receive no study treatment. `DM.RFICDTC`, `DM.RFENDTC`, and `DM.RFPENDTC` still record consent and the end of participation. Study day is blank where it depends on `RFSTDTC`. Age uses the collected age when `RFSTDTC` is blank.
- `tests/verify_all.R` writes generated metadata, raw EDC, and SDTM files under `output/verify-work/` and does not rewrite committed workbooks.
- Workbook core timestamps use a fixed clock so a regeneration does not change an `.xlsx` only because the wall clock moved.

### Added

- `DESCRIPTION` dependency manifest (R >= 4.3.0) and `scripts/setup_and_launch.R`.
- GitHub Actions workflow `.github/workflows/verify.yml`.
- `SECURITY.md`, `CONTRIBUTING.md`, and `CITATION.cff`.
- Acceptance gates for ASCII XPT text, screen-failure `RFSTDTC`, saved-baseline drift, and the de-identification self-check.

Saved `data/demo_clean` and `data/demo_qc_stress` tables were regenerated with seed `20260101` and 24 subjects so the committed raw EDC matches the generator. Repeat-run identity remains 29/29. The stress scenario still detects 12/12 fault classes.
