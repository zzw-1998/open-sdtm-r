# Contributing

OpenSDTM-R uses the fictional study `OPEN-SDTM-001` only. Do not add real subjects, sites, sponsors, institution names, cohort names, personal names, or absolute machine paths.

## Requirements

- R >= 4.3.0
- The packages in `DESCRIPTION`

Install them and start the studio:

```bash
Rscript scripts/setup_and_launch.R
```

On Debian or Ubuntu, install these packages before a source install:

```bash
sudo apt-get install -y build-essential libcurl4-openssl-dev libssl-dev libxml2-dev libuv1-dev
```

`fs` uses `libuv1-dev`. Optional fallback when those headers are not installed: `sudo apt-get install -y cmake`. `scripts/setup_and_launch.R` sets `USE_BUNDLED_LIBUV=1` only when `pkg-config` cannot find `libuv` and `cmake` is on `PATH`. Otherwise it leaves the variable unset so the system libuv is used. If installation still fails, the script names both `libuv1-dev` and `cmake`. `curl` needs `libcurl4-openssl-dev`.

## Checks

```bash
Rscript tests/verify_all.R
Rscript R/08_deid_audit.R
```

`tests/verify_all.R` writes metadata, raw EDC, and SDTM outputs under `output/verify-work/` (gitignored). It must leave `data/` and `metadata/` unchanged. `git status` should be clean after it finishes, apart from files you already intended to change.

Refresh the committed demo tables only when the generator itself changes:

```bash
Rscript scripts/run_all_cli.R --scenario both --n-subjects 24 --seed 20260101 --double-run true --audit true
```

Acceptance for the saved seed `20260101` and 24 subjects:

- `demo_clean`: 29/29 double-run PASS, 0 errors, 0 warnings
- `demo_qc_stress`: 29/29 double-run PASS, 12/12 fault classes
- every XPT character value, variable name, and label is ASCII
- de-identification audit PASS with 0 findings

## Private denylist

Do not commit `local/deid-denylist.txt` or put real identifier values in the tree. See `local/deid-denylist.example.txt` and `SECURITY.md`.

## Security reports

`SECURITY.md` links to GitHub private vulnerability reporting. If this repository is deleted and created again, enable private vulnerability reporting in the repository settings before relying on that link. There is no personal email address for reports.

## Pull requests

Open pull requests against `main`. Do not force-push rewritten history unless a maintainer has agreed to that separately. SAS Transport character values stay ASCII. Chinese display text belongs in the UI or in `metadata/ae_term_dictionary.csv`, not in an `.xpt` column.
