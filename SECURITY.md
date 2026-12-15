# Security

OpenSDTM-R is a synthetic-data studio. It does not accept real clinical records, and it does not call a cloud model.

## Reporting a vulnerability

Use GitHub private vulnerability reporting:

https://github.com/zzw-1998/open-sdtm-r/security/advisories/new

Please do not include real patient data, sponsor identifiers, or local machine paths in a report. A description of the file and the check that failed is enough.

There is no private email address for security reports.

If this repository is deleted and created again under the same name, private vulnerability reporting must be turned on in the repository settings. Until that setting is enabled, the link above does not accept reports.

## What the de-identification audit checks

`R/08_deid_audit.R` scans project text and workbook core properties for:

- hardcoded drive-letter paths and user-home prefixes
- email addresses
- workbook `creator` / `lastModifiedBy` values other than `OpenSDTM-R`

Project-specific names and study codes are not stored in the repository. To check additional literals or regular expressions on your own machine, copy `local/deid-denylist.example.txt` to `local/deid-denylist.txt` (gitignored) or set `OPENSDTM_DEID_DENYLIST` to a file path or to a `|`-separated list. The audit prints how many private entries were loaded. It does not print the entries.

The audit scans its own source. A comment on a line does not exempt that line.

## Out of scope

This repository does not claim a security review of SAS Transport consumers, Excel, or the host R installation.
