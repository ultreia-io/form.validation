## Check results

Local `R CMD check --as-cran`: 0 errors, 0 warnings, 1 note.

* Local computer — Linux Mint 22.3, R 4.6.2.
* GitHub Actions — Ubuntu, R 4.6.2.
* GitHub Actions — Ubuntu, R-devel (2026-12-05, r91033).
* GitHub Actions — macOS, R 4.6.2.
* GitHub Actions — Windows, R 4.6.2 (UCRT).

The CRAN incoming note flags `Remotes` in `DESCRIPTION`, which specifies the GitHub version of `form.model` to install.

## Release summary

* Load generated and optional business rules directly from YAML.
* Execute all structure rules before field rules.
* Report one mandatory finding per missing primary-key component.
* Apply date-time patterns to text.
* Require form.model 0.10.0.
