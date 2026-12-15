# CI workflows

## Overview

### Run package checks

You can test any commit on Linux, Windows and macOS. Select the branch or tag pointing to that commit in GitHub Actions. Start with [R-CMD-check (Linux R-release)](#r-cmd-check-linux-r-release) to build and check the package, or select a [single platform](#running-a-single-platform-check) or [R-CMD-check (All platforms)](#r-cmd-check-all-platforms) to check the same package on other systems.

### Deploy the site

Run [Deploy Site](#deploy-site) manually on `develop` to publish the current documentation.

### Start a release

Run [Release - Start](#release---start) manually on `develop` to open a release pull request once the checks pass. Merging it into `main` starts [Release - Finish](#release---finish).

## Workflow index

| Task | Workflow or service |
| --- | --- |
| Build and check the R package | [R-CMD-check (Linux R-release)](#r-cmd-check-linux-r-release) |
| Check one platform | [R-CMD-check (Linux R-devel)](#r-cmd-check-linux-r-devel), [R-CMD-check (Windows R-release)](#r-cmd-check-windows-r-release), [R-CMD-check (macOS R-release)](#r-cmd-check-macos-r-release) |
| Check all three platforms | [R-CMD-check (All platforms)](#r-cmd-check-all-platforms) |
| Publish documentation | [Deploy Site](#deploy-site) |
| Prepare or publish a release | [Release - Start](#release---start), [Release - Finish](#release---finish) |
| Update GitHub Actions dependencies | [Dependabot](#dependabot) |

## Reading the job logs

**Checkout** retrieves the package sources and CI tools together at the
requested commit. An older tag can be checked if it contains the required
tools. **Setup** groups R and the dependencies for the check, the site or
CRAN submission.

## R-CMD-check (Linux R-release)

Linux R-release builds the R source package, runs `R CMD check --as-cran` on it (including the PDF manual) and uploads the checked `.tar.gz` as the `checked-package` artifact. When it measures test coverage, it also uploads `coverage.xml` as a separate `coverage` artifact.

- **When does the check run?** It runs automatically on pushes to `develop` or `feature/**`. You can also start it manually, and another workflow can request it.
- **When is coverage measured?** On a push to `develop` or a manual run targeting `develop`. In both cases, the workflow sends the report to Codecov.

## Running a single platform check

Run Linux R-devel, Windows R-release or macOS R-release manually in GitHub Actions. These checks, including those run by **All platforms**, use the latest Linux R-release run for the selected commit SHA.

- **If Linux R-release has already passed**, the other checks reuse its `checked-package` artifact.
- **If Linux R-release is queued or running**, the other checks wait for it to pass before using the package.
- **If no Linux R-release run exists for that commit**, the other checks start one and wait for it to pass before using the package.

A failed or cancelled Linux R-release run, or a missing or expired artifact, stops the check. Windows and macOS can also use an artifact supplied directly by a calling workflow.

## R-CMD-check (Linux R-devel)

This check includes the PDF manual.

`R CMD check --as-cran`

## R-CMD-check (Windows R-release)

`R CMD check --as-cran --no-manual`

## R-CMD-check (macOS R-release)

`R CMD check --as-cran --no-manual`

## R-CMD-check (All platforms)

Check the package on different platforms. The following jobs run in parallel:

- [R-CMD-check (Linux R-devel)](#r-cmd-check-linux-r-devel)
- [R-CMD-check (Windows R-release)](#r-cmd-check-windows-r-release)
- [R-CMD-check (macOS R-release)](#r-cmd-check-macos-r-release)

## Deploy Site

Publish the package documentation to GitHub Pages.

- **On `develop`**, use the same [package selection](#running-a-single-platform-check) as the platform checks to get `checked-package`.
- **On a release tag**, download `<package>_<version>.tar.gz` from the GitHub release. The `github-pages` environment must allow version tags.
- **Build the site.** Install the checked package and render its documentation with pkgdown.
- **Deploy.** Upload the built site to GitHub Pages.

## Release - Start

Open a release pull request once the candidate passes its checks.

- **Get `checked-package`.** Use the same [package selection](#running-a-single-platform-check) for the release commit on `develop`.
- **Check all platforms.** Use the latest [R-CMD-check (All platforms)](#r-cmd-check-all-platforms) run for that SHA. Wait for it to pass, or start one if none exists.
- **Record the artifact ID.** Save the commit SHA, Linux run ID and `checked-package` artifact ID in `release-source.json` for **Release - Finish**.
- **Open the pull request** for a maintainer to review and merge into `main`.

## Release - Finish

Publish the checked package when its release pull request is merged into `main`.

- **Match the release candidate.** Check that the merged files match the candidate and find its successful **Release - Start** run.
- **Download `checked-package`.** Use the artifact ID recorded in `release-source.json`. If the artifact has expired, publication stops.
- **Report coverage on `main`.** Use the `coverage` artifact from the same Linux run, or measure coverage on the merged sources if the report is unavailable. Upload the report to Codecov for the merge commit.
- **Publish on GitHub.** Generate the SHA-256 checksum from the checked package. Attach `<package>_<version>.tar.gz` and `<package>_<version>.tar.gz.sha256` as release assets.
- **Deploy the site.** Start [Deploy Site](#deploy-site) on the published tag and wait up to 10 minutes for that run to succeed.
- **Submit to CRAN if enabled.** When `SUBMIT_TO_CRAN` is `true`, a separate job downloads both assets, verifies the package against its checksum and submits it to CRAN.

## Dependabot

Each month, Dependabot checks the GitHub Actions used by this repository for new versions. When an update is available, it opens a pull request labelled `dependencies` for a maintainer to review. Repository administrators and organization owners can also run the check manually by selecting **Check for updates** in Dependabot’s recent update jobs for GitHub Actions.
