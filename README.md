# gh.dash

{gh.dash} is an R package that creates a simple dashboard that summarizes the development status for GitHub repos. The user provides a list of packages to include and the package does the following:

- Pulls data about package releases, milestones and, optionally qualification status using the GitHub API
- Creates a report summarizing the status for each package using R Markdown
- Includes a PR activity tab summarizing PRs opened and reviewed by user over a configurable lookback window (default: 365 days)
- Uses pre-configured GitHub Actions to automatically push the report to GitHub Pages

The {gh.dash} repo automatically runs a sample report for tidyverse packages, but the package can be configured to work with any GitHub repos using the steps below. 

# Configuration

## GitHub Actions Overview

The {gh.dash} package includes reusable GitHub Actions workflows that automate report generation and deployment. 
- The reusable workflow (`render-report-reusable.yaml`) orchestrates the entire process: it checks out your repository, installs R and dependencies, fetches package data from the GitHub API using your package list CSV, optionally enriches the data with qualification status from a registry repository, renders the dashboard report using R Markdown, and deploys the resulting HTML to GitHub Pages. You can configure workflows to run on different triggers (push, pull request, scheduled) and deploy to different subdirectories on `gh-pages` (e.g., `main` branch to root, `dev` branch to `/dev`, pull requests to `/pr/{number}`). This automation ensures your dashboard stays up-to-date without manual intervention—simply push changes or wait for the scheduled run, and your stakeholders will see the latest package status at your GitHub Pages URL.

One workflow keeps the hosted reports current:
- `render-package-status-report.yaml` handles pushes to main and dev, pull requests, manual workflow_dispatch runs, and a nightly scheduled run at 05:00 UTC. Each job calls the reusable workflow in render-report-reusable.yaml, passing the branch-specific ref and output directory. Main publishes to the root of GitHub Pages, dev publishes to the dev/ subdirectory, and pull requests publish to pr/<number>/ while also posting a comment that links to the preview site. The scheduled run refreshes both environments even when there are no new commits during the day.
## Running a Single Report

Use `render_dash()` to generate a local HTML report from an R session:

```r
library(gh.dash)

render_dash(
	packages = c(
		"tidyverse/ggplot2",
		"tidyverse/dplyr",
		"tidyverse/tidyr"
	),
	pr_activity_days = 365,
	output_dir = "report",
	output_file = "index.html",
	title = "Tidyverse"
)
```

## Rendering in Development Mode

When actively editing the package (e.g. modifying `inst/report/package_status_report.Rmd` or R source files), rendered reports must be generated from the **source tree** rather than the installed copy of the package. If you run `render_dash()` straight from `library(gh.dash)`, R uses the last-installed version and your in-progress changes will not appear in the output.

Use `pkgload::load_all()` from the package root before calling `render_dash()`:

```r
pkgload::load_all(".")   # load source files, including inst/report/

render_dash(
  packages = c("owner/repo1", "owner/repo2"),
  output_dir = "report",
  output_file = "index.html",
  title = "My Dashboard"
)
```

`load_all(".")` must be run from (or pointed at) the directory that contains `DESCRIPTION`. This makes `system.file()` inside `render_dash()` resolve to `inst/report/package_status_report.Rmd` in the source tree rather than the installed library path.

> **Why this matters:** `render_dash()` locates the report template with  
> `system.file("report", "package_status_report.Rmd", package = "gh.dash")`.  
> After `load_all()`, `system.file()` returns paths inside the source tree.  
> Without it, the call falls back to the installed package, ignoring any local edits.

The example script `inst/examples/RenderReport.R` follows this pattern automatically — it walks two directories up from its own location to find the package root and calls `pkgload::load_all()` there before rendering.

Additional rendering options: 

- From console with `source("inst/examples/RenderReport.R")`
- From the terminal with `Rscript inst/examples/RenderReport.R`

The script writes the HTML output to `inst/examples/output/index.html`. Open that file in a browser to preview changes. The document is self-contained, so no additional assets are required when publishing.

## Setting up Automated Dashboards

You can set up a repo that will automatically post the gh.dash report to GitHub Pages by following these steps:

1. Create a CSV package list with a `repo` column (recommended: `/pkg_list.csv`).
2. Set a repository (or organization) PAT/secret `GH_DASH_REPOS` if you need access to private repositories. See below for details about fine-grained permissions.  
3. Enable GitHub Pages (deploys to `gh-pages`) if you want the report to be hosted.
4. Add a workflow (e.g. `.github/workflows/render-package-status-report.yaml`) to run the {gh.dash} action. See below for a template. 
5. Update the `with:` section of the yaml to match the configuration of your repo. See below for config details. 


# Technical Details

## GitHub Action template

The following template can be customized to automatically run the {gh.dash} report in different repos. 

```yaml
name: render-package-status-report

on:
	workflow_dispatch:
	push:
		branches: [main]

jobs:
	render:
		uses: Gilead-BioStats/gh.dash/.github/workflows/render-report-reusable.yaml@main
		with:
			ref: ${{ github.ref_name }}
			pkg-list-path: "pkg_list.csv"
			output-subdir: ""
			deploy: true
			deploy-target: ""
			deploy-clean: false
			deploy-clean-exclude: ""
		secrets:
			GH_DASH_REPOS: ${{ secrets.GH_DASH_REPOS }}
```

The following inputs can be customized using the `with:` section. 

- `title` : Report title displayed in the dashboard.
- `pkg-list-path` (optional): Path to a CSV file with a `repo` column containing repository slugs (default: `pkg_list.csv`).
- `qual-repo` (optional): Qualification registry repository slug (e.g. `Gilead-BioStats/r-qualification`). 
- `qual-path` (optional): Path to the qualification registry CSV within the repo (e.g. `qualified-releases.csv`).
- `output-subdir` (optional): Subdirectory for output (e.g. `dev`).
- `deploy` (optional): Whether to deploy the rendered report to `gh-pages` (default: true).
- `deploy-target` (optional): Target folder on `gh-pages` to deploy into.
- `deploy-clean` (optional): Whether to clean the target folder before deploy (default: false).
- `deploy-clean-exclude` (optional): Newline-delimited patterns to preserve when cleaning.

For a slightly more complex implementation of GHA deploy see `.github/workflows/render-package-status-report.yaml`. 

## PAT for GitHub API

The workflows optionally use the following repository secret:

- `GH_DASH_REPOS` (optional): A fine-grained PAT used to access private repositories and (optionally) the qualification registry. If not provided, the workflow falls back to the default `github.token`, which only has access to public repositories.

If you use a fine-grained PAT for `GH_DASH_REPOS`, grant access to all repositories you want to report on (and to the qualification registry repository, if used), then grant the following repository permissions:

- Contents: Read (releases, branch comparison, and optional qualification registry file)
- Metadata: Read (repository metadata)
- Issues: Read (milestones)
- Pull requests: Read (open PR counts)

For public repositories, `GH_DASH_REPOS` is optional. The workflow can use the default `github.token`, but it cannot access private repositories outside the workflow repository.

## Controlled PR review benchmark

`tools/benchmark-pr-reviews.R` runs alternating full-report comparisons for REST and GraphQL review retrieval, with both cold and warm REST review-cache conditions. For issue #54 it requires the pinned historical 26-repository package list, not the current 15-entry report list. It freezes and fingerprints the PR-list snapshot, records phase times and aggregate request/cache counters, compares report data, and checkpoints completed pairs. It requires the `digest` package in addition to the normal development dependencies.

Run it from the package root with the exact workload and registry CSVs:

```sh
Rscript tools/benchmark-pr-reviews.R package-list.csv registry.csv 5 benchmark-pr-results.csv
```

Set `GH_DASH_BENCHMARK_WORKLOAD_REF` to the immutable commit containing the historical 26-repository input. Set `GITHUB_PAT` to the default/registry credential and set the non-secret `GH_DASH_BENCHMARK_CREDENTIAL_SET_ID` to a stable label. When an organization-specific repository token is needed, set `GH_DASH_OWNER` and `GH_DASH_OWNER_TOKEN`; the default token remains in use for the registry and other owners. Supply all credentials through the environment, never command-line arguments.

If a run stops between pairs for quota reasons, rerun the same command with `--resume` as the final argument. Resume is refused if the package revision, input files, credential-set label, settings, or PR snapshot changed. Checkpoint state and temporary render/cache files are ignored by Git; publish only the aggregate CSV, never temporary HTML, cache contents, input files, or checkpoint state.

Quota waiting is fail-fast by default. To opt in within CI, set
`GH_DASH_BENCHMARK_WAIT_FOR_QUOTA=true` and
`GH_DASH_BENCHMARK_MAX_QUOTA_WAIT_SECONDS` to a finite integer from 1 to 18,000.
Waiting is only considered between completed pairs; the first pair and the
frozen PR snapshot remain fail-fast. The script derives the next eligible reset
from every deficient routed credential's rate-limit response, waits through the
latest required reset plus a short safety margin, and rechecks all credentials.
The cap is cumulative across the job, leaves at least 60 minutes of the
360-minute workflow timeout after script startup, and does not sleep if reset or
quota-limit data is missing or cannot support the next pair. The next-pair quota
threshold includes the largest completed pair's observed request/cost totals
plus safety reserves; a quota reset that still cannot support that estimate
fails closed. Waiting logs contain only aggregate delay information.

Snapshot failures report only fixed categories: `http_401`, `http_403`,
`http_404`, `unrecognized_token_route`, `other_http_network`, or
`quota_guard_failure`. Error text, endpoint URLs, repository names, and tokens
are not included. Render failures are likewise recorded with an allow-listed
`failure_category` (including API status, rate-limit, cache-state, phase-metric,
and output-equivalence failures) plus scalar aggregate request/cache metrics.
Raw render conditions, response payloads, repository identifiers, and
credentials are never written to the results CSV. Quota failures distinguish
`quota_reserve_reached`, `quota_probe_failure`,
`graphql_cost_unavailable`, and `quota_guard_failure`; where available, failed
rows include only numeric core/GraphQL remaining and required thresholds, plus
an HTTP status code for a failed rate-limit probe. A 404 is considered expected
only for the optional branch comparison (`main...dev`). A coverage asset is
requested only after being listed in release metadata, so its download 404
remains fatal. Other 404s likewise remain fatal; their result row includes a
fixed endpoint category (for example, `repository_tree` or
`pull_request_reviews`), never the URL, repository, or path.

When a report GraphQL response omits `rateLimit.cost` (for example, the regular
issue-count query), the benchmark immediately refreshes quota for all routed
credentials. It continues only when core reserve and GraphQL reserve plus
request headroom remain available; failed probes and insufficient quota stop
with sanitized categories and numeric observations. The report query itself is
unchanged.

During each pair the script polls every routed credential at most every 20 API
calls and every 5 GraphQL calls, estimates usage between polls, and stops before
the next request when the remaining quota approaches the 1,000 REST or 250
GraphQL safety reserves. GraphQL requests also require 500 points of headroom
beyond the reserve; the reported per-query cost updates the estimate and fails
the pair if a response reaches the reserve. Probe time is excluded from measured
render and phase times. Budget checks cannot predict the exact cost of a
not-yet-executed GraphQL request or GitHub secondary limits; a single
unexpectedly costly query can cross the reserve, in which case the pair stops
immediately. Secondary limits can only be detected from API errors, which
invalidate the pair. The script also fails closed on API errors, cache-state
mismatches, missing phase timings, or report-output differences. Five valid
pairs are still required for the issue's acceptance decision.