# shinyburndown

Generates "burndown" type charts about issues in your GitHub repo. Available as both a Shiny web app and a command-line tool.

**Live demo:** https://colindiesh.shinyapps.io/github_burndown/

## Screenshots

![](img/1.png)

Simple graph of 'open issues over time'. Note that it includes open PRs as 'open issues'

![](img/2.png)

This is my favorite chart where color reveals how long an issue has been open for, and then dots below the 'main curve' show old issues being closed. This can help show how both old and new issues are being solved. Note that some vertical stripes in this plot are basically closing stale issues



## Installation

### Install dependencies

```r
install.packages(c(
  "tidyverse",
  "lubridate",
  "gh",
  "glue",
  "cli",
  "fs",
  "shiny",
  "plotly",
  "survival"
))
```

Or install as a package (from the repo directory):

```r
# Install devtools if needed
install.packages("devtools")

# Install shinyburndown and all dependencies
devtools::install()
```

## Usage

### Shiny App

Run the interactive web app:

```r
shiny::runApp()
```

The app can show issues, pull requests or both, and can leave out bot
accounts such as dependabot.

Or from the command line:

```bash
Rscript -e "shiny::runApp()"
```

### Command Line

```bash
Rscript burndown_cli.R [<org/repo>] [options]
```

**Examples:**

```bash
# Basic usage
Rscript burndown_cli.R GMOD/jbrowse-components

# Force refresh cached data
Rscript burndown_cli.R GMOD/jbrowse-components --refresh

# Custom output directory
Rscript burndown_cli.R GMOD/jbrowse-components --output-dir=plots

# Show summary only, skip plot generation
Rscript burndown_cli.R GMOD/jbrowse-components --no-plots

# Use colorblind-friendly viridis palette
Rscript burndown_cli.R GMOD/jbrowse-components --viridis

# File lifetimes for one folder of a local checkout, no GitHub needed
Rscript burndown_cli.R --git-repo=~/src/jbrowse-components --git-dir=agent-docs

# Both at once
Rscript burndown_cli.R GMOD/jbrowse-components --git-repo=~/src/jbrowse-components --git-dir=agent-docs
```

**Options:**

| Option | Description |
|--------|-------------|
| `--refresh` | Force refresh of cached data |
| `--update` | Incremental update: fetch only issues updated since the cache |
| `--git-repo=PATH` | Also plot file lifetimes from a local git checkout |
| `--git-dir=DIR` | Folder within `--git-repo` to follow (default: the whole repo) |
| `--output-dir=DIR` | Directory for output plots (default: `output`) |
| `--no-plots` | Skip generating plots, just show summary |
| `--viridis` | Use colorblind-friendly viridis color palette |
| `--width=N` | Plot width in inches (default: 8) |
| `--height=N` | Plot height in inches (default: 4) |

### GitHub Token

For repos with many issues, you may hit GitHub API rate limits. Set a token:

```bash
export GITHUB_TOKEN=your_token_here
```

Or create a `.Renviron` file:

```
GITHUB_TOKEN=your_token_here
```

Generate a token at: https://github.com/settings/tokens

## Caching

The CLI caches fetched data in `cache/<org>_<repo>.rds`. Subsequent runs load from cache unless `--refresh` is passed. A cache written before the PR, close-reason and author columns existed is fetched again in full.

## Output

The CLI generates these plots in both PDF and PNG formats:

- **months_vs_timespan** - Months to complete vs time span covered
- **issues_timeline** - Issues completed over time
- **completion_time** - Close date vs months taken
- **close_date** - Close date vs issue number
- **completion_histogram** - Distribution of time to complete
- **open_issues** - Total issues open over time
- **closed_per_day** - Issues closed per day distribution
- **close_reason** - The close_date chart colored by outcome: PR merged, PR closed unmerged, issue completed, issue not planned or duplicate. Shows whether a vertical stripe was real fixes or a stale-issue sweep
- **open_by_age** - Open issues stacked by the year they were opened, PRs excluded
- **opened_vs_closed** - Cumulative issues opened and closed; the gap between them is the backlog
- **survival** - Kaplan-Meier curves of the share of issues still open, by year opened
- **monthly_flow** - Issues and PRs opened (up) and closed (down) each month
- **punchcard** - Weekday and hour (UTC) that issues and PRs get opened
- **authors** - The 15 people (and bots) who open the most issues and PRs

With `--git-repo`, two more plots follow every file ever written to `--git-dir`. They need only a local checkout:

- **file_lifetimes** - When each file was written against when it was deleted, the close_date chart for files. Files still in the tree sit in a column on the right
- **files_alive** - Files in the folder over time, stacked by the subfolder each was written in

## Tests

```bash
Rscript -e 'testthat::test_dir("tests/testthat")'
```

## Deploy to shinyapps.io

```r
library(rsconnect)
deployApp()
```
