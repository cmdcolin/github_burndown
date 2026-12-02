#!/usr/bin/env Rscript

source("burndown_utils.R")
source("git_lifetimes.R")

print_summary <- function(df) {
  cli_h1("Issue Summary")
  cli_bullets(c(
    "*" = "Total issues: {nrow(df)}",
    "*" = "Open issues: {sum(is.na(df$end_date))}",
    "*" = "Closed issues: {sum(!is.na(df$end_date))}"
  ))

  if (any(!is.na(df$months))) {
    cli_bullets(c(
      "*" = "Median time to close: {round(median(df$months, na.rm = TRUE), 1)} months",
      "*" = "Mean time to close: {round(mean(df$months, na.rm = TRUE), 1)} months"
    ))
  }

  cli_h2("Top 10 Longest Open Issues")
  top <- get_longest_open_issues(df, 10)

  pwalk(top, \(issue_number, title, open, months) {
    status <- if (open) " (still open)" else ""
    cli_alert("#{issue_number}: {round(months, 1)} months{status} - {str_trunc(title, 60)}")
  })
}

parse_named_arg <- function(args, prefix, default) {
  matches <- args[str_starts(args, paste0("--", prefix, "="))]
  if (length(matches) > 0) {
    str_remove(matches[1], paste0("^--", prefix, "="))
  } else {
    default
  }
}

parse_args <- function(args) {
  positional <- args[!str_starts(args, "--")]
  list(
    orgrepo = if (length(positional) > 0) positional[1] else NULL,
    git_repo = parse_named_arg(args, "git-repo", NULL),
    git_dir = parse_named_arg(args, "git-dir", "."),
    force_refresh = "--refresh" %in% args,
    incremental = "--update" %in% args,
    no_plots = "--no-plots" %in% args,
    use_viridis = "--viridis" %in% args,
    output_dir = parse_named_arg(args, "output-dir", "output"),
    width = as.numeric(parse_named_arg(args, "width", "8")),
    height = as.numeric(parse_named_arg(args, "height", "4"))
  )
}

print_usage <- function() {
  cli_h1("GitHub Issue Burndown CLI")
  cli_text("Usage: {.file Rscript burndown_cli.R} [{.arg <org/repo>}] [options]")
  cli_text("")
  cli_text("Example: {.code Rscript burndown_cli.R GMOD/bam-js}")
  cli_text("Example: {.code Rscript burndown_cli.R --git-repo=~/src/jbrowse-components --git-dir=agent-docs}")
  cli_h2("Options")
  cli_bullets(c(
    "*" = "{.arg --refresh}: Force full refresh of cached data",
    "*" = "{.arg --update}: Incremental update (fetch only recently updated issues)",
    "*" = "{.arg --output-dir=DIR}: Directory for output plots (default: output)",
    "*" = "{.arg --no-plots}: Skip generating plots, just show summary",
    "*" = "{.arg --viridis}: Use colorblind-friendly viridis palette",
    "*" = "{.arg --width=N}: Plot width in inches (default: 8)",
    "*" = "{.arg --height=N}: Plot height in inches (default: 4)",
    "*" = "{.arg --git-repo=PATH}: Also plot file lifetimes from a local git checkout",
    "*" = "{.arg --git-dir=DIR}: Folder within --git-repo to follow (default: the whole repo)"
  ))
}

run_issue_plots <- function(opts) {
  token <- Sys.getenv("GITHUB_TOKEN")
  if (token == "") {
    token <- NULL
    cli_alert_warning("GITHUB_TOKEN not set - using unauthenticated requests (60/hour limit)")
  } else {
    cli_alert_success("Using GITHUB_TOKEN for authenticated requests (5000/hour limit)")
  }

  df <- load_or_fetch_issues(opts$orgrepo, token, opts$force_refresh, opts$incremental)
  print_summary(df)

  if (!opts$no_plots) {
    cli_h1("Generating plots")
    generate_all_plots(df, opts$output_dir,
                       use_viridis = opts$use_viridis,
                       width = opts$width,
                       height = opts$height)
  }
}

run_git_plots <- function(opts) {
  cli_h1("File lifetimes in {opts$git_repo}/{opts$git_dir}")
  generate_git_plots(opts$git_repo, opts$git_dir, opts$output_dir,
                     use_viridis = opts$use_viridis,
                     width = opts$width,
                     height = opts$height)
}

main <- function() {
  opts <- parse_args(commandArgs(trailingOnly = TRUE))

  if (is.null(opts$orgrepo) && is.null(opts$git_repo)) {
    print_usage()
    quit(status = 1)
  } else {
    if (!is.null(opts$orgrepo)) {
      run_issue_plots(opts)
    }
    if (!is.null(opts$git_repo) && !opts$no_plots) {
      run_git_plots(opts)
    }
    if (!opts$no_plots) {
      cli_alert_success("Plots saved to {opts$output_dir}/")
    }
  }
}

if (!interactive()) {
  main()
}
