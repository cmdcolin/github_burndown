library(tidyverse)
library(lubridate)
library(gh)
library(glue)
library(cli)

PLOT_WIDTH <- 8
PLOT_HEIGHT <- 4
PLOT_SCALE <- 2

ORGREPO_PATTERN <- "^[a-zA-Z0-9_.-]+/[a-zA-Z0-9_.-]+$"

validate_orgrepo <- function(orgrepo) {
  if (is.null(orgrepo) || orgrepo == "") {
    return(list(valid = FALSE, error = "Repository name cannot be empty"))
  }

  if (!str_detect(orgrepo, "/")) {
    return(list(valid = FALSE, error = "Repository must be in 'org/repo' format (missing '/')"))
  }

  parts <- str_split_1(orgrepo, "/")
  if (length(parts) != 2) {
    return(list(valid = FALSE, error = "Repository must be in 'org/repo' format (too many '/')"))
  }

  org <- parts[1]
  repo <- parts[2]

  if (org == "") {
    return(list(valid = FALSE, error = "Organization/owner name cannot be empty"))
  }

  if (repo == "") {
    return(list(valid = FALSE, error = "Repository name cannot be empty"))
  }

  if (!str_detect(orgrepo, ORGREPO_PATTERN)) {
    return(list(
      valid = FALSE,
      error = "Invalid characters in org/repo (allowed: letters, numbers, hyphens, underscores, dots)"
    ))
  }

  list(valid = TRUE, error = NULL)
}

get_cache_path <- function(orgrepo) {
  safe_name <- str_replace(orgrepo, "/", "_")
  fs::path("cache", glue("{safe_name}.rds"))
}

empty_issues_tibble <- function() {
  tibble(
    start = as.POSIXct(character()),
    end = character(),
    title = character(),
    start_date = as.Date(character()),
    end_date = as.Date(character()),
    months = numeric(),
    issue_number = integer(),
    is_pr = logical(),
    merged = logical(),
    state_reason = character(),
    author = character(),
    bot = logical()
  )
}

ISSUE_COLUMNS <- names(empty_issues_tibble())

cache_is_current <- function(df) {
  all(ISSUE_COLUMNS %in% names(df))
}

wait_for_rate_limit <- function(token = NULL) {
  result <- if (!is.null(token) && token != "") {
    gh_rate_limit(.token = token)
  } else {
    gh_rate_limit()
  }

  if (result$remaining == 0) {
    wait_time <- as.numeric(difftime(result$reset, Sys.time(), units = "secs"))
    if (wait_time > 0) {
      cli_alert_warning("Rate limited. Waiting {round(wait_time)} seconds...")
      Sys.sleep(wait_time + 1)
    }
  }
}

fetch_all_issues <- function(orgrepo, token = NULL, since = NULL) {
  all_issues <- list()
  page <- 1

  msg <- if (!is.null(since)) {
    glue("Fetching issues updated since {since}")
  } else {
    "Fetching all issues"
  }
  cli_progress_bar(msg, type = "tasks")

  repeat {
    wait_for_rate_limit(token)

    endpoint <- if (!is.null(since)) {
      glue("GET /repos/{orgrepo}/issues?state=all&since={since}")
    } else {
      glue("GET /repos/{orgrepo}/issues?state=all")
    }
    data <- if (!is.null(token) && token != "") {
      gh(endpoint, page = page, per_page = 100, .token = token)
    } else {
      gh(endpoint, page = page, per_page = 100)
    }

    if (length(data) == 0) break

    all_issues <- c(all_issues, data)
    cli_progress_update(set = length(all_issues), status = glue("page {page}"))
    page <- page + 1
  }

  cli_progress_done()
  cli_alert_success("Fetched {length(all_issues)} issues")
  all_issues
}

parse_issues_to_tibble <- function(issues) {
  if (length(issues) == 0) {
    return(empty_issues_tibble())
  }

  tibble(
    title = map_chr(issues, "title"),
    issue_number = map_int(issues, "number"),
    created_at = map_chr(issues, "created_at"),
    closed_at = map_chr(issues, "closed_at", .default = NA_character_),
    is_pr = map_lgl(issues, \(x) !is.null(x$pull_request)),
    merged = map_lgl(issues, \(x) !is.null(x$pull_request$merged_at)),
    state_reason = map_chr(issues, "state_reason", .default = NA_character_),
    author = map_chr(issues, \(x) x$user$login %||% "ghost"),
    bot = map_lgl(issues, \(x) identical(x$user$type, "Bot"))
  ) |>
    mutate(
      start = ymd_hms(created_at),
      end = closed_at,
      start_date = as.Date(start),
      end_date = as.Date(end),
      months = as.numeric(end_date - start_date) / 30
    ) |>
    select(all_of(ISSUE_COLUMNS))
}

load_or_fetch_issues <- function(orgrepo, token = NULL, force_refresh = FALSE, incremental = FALSE) {
  validation <- validate_orgrepo(orgrepo)
  if (!validation$valid) {
    cli_abort(validation$error)
  }

  cache_path <- get_cache_path(orgrepo)
  fs::dir_create("cache")

  cached_df <- if (fs::file_exists(cache_path)) readRDS(cache_path) else NULL
  usable <- !is.null(cached_df) && cache_is_current(cached_df)
  if (!is.null(cached_df) && !usable) {
    cli_alert_warning("{cache_path} predates the PR and close-reason columns, fetching everything again")
  }

  if (usable && !force_refresh && !incremental) {
    cli_alert_info("Loading cached data from {cache_path}")
    cached_df
  } else {
    df <- if (usable && incremental && !force_refresh) {
      cli_alert_info("Performing incremental update...")
      since <- max(cached_df$start, na.rm = TRUE)
      since_iso <- format(since, "%Y-%m-%dT%H:%M:%SZ")
      cli_alert_info("Fetching issues updated since {since_iso}")

      new_issues <- fetch_all_issues(orgrepo, token, since = since_iso)
      if (length(new_issues) > 0) {
        new_df <- parse_issues_to_tibble(new_issues)
        cli_alert_success("Merged {nrow(new_df)} updated issues with {nrow(cached_df)} cached issues")
        cached_df |>
          filter(!issue_number %in% new_df$issue_number) |>
          bind_rows(new_df) |>
          arrange(issue_number)
      } else {
        cli_alert_info("No new updates found")
        cached_df
      }
    } else {
      parse_issues_to_tibble(fetch_all_issues(orgrepo, token))
    }

    saveRDS(df, cache_path)
    cli_alert_success("Cached data to {cache_path}")
    df
  }
}

get_color_scale <- function(use_viridis = FALSE) {
  if (use_viridis) {
    scale_color_viridis_c()
  } else {
    scale_color_gradientn(colours = rainbow(5))
  }
}

filter_closed_issues <- function(df) {
  filter(df, !is.na(end_date))
}

create_months_vs_timespan_plot <- function(df, use_viridis = FALSE) {
  df |>
    filter_closed_issues() |>
    ggplot(aes(x = months, ymin = end_date, ymax = start_date,
               color = issue_number, text = title)) +
    geom_linerange(linewidth = 1) +
    get_color_scale(use_viridis) +
    labs(
      x = "Months taken",
      y = "Time span that issue covered",
      title = "Months to complete vs Time span that issue covered"
    ) +
    theme_classic()
}

create_issues_timeline_plot <- function(df, use_viridis = FALSE) {
  df |>
    filter_closed_issues() |>
    ggplot(aes(x = issue_number, ymin = end_date, ymax = start_date,
               color = months, text = title)) +
    geom_linerange(linewidth = 1) +
    get_color_scale(use_viridis) +
    labs(
      x = "Issue number",
      y = "Time taken to close issue",
      title = "Issues completed over time"
    ) +
    theme_classic()
}

create_completion_time_plot <- function(df, use_viridis = FALSE) {
  df |>
    filter_closed_issues() |>
    ggplot(aes(x = end_date, y = months, color = issue_number, text = title)) +
    geom_point(size = 1) +
    get_color_scale(use_viridis) +
    labs(
      x = "Close date",
      y = "Months taken to finish",
      title = "Issue number vs Time taken to complete"
    ) +
    theme_classic()
}

create_close_date_plot <- function(df, use_viridis = FALSE) {
  df |>
    filter_closed_issues() |>
    ggplot(aes(x = end_date, y = issue_number, color = months, text = title)) +
    geom_point(size = 1) +
    get_color_scale(use_viridis) +
    labs(
      x = "Close date",
      y = "Issue number",
      title = "Issue close date vs Issue number"
    ) +
    theme_classic()
}

create_completion_histogram_plot <- function(df, use_viridis = FALSE) {
  df |>
    filter_closed_issues() |>
    ggplot(aes(x = months)) +
    geom_histogram(bins = 30) +
    scale_y_sqrt() +
    labs(
      x = "Months taken to complete",
      y = "sqrt(#issues in bin)",
      title = "Binned distribution of time taken to complete issues"
    ) +
    theme_classic()
}

create_open_issues_plot <- function(df, use_viridis = FALSE, max_points = 1000) {
  df_prepared <- df |>
    mutate(
      start = as.POSIXct(start),
      end = as.POSIXct(if_else(is.na(end), format(Sys.time()), end))
    )

  total_days <- as.numeric(difftime(Sys.time(), min(df_prepared$start), units = "days"))

  interval <- if (total_days > max_points) {
    ceiling(total_days / max_points) * 86400
  } else {
    86400
  }

  days <- seq(min(df_prepared$start), Sys.time(), by = interval) |> as.Date()
  total <- rowSums(outer(days, df_prepared$start, ">=") &
                   outer(days, df_prepared$end, "<="))

  tibble(days, total) |>
    ggplot(aes(x = days, y = total)) +
    geom_line() +
    geom_point(size = 0.5) +
    labs(
      x = "Time",
      y = "Issues open",
      title = "Total issues open at any given time"
    ) +
    theme_classic()
}

create_closed_per_day_plot <- function(df, use_viridis = FALSE) {
  df |>
    mutate(day = floor_date(end_date, unit = "day")) |>
    filter(!is.na(day)) |>
    count(day, name = "count") |>
    ggplot(aes(x = count)) +
    geom_bar() +
    labs(title = "Issues closed per day") +
    theme_classic()
}

get_discrete_color_scale <- function(use_viridis = FALSE, aesthetics = "color") {
  if (use_viridis) {
    scale_color_viridis_d(aesthetics = aesthetics, end = 0.9)
  } else {
    scale_color_brewer(palette = "Set1", aesthetics = aesthetics)
  }
}

get_ordinal_color_scale <- function(n, use_viridis = FALSE, aesthetics = "color") {
  if (use_viridis) {
    scale_color_viridis_d(aesthetics = aesthetics, direction = -1)
  } else {
    scale_color_manual(values = rev(rainbow(n, end = 0.8)), aesthetics = aesthetics)
  }
}

issues_only <- function(df) {
  filter(df, !is_pr)
}

with_end_or_now <- function(df) {
  mutate(df, end_or_now = if_else(is.na(end), Sys.time(), as.POSIXct(ymd_hms(end))))
}

weekly_grid <- function(df) {
  seq(min(df$start), Sys.time(), by = "1 week")
}

OUTCOMES <- c("PR merged", "PR closed unmerged", "Issue completed",
              "Issue not planned or duplicate")

create_close_reason_plot <- function(df, use_viridis = FALSE) {
  df |>
    filter_closed_issues() |>
    mutate(outcome = factor(case_when(
      is_pr & merged ~ OUTCOMES[1],
      is_pr ~ OUTCOMES[2],
      state_reason %in% c("not_planned", "duplicate") ~ OUTCOMES[4],
      TRUE ~ OUTCOMES[3]
    ), levels = OUTCOMES)) |>
    arrange(outcome) |>
    ggplot(aes(x = end_date, y = issue_number, color = outcome, text = title)) +
    geom_point(size = 1) +
    get_discrete_color_scale(use_viridis) +
    guides(color = guide_legend(override.aes = list(size = 3))) +
    labs(
      x = "Close date",
      y = "Issue number",
      color = NULL,
      title = "Issue close date vs Issue number, by how it closed"
    ) +
    theme_classic()
}

create_open_by_age_plot <- function(df, use_viridis = FALSE) {
  issues <- df |>
    issues_only() |>
    with_end_or_now() |>
    mutate(year_opened = factor(year(start)))
  days <- weekly_grid(issues)

  open <- issues |>
    group_by(year_opened) |>
    group_modify(\(cohort, key) tibble(
      day = as.Date(days),
      open = rowSums(outer(days, cohort$start, ">=") & outer(days, cohort$end_or_now, "<"))
    )) |>
    ungroup()

  ggplot(open, aes(x = day, y = open, fill = year_opened)) +
    geom_area(stat = "identity", position = position_stack(reverse = TRUE)) +
    get_ordinal_color_scale(nlevels(issues$year_opened), use_viridis, aesthetics = "fill") +
    labs(
      x = "Time",
      y = "Issues open",
      fill = "Year opened",
      title = "Open issues by the year they were opened (PRs excluded)"
    ) +
    theme_classic()
}

create_opened_vs_closed_plot <- function(df, use_viridis = FALSE) {
  issues <- issues_only(df)
  days <- seq(min(issues$start_date), Sys.Date(), by = "1 day")
  opened <- cumsum(tabulate(match(issues$start_date, days), length(days)))
  closed <- cumsum(tabulate(match(issues$end_date, days), length(days)))
  counts <- tibble(day = days, opened = opened, closed = closed)

  counts |>
    pivot_longer(c(opened, closed), names_to = "series", values_to = "issues") |>
    mutate(series = factor(series, levels = c("opened", "closed"),
                           labels = c("Opened, ever", "Closed, ever"))) |>
    ggplot(aes(x = day, y = issues)) +
    geom_ribbon(data = counts, aes(x = day, ymin = closed, ymax = opened),
                inherit.aes = FALSE, fill = "grey85") +
    geom_line(aes(color = series), linewidth = 0.8) +
    get_discrete_color_scale(use_viridis) +
    labs(
      x = "Time",
      y = "Issues",
      color = NULL,
      title = "Issues opened vs closed, cumulative (PRs excluded)",
      subtitle = "The shaded gap is the open backlog"
    ) +
    theme_classic()
}

create_survival_plot <- function(df, use_viridis = FALSE) {
  issues <- df |>
    issues_only() |>
    with_end_or_now() |>
    mutate(
      days = pmax(as.numeric(difftime(end_or_now, start, units = "days")), 1 / 24),
      closed = !is.na(end),
      year_opened = year(start)
    )
  fit <- survival::survfit(survival::Surv(days, closed) ~ year_opened, data = issues)
  strata <- if (is.null(fit$strata)) {
    setNames(length(fit$time), unique(issues$year_opened))
  } else {
    setNames(fit$strata, sub("year_opened=", "", names(fit$strata)))
  }
  years <- names(strata)

  curves <- tibble(
    days = fit$time,
    still_open = fit$surv,
    year_opened = rep(years, strata)
  ) |>
    bind_rows(tibble(days = 1 / 24, still_open = 1, year_opened = years)) |>
    mutate(year_opened = factor(year_opened, levels = years)) |>
    arrange(year_opened, days)

  ggplot(curves, aes(x = days, y = still_open, color = year_opened)) +
    geom_step(linewidth = 0.8) +
    get_ordinal_color_scale(length(years), use_viridis) +
    scale_x_log10(
      breaks = c(1 / 24, 1, 7, 30, 365, 365 * 4),
      labels = c("1 hour", "1 day", "1 week", "1 month", "1 year", "4 years")
    ) +
    scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
    labs(
      x = "Time since the issue was opened (log scale)",
      y = "Still open",
      color = "Year opened",
      title = "Share of issues still open, by the year they were opened (PRs excluded)"
    ) +
    theme_classic()
}

with_kind <- function(df) {
  mutate(df, kind = if_else(is_pr, "Pull request", "Issue"))
}

create_monthly_flow_plot <- function(df, use_viridis = FALSE) {
  items <- with_kind(df)
  bind_rows(
    transmute(items, month = floor_date(start_date, "month"), kind, direction = "opened", n = 1),
    items |>
      filter_closed_issues() |>
      transmute(month = floor_date(end_date, "month"), kind, direction = "closed", n = -1)
  ) |>
    count(month, kind, direction, wt = n, name = "n") |>
    ggplot(aes(
      x = month, y = n, fill = kind,
      text = glue("{abs(n)} {kind} {direction} in {format(month, '%B %Y')}")
    )) +
    geom_hline(yintercept = 0, color = "grey60") +
    geom_col() +
    get_discrete_color_scale(use_viridis, aesthetics = "fill") +
    labs(
      x = "Month",
      y = "Closed (down) and opened (up)",
      fill = NULL,
      title = "Issues and PRs opened and closed per month"
    ) +
    theme_classic()
}

WEEKDAYS <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")

create_punchcard_plot <- function(df, use_viridis = FALSE) {
  df |>
    mutate(
      weekday = factor(wday(start, week_start = 1), levels = 7:1, labels = rev(WEEKDAYS)),
      hour = hour(start)
    ) |>
    count(weekday, hour) |>
    ggplot(aes(x = hour, y = weekday, size = n, text = glue("{n} opened on {weekday} at {hour}:00 UTC"))) +
    geom_point(color = "#2370cd") +
    scale_size_area(max_size = 10, guide = "none") +
    scale_x_continuous(breaks = seq(0, 21, 3)) +
    labs(
      x = "Hour of day (UTC)",
      y = NULL,
      title = "When issues and PRs get opened"
    ) +
    theme_classic()
}

create_authors_plot <- function(df, use_viridis = FALSE, top_n = 15) {
  items <- with_kind(df)
  top <- items |>
    count(author, sort = TRUE) |>
    slice_head(n = top_n) |>
    pull(author)

  items |>
    filter(author %in% top) |>
    count(author, kind) |>
    mutate(author = factor(author, levels = rev(top))) |>
    ggplot(aes(x = n, y = author, fill = kind, text = glue("{n} {kind} by {author}"))) +
    geom_col() +
    get_discrete_color_scale(use_viridis, aesthetics = "fill") +
    labs(
      x = "Issues and PRs opened",
      y = NULL,
      fill = NULL,
      title = "Top authors"
    ) +
    theme_classic()
}

get_longest_open_issues <- function(df, n = 100) {
  df |>
    with_end_or_now() |>
    mutate(
      open = is.na(end),
      months = as.numeric(difftime(end_or_now, start, units = "days")) / 30
    ) |>
    arrange(desc(months)) |>
    select(issue_number, title, open, months) |>
    slice_head(n = n)
}

save_plot <- function(plot, name, output_dir, width = PLOT_WIDTH,
                      height = PLOT_HEIGHT, formats = c("pdf", "png")) {
  for (fmt in formats) {
    filename <- file.path(output_dir, paste0(name, ".", fmt))
    ggsave(filename, plot = plot, device = fmt,
           width = width, height = height)
    cli_alert_success("Saved {filename}")
  }
}

get_plot_functions <- function() {
  list(
    months_vs_timespan = create_months_vs_timespan_plot,
    issues_timeline = create_issues_timeline_plot,
    completion_time = create_completion_time_plot,
    close_date = create_close_date_plot,
    completion_histogram = create_completion_histogram_plot,
    open_issues = create_open_issues_plot,
    closed_per_day = create_closed_per_day_plot,
    close_reason = create_close_reason_plot,
    open_by_age = create_open_by_age_plot,
    opened_vs_closed = create_opened_vs_closed_plot,
    survival = create_survival_plot,
    monthly_flow = create_monthly_flow_plot,
    punchcard = create_punchcard_plot,
    authors = create_authors_plot
  )
}

generate_all_plots <- function(df, output_dir = "output", use_viridis = FALSE,
                               width = PLOT_WIDTH, height = PLOT_HEIGHT) {
  fs::dir_create(output_dir)

  plot_fns <- get_plot_functions()
  plot_names <- names(plot_fns)

  plots <- list()
  for (name in plot_names) {
    cli_alert_info("Creating {name}...")
    plots[[name]] <- plot_fns[[name]](df, use_viridis = use_viridis)
    save_plot(plots[[name]], name, output_dir, width = width, height = height)
  }

  plots
}
