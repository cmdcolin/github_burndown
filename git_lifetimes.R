read_git_name_status <- function(repo, dir) {
  lines <- suppressWarnings(system2(
    "git",
    c("-C", shQuote(fs::path_expand(repo)), "log", "--reverse", "--date-order", "--format='C %at'",
      "--name-status", "-M", "--", shQuote(dir)),
    stdout = TRUE
  ))
  if (!is.null(attr(lines, "status")) || !any(startsWith(lines, "C "))) {
    cli_abort("No git history for {dir} in {repo}")
  }
  lines
}

area_of <- function(path, dir) {
  prefix <- paste0(sub("/$", "", dir), "/")
  rel <- if_else(startsWith(path, prefix), substring(path, nchar(prefix) + 1), path)
  if_else(str_detect(rel, "/"), str_extract(rel, "^[^/]+"), "(top level)")
}

parse_file_lifetimes <- function(lines, dir) {
  born <- numeric()
  died <- numeric()
  born_path <- character()
  path <- character()
  alive <- new.env(hash = TRUE)
  when <- NA_real_

  start_life <- function(p) {
    born <<- c(born, when)
    died <<- c(died, NA_real_)
    born_path <<- c(born_path, p)
    path <<- c(path, p)
    assign(p, length(born), envir = alive)
  }

  for (line in lines[nzchar(lines)]) {
    if (startsWith(line, "C ")) {
      when <- as.numeric(substring(line, 3))
    } else {
      fields <- strsplit(line, "\t", fixed = TRUE)[[1]]
      status <- substr(fields[1], 1, 1)
      if (status == "A") {
        start_life(fields[2])
      } else if (status == "D" && exists(fields[2], envir = alive, inherits = FALSE)) {
        died[get(fields[2], envir = alive)] <- when
        rm(list = fields[2], envir = alive)
      } else if (status == "R") {
        if (exists(fields[2], envir = alive, inherits = FALSE)) {
          i <- get(fields[2], envir = alive)
          rm(list = fields[2], envir = alive)
          path[i] <- fields[3]
          assign(fields[3], i, envir = alive)
        } else {
          start_life(fields[3])
        }
      }
    }
  }

  tibble(
    born = as.POSIXct(born, origin = "1970-01-01", tz = "UTC"),
    died = as.POSIXct(died, origin = "1970-01-01", tz = "UTC"),
    born_path = born_path,
    path = path,
    area = area_of(born_path, dir),
    days = as.numeric(difftime(died, born, units = "days"))
  )
}

load_file_lifetimes <- function(repo, dir) {
  parse_file_lifetimes(read_git_name_status(repo, dir), dir)
}

lump_areas <- function(lives, n = 7) {
  top <- lives |>
    count(area, sort = TRUE) |>
    slice_head(n = n) |>
    pull(area)
  mutate(lives, area = factor(if_else(area %in% top, area, "other"), levels = c(top, "other")))
}

create_file_lifetimes_plot <- function(lives, dir, use_viridis = FALSE) {
  now <- max(c(lives$born, lives$died), na.rm = TRUE)
  span <- as.numeric(difftime(now, min(lives$born), units = "secs"))
  column_start <- now + span * 0.04
  column_width <- span * 0.06

  points <- lives |>
    lump_areas() |>
    mutate(x = if_else(is.na(died), column_start + runif(n(), 0, column_width), died))

  ggplot(points, aes(x = x, y = born, color = area, text = born_path)) +
    annotate("rect", xmin = column_start, xmax = column_start + column_width,
             ymin = min(lives$born), ymax = now, fill = "grey92") +
    annotate("segment", x = min(lives$born), y = min(lives$born), xend = now, yend = now,
             color = "grey60") +
    annotate("text", x = column_start + column_width / 2, y = now,
             label = paste0("still here: ", sum(is.na(lives$died))), vjust = -0.6, size = 3) +
    geom_point(size = 1, alpha = 0.8) +
    get_discrete_color_scale(use_viridis) +
    guides(color = guide_legend(override.aes = list(size = 3, alpha = 1))) +
    labs(
      x = "Deleted",
      y = "Written",
      color = glue("Written in {dir}/"),
      title = glue("Every file ever written to {dir}/, by when it was written and deleted"),
      subtitle = "Distance below the diagonal is how long a file lived; vertical stripes are cleanup sweeps"
    ) +
    theme_classic()
}

create_files_alive_plot <- function(lives, dir, use_viridis = FALSE) {
  lumped <- lump_areas(lives)
  days <- seq(min(lives$born), max(c(lives$born, lives$died), na.rm = TRUE), by = "1 day")

  alive <- lumped |>
    group_by(area) |>
    group_modify(\(files, key) tibble(
      day = days,
      files = findInterval(days, sort(files$born)) -
        findInterval(days, sort(files$died[!is.na(files$died)]))
    )) |>
    ungroup()

  ggplot(alive, aes(x = day, y = files, fill = area)) +
    geom_area(stat = "identity") +
    get_discrete_color_scale(use_viridis, aesthetics = "fill") +
    labs(
      x = "Time",
      y = "Files",
      fill = glue("Written in {dir}/"),
      title = glue("Files in {dir}/ at any given time")
    ) +
    theme_classic()
}

generate_git_plots <- function(repo, dir, output_dir = "output", use_viridis = FALSE,
                               width = PLOT_WIDTH, height = PLOT_HEIGHT) {
  fs::dir_create(output_dir)
  lives <- load_file_lifetimes(repo, dir)
  cli_alert_info("{nrow(lives)} files ever written to {dir}/, {sum(is.na(lives$died))} still there")
  save_plot(create_file_lifetimes_plot(lives, dir, use_viridis), "file_lifetimes",
            output_dir, width = width, height = height)
  save_plot(create_files_alive_plot(lives, dir, use_viridis), "files_alive",
            output_dir, width = width, height = height)
  lives
}
