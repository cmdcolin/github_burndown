fake_issue <- function(number, created, closed = NULL, pr = FALSE, login = "someone", type = "User") {
  list(
    number = number,
    title = paste("Item", number),
    created_at = created,
    closed_at = closed,
    pull_request = if (pr) list(merged_at = closed),
    state_reason = NULL,
    user = list(login = login, type = type)
  )
}

issues <- parse_issues_to_tibble(list(
  fake_issue(1, "2020-01-01T10:00:00Z"),
  fake_issue(2, "2021-03-02T15:30:00Z", "2021-03-04T15:30:00Z", pr = TRUE),
  fake_issue(3, "2022-06-07T23:00:00Z", "2022-06-08T01:00:00Z", login = "dependabot[bot]", type = "Bot")
))

test_that("authors and bots are parsed", {
  expect_equal(issues$author, c("someone", "someone", "dependabot[bot]"))
  expect_equal(issues$bot, c(FALSE, FALSE, TRUE))
  expect_true(cache_is_current(issues))
})

test_that("a cache without author columns is refetched", {
  expect_false(cache_is_current(select(issues, -author, -bot)))
})

test_that("still-open issues lead the longest open table", {
  top <- get_longest_open_issues(issues)
  expect_equal(top$issue_number[1], 1)
  expect_true(top$open[1])
  expect_gt(top$months[1], top$months[2])
})

test_that("monthly flow counts opened up and closed down", {
  flow <- create_monthly_flow_plot(issues)$data
  expect_equal(sum(flow$n[flow$direction == "opened"]), 3)
  expect_equal(sum(flow$n[flow$direction == "closed"]), -2)
})

test_that("punchcard and authors plots build", {
  expect_equal(nrow(ggplot_build(create_punchcard_plot(issues))$data[[1]]), 3)
  expect_equal(nrow(ggplot_build(create_authors_plot(issues))$data[[1]]), 3)
})
