log_lines <- c(
  "C 100",
  "A\tdocs/ideas/a.md",
  "A\tdocs/top.md",
  "",
  "C 200",
  "R100\tdocs/ideas/a.md\tdocs/done/a.md",
  "M\tdocs/top.md",
  "C 300",
  "D\tdocs/done/a.md",
  "R095\toutside/b.md\tdocs/ideas/b.md",
  "C 400",
  "A\tdocs/ideas/a.md"
)

lives <- parse_file_lifetimes(log_lines, "docs")

test_that("a rename keeps a file alive and a delete ends it", {
  a <- lives[lives$born_path == "docs/ideas/a.md", ]
  expect_equal(nrow(a), 2)
  expect_equal(as.numeric(a$born[1]), 100)
  expect_equal(as.numeric(a$died[1]), 300)
  expect_equal(a$path[1], "docs/done/a.md")
  expect_equal(a$days[1], 200 / 86400)
})

test_that("a path re-added after deletion starts a new life", {
  readded <- lives[lives$born_path == "docs/ideas/a.md", ][2, ]
  expect_equal(as.numeric(readded$born), 400)
  expect_true(is.na(readded$died))
})

test_that("a rename in from outside the folder is a birth", {
  b <- lives[lives$path == "docs/ideas/b.md", ]
  expect_equal(as.numeric(b$born), 300)
  expect_true(is.na(b$died))
})

test_that("areas are the first folder under the followed directory", {
  expect_setequal(lives$area, c("ideas", "(top level)"))
  expect_equal(area_of("docs/x/y/z.md", "docs/"), "x")
  expect_equal(area_of("src/x.ts", "."), "src")
  expect_equal(area_of("x.ts", "."), "(top level)")
})
