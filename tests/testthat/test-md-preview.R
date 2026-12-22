# Source the same file users can reload into an existing RStudio session.
local_md <- new.env(parent = globalenv())
local_md$`%>%` <- magrittr::`%>%`
sys.source(testthat::test_path("..", "..", "R", "markdwon_table.R"), local_md)
md_table <- local_md$md

sem_table <- tibble::tibble(
  Path = c("부모코칭역량 → 양육효능감 → 자녀사회정서역량", "총간접효과"),
  est = c(-0.269, 0.508), std = c(-0.238, 0.45),
  z = c("-0.47*", "0.64"), CI_95 = c("[-0.787, -0.01]", "[-0.131, 1.02]")
)

test_that("md previews a complete local HTML file outside RStudio", {
  skip_if_not_installed("kableExtra")
  skip_if_not_installed("rmarkdown")
  opened <- character()
  withr::local_envvar(RSTUDIO = "0")
  old <- options(browser = function(url, ...) opened <<- c(opened, url),
                 viewer = NULL)
  on.exit(options(old), add = TRUE)
  result <- withVisible(md_table(sem_table, preview = TRUE))
  expect_false(result$visible)
  expect_s3_class(result$value, "kableExtra")
  expect_length(opened, 1L)
  expect_match(opened, "^file:///")
  expect_false(grepl("127.0.0.1", opened, fixed = TRUE))
  path <- utils::URLdecode(sub("^file:///", "", opened))
  if (.Platform$OS.type != "windows") path <- paste0("/", path)
  expect_true(file.exists(path))
  html <- paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  for (text in c("<table", sem_table$Path, sem_table$z, sem_table$CI_95)) {
    expect_match(html, text, fixed = TRUE)
  }
  expect_true(dir.exists(file.path(dirname(path), "lib")))
  expect_match(html, "lightable", fixed = TRUE)
  unlink(dirname(path), recursive = TRUE)
})


test_that("md sends HTML to the internal Viewer and starts a stopped RStudio help server", {
  skip_if_not_installed("kableExtra")
  skip_if_not_installed("rmarkdown")
  withr::local_envvar(RSTUDIO = "1")
  get_port <- function() {
    port <- get("httpdPort", asNamespace("tools"))
    if (is.function(port)) port() else port
  }
  # This test runs in an isolated R process, never in the user's R session.
  was_running <- get_port() > 0L
  if (!was_running) on.exit(tools::startDynamicHelp(start = FALSE), add = TRUE)
  shown <- character()
  withr::local_options(list(
    viewer = function(path, ...) shown <<- c(shown, path),
    browser = function(...) stop("md must not open an external browser")
  ))
  result <- withVisible(md_table(sem_table, preview = TRUE))
  expect_false(result$visible)
  expect_s3_class(result$value, "kableExtra")
  expect_gt(get_port(), 0L)
  expect_length(shown, 1L)
  expect_true(file.exists(shown))
  # A second call must reuse the server instead of trying to start it again.
  expect_s3_class(md_table(sem_table, preview = TRUE), "kableExtra")
  expect_length(shown, 2L)
  on.exit(unlink(dirname(shown[2]), recursive = TRUE), add = TRUE)
  html <- paste(readLines(shown[1], encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(html, "총간접효과", fixed = TRUE)
  expect_match(html, "[-0.787, -0.01]", fixed = TRUE)
  unlink(dirname(shown[1]), recursive = TRUE)
})

test_that("md keeps all styles, report output and pass-through usable", {
  skip_if_not_installed("kableExtra")
  old <- options(browser = function(...) stop("Unexpected browser"))
  on.exit(options(old), add = TRUE)
  for (style in c("paper", "classic", "dark", "minimal", "basic")) {
    result <- withVisible(md_table(sem_table, table = style, preview = FALSE))
    expect_true(result$visible)
    expect_s3_class(result$value, "kableExtra")
    expect_match(as.character(result$value), "총간접효과", fixed = TRUE)
  }
  expect_identical(md_table(sem_table, pass = TRUE), sem_table)
  expect_s3_class(md_table(sem_table, format = "pipe", preview = TRUE), "knitr_kable")
  expect_match(as.character(md_table(sem_table, format = "latex", preview = TRUE)),
               "tabular", fixed = TRUE)
  expect_s3_class(md_table(stats::lm(mpg ~ wt, mtcars), show = "lm", preview = FALSE),
                  "kableExtra")
  expect_s3_class(md_table(data.frame(p.value = c(.01, .1)), show = "p_add", preview = FALSE),
                  "kableExtra")
  expect_error(md_table(sem_table, preview = NA), "preview must be TRUE or FALSE")
  expect_error(md_table(sem_table, table = "bad", preview = FALSE), "arg")
  options(knitr.in.progress = TRUE)
  on.exit(options(knitr.in.progress = NULL), add = TRUE)
  expect_s3_class(md_table(sem_table), "kableExtra")
})

test_that("web uses a file URL with escaped spaces and reserved characters", {
  skip_if_not_installed("htmlTable")
  skip_if_not_installed("jjstat")
  withr::local_package("dplyr")
  env <- new.env(parent = globalenv())
  sys.source(testthat::test_path("..", "..", "R", "web.R"), env)
  report_dir <- tempfile("table space # 한글 ")
  dir.create(report_dir)
  on.exit(unlink(report_dir, recursive = TRUE), add = TRUE)
  env$tempfile <- function(...) file.path(report_dir, "table # 1.html")
  opened <- character()
  old <- options(browser = function(url, ...) opened <<- c(opened, url))
  on.exit(options(old), add = TRUE)
  env$web(sem_table)
  expect_length(opened, 1L)
  expect_match(opened, "^file:///")
  expect_match(opened, "%20", fixed = TRUE)
  expect_match(opened, "%23", fixed = TRUE)
  expect_false(grepl("%2F", opened, fixed = TRUE))
  path <- utils::URLdecode(sub("^file:///", "", opened))
  if (.Platform$OS.type != "windows") path <- paste0("/", path)
  expect_true(file.exists(path))
  expect_s3_class(env$web(sem_table, out = FALSE), "tbl_df")
})
