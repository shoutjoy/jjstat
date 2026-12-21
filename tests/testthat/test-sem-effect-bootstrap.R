test_that("CI significance uses unrounded bounds and is independent of p values", {
  pe <- data.frame(
    lhs = paste0("ind", 1:7), op = ":=", rhs = "H1*H2", label = "",
    est = 0.1, se = 0.2, std.all = 0.3,
    pvalue = c(0.9, 0.9, 0.001, 0.001, 0.001, NA, 0.9),
    ci.lower = c(0.01, -0.4, -0.1, 0, -0.2, NA, 0.00001),
    ci.upper = c(0.2, -0.01, 0.1, 0.2, 0, 0.2, 0.2)
  )
  out <- .sem_effect_boot_table(pe)
  expect_identical(out$CI_sig, c("*", "*", "", "", "", NA_character_, "*"))
  expect_true(is.na(out$CI_95[6]))
  expect_identical(out$H, rep("H1*H2", 7))
  expect_equal(out$SE, rep(0.2, 7))
  expect_identical(.sem_effect_boot_table(pe, unite = TRUE)$B,
                   c("0.1*", "0.1*", "0.1", "0.1", "0.1", "0.1", "0.1*"))
  expect_equal(nrow(.sem_effect_boot_table(pe[FALSE, ])), 0L)
  expect_type(.sem_effect_boot_table(pe[FALSE, ])$CI_sig, "character")
  expect_error(.sem_effect_boot_table(pe, digits = -1), "digits")
})

test_that("all SEM summaries support actual bootstrap fits", {
  skip_if_not_installed("lavaan")
  set.seed(20261221)
  dat <- data.frame(x = rnorm(160))
  dat$m <- 0.5 * dat$x + rnorm(160)
  dat$y <- 0.2 * dat$x + 0.6 * dat$m + rnorm(160)
  model <- '
    m ~ H1*x
    y ~ H2*m + H3*x
    IE := H1*H2
    DE := H3
    TE := H3+H1*H2
    Diff := H1-H2
  '
  fit <- lavaan::sem(model, data = dat, se = "bootstrap", bootstrap = 60)
  pe <- .sem_effect_boot_parameters(fit, 0.95, "perc")
  columns <- c("Effect", "H", "B", "SE", "Beta", "CI_95", "CI_sig")
  calls <- list(
    DE_effect = list(effect = ":="),
    sem_effect = list(effect = ":="),
    sem_effect_ci = list(), sem_effect_ind = list(),
    sem_effect_ie = list(), IE_effect = list(),
    TE_effect = list(), sem_effect_te = list(),
    sem_effect_diff = list(), Diff_effect = list()
  )
  for (name in names(calls)) {
    out <- do.call(get(name), c(list(model_sem = fit, boot = TRUE), calls[[name]]))
    expect_identical(names(out), columns, info = name)
    expect_true(nrow(out) > 0L, info = name)
    expected <- pe[match(out$Effect, pe$lhs), ]
    expect_equal(out$B, round(expected$est, 3), info = name)
    expect_equal(out$SE, round(expected$se, 3), info = name)
    expect_equal(out$Beta, round(expected$std.all, 3), info = name)
    expect_equal(out$H, expected$rhs, info = name)
    expect_equal(out$CI_sig, ifelse(expected$ci.lower > 0 | expected$ci.upper < 0,
                                  "*", ""), info = name)
  }
  paths <- sem_effect(fit, effect = "~", effect2 = ":=", boot = TRUE)
  expect_equal(paths$H[1:3], pe$label[pe$op == "~"])
  expect_equal(paths$Effect[1:3], paste0(pe$rhs[pe$op == "~"], " -> ", pe$lhs[pe$op == "~"]))
  expect_equal(nrow(paths), 7L)
  expect_equal(nrow(sem_effect_ie(fit, "absent", "^m$", boot = TRUE)), 0L)
  expect_equal(nrow(sem_effect(fit, effect = "absent", boot = TRUE)), 0L)
  expect_identical(names(sem_effect_ie(fit, boot = TRUE, ci = FALSE, label = FALSE)), columns)
  expect_equal(sem_effect_ie(fit, boot = TRUE, unite = TRUE)$B,
               paste0(sem_effect_ie(fit, boot = TRUE)$B,
                      sem_effect_ie(fit, boot = TRUE)$CI_sig))
  custom <- sem_effect_ie(fit, boot = TRUE, level = 0.9, boot.ci.type = "basic", digits = 5)
  expected <- .sem_effect_boot_parameters(fit, 0.9, "basic")
  expected <- expected[expected$lhs == "IE" & expected$op == ":=", ]
  expect_equal(custom$CI_95, sprintf("[%s, %s]", round(expected$ci.lower, 5),
                                round(expected$ci.upper, 5)))
  expect_error(sem_effect_ie(fit, boot = TRUE, level = 1), "level")
  # The regular CI mode follows the same rule, including the default IE call.
  for (name in setdiff(names(calls), "DE_effect")) {
    args <- c(list(model_sem = fit, ci = TRUE), calls[[name]])
    out <- do.call(get(name), args)
    expect_true(all(c("CI_95", "CI_sig") %in% names(out)), info = name)
    expect_false(any(c("ci.lower", "ci.upper", "sig", "CI_95p") %in% names(out)), info = name)
    expect_type(out$z, "double")
    expect_false(any(grepl("*", as.character(out$z), fixed = TRUE)), info = name)
    if (name %in% c("sem_effect_ie", "IE_effect")) {
      expected_ie <- pe[pe$lhs == "IE" & pe$op == ":=", ]
      expect_equal(out$CI_sig, ifelse(expected_ie$ci.lower > 0 | expected_ie$ci.upper < 0, "*", ""))
    }
  }
  mixed <- sem_effect(fit, effect = "~", effect2 = ":=", ci = TRUE)
  expect_equal(nrow(mixed), 7L)
  expect_equal(mixed$H[1:3], pe$label[pe$op == "~"])
  expect_equal(mixed$CI_sig, paths$CI_sig)
  combined <- sem_effect(fit, ci = TRUE, unite = TRUE)
  expect_identical(combined$z, sprintf("%s%s", round(pe$z[pe$op == "~"], 3),
                                    mixed$CI_sig[1:3]))
  empty <- sem_effect_ie(fit, "absent", "^m$", ci = TRUE)
  expect_equal(nrow(empty), 0L)
  expect_type(empty$CI_sig, "character")
  expect_identical(names(sem_effect_ie(fit)), c("Path", "est", "std", "z", "CI_95", "CI_sig"))
  plain <- lavaan::sem(model, data = dat)
  expect_error(sem_effect_ie(plain, boot = TRUE), 'se="bootstrap"', fixed = TRUE)
})
