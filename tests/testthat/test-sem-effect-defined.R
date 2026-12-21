test_that("SEM contrasts and totals support bootstrap CIs and Markdown output", {
  skip_if_not_installed("lavaan")
  set.seed(20261220)
  n <- 180
  dat <- data.frame(PCC = rnorm(n))
  dat$CPE <- 0.6 * dat$PCC + rnorm(n)
  dat$PEX <- 0.3 * dat$PCC + 0.4 * dat$CPE + rnorm(n)
  dat$CSEC <- 0.2 * dat$PCC + 0.3 * dat$CPE + 0.5 * dat$PEX + rnorm(n)
  model <- '
    CPE ~ H1*PCC
    PEX ~ H2*PCC + H4*CPE
    CSEC ~ H3*PCC + H5*CPE + H6*PEX
    gap01_h1_h2 := H1-H2
    gap02_h1_h3 := H1-H3
    gap03_h2_h3 := H2-H3
    gap04_h5_h6 := H5-H6
    gap05_h5_h3 := H5-H3
    gap06_h3_h6 := H3-H6
    gap07_i1_i2 := H1*H5-H2*H6
    gap08_i1_i3 := H1*H5-H1*H4*H6
    gap09_i2_i3 := H2*H6-H1*H4*H6
    gap10_d_i1 := H3-H1*H5
    gap11_d_i2 := H3-H2*H6
    gap12_d_i3 := H3-H1*H4*H6
    gap13_d_ti := H3-(H1*H5+H2*H6+H1*H4*H6)
    total_indirect := H1*H5+H2*H6+H1*H4*H6
    total_effect := H3+H1*H5+H2*H6+H1*H4*H6
    total_pc_pe := H2+H1*H4
    total_cp_cs := H5+H4*H6
    te := H3+H1*H5+H2*H6+H1*H4*H6
    Diff := H1-H2
  '
  fit <- lavaan::sem(model, data = dat, se = "bootstrap", bootstrap = 40)
  pe <- lavaan::parameterEstimates(fit, standardized = TRUE)

  for (ci in c(TRUE, FALSE)) {
    for (label in c(TRUE, FALSE)) {
      gaps <- sem_effect_diff(fit, effect1 = "gap", effect2 = "gap",
                              ci = ci, label = label)
      totals <- sem_effect_te(fit, effect1 = "total", effect2 = "total",
                              ci = ci, label = label)
      expected_gap <- pe[pe$op == ":=" & grepl("gap", pe$lhs), ]
      expected_total <- pe[pe$op == ":=" & grepl("total", pe$lhs), ]
      expect_equal(nrow(gaps), 13L)
      expect_equal(nrow(totals), 4L)
      expect_equal(gaps[[1]], expected_gap$lhs)
      expect_equal(totals[[1]], expected_total$lhs)
      expect_equal(gaps$est, if (ci) round(expected_gap$est, 3) else expected_gap$est)
      expect_equal(totals$est, expected_total$est)
      expect_equal("CI_95" %in% names(gaps), ci)
      expect_false(any(c("ci.lower", "ci.upper") %in% names(totals)))
      expect_equal("CI_sig" %in% names(totals), ci)
      expect_equal("Path" %in% names(totals), label)
      expect_equal(ncol(gaps), 7L + label)
      if (ci) {
        expect_equal(totals$CI_sig, ifelse(expected_total$ci.lower > 0 | expected_total$ci.upper < 0, "*", ""))
        expect_equal(gaps$CI_sig, ifelse(expected_gap$ci.lower > 0 | expected_gap$ci.upper < 0, "*", ""))
        expect_type(gaps$z, "double")
        expect_equal(gaps$CI_95, paste0("[", round(expected_gap$ci.lower, 3),
                                        ", ", round(expected_gap$ci.upper, 3), "]"))
      }
    }
  }
  expect_equal(nrow(sem_effect_te(fit)), 1L)
  expect_equal(nrow(sem_effect_diff(fit)), 1L)
  expect_equal(nrow(sem_effect_diff(fit, "absent", "^CPE$")), 0L)
  expect_equal(nrow(sem_effect_te(fit, "absent", "^CPE$")), 0L)
  expect_equal(TE_effect(fit, "total", "total", ci = TRUE),
               sem_effect_te(fit, "total", "total", ci = TRUE))
  expect_equal(Diff_effect(fit, "gap", "gap", ci = TRUE),
               sem_effect_diff(fit, "gap", "gap", ci = TRUE))

  skip_if_not_installed("kableExtra")
  html <- fit %>% sem_effect_te("total", "total", ci = TRUE) %>% md()
  expect_match(as.character(html), "total_effect", fixed = TRUE)
  expect_match(as.character(html), "CI_95", fixed = TRUE)
  html_gap <- fit %>% sem_effect_diff("gap", "gap", ci = TRUE) %>% md()
  expect_match(as.character(html_gap), "gap13_d_ti", fixed = TRUE)
})
