#' Independent and Paired Samples t-Test Table
#'
#' Performs independent samples or paired samples t-tests
#' for one dependent variable and multiple grouping variables.
#' The function returns a formatted statistical table containing
#' group means, degrees of freedom, t-statistics, and p-values.
#'
#' @param data A data.frame or tibble containing analysis data.
#' @param dv_var Character. Name of the numeric dependent variable.
#' @param iv_vars Character vector. Names of grouping variables.
#'   Each grouping variable must have exactly two observed levels.
#' @param grp_mean Logical. If TRUE, returns one row per group.
#'   If FALSE, returns one row per t-test with Mean1 and Mean2.
#' @param unite_t Logical. If TRUE, combines the t-statistic
#'   with significance symbols.
#' @param unite_p Logical. If TRUE, combines the p-value
#'   with significance symbols.
#' @param digits Integer. Number of decimal places.
#' @param var.equal Logical. If TRUE, performs Student's independent
#'   samples t-test. If FALSE, performs Welch's t-test.
#'   Ignored when paired = TRUE.
#' @param paired Logical. If TRUE, performs a paired samples t-test.
#' @param sig Logical. If TRUE, includes significance symbols.
#' @param id_var Character or NULL. Subject identifier used to match
#'   observations for paired samples t-tests. If NULL, observations
#'   are paired according to their within-group row order.
#' @param group_levels Character vector of length two or NULL.
#'   Specifies the comparison order. The t-statistic is calculated
#'   using the first group minus the second group.
#'   When multiple grouping variables are supplied, the specified
#'   levels must exist in every grouping variable.
#' @param conf.level Numeric. Confidence level for the test.
#' @param alternative Character. Alternative hypothesis:
#'   "two.sided", "less", or "greater".
#' @param mu Numeric. Hypothesized difference between group means.
#'
#' @details
#' Group means are calculated directly from observations included
#' in each t-test rather than extracted from broom::tidy().
#'
#' For paired samples t-tests, subject identifiers are used to
#' match repeated observations when id_var is supplied.
#' Incomplete pairs are excluded from both the hypothesis test
#' and descriptive statistics.
#'
#' If id_var is NULL, paired observations are matched according
#' to their row order within each group. Users are responsible
#' for ensuring that this order is correct.
#'
#' Duplicate subject-condition combinations are not permitted
#' when id_var is supplied.
#'
#' Significance symbols are calculated using unrounded p-values:
#' p < .001 (***), p < .01 (**), and p < .05 (*).
#'
#' @return A tibble containing grouping variables, group means,
#'   degrees of freedom, t-statistics, and p-values.
#'   When grp_mean = TRUE, the output contains two rows per test.
#'   When grp_mean = FALSE, the output contains one row per test.
#'   The t-statistic or p-value is converted to character when
#'   unite_t or unite_p is TRUE, respectively.
#'
#' @references
#' Student. (1908). The probable error of a mean.
#' Biometrika, 6(1), 1-25.
#' doi:10.1093/biomet/6.1.1
#'
#' Welch, B. L. (1947). The generalization of Student's problem
#' when several different population variances are involved.
#' Biometrika, 34(1-2), 28-35.
#' doi:10.1093/biomet/34.1-2.28
#'
#' @seealso [stats::t.test()]
#'
#' @export
#'
#' @examples
#' # Example 1: Independent samples t-test
#' ttest_df(
#'   data = mtcars,
#'   dv_var = "mpg",
#'   iv_vars = "am"
#' )
#'
#' # Example 2: Multiple grouping variables
#' ttest_df(
#'   data = mtcars,
#'   dv_var = "mpg",
#'   iv_vars = c("am", "vs")
#' )
#'
#' # Example 3: Welch's t-test
#' ttest_df(
#'   data = mtcars,
#'   dv_var = "mpg",
#'   iv_vars = "am",
#'   var.equal = FALSE
#' )
#'
#' # Example 4: Significance symbols
#' ttest_df(
#'   data = mtcars,
#'   dv_var = "mpg",
#'   iv_vars = "am",
#'   sig = TRUE
#' )
#'
#' # Example 5: Combine t-statistics and significance
#' ttest_df(
#'   data = mtcars,
#'   dv_var = "mpg",
#'   iv_vars = c("am", "vs"),
#'   unite_t = TRUE
#' )
#'
#' # Example 6: Combine p-values and significance
#' ttest_df(
#'   data = mtcars,
#'   dv_var = "mpg",
#'   iv_vars = "am",
#'   unite_p = TRUE
#' )
#'
#' # Example 7: One row per test
#' ttest_df(
#'   data = mtcars,
#'   dv_var = "mpg",
#'   iv_vars = c("am", "vs"),
#'   grp_mean = FALSE
#' )
#'
#' # Example 8: Create paired samples data
#' paired_data <- data.frame(
#'   id = rep(LETTERS[1:8], times = 2),
#'   trt = rep(c("1", "2"), each = 8),
#'   response = c(
#'     1, 2, 2, 3, 4, 3, 3, 4,
#'     3, 4, 4, 3, 4, 4, 4, 4
#'   )
#' )
#'
#' ttest_df(
#'   data = paired_data,
#'   dv_var = "response",
#'   iv_vars = "trt",
#'   paired = TRUE,
#'   id_var = "id"
#' )
#'
#' # Example 9: Reverse the comparison order
#' ttest_df(
#'   data = paired_data,
#'   dv_var = "response",
#'   iv_vars = "trt",
#'   paired = TRUE,
#'   id_var = "id",
#'   group_levels = c("2", "1"),
#'   grp_mean = FALSE,
#'   sig = TRUE
#' )
#'
#' # Example 10: Paired t-test with missing values
#' paired_data$response[1] <- NA
#'
#' ttest_df(
#'   data = paired_data,
#'   dv_var = "response",
#'   iv_vars = "trt",
#'   paired = TRUE,
#'   id_var = "id"
#' )
#'
#' # Example 11: CIPP evaluation data
#' \dontrun{
#' ttest_df(
#'   data = ojm2024_long3[
#'     ojm2024_long3$cipp == "context", ],
#'   dv_var = "response",
#'   iv_vars = "trt",
#'   paired = TRUE,
#'   id_var = "참가자",
#'   sig = TRUE
#' )
#' }
ttest_df <- function(
    data,
    dv_var = NULL,
    iv_vars = NULL,
    grp_mean = TRUE,
    unite_t = FALSE,
    unite_p = FALSE,
    digits = 2,
    var.equal = TRUE,
    paired = FALSE,
    sig = FALSE,
    id_var = NULL,
    group_levels = NULL,
    conf.level = 0.95,
    alternative = "two.sided",
    mu = 0
) {

  # ==============================================
  # 1. 입력 데이터 및 매개변수 검증
  # ==============================================

  if (!is.data.frame(data)) {
    stop("data must be a data.frame or tibble.")
  }

  if (!is.character(dv_var) ||
      length(dv_var) != 1L ||
      is.na(dv_var) ||
      !nzchar(dv_var)) {
    stop("Please specify one dependent variable.")
  }

  if (!is.character(iv_vars) ||
      length(iv_vars) == 0L ||
      anyNA(iv_vars) ||
      any(!nzchar(iv_vars))) {
    stop("Please specify at least one grouping variable.")
  }

  if (!is.null(id_var)) {
    if (!is.character(id_var) ||
        length(id_var) != 1L ||
        is.na(id_var) ||
        !nzchar(id_var)) {
      stop("id_var must be a single variable name.")
    }
  }

  if (dv_var %in% iv_vars) {
    stop("The dependent and grouping variables must differ.")
  }

  if (anyDuplicated(iv_vars)) {
    stop("iv_vars contains duplicate variable names.")
  }

  if (!is.null(id_var) &&
      id_var %in% c(dv_var, iv_vars)) {
    stop("id_var must differ from the analysis variables.")
  }

  required_vars <- unique(
    c(dv_var, iv_vars, id_var)
  )

  missing_vars <- setdiff(
    required_vars,
    names(data)
  )

  if (length(missing_vars) > 0L) {
    stop(
      "Variables not found: ",
      paste(missing_vars, collapse = ", ")
    )
  }

  if (!is.numeric(data[[dv_var]])) {
    stop("The dependent variable must be numeric.")
  }

  # 논리형 매개변수 검사
  logical_args <- list(
    grp_mean = grp_mean,
    unite_t = unite_t,
    unite_p = unite_p,
    var.equal = var.equal,
    paired = paired,
    sig = sig
  )

  for (arg in names(logical_args)) {

    value <- logical_args[[arg]]

    if (!is.logical(value) ||
        length(value) != 1L ||
        is.na(value)) {
      stop(arg, " must be TRUE or FALSE.")
    }
  }

  if (!is.numeric(digits) ||
      length(digits) != 1L ||
      !is.finite(digits) ||
      digits < 0 ||
      digits != floor(digits)) {
    stop("digits must be a non-negative integer.")
  }

  if (!is.numeric(conf.level) ||
      length(conf.level) != 1L ||
      !is.finite(conf.level) ||
      conf.level <= 0 ||
      conf.level >= 1) {
    stop("conf.level must be between 0 and 1.")
  }

  if (!is.numeric(mu) ||
      length(mu) != 1L ||
      !is.finite(mu)) {
    stop("mu must be a finite numeric value.")
  }

  alternative <- match.arg(
    alternative,
    c("two.sided", "less", "greater")
  )

  # 지정된 집단 수준 검사
  if (!is.null(group_levels)) {

    group_levels <- as.character(group_levels)

    if (length(group_levels) != 2L ||
        anyNA(group_levels) ||
        anyDuplicated(group_levels)) {
      stop("group_levels must contain two distinct levels.")
    }
  }

  # ==============================================
  # 2. 분석 옵션 안내
  # ==============================================

  if (paired && is.null(id_var)) {
    warning(
      "id_var was not supplied. Paired observations ",
      "will be matched according to their within-group ",
      "row order. Verify subject alignment.",
      call. = FALSE
    )
  }

  cat("\nt.test_df Result\n\n")

  # 결과 저장 리스트
  result_list <- vector(
    mode = "list",
    length = length(iv_vars)
  )

  # ==============================================
  # 3. 각 독립변수별 t 검정
  # ==============================================

  for (i in seq_along(iv_vars)) {

    iv <- iv_vars[i]

    # 분석에 필요한 변수 추출
    dat <- data.frame(
      response = data[[dv_var]],
      group = data[[iv]],
      stringsAsFactors = FALSE
    )

    # 대응표본 식별변수 추가
    if (paired && !is.null(id_var)) {
      dat$id <- data[[id_var]]
    }

    # 집단변수의 결측값 제거
    dat <- dat[
      !is.na(dat$group),
      ,
      drop = FALSE
    ]

    # --------------------------------------------
    # 3-1. 집단변수 factor 변환 및 수준 확인
    # --------------------------------------------

    if (is.factor(dat$group)) {

      dat$group <- droplevels(dat$group)

    } else {

      dat$group <- factor(dat$group)
    }

    observed_levels <- levels(dat$group)

    if (length(observed_levels) != 2L) {
      stop(
        sprintf(
          paste0(
            "Variable '%s' must have exactly two ",
            "observed levels. Found %d: %s"
          ),
          iv,
          length(observed_levels),
          paste(observed_levels, collapse = ", ")
        ),
        call. = FALSE
      )
    }

    # 사용자가 지정한 비교 순서 적용
    if (!is.null(group_levels)) {

      if (!setequal(
        group_levels,
        observed_levels
      )) {
        stop(
          "group_levels does not match levels of '",
          iv, "'."
        )
      }

      dat$group <- factor(
        dat$group,
        levels = group_levels
      )
    }

    lev <- levels(dat$group)

    # --------------------------------------------
    # 3-2. 두 집단의 데이터 분리
    # --------------------------------------------

    group1 <- dat[
      dat$group == lev[1],
      ,
      drop = FALSE
    ]

    group2 <- dat[
      dat$group == lev[2],
      ,
      drop = FALSE
    ]

    # ============================================
    # 4. 대응표본 t 검정 데이터 구성
    # ============================================

    if (paired) {

      if (!is.null(id_var)) {

        # 참가자 식별변수의 결측값 검사
        if (anyNA(group1$id) ||
            anyNA(group2$id)) {
          stop(
            "Missing subject identifiers in '",
            iv, "'."
          )
        }

        # 동일 참가자의 중복 측정 검사
        if (anyDuplicated(group1$id) ||
            anyDuplicated(group2$id)) {
          stop(
            "Duplicate subject-condition observations ",
            "detected for '", iv, "'. ",
            "Filter by domain or aggregate first."
          )
        }

        # 각 시기에 존재하는 참가자 확인
        common_id <- intersect(
          group1$id,
          group2$id
        )

        # 참가자 ID를 기준으로 정확하게 대응
        x <- group1$response[
          match(common_id, group1$id)
        ]

        y <- group2$response[
          match(common_id, group2$id)
        ]

        if (!setequal(group1$id, group2$id)) {
          warning(
            "Unmatched subjects excluded for '",
            iv, "'.",
            call. = FALSE
          )
        }

      } else {

        # ID가 없는 경우 집단 내 행 순서로 대응
        x <- group1$response
        y <- group2$response

        if (length(x) != length(y)) {
          stop(
            "Paired samples must have equal lengths ",
            "when id_var is NULL. Variable: ", iv
          )
        }
      }

      # 대응표본 중 하나라도 결측이면 쌍 전체 제외
      complete_pair <- is.finite(x) & is.finite(y)

      x <- x[complete_pair]
      y <- y[complete_pair]

      # 최소 대응표본 수 확인
      if (length(x) < 2L) {
        stop(
          "At least two complete pairs are required: ",
          iv
        )
      }

      # 대응표본 t 검정
      test_result <- stats::t.test(
        x = x,
        y = y,
        paired = TRUE,
        alternative = alternative,
        mu = mu,
        conf.level = conf.level
      )

      # ============================================
      # 5. 독립표본 t 검정
      # ============================================

    } else {

      x <- group1$response
      y <- group2$response

      # 독립표본은 집단별로 결측값 제거
      x <- x[is.finite(x)]
      y <- y[is.finite(y)]

      if (length(x) < 2L ||
          length(y) < 2L) {
        stop(
          "At least two observations per group ",
          "are required: ", iv
        )
      }

      # Student 또는 Welch t 검정
      test_result <- stats::t.test(
        x = x,
        y = y,
        paired = FALSE,
        var.equal = var.equal,
        alternative = alternative,
        mu = mu,
        conf.level = conf.level
      )
    }

    # ============================================
    # 6. 기술통계 및 t 검정 결과 추출
    # ============================================

    # broom::tidy()의 estimate1, estimate2에
    # 의존하지 않고 실제 분석자료에서 평균 계산
    Mean1 <- mean(x)
    Mean2 <- mean(y)

    t_value <- unname(test_result$statistic)
    df <- unname(test_result$parameter)
    p_value <- test_result$p.value

    # ============================================
    # 7. 출력 형태 설정
    # ============================================

    if (grp_mean) {

      # 기존 방식: 집단별 평균을 행으로 표시
      result <- data.frame(
        iv = rep(iv, 2),
        dv = rep(dv_var, 2),
        level = lev,
        Mean = c(Mean1, Mean2),
        df = rep(df, 2),
        t_value = rep(t_value, 2),
        p_value = rep(p_value, 2),
        stringsAsFactors = FALSE
      )

    } else {

      # 기존 방식: 한 행에 두 집단 평균 표시
      result <- data.frame(
        iv = iv,
        dv = dv_var,
        levels = paste(lev, collapse = ", "),
        Mean1 = Mean1,
        Mean2 = Mean2,
        df = df,
        t_value = t_value,
        p_value = p_value,
        stringsAsFactors = FALSE
      )
    }

    result_list[[i]] <- result
  }

  # ==============================================
  # 8. 각 독립변수의 분석결과 결합
  # ==============================================

  result_df <- do.call(
    rbind,
    result_list
  )

  rownames(result_df) <- NULL

  # ==============================================
  # 9. 유의수준 표시
  # 반올림 이전의 실제 p값으로 판단
  # ==============================================

  sig_mark <- ifelse(
    result_df$p_value < 0.001, "***",
    ifelse(
      result_df$p_value < 0.01, "**",
      ifelse(
        result_df$p_value < 0.05, "*", ""
      )
    )
  )

  # ==============================================
  # 10. 소수점 처리
  # p값은 분석의 정확성을 위해 반올림하지 않음
  # ==============================================

  numeric_cols <- names(result_df)[
    vapply(
      result_df,
      is.numeric,
      logical(1)
    )
  ]

  round_cols <- setdiff(
    numeric_cols,
    "p_value"
  )

  result_df[round_cols] <- lapply(
    result_df[round_cols],
    round,
    digits = digits
  )

  # ==============================================
  # 11. t값 또는 p값과 유의수준 결합
  # ==============================================

  if (unite_t) {

    result_df$t_value <- paste0(
      formatC(
        result_df$t_value,
        format = "f",
        digits = digits
      ),
      sig_mark
    )
  }

  if (unite_p) {

    result_df$p_value <- ifelse(
      result_df$p_value < 0.001,
      paste0("< .001", sig_mark),
      paste0(
        formatC(
          result_df$p_value,
          format = "f",
          digits = max(3L, digits)
        ),
        sig_mark
      )
    )
  }

  # 별도의 유의수준 열 추가
  if (sig) {
    result_df$sig <- sig_mark
  }

  # ==============================================
  # 12. 최종 결과 반환
  # ==============================================

  return(
    tibble::as_tibble(result_df)
  )
}
