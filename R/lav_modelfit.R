
#' Extract and Compare lavaan Model Fit Indices
#'
#' @description
#' Extracts and compares global model fit indices from one or more
#' fitted lavaan models. Supports CFA, SEM, multiple-group CFA,
#' and measurement invariance analysis.
#'
#' Unlike lavaanExtra::nice_fit(), this function directly extracts
#' fit indices using lavaan::fitMeasures(), ensuring a consistent
#' output structure even when some fit indices are unavailable.
#'
#' @param ... One or more fitted lavaan objects or a list of
#'   fitted lavaan objects. Named arguments are recommended
#'   when comparing multiple models.
#' @param nice_table Logical. If TRUE, returns a formatted
#'   HTML table using knitr::kable(). Default is FALSE.
#' @param fit_type Character. Type of fit indices to extract:
#'   \describe{
#'     \item{"standard"}{Conventional fit indices.}
#'     \item{"scaled"}{Scaled fit indices.}
#'     \item{"robust"}{Robust CFI, TLI, and RMSEA with scaled
#'       chi-square statistics.}
#'     \item{"auto"}{Selects a common fit-index type across models,
#'       preferring robust, then scaled, then standard.}
#'   }
#' @param digits Integer. Number of decimal places used for
#'   formatted confidence intervals and HTML output.
#'   Default is 3.
#' @param ci Logical. If TRUE, combines RMSEA and its confidence
#'   interval into a single character column. Default is TRUE.
#' @param ci_level Numeric. Confidence level for RMSEA.
#'   Default is 0.90.
#' @param delta Logical. If TRUE, calculates differences in
#'   fit indices between consecutive models in the input order.
#'   Default is FALSE.
#' @param warn Logical. If TRUE, issues warnings for
#'   non-converged models and unavailable fit indices.
#'   Default is TRUE.
#'
#' @details
#' The function extracts the following fit indices:
#' chi-square, degrees of freedom, p-value, chi-square/df,
#' CFI, TLI, SRMR, RMSEA, and RMSEA confidence intervals.
#'
#' Unavailable fit indices are returned as NA rather than
#' generating column-selection errors.
#'
#' When delta = TRUE, changes are calculated as the current
#' model minus the immediately preceding model.
#'
#' SRMR is extracted without a scaled or robust suffix.
#' Robust and scaled fit indices are not interchangeable.
#'
#' @return
#' A tibble containing model fit indices.
#' If nice_table = TRUE, returns a knitr HTML table.
#'
#' @references
#' Rosseel, Y. (2012).
#' lavaan: An R package for structural equation modeling.
#' Journal of Statistical Software, 48(2), 1-36.
#' doi:10.18637/jss.v048.i02
#'
#' Chen, F. F. (2007).
#' Sensitivity of goodness of fit indexes to lack of
#' measurement invariance.
#' Structural Equation Modeling, 14(3), 464-504.
#' doi:10.1080/10705510701301834
#'
#' @seealso
#' \code{\link[lavaan]{fitMeasures}},
#' \code{\link[lavaan]{lavInspect}},
#' \code{\link[lavaan]{lavTestLRT}}
#'
#' @export
#'
#' @examples
#' model <- '
#'   visual  =~ x1 + x2 + x3
#'   textual =~ x4 + x5 + x6
#'   speed   =~ x7 + x8 + x9
#' '
#'
#' dat <- lavaan::HolzingerSwineford1939
#'
#' # Example 1: Single CFA model
#' fit <- lavaan::cfa(model, data = dat)
#' lav_modelfit(fit)
#'
#' # Example 2: Numeric RMSEA and confidence limits
#' lav_modelfit(fit, ci = FALSE)
#'
#' # Example 3: HTML table
#' lav_modelfit(fit, nice_table = TRUE)
#'
#' # Example 4: Multiple-group CFA
#' fit_config <- lavaan::cfa(
#'   model, data = dat, group = "school"
#' )
#'
#' fit_metric <- lavaan::cfa(
#'   model, data = dat, group = "school",
#'   group.equal = "loadings"
#' )
#'
#' fit_scalar <- lavaan::cfa(
#'   model, data = dat, group = "school",
#'   group.equal = c("loadings", "intercepts")
#' )
#'
#' fit_strict <- lavaan::cfa(
#'   model, data = dat, group = "school",
#'   group.equal = c("loadings", "intercepts", "residuals")
#' )
#'
#' # Example 5: Measurement invariance comparison
#' lav_modelfit(
#'   Configural = fit_config,
#'   Metric = fit_metric,
#'   Scalar = fit_scalar,
#'   Strict = fit_strict,
#'   delta = TRUE
#' )
#'
#' # Example 6: Input as a named list
#' models <- list(
#'   Configural = fit_config,
#'   Metric = fit_metric,
#'   Scalar = fit_scalar
#' )
#'
#' lav_modelfit(models, delta = TRUE)
#'
#' # Example 7: Robust estimation
#' fit_mlr <- lavaan::cfa(
#'   model, data = dat, estimator = "MLR"
#' )
#'
#' lav_modelfit(fit_mlr, fit_type = "robust")
#'
#' # Example 8: Automatic fit-index selection
#' lav_modelfit(fit_mlr, fit_type = "auto")
#'
#' # Example 9: 95% RMSEA confidence interval
#' lav_modelfit(fit, ci_level = 0.95)
lav_modelfit <- function(
    ...,
    nice_table = FALSE,
    fit_type = c("auto", "standard", "scaled", "robust"),
    digits = 3,
    ci = TRUE,
    ci_level = 0.90,
    delta = FALSE,
    warn = TRUE
) {

  # ==================================================
  # 1. 입력값 확인
  # ==================================================

  fit_type <- match.arg(fit_type)

  models <- list(...)

  if (length(models) == 1L &&
      is.list(models[[1]]) &&
      !inherits(models[[1]], "lavaan")) {
    models <- models[[1]]
  }

  if (length(models) == 0L) {
    stop("At least one fitted lavaan model is required.")
  }

  if (!all(vapply(
    models, inherits, logical(1), what = "lavaan"
  ))) {
    stop("All input models must be lavaan objects.")
  }

  if (!is.numeric(ci_level) ||
      length(ci_level) != 1L ||
      !is.finite(ci_level) ||
      ci_level <= 0 || ci_level >= 1) {
    stop("ci_level must be between 0 and 1.")
  }

  if (!is.numeric(digits) ||
      length(digits) != 1L ||
      !is.finite(digits) ||
      digits < 0 || digits != floor(digits)) {
    stop("digits must be a non-negative integer.")
  }

  # ==================================================
  # 2. 모형 이름 자동 설정
  # ==================================================

  model_names <- names(models)

  if (is.null(model_names)) {
    model_names <- rep("", length(models))
  }

  empty_names <- is.na(model_names) | model_names == ""

  model_names[empty_names] <- paste0(
    "Model", which(empty_names)
  )

  model_names <- make.unique(model_names)

  names(models) <- model_names

  # ==================================================
  # 3. 적합도 지표 안전 추출 함수
  # ==================================================

  get_value <- function(x, name) {

    if (!name %in% names(x)) {
      return(NA_real_)
    }

    value <- as.numeric(x[name])

    if (length(value) != 1L || !is.finite(value)) {
      return(NA_real_)
    }

    value
  }

  # ==================================================
  # 4. 각 모형의 적합도 지표 추출
  # ==================================================

  fit_list <- lapply(seq_along(models), function(i) {

    fit <- models[[i]]

    # 모형 수렴 여부 확인
    converged <- isTRUE(
      lavaan::lavInspect(fit, "converged")
    )

    if (!converged) {

      if (warn) {
        warning(
          model_names[i],
          ": Model did not converge.",
          call. = FALSE
        )
      }

      return(numeric(0))
    }

    # 부적절한 해 여부 확인
    if (warn &&
        !isTRUE(lavaan::lavInspect(fit, "post.check"))) {
      warning(
        model_names[i],
        ": Model may contain an improper solution.",
        call. = FALSE
      )
    }

    # lavaan에서 적합도 지표 직접 추출
    tryCatch(
      lavaan::fitMeasures(
        fit,
        fit.measures = "all",
        fm.args = list(
          rmsea.ci.level = ci_level,
          robust = TRUE
        )
      ),
      error = function(e) {

        if (warn) {
          warning(
            model_names[i], ": ",
            conditionMessage(e),
            call. = FALSE
          )
        }

        numeric(0)
      }
    )
  })

  names(fit_list) <- model_names

  # ==================================================
  # 5. 적합도 지표 유형별 이름 설정
  # ==================================================

  fit_keys <- list(

    standard = c(
      chisq = "chisq",
      df = "df",
      pvalue = "pvalue",
      CFI = "cfi",
      TLI = "tli",
      RMSEA = "rmsea",
      lower = "rmsea.ci.lower",
      upper = "rmsea.ci.upper"
    ),

    scaled = c(
      chisq = "chisq.scaled",
      df = "df.scaled",
      pvalue = "pvalue.scaled",
      CFI = "cfi.scaled",
      TLI = "tli.scaled",
      RMSEA = "rmsea.scaled",
      lower = "rmsea.ci.lower.scaled",
      upper = "rmsea.ci.upper.scaled"
    ),

    robust = c(
      chisq = "chisq.scaled",
      df = "df.scaled",
      pvalue = "pvalue.scaled",
      CFI = "cfi.robust",
      TLI = "tli.robust",
      RMSEA = "rmsea.robust",
      lower = "rmsea.ci.lower.robust",
      upper = "rmsea.ci.upper.robust"
    )
  )

  # ==================================================
  # 6. 공통 적합도 지표 유형 자동 결정
  # ==================================================

  if (fit_type == "auto") {

    valid_fits <- Filter(
      function(x) length(x) > 0L,
      fit_list
    )

    has_type <- function(type) {

      keys <- fit_keys[[type]][
        c("chisq", "df", "CFI", "TLI", "RMSEA")
      ]

      length(valid_fits) > 0L &&
        all(vapply(valid_fits, function(x) {

          values <- vapply(
            keys,
            function(k) get_value(x, k),
            numeric(1)
          )

          all(is.finite(values))

        }, logical(1)))
    }

    fit_type <- if (has_type("robust")) {
      "robust"
    } else if (has_type("scaled")) {
      "scaled"
    } else {
      "standard"
    }

    if (warn && fit_type == "standard" &&
        any(vapply(
          valid_fits,
          function(x) "chisq.scaled" %in% names(x),
          logical(1)
        ))) {

      warning(
        "A common robust/scaled solution was unavailable. ",
        "Standard fit indices are used for all models.",
        call. = FALSE
      )
    }
  }

  keys <- fit_keys[[fit_type]]

  # ==================================================
  # 7. 모형별 결과 데이터 생성
  # ==================================================

  result_list <- lapply(seq_along(fit_list), function(i) {

    fm <- fit_list[[i]]

    values <- vapply(
      keys,
      function(k) get_value(fm, k),
      numeric(1)
    )

    # SRMR은 별도로 추출
    srmr <- get_value(fm, "srmr")

    chisq <- values[["chisq"]]
    df <- values[["df"]]

    # 자유도가 0인 경우 chi-square/df 계산 방지
    chi2_df <- if (is.finite(df) && df > 0) {
      chisq / df
    } else {
      NA_real_
    }

    # 누락된 적합도 지표 확인
    if (warn && length(fm) > 0L) {

      missing_indices <- names(values)[is.na(values)]

      if (is.na(srmr)) {
        missing_indices <- c(missing_indices, "SRMR")
      }

      if (length(missing_indices) > 0L) {
        warning(
          model_names[i],
          ": Unavailable fit indices: ",
          paste(missing_indices, collapse = ", "),
          call. = FALSE
        )
      }
    }

    tibble::tibble(
      Model = model_names[i],
      chisq = chisq,
      df = df,
      pvalue = values[["pvalue"]],
      chi2.df = chi2_df,
      CFI = values[["CFI"]],
      TLI = values[["TLI"]],
      SRMR = srmr,
      RMSEA = values[["RMSEA"]],
      rmsea.ci.lower = values[["lower"]],
      rmsea.ci.upper = values[["upper"]]
    )
  })

  res <- dplyr::bind_rows(result_list)

  # ==================================================
  # 8. 측정동일성 검증용 변화량 계산
  # ==================================================

  if (delta) {

    if (nrow(res) < 2L && warn) {
      warning(
        "At least two models are needed for comparison.",
        call. = FALSE
      )
    }

    # 현재 모형 - 직전 모형
    res$delta_CFI <- c(NA_real_, diff(res$CFI))
    res$delta_TLI <- c(NA_real_, diff(res$TLI))
    res$delta_SRMR <- c(NA_real_, diff(res$SRMR))
    res$delta_RMSEA <- c(NA_real_, diff(res$RMSEA))
  }

  # ==================================================
  # 9. RMSEA와 신뢰구간 결합
  # ==================================================

  if (ci) {

    fmt <- function(x) {
      formatC(x, format = "f", digits = digits)
    }

    rmsea_text <- vapply(
      seq_len(nrow(res)),
      function(i) {

        est <- res$RMSEA[i]
        lower <- res$rmsea.ci.lower[i]
        upper <- res$rmsea.ci.upper[i]

        if (is.na(est)) {
          return(NA_character_)
        }

        if (is.na(lower) || is.na(upper)) {
          return(fmt(est))
        }

        paste0(
          fmt(est),
          " [", fmt(lower),
          ", ", fmt(upper), "]"
        )
      },
      character(1)
    )

    res$RMSEA <- rmsea_text

    # 결합한 신뢰구간 열 제거
    res$rmsea.ci.lower <- NULL
    res$rmsea.ci.upper <- NULL
  }

  # ==================================================
  # 10. 분석 정보 속성 저장
  # ==================================================

  attr(res, "fit_type") <- fit_type
  attr(res, "ci_level") <- ci_level

  # ==================================================
  # 11. 결과 출력
  # ==================================================

  if (nice_table) {

    return(
      knitr::kable(
        res,
        format = "html",
        digits = digits,
        row.names = FALSE,
        caption = paste0(
          "Model Fit Comparison (",
          fit_type,
          "; RMSEA ",
          ci_level * 100,
          "% CI)"
        )
      )
    )
  }

  return(res)
}
