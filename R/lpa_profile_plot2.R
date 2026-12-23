
#' Latent Profile Analysis Bar Plot Using Mclust
#'
#' Estimates a Gaussian mixture model using mclust and visualizes
#' the estimated profile means in raw and standardized scores.
#' Both scores are derived from the same fitted model to ensure
#' consistency of profile membership.
#'
#' @param data Numeric data.frame or matrix containing LPA indicators.
#' @param n_profiles Integer. Number of latent profiles.
#' @param model_name Character. Mclust covariance model, such as
#'   "EEE", "EEI", "VVV", or "VVI". NULL selects the best model by BIC.
#' @param view Character. "pair" or "each".
#' @param standardize Logical. If TRUE, estimate the model using
#'   standardized indicators. Default is FALSE.
#' @param na.rm Logical. If TRUE, remove incomplete observations.
#' @param plot Logical. If TRUE, display the plots.
#' @param base_size Numeric. Base font size.
#' @param ... Additional arguments passed to mclust::Mclust().
#'
#' @return A list containing:
#' \describe{
#'   \item{std}{Standardized profile means.}
#'   \item{est}{Raw profile means.}
#'   \item{graph}{Combined plot object.}
#'   \item{raw_plot}{Raw score ggplot object.}
#'   \item{std_plot}{Standardized score ggplot object.}
#'   \item{fit}{Fitted Mclust model.}
#'   \item{classification}{Profile membership.}
#'   \item{probability}{Posterior membership probabilities.}
#'   \item{profile_size}{Profile frequencies and proportions.}
#'   \item{row_index}{Indices of observations used in estimation.}
#' }
#'
#' @details
#' The model is estimated only once. Raw and standardized profile
#' means are obtained through linear transformation using the
#' overall sample means and standard deviations.
#'
#' @references
#' Scrucca, L., Fop, M., Murphy, T. B., & Raftery, A. E. (2016).
#' mclust 5: Clustering, classification and density estimation
#' using Gaussian finite mixture models.
#' The R Journal, 8(1), 289-317.
#' doi:10.32614/RJ-2016-021
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Example 1: Four profiles with VVV
#' lpa_profile_plot2(iris[, -5], 4, "VVV")
#'
#' # Example 2: Three profiles with EEE
#' lpa_profile_plot2(iris[, -5], 3, "EEE")
#'
#' # Example 3: Standardized indicators
#' lpa_profile_plot2(
#'   iris[, -5], 3, "VVV",
#'   standardize = TRUE
#' )
#'
#' # Example 4: Return individual plots
#' res <- lpa_profile_plot2(
#'   iris[, -5], 3, "VVV",
#'   view = "each", plot = FALSE
#' )
#' res$raw_plot
#' res$std_plot
#'
#' # Example 5: Extract profile means and sizes
#' res$std
#' res$est
#' res$profile_size
#'
#' # Example 6: Pipe operator
#' iris[, -5] |>
#'   lpa_profile_plot2(3, "EEE")
#' }

lpa_profile_plot2 <- function(
    data,
    n_profiles = 3,
    model_name = NULL,
    view = "pair",
    standardize = FALSE,
    na.rm = TRUE,
    plot = TRUE,
    base_size = 12,
    ...
) {

  # 1. 필수 패키지 설치 여부 확인 ---------------------

  pkgs <- c("mclust", "ggplot2", "tidyr", "gridExtra")

  for (pkg in pkgs) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop(
        sprintf(
          "Package '%s' is required. Run install.packages('%s').",
          pkg, pkg
        ),
        call. = FALSE
      )
    }
  }

  # 2. 입력값 검증 ------------------------------------

  view <- match.arg(view, c("pair", "each"))

  if (!is.data.frame(data) && !is.matrix(data)) {
    stop("data must be a data.frame or matrix.")
  }

  data <- as.data.frame(data)

  if (ncol(data) < 1L) {
    stop("No indicator variables were supplied.")
  }

  if (anyDuplicated(names(data))) {
    stop("Indicator names must be unique.")
  }

  if (!all(vapply(data, is.numeric, logical(1)))) {
    stop("All indicator variables must be numeric.")
  }

  if (!is.numeric(n_profiles) ||
      length(n_profiles) != 1L ||
      !is.finite(n_profiles) ||
      n_profiles < 1 ||
      n_profiles != floor(n_profiles)) {
    stop("n_profiles must be a positive integer.")
  }

  # 3. 결측값 및 무한값 처리 ---------------------------

  valid <- apply(
    as.matrix(data),
    1,
    function(x) all(is.finite(x))
  )

  if (any(!valid)) {

    if (!na.rm) {
      stop("Missing or infinite values were detected.")
    }

    warning(
      sum(!valid),
      " incomplete or non-finite observations removed.",
      call. = FALSE
    )
  }

  row_index <- which(valid)
  data <- data[valid, , drop = FALSE]

  if (nrow(data) <= n_profiles) {
    stop("Insufficient observations for the requested profiles.")
  }

  # 4. 전체 표본의 평균 및 표준편차 --------------------

  vars <- names(data)

  grand_mean <- colMeans(data)

  grand_sd <- vapply(
    data, stats::sd, numeric(1)
  )

  if (any(!is.finite(grand_sd) | grand_sd <= 0)) {
    stop("Constant or invalid indicator variables detected.")
  }

  # 5. 분석 데이터 설정 -------------------------------

  fit_data <- if (standardize) {
    scale(data)
  } else {
    as.matrix(data)
  }

  # 6. Mclust 모형 추정: 단 한 번만 실행 ---------------

  fit <- tryCatch(

    mclust::Mclust(
      data = fit_data,
      G = n_profiles,
      modelNames = model_name,
      verbose = FALSE,
      ...
    ),

    error = function(e) {
      stop(
        "Mclust estimation failed: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  # 7. 모형 추정 결과 확인 -----------------------------

  if (is.null(fit) ||
      is.null(fit$parameters$mean) ||
      is.null(fit$G) ||
      fit$G != n_profiles ||
      !is.finite(fit$loglik)) {

    stop(
      "The requested model could not be estimated. ",
      "Check sample size, covariance structure, ",
      "and the number of profiles.",
      call. = FALSE
    )
  }

  # 8. 잠재프로파일 추정 평균 추출 ---------------------

  mu <- matrix(
    fit$parameters$mean,
    nrow = ncol(data),
    ncol = fit$G
  )

  profile_names <- paste0(
    "profile", seq_len(fit$G)
  )

  rownames(mu) <- vars
  colnames(mu) <- profile_names

  # 9. 원점수 및 표준점수 변환 -------------------------
  # 동일한 모형의 평균을 변환하므로
  # 프로파일 번호와 분류 결과가 일치함

  if (standardize) {

    std_mu <- mu

    raw_mu <- sweep(
      std_mu, 1, grand_sd, "*"
    )

    raw_mu <- sweep(
      raw_mu, 1, grand_mean, "+"
    )

  } else {

    raw_mu <- mu

    std_mu <- sweep(
      raw_mu, 1, grand_mean, "-"
    )

    std_mu <- sweep(
      std_mu, 1, grand_sd, "/"
    )
  }

  # 10. 원점수 평균 테이블 -----------------------------

  raw_mean_data <- data.frame(
    factor = vars,
    raw_mu,
    check.names = FALSE,
    row.names = NULL
  )

  # 11. 표준점수 평균 테이블 ---------------------------

  mean_data <- data.frame(
    profile = profile_names,
    t(std_mu),
    check.names = FALSE,
    row.names = NULL
  )

  # 12. 그래프용 데이터 변환 ---------------------------

  raw_long <- tidyr::pivot_longer(
    raw_mean_data,
    cols = -1,
    names_to = "profile",
    values_to = "val"
  )

  # 원래 변수명을 안전하게 유지하면서 long format 생성

  std_long <- data.frame(
    profile = rep(profile_names, each = length(vars)),
    factor = rep(vars, times = fit$G),
    val = as.vector(std_mu)
  )

  raw_long$profile <- factor(
    raw_long$profile,
    levels = profile_names
  )

  std_long$profile <- factor(
    std_long$profile,
    levels = profile_names
  )

  raw_long$factor <- factor(
    raw_long$factor,
    levels = vars
  )

  std_long$factor <- factor(
    std_long$factor,
    levels = vars
  )

  # 13. 원점수 막대그래프 ------------------------------

  gg2 <- ggplot2::ggplot(
    raw_long,
    ggplot2::aes(
      x = .data$profile,
      y = .data$val,
      fill = .data$factor
    )
  ) +
    ggplot2::geom_col(position = "dodge") +
    ggplot2::labs(
      title = "잠재프로파일 평균의 원점수",
      subtitle = paste0(
        "Model: ", fit$modelName,
        " | Profiles: ", fit$G
      ),
      x = "(a)",
      y = "Raw-score",
      fill = NULL
    ) +
    ggplot2::theme_bw(base_size = base_size)

  # 14. 표준점수 막대그래프 ----------------------------

  gg <- ggplot2::ggplot(
    std_long,
    ggplot2::aes(
      x = .data$profile,
      y = .data$val,
      fill = .data$factor
    )
  ) +
    ggplot2::geom_col(position = "dodge") +
    ggplot2::geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "grey40"
    ) +
    ggplot2::labs(
      title = "잠재프로파일 평균의 표준점수",
      subtitle = paste0(
        "Model: ", fit$modelName,
        " | Profiles: ", fit$G
      ),
      x = "(b)",
      y = "Z-score",
      fill = NULL
    ) +
    ggplot2::theme_bw(base_size = base_size)

  # 15. 그래프 결합 -----------------------------------

  ggg <- gridExtra::arrangeGrob(
    gg2, gg,
    ncol = 2
  )

  # 16. 프로파일별 빈도 및 비율 -----------------------

  freq <- tabulate(
    fit$classification,
    nbins = fit$G
  )

  profile_size <- data.frame(
    profile = profile_names,
    n = freq,
    proportion = freq / sum(freq),
    percent = 100 * freq / sum(freq),
    estimated_proportion = fit$parameters$pro
  )

  # 17. 그래프 출력 -----------------------------------

  if (plot) {

    if (view == "pair") {

      grid::grid.newpage()
      grid::grid.draw(ggg)

    } else {

      print(gg2)
      print(gg)
    }
  }

  # 18. 분석 결과 반환 --------------------------------

  res <- list(
    std = mean_data,
    est = raw_mean_data,
    graph = ggg,
    raw_plot = gg2,
    std_plot = gg,
    fit = fit,
    classification = fit$classification,
    probability = fit$z,
    profile_size = profile_size,
    row_index = row_index
  )

  return(invisible(res))
}
