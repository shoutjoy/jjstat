
#' Forest Plot of Cronbach's Alpha and Confidence Intervals
#'
#' Visualizes Cronbach's alpha coefficients and their confidence
#' intervals using the output of bind_alpha_table().
#' Duplicated factor-level results are removed automatically,
#' and reliability coefficients are classified using user-defined
#' thresholds.
#'
#' @param data A data.frame returned by bind_alpha_table().
#' @param var_col Character. Column containing factor names.
#'   Default is "Var".
#' @param alpha_col Character. Column containing Cronbach's alpha
#'   and confidence interval strings. Default is "alpha_95\%CI".
#' @param cutoff Numeric. Reference threshold for reliability.
#'   Default is 0.70.
#' @param lower_cutoff Numeric. Lower threshold for marginal
#'   reliability. Default is cutoff - 0.10.
#' @param digits Integer. Number of decimal places for alpha labels.
#'   Default is 3.
#' @param title Character. Main title of the plot.
#' @param subtitle Character. Subtitle of the plot.
#' @param xlab Character. Label of the x-axis.
#' @param ylab Character. Label of the y-axis.
#' @param xlim Numeric vector of length two specifying the
#'   displayed x-axis range. NULL determines the range automatically.
#' @param breaks Numeric vector specifying x-axis tick positions.
#'   NULL determines the positions automatically.
#' @param sort Character. Factor ordering: "original", "asc",
#'   or "desc".
#' @param remove_code Logical. Remove trailing parenthesized
#'   factor codes such as "(SUN)". Default is FALSE.
#' @param color Logical. Use reliability-based colors.
#'   If FALSE, a monochrome plot is produced.
#' @param colors Character vector of three colors corresponding
#'   to low, marginal, and acceptable reliability.
#' @param theme Character. Plot theme: "white", "dark", or "classic".
#' @param base_size Numeric. Base font size.
#' @param base_family Character. Font family.
#' @param point_size Numeric. Size of the alpha points.
#' @param line_size Numeric. Width of confidence interval lines.
#' @param errorbar_width Numeric. Height of confidence interval caps.
#' @param label_size Numeric. Size of numeric labels.
#' @param label_offset Numeric. Horizontal distance between the
#'   upper confidence limit and the numeric label.
#' @param show_label Logical. Display numeric alpha labels.
#' @param show_ci Logical. Display confidence intervals.
#' @param show_cutoff Logical. Display the reference line.
#' @param show_legend Logical. Display the reliability legend.
#' @param label_type Character. Display "alpha" or "alpha_ci".
#' @param type Character. Return "plot", "data", or "all".
#'
#' @details
#' This function extracts factor-level reliability coefficients
#' from the formatted alpha and confidence interval column.
#' The item-deleted alpha column is not used.
#'
#' The default classification is:
#' \itemize{
#'   \item Low: alpha below 0.60.
#'   \item Marginal: alpha from 0.60 to below 0.70.
#'   \item Acceptable: alpha greater than or equal to 0.70.
#' }
#'
#' These thresholds are descriptive guidelines rather than
#' universal psychometric decision rules.
#'
#' Confidence intervals are extracted from the supplied table
#' without recalculation. Their precision therefore depends on
#' the precision of the original formatted output.
#'
#' @return
#' If type = "plot", returns a ggplot object.
#' If type = "data", returns a factor-level data.frame.
#' If type = "all", returns a list containing data and plot.
#'
#' @seealso bind_alpha_table, alpha_table, alpha_apa
#'
#' @references
#' Cronbach, L. J. (1951). Coefficient alpha and the internal
#' structure of tests. Psychometrika, 16, 297-334.
#' doi:10.1007/BF02310555
#'
#' Tavakol, M., & Dennick, R. (2011). Making sense of
#' Cronbach's alpha. International Journal of Medical Education,
#' 2, 53-55. doi:10.5116/ijme.4dfb.8dfd
#'
#' @importFrom rlang .data
#' @export
#'
#' @examples
#' # Example 1: Create an example reliability table
#' dat <- data.frame(
#'   Var = rep(c("Factor A", "Factor B", "Factor C"), each = 3),
#'   subfactor = paste0("Q", 1:9),
#'   check.names = FALSE
#' )
#'
#' dat[["alpha_95%CI"]] <- rep(
#'   c(
#'     "alpha = 0.589\n, 95%CI[0.53, 0.64]",
#'     "alpha = 0.690\n, 95%CI[0.64, 0.73]",
#'     "alpha = 0.842\n, 95%CI[0.82, 0.86]"
#'   ),
#'   each = 3
#' )
#'
#' # Example 2: Default forest plot
#' bind_alpha_table_plot(dat)
#'
#' # Example 3: Dark theme
#' bind_alpha_table_plot(dat, theme = "dark")
#'
#' # Example 4: Sort by reliability
#' bind_alpha_table_plot(dat, sort = "desc")
#'
#' # Example 5: Monochrome plot for publication
#' bind_alpha_table_plot(dat, color = FALSE)
#'
#' # Example 6: Change reliability thresholds
#' bind_alpha_table_plot(
#'   dat, cutoff = 0.80, lower_cutoff = 0.70
#' )
#'
#' # Example 7: Display alpha and confidence interval
#' bind_alpha_table_plot(dat, label_type = "alpha_ci")
#'
#' # Example 8: Extract plotting data
#' bind_alpha_table_plot(dat, type = "data")
#'
#' # Example 9: Return data and plot
#' result <- bind_alpha_table_plot(dat, type = "all")
#' result$data
#' result$plot
#'
#' # Example 10: Direct integration with bind_alpha_table()
#' \dontrun{
#' psych::bfi[, 1:25] |>
#'   bind_alpha_table(
#'     1:5, 6:10, 11:15, 16:20, 21:25,
#'     check.keys = TRUE
#'   ) |>
#'   bind_alpha_table_plot()
#' }
bind_alpha_table_plot <- function(
    data,
    var_col = "Var",
    alpha_col = "alpha_95%CI",
    cutoff = 0.70,
    lower_cutoff = cutoff - 0.10,
    digits = 3,
    title = "Cronbach's alpha and 95% confidence intervals",
    subtitle = NULL,
    xlab = "Cronbach's \u03b1",
    ylab = NULL,
    xlim = NULL,
    breaks = NULL,
    sort = c("original", "asc", "desc"),
    remove_code = FALSE,
    color = TRUE,
    colors = c("#D32F2F", "#D88916", "#4689BA"),
    theme = c("white", "dark", "classic"),
    base_size = 14,
    base_family = "",
    point_size = 4,
    line_size = 1.1,
    errorbar_width = 0.25,
    label_size = 4.5,
    label_offset = 0.02,
    show_label = TRUE,
    show_ci = TRUE,
    show_cutoff = TRUE,
    show_legend = FALSE,
    label_type = c("alpha", "alpha_ci"),
    type = c("plot", "data", "all")
) {

  # --------------------------------------------------
  # 1. 인수 설정 및 입력 데이터 검증
  # --------------------------------------------------

  sort <- match.arg(sort)
  theme <- match.arg(theme)
  type <- match.arg(type)
  label_type <- match.arg(label_type)

  if (!is.data.frame(data) || nrow(data) == 0L) {
    stop("data must be a non-empty data.frame.")
  }

  required_cols <- c(var_col, alpha_col)

  if (!all(required_cols %in% names(data))) {
    stop(
      "Missing columns: ",
      paste(setdiff(required_cols, names(data)),
            collapse = ", ")
    )
  }

  if (!is.numeric(cutoff) ||
      length(cutoff) != 1L ||
      !is.finite(cutoff) ||
      cutoff < 0 || cutoff > 1) {
    stop("cutoff must be a number between 0 and 1.")
  }

  if (!is.numeric(lower_cutoff) ||
      length(lower_cutoff) != 1L ||
      !is.finite(lower_cutoff) ||
      lower_cutoff < 0 ||
      lower_cutoff > cutoff) {
    stop("lower_cutoff must be between 0 and cutoff.")
  }

  if (!is.numeric(digits) ||
      length(digits) != 1L ||
      !is.finite(digits) ||
      digits < 0 || digits > 10 ||
      digits != floor(digits)) {
    stop("digits must be an integer between 0 and 10.")
  }

  if (!is.character(colors) || length(colors) != 3L) {
    stop("colors must contain exactly three colors.")
  }

  if (!is.null(xlim)) {
    if (!is.numeric(xlim) ||
        length(xlim) != 2L ||
        any(!is.finite(xlim)) ||
        xlim[1] >= xlim[2]) {
      stop("xlim must contain two increasing numeric values.")
    }
  }

  # --------------------------------------------------
  # 2. 하위요인명과 신뢰도 문자열 추출
  # --------------------------------------------------

  df <- data.frame(
    Var = trimws(as.character(data[[var_col]])),
    alpha_text = as.character(data[[alpha_col]]),
    stringsAsFactors = FALSE
  )

  if (anyNA(df$Var) || any(!nzchar(df$Var))) {
    stop("Factor names contain missing or empty values.")
  }

  # 실제 줄바꿈 및 문자 형태의 \n을 공백으로 변환
  df$alpha_text <- gsub(
    "\\n", " ", df$alpha_text, fixed = TRUE
  )

  df$alpha_text <- gsub(
    "[[:space:]]+", " ", df$alpha_text
  )

  # --------------------------------------------------
  # 3. 정규표현식을 이용한 Alpha 및 CI 추출
  # --------------------------------------------------

  # 음수, 정수, 소수 및 지수표기 숫자 지원
  num_pattern <- paste0(
    "[-+]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)",
    "(?:[eE][-+]?[0-9]+)?"
  )

  # alpha = 0.589
  alpha_pattern <- paste0(
    "(?i)(?:alpha|\u03b1)\\s*=\\s*(",
    num_pattern, ")"
  )

  # 95%CI[0.53, 0.64]
  ci_pattern <- paste0(
    "(?i)95\\s*%\\s*CI\\s*",
    "\\[\\s*(",
    num_pattern,
    ")\\s*,\\s*(",
    num_pattern,
    ")\\s*\\]"
  )

  alpha_match <- stringr::str_match(
    df$alpha_text,
    alpha_pattern
  )

  ci_match <- stringr::str_match(
    df$alpha_text,
    ci_pattern
  )

  df$alpha <- as.numeric(alpha_match[, 2])
  df$lower <- as.numeric(ci_match[, 2])
  df$upper <- as.numeric(ci_match[, 3])

  # --------------------------------------------------
  # 4. 추출된 신뢰도 및 신뢰구간 검증
  # --------------------------------------------------

  invalid <- !is.finite(df$alpha) |
    !is.finite(df$lower) |
    !is.finite(df$upper)

  if (any(invalid)) {
    stop(
      "Failed to extract alpha or 95% CI for: ",
      paste(unique(df$Var[invalid]), collapse = ", ")
    )
  }

  invalid_ci <- df$lower > df$upper |
    df$alpha < df$lower - 1e-8 |
    df$alpha > df$upper + 1e-8

  if (any(invalid_ci)) {
    stop(
      "Invalid confidence intervals for: ",
      paste(unique(df$Var[invalid_ci]), collapse = ", ")
    )
  }

  # --------------------------------------------------
  # 5. 요인별 중복 행 제거
  # --------------------------------------------------

  plot_data <- unique(
    df[, c("Var", "alpha", "lower", "upper")]
  )

  # 동일 요인에 서로 다른 신뢰도가 존재하는지 확인
  if (anyDuplicated(plot_data$Var)) {
    stop(
      "Conflicting reliability estimates for: ",
      paste(
        unique(plot_data$Var[duplicated(plot_data$Var)]),
        collapse = ", "
      ),
      ". Please check factor names."
    )
  }

  # 요인명 뒤의 영문 코드 제거
  if (remove_code) {
    plot_data$Var <- trimws(
      sub(
        "\\s*\\([A-Za-z][A-Za-z0-9_.-]*\\)\\s*$",
        "",
        plot_data$Var
      )
    )
  }

  if (anyDuplicated(plot_data$Var) ||
      any(!nzchar(plot_data$Var))) {
    stop("Factor labels are duplicated or empty after renaming.")
  }

  # --------------------------------------------------
  # 6. 신뢰도 수준 분류
  # --------------------------------------------------

  plot_data$Status <- ifelse(
    plot_data$alpha >= cutoff,
    "Acceptable",
    ifelse(
      plot_data$alpha >= lower_cutoff,
      "Marginal",
      "Low"
    )
  )

  plot_data$Status <- factor(
    plot_data$Status,
    levels = c("Low", "Marginal", "Acceptable")
  )

  # 기준선과 신뢰구간의 관계
  plot_data$CI_status <- ifelse(
    plot_data$lower >= cutoff,
    "At or above cutoff",
    ifelse(
      plot_data$upper < cutoff,
      "Below cutoff",
      "Includes cutoff"
    )
  )

  # --------------------------------------------------
  # 7. 하위요인 정렬
  # --------------------------------------------------

  if (sort == "asc") {
    plot_data <- plot_data[
      order(plot_data$alpha), , drop = FALSE
    ]
  }

  if (sort == "desc") {
    plot_data <- plot_data[
      order(plot_data$alpha, decreasing = TRUE),
      , drop = FALSE
    ]
  }

  rownames(plot_data) <- NULL

  # --------------------------------------------------
  # 8. 신뢰도 수치 및 신뢰구간 레이블 생성
  # --------------------------------------------------

  fmt <- function(x) {
    formatC(x, format = "f", digits = digits)
  }

  plot_data$Label <- fmt(plot_data$alpha)

  if (label_type == "alpha_ci") {
    plot_data$Label <- paste0(
      fmt(plot_data$alpha),
      " [",
      fmt(plot_data$lower),
      ", ",
      fmt(plot_data$upper),
      "]"
    )
  }

  plot_data$Label_x <- if (show_ci) {
    plot_data$upper + label_offset
  } else {
    plot_data$alpha + label_offset
  }

  # 데이터만 반환하는 경우
  if (type == "data") {
    return(plot_data)
  }

  # ggplot의 y축에서 첫 번째 요인이 위에 위치하도록 설정
  graph_data <- plot_data

  graph_data$Var <- factor(
    graph_data$Var,
    levels = rev(graph_data$Var)
  )

  # --------------------------------------------------
  # 9. 그래프 색상 및 테마 설정
  # --------------------------------------------------

  if (theme == "dark") {
    bg_color <- "#222222"
    text_color <- "#EEEEEE"
    grid_color <- "#404040"
  } else {
    bg_color <- "#FFFFFF"
    text_color <- "#222222"
    grid_color <- "#DDDDDD"
  }

  if (!color) {
    colors <- rep(text_color, 3)
  }

  names(colors) <- c("Low", "Marginal", "Acceptable")

  ref_color <- if (color) "#D32F2F" else text_color

  # --------------------------------------------------
  # 10. x축 범위 자동 설정
  # --------------------------------------------------

  if (is.null(xlim)) {

    axis_values <- graph_data$alpha

    if (show_ci) {
      axis_values <- c(
        axis_values,
        graph_data$lower,
        graph_data$upper
      )
    }

    if (show_cutoff) {
      axis_values <- c(axis_values, cutoff)
    }

    if (show_label) {
      axis_values <- c(axis_values, graph_data$Label_x)
    }

    xmin <- floor((min(axis_values) - 0.05) * 10) / 10
    xmax <- max(
      1,
      ceiling((max(axis_values) + 0.05) * 10) / 10
    )

    xlim <- c(xmin, xmax)
  }

  if (is.null(breaks)) {
    breaks <- pretty(xlim, n = 6)
  }

  # --------------------------------------------------
  # 11. Forest plot 기본 객체 생성
  # --------------------------------------------------

  p <- ggplot2::ggplot(
    graph_data,
    ggplot2::aes(
      x = .data$alpha,
      y = .data$Var,
      color = .data$Status
    )
  )

  # 신뢰도 기준선
  if (show_cutoff) {
    p <- p +
      ggplot2::geom_vline(
        xintercept = cutoff,
        linetype = "dashed",
        linewidth = 0.8,
        color = ref_color,
        alpha = 0.8
      )
  }

  # 95% 신뢰구간
  if (show_ci) {
    p <- p +
      ggplot2::geom_errorbar(
        ggplot2::aes(
          xmin = .data$lower,
          xmax = .data$upper
        ),
        orientation = "y",
        width = errorbar_width,
        linewidth = line_size
      )
  }

  # Cronbach's alpha 점추정치
  p <- p +
    ggplot2::geom_point(
      size = point_size
    )

  # 신뢰도 수치 레이블
  if (show_label) {
    p <- p +
      ggplot2::geom_text(
        ggplot2::aes(
          x = .data$Label_x,
          label = .data$Label
        ),
        hjust = 0,
        size = label_size,
        family = base_family,
        show.legend = FALSE
      )
  }

  # --------------------------------------------------
  # 12. 축, 범례 및 레이블 설정
  # --------------------------------------------------

  legend_labels <- c(
    Low = paste0(
      "Low (< ", formatC(lower_cutoff, digits = 2,
                         format = "f"), ")"
    ),
    Marginal = paste0(
      "Marginal (",
      formatC(lower_cutoff, digits = 2, format = "f"),
      " to < ",
      formatC(cutoff, digits = 2, format = "f"),
      ")"
    ),
    Acceptable = paste0(
      "Acceptable (>= ",
      formatC(cutoff, digits = 2, format = "f"),
      ")"
    )
  )

  p <- p +
    ggplot2::scale_color_manual(
      values = colors,
      breaks = names(colors),
      labels = legend_labels
    ) +
    ggplot2::scale_x_continuous(
      breaks = breaks,
      expand = ggplot2::expansion(mult = c(0.01, 0.02))
    ) +
    ggplot2::scale_y_discrete(
      expand = ggplot2::expansion(add = 0.5)
    ) +
    ggplot2::coord_cartesian(
      xlim = xlim,
      clip = "off"
    ) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = xlab,
      y = ylab,
      color = NULL
    )

  # --------------------------------------------------
  # 13. 그래프 테마 적용
  # --------------------------------------------------

  base_theme <- if (theme == "classic") {
    ggplot2::theme_classic(
      base_size = base_size,
      base_family = base_family
    )
  } else {
    ggplot2::theme_minimal(
      base_size = base_size,
      base_family = base_family
    )
  }

  p <- p +
    base_theme +
    ggplot2::theme(

      plot.background = ggplot2::element_rect(
        fill = bg_color,
        color = NA
      ),

      panel.background = ggplot2::element_rect(
        fill = bg_color,
        color = NA
      ),

      legend.background = ggplot2::element_rect(
        fill = bg_color,
        color = NA
      ),

      legend.key = ggplot2::element_rect(
        fill = bg_color,
        color = NA
      ),

      text = ggplot2::element_text(
        color = text_color
      ),

      plot.title = ggplot2::element_text(
        face = "bold",
        color = text_color,
        size = base_size * 1.1
      ),

      plot.subtitle = ggplot2::element_text(
        color = text_color
      ),

      axis.text = ggplot2::element_text(
        color = text_color
      ),

      axis.text.y = ggplot2::element_text(
        size = base_size
      ),

      axis.title = ggplot2::element_text(
        color = text_color
      ),

      panel.grid.major.x = if (theme == "classic") {
        ggplot2::element_blank()
      } else {
        ggplot2::element_line(
          color = grid_color,
          linetype = "dotted",
          linewidth = 0.5
        )
      },

      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),

      legend.position = if (show_legend) {
        "bottom"
      } else {
        "none"
      },

      plot.margin = ggplot2::margin(
        t = 15,
        r = if (label_type == "alpha_ci") 110 else 45,
        b = 15,
        l = 15
      )
    )

  # --------------------------------------------------
  # 14. 결과 반환
  # --------------------------------------------------

  if (type == "all") {
    return(
      list(
        data = plot_data,
        plot = p
      )
    )
  }

  return(p)
}
