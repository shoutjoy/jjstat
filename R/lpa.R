#' Profile Mean Line Plot for an mclust Model
#'
#' Plots component-specific estimated means (not modal-group sample means).
#' @param fit An mclust object or the output of lpa(). A lpa() result is
#'   automatically transformed back to the original indicator scale.
#' @param labels Named character vector mapping indicator codes to labels.
#'   An unnamed vector of the same length is also accepted.
#' @param y_limits Optional two-element y-axis display range.
#' @param bw Logical; black lines with distinct line types and shapes.
#' @param line_types Optional vector of one ggplot2 line type per component.
#' @param line_colors Optional vector of one colour per component.
#' @param profile_names Optional vector of component names.
#' @param font_family Plot font name.
#' @param size_axis Axis label font size.
#' @param angle X-axis label angle.
#' @return A ggplot object. A bare mclust fit is plotted on its fitted scale.
#' @export
#' @examples
#' \dontrun{
#' fit <- mclust::Mclust(iris[, 1:4], G = 3, modelNames = "EEE")
#' lpa_mclust_plot(fit)
#' lpa_mclust_plot(fit, labels = c(Sepal.Length = "Sepal length"), bw = TRUE)
#' }
lpa_mclust_plot <- function(fit, labels = NULL, y_limits = NULL, bw = FALSE,
                            line_types = NULL, line_colors = NULL,
                            profile_names = NULL, font_family = NULL,
                            size_axis = 12, angle = 25) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("ggplot2 is required.")
  if (is.null(font_family)) font_family <- if (.Platform$OS.type == "windows") "Malgun Gothic" else "sans"
  if (.Platform$OS.type == "windows" && !font_family %in% c("sans","serif","mono"))
    do.call(grDevices::windowsFonts, stats::setNames(list(grDevices::windowsFont(font_family)), font_family))
  if (!is.null(fit$estimated_means_raw)) {
    mu <- as.matrix(fit$estimated_means_raw)
    if (is.null(profile_names)) profile_names <- fit$profile_names
  } else {
    if (!is.null(fit$fit)) fit <- fit$fit
    if (is.null(fit$parameters$mean) || is.null(fit$G)) stop("Provide a fitted Mclust object or lpa() result.")
    mu <- fit$parameters$mean
    G <- as.integer(fit$G)
    dn <- if (is.matrix(mu)) rownames(mu) else names(mu)
    mu <- matrix(mu, ncol = G)
    if (is.null(dn) && !is.null(fit$data)) dn <- colnames(fit$data)
    rownames(mu) <- if (length(dn) == nrow(mu)) dn else paste0("V", seq_len(nrow(mu)))
  }
  G <- ncol(mu); vars <- rownames(mu)
  if (is.null(vars)) vars <- paste0("V", seq_len(nrow(mu)))
  display <- .lpa_indicator_labels(vars, labels)
  if (is.null(profile_names)) profile_names <- as.character(seq_len(G))
  if (length(profile_names) != G || anyNA(profile_names)) stop("profile_names must have G entries.")
  ids <- paste0("profile_", seq_len(G))
  profile_names <- ifelse(profile_names == "-", as.character(seq_len(G)), as.character(profile_names))
  if (anyDuplicated(profile_names)) profile_names <- paste(seq_len(G), profile_names, sep = ": ")
  d <- data.frame(Variable = factor(rep(vars, G), levels = vars),
                  Profile = factor(rep(ids, each = length(vars)), levels = ids),
                  Mean = as.vector(mu))
  if (is.null(line_types)) line_types <- if (bw) rep(c("solid","dashed","dotted","dotdash","longdash","twodash"), length.out = G) else rep("solid", G)
  if (length(line_types) != G || anyNA(line_types)) stop("line_types must have G entries.")
  if (is.null(line_colors)) line_colors <- if (bw) rep("black", G) else grDevices::hcl.colors(G, "Dark 3")
  if (length(line_colors) != G || anyNA(line_colors)) stop("line_colors must have G entries.")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$Variable, y = .data$Mean, group = .data$Profile,
                                       colour = .data$Profile, linetype = .data$Profile, shape = .data$Profile)) +
    ggplot2::geom_line(linewidth = .8) + ggplot2::geom_point(size = 2.7) +
    ggplot2::scale_x_discrete(labels = stats::setNames(display, vars)) +
    ggplot2::scale_colour_manual(values = stats::setNames(line_colors, ids), labels = profile_names) +
    ggplot2::scale_linetype_manual(values = stats::setNames(line_types, ids), labels = profile_names) +
    ggplot2::scale_shape_manual(values = stats::setNames(rep(c(16,17,15,18,0,1,2,5,6,7,8), length.out = G), ids), labels = profile_names) +
    ggplot2::labs(x = NULL, y = "\ucd94\uc815 \ud3c9\uade0", colour = "\uc7a0\uc7ac\ud504\ub85c\ud30c\uc77c", linetype = "\uc7a0\uc7ac\ud504\ub85c\ud30c\uc77c", shape = "\uc7a0\uc7ac\ud504\ub85c\ud30c\uc77c") +
    ggplot2::theme_minimal(base_family = font_family, base_size = size_axis) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = angle, hjust = if (angle == 0) .5 else 1),
                   panel.grid.minor = ggplot2::element_blank())
  if (!is.null(y_limits)) {
    if (!is.numeric(y_limits) || length(y_limits) != 2L || any(!is.finite(y_limits)) ||
        y_limits[1] >= y_limits[2]) stop("y_limits must contain increasing finite values.")
    p <- p + ggplot2::coord_cartesian(ylim = y_limits)
  }
  p
}

# Resolve display labels without changing the source variable names.
.lpa_indicator_labels <- function(vars, labels = NULL) {
  if (is.null(labels)) return(vars)
  if (!is.character(labels) || anyNA(labels)) stop("labels must be a character vector.")
  if (is.null(names(labels))) {
    if (length(labels) != length(vars)) stop("Unnamed labels must match the indicator count.")
    return(unname(labels))
  }
  if (anyDuplicated(names(labels)) || any(!nzchar(names(labels)))) stop("Use unique named labels.")
  if (length(setdiff(names(labels), vars))) warning("Some labels do not match indicators.", call. = FALSE)
  out <- vars; idx <- match(vars, names(labels)); ok <- !is.na(idx)
  out[ok] <- unname(labels[idx[ok]])
  unname(out)
}

#' BCH Modal Classification Correction Weights
#'
#' Computes H[a,b] = P(modal class b | latent class a) using posterior
#' probabilities and modal assignments. Signed BCH weights are A %*% solve(H).
#' Class labels are retained in the original component order.
#' @param fit An mclust object or lpa() result containing fit.
#' @param tolerance Minimum reciprocal condition number for H.
#' @return A list with weights, error_matrix, inverse, summary, diagnostics,
#'   status and entropy. Singular or unstable H produces NA weights.
#' @details Negative weights are intentional, not probabilities. Do not pass
#'   them to lm(weights=...), truncate them or renormalize by class.
#' @references Asparouhov, T., & Muthen, B. (2021). Auxiliary variables in
#'   mixture modeling: Using the BCH method in Mplus to estimate a distal
#'   outcome model and an arbitrary secondary model. Mplus Web Notes 21.
#'   https://www.statmodel.com/examples/webnotes/webnote21.pdf
#' @export
lpa_bch_weights <- function(fit, tolerance = 1e-8) {
  if (!is.null(fit$fit)) fit <- fit$fit
  if (!is.numeric(tolerance) || length(tolerance) != 1L || !is.finite(tolerance) || tolerance <= 0 || tolerance >= 1)
    stop("tolerance must lie between zero and one.")
  G <- as.integer(fit$G); cls <- fit$classification; N <- length(cls)
  if (!length(G) || is.na(G) || G < 1L || N < 1L || anyNA(cls) ||
      !all(cls %in% seq_len(G)) || length(fit$z) != N * G) stop("Invalid fitted classification.")
  Z <- matrix(fit$z, nrow = N, ncol = G)
  if (any(!is.finite(Z)) || any(Z < 0) || any(abs(rowSums(Z) - 1) > 1e-5))
    stop("Invalid posterior probabilities.")
  A <- matrix(0, N, G); A[cbind(seq_len(N), cls)] <- 1
  ids <- paste0("profile_", seq_len(G))
  H <- sweep(crossprod(Z, A), 1L, colSums(Z), "/")
  dimnames(H) <- list(Latent = ids, Modal = ids)
  inverse <- matrix(NA_real_, G, G, dimnames = list(Modal = ids, Latent = ids))
  W <- matrix(NA_real_, N, G, dimnames = list(NULL, paste0("BCH_", seq_len(G))))
  rc <- if (all(is.finite(H))) tryCatch(rcond(H), error = function(e) 0) else 0
  status <- "ok"
  if (!is.finite(rc) || rc < tolerance || any(colSums(A) == 0)) {
    status <- "Singular/unstable classification matrix or empty modal class; BCH not estimable."
  } else {
    Hinv <- tryCatch(solve(H), error = function(e) NULL)
    if (is.null(Hinv) || any(!is.finite(Hinv))) status <- "Classification matrix inversion failed."
    else {
      inverse[,] <- Hinv
      W[,] <- A %*% inverse
      if (any(!is.finite(W)) || max(abs(rowSums(W) - 1)) > 1e-5) {
        status <- "Invalid BCH row sums or nonfinite weights."; W[,] <- NA_real_; inverse[,] <- NA_real_
      }
    }
  }
  good <- identical(status, "ok")
  if (!good) warning(status, call. = FALSE)
  else if (rc < 1e-3) warning("Classification matrix has a low reciprocal condition number; BCH results may be unstable.", call. = FALSE)
  ent <- if (G > 1L) 1 + sum(Z * log(pmax(Z, .Machine$double.xmin))) / (N * log(G)) else NA_real_
  summary <- data.frame(Profile = ids, Modal_n = colSums(A),
                        Posterior_expected_n = colSums(Z), BCH_sum = if (good) colSums(W) else rep(NA_real_, G),
                        BCH_mean = if (good) colMeans(W) else rep(NA_real_, G),
                        BCH_min = if (good) apply(W, 2L, min) else rep(NA_real_, G),
                        BCH_max = if (good) apply(W, 2L, max) else rep(NA_real_, G),
                        Negative_n = if (good) colSums(W < 0) else rep(NA_real_, G),
                        Negative_pct = if (good) 100 * colMeans(W < 0) else rep(NA_real_, G))
  diagnostics <- data.frame(Status = status, N = N, G = G, Entropy = ent, Rcond_H = rc,
                            Max_row_sum_error = if (good) max(abs(rowSums(W) - 1)) else NA_real_,
                            Max_abs_weight = if (good) max(abs(W)) else NA_real_)
  list(weights = W, error_matrix = H, inverse = inverse, summary = summary,
       diagnostics = diagnostics, status = status, entropy = ent)
}

# Signed BCH linear estimating equations. Common slopes implement an ANCOVA.
# Sandwich score contributions are summed within each original individual.
# This is conditional on estimated H (first-stage uncertainty not included).
.lpa_bch_cov <- function(dat, W, outcomes, covariates, alpha = .05, tolerance = 1e-8) {
  G <- ncol(W)
  if (G < 2) stop("BCH ANCOVA requires at least two profiles.")
  if (!length(outcomes) || !length(covariates)) stop("cov_analysis=TRUE requires outcomes and covariates.")
  if (anyDuplicated(outcomes) || anyDuplicated(covariates) || length(intersect(outcomes, covariates)))
    stop("Specify distinct outcomes and covariates.")
  missing <- setdiff(c(outcomes, covariates), names(dat))
  if (length(missing)) stop("Unknown auxiliary variables: ", paste(missing, collapse = ", "))
  if (!all(vapply(dat[outcomes], is.numeric, logical(1)))) stop("Continuous numeric outcomes are required.")
  if (any(!vapply(dat[covariates], function(v) is.numeric(v) || is.factor(v) || is.character(v) || is.logical(v), logical(1))))
    stop("Covariates must be numeric, factor, character or logical.")
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1)
    stop("alpha must be between zero and one.")
  zcrit <- stats::qnorm(1 - alpha/2)
  finite_rows <- function(d) {
    ok <- stats::complete.cases(d)
    for (v in d) if (is.numeric(v)) ok <- ok & is.finite(v)
    ok
  }
  linear_fit <- function(y, C, wt, separate = FALSE) {
    n <- length(y); q <- ncol(C); p <- G + if (separate) G*q else q
    if (n <= p) stop("Too few complete cases for this model.")
    X <- lapply(seq_len(G), function(g) {
      Xg <- matrix(0, n, p); Xg[,g] <- 1
      if (q) {
        j <- G + if (separate) (g-1L)*q + seq_len(q) else seq_len(q)
        Xg[,j] <- C
      }
      Xg
    })
    bread <- matrix(0, p, p); rhs <- numeric(p)
    for (g in seq_len(G)) {
      Xg <- X[[g]]; wg <- wt[,g]
      bread <- bread + crossprod(Xg, Xg * wg)
      rhs <- rhs + drop(crossprod(Xg, wg*y))
    }
    if (any(!is.finite(bread)) || rcond(bread) < tolerance ||
        is.null(tryCatch(chol(bread), error = function(e) NULL)))
      stop("Signed BCH design is singular, ill-conditioned or not positive definite.")
    B <- solve(bread); beta <- drop(B %*% rhs)
    score <- matrix(0, n, p); rss <- numeric(G)
    for (g in seq_len(G)) {
      Xg <- X[[g]]; e <- y - drop(Xg %*% beta); wg <- wt[,g]
      score <- score + Xg * (wg * e)
      rss[g] <- sum(wg * e^2)
    }
    if (!is.finite(sum(rss)) || sum(rss) <= 0) stop("Nonpositive pooled residual variance.")
    V <- B %*% crossprod(score) %*% t(B)
    V <- (V+t(V))/2
    if (any(!is.finite(beta)) || any(!is.finite(V))) stop("Nonfinite BCH estimates.")
    list(beta = beta, vcov = V, rss = rss, n = n)
  }
  contrast_table <- function(obj, L, labels) {
    b <- drop(L %*% obj$beta); v <- diag(L %*% obj$vcov %*% t(L))
    se <- sqrt(pmax(v, 0)); se[!is.finite(v) | v <= 0] <- NA_real_
    z <- b/se
    data.frame(Term = labels, Estimate = b, SE = se, z = z,
               p = 2*stats::pnorm(abs(z), lower.tail = FALSE), Lower = b-zcrit*se, Upper = b+zcrit*se)
  }
  wald <- function(obj, L) {
    b <- drop(L %*% obj$beta); V <- L %*% obj$vcov %*% t(L)
    stat <- if (all(is.finite(V)) && rcond(V) >= tolerance &&
                !is.null(tryCatch(chol(V), error = function(e) NULL))) drop(crossprod(b, solve(V,b))) else NA_real_
    data.frame(Chi_square = stat, df = nrow(L), p = stats::pchisq(stat, nrow(L), lower.tail = FALSE))
  }
  analyse <- function(outcome) {
    ok <- finite_rows(dat[c(outcome, covariates)]) & apply(is.finite(W), 1L, all)
    y <- dat[[outcome]][ok]; wt <- W[ok,,drop=FALSE]; N <- length(y)
    if (N < 3L || any(colSums(wt) <= 0)) stop("Too few complete cases or nonpositive class weight sum.")
    cc <- dat[ok, covariates, drop = FALSE]
    for (j in seq_along(cc)) if (is.character(cc[[j]]) || is.logical(cc[[j]]) || is.factor(cc[[j]]))
      cc[[j]] <- droplevels(as.factor(cc[[j]]))
    names(cc) <- make.names(covariates, unique = TRUE)
    C <- stats::model.matrix(~ ., data = cc)[,-1L,drop=FALSE]
    if (!ncol(C)) stop("No usable covariate design columns.")
    cov_means <- colMeans(C)
    C <- sweep(C, 2L, cov_means, "-")
    q <- ncol(C); p <- G+q
    obj <- linear_fit(y,C,wt)
    Lmeans <- diag(p)[seq_len(G),,drop=FALSE]
    Lcontrast <- Lmeans[-1L,,drop=FALSE] - matrix(Lmeans[1L,], G-1L, p, byrow=TRUE)
    omnibus <- wald(obj,Lcontrast)
    adjusted <- contrast_table(obj,Lmeans,paste0("profile_",seq_len(G)))
    adjusted <- adjusted[,c("Term","Estimate","SE","Lower","Upper")]
    Lreg <- rbind(Lmeans[1L,,drop=FALSE],Lcontrast,diag(p)[G+seq_len(q),,drop=FALSE])
    reg <- contrast_table(obj,Lreg,c("Intercept (profile_1 at covariate means)",
                                     paste0("profile_",2:G," vs profile_1"),colnames(C)))
    pairs <- utils::combn(G,2)
    Lpair <- Lmeans[pairs[2,],,drop=FALSE]-Lmeans[pairs[1,],,drop=FALSE]
    pairwise <- contrast_table(obj,Lpair,paste0("profile_",pairs[2,]," - profile_",pairs[1,]))
    pairwise$p_Holm <- stats::p.adjust(pairwise$p,method="holm")
    # Optional diagnostic of homogeneity of regression slopes.
    slope_test <- tryCatch({
      full <- linear_fit(y,C,wt,separate=TRUE); pp <- G+G*q
      L <- do.call(rbind,lapply(2:G,function(g) {
        diag(pp)[G+(g-1L)*q+seq_len(q),,drop=FALSE]-diag(pp)[G+seq_len(q),,drop=FALSE]
      }))
      wald(full,L)
    },error=function(e) data.frame(Chi_square=NA_real_,df=(G-1L)*q,p=NA_real_,Note=conditionMessage(e)))
    # Avoid presenting the mean/intercept point tests as omnibus effects.
    meta <- data.frame(Outcome=outcome,N=N,Excluded=nrow(dat)-N,
                       Negative_class_RSS=any(obj$rss < 0), Pooled_RSS=sum(obj$rss),
                       Note="Fixed-H sandwich; approximate normal/Wald inference")
    list(status="ok", info=meta, omnibus=omnibus, adjusted_means=adjusted,
         regression=reg, pairwise=pairwise, slope_homogeneity=slope_test,
         covariate_center=data.frame(Term=names(cov_means),Center=unname(cov_means)),
         coefficients=obj$beta, vcov=obj$vcov)
  }
  stats::setNames(lapply(outcomes,function(y) tryCatch(analyse(y),error=function(e) list(status=conditionMessage(e)))),outcomes)
}


# Internal helper: resolve named, inclusive range, or positive positional
# indicator selectors without evaluating arbitrary user-supplied expressions.
.lpa_select_columns <- function(data, lpa_var = NULL) {
  if (!is.data.frame(data) && !is.matrix(data))
    stop("df must be a data frame or matrix.", call. = FALSE)
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  nm <- names(data)
  if (anyNA(nm) || any(!nzchar(nm)) || anyDuplicated(nm))
    stop("df column names must be nonempty and unique.", call. = FALSE)
  if (is.null(lpa_var)) return(nm)
  if (!length(lpa_var) || anyNA(lpa_var) || !is.null(dim(lpa_var)))
    stop("lpa_var must be NULL, column names/ranges, or positive column numbers.", call. = FALSE)
  if (is.character(lpa_var)) {
    idx <- unlist(lapply(lpa_var, function(spec) {
      # A literal column name has priority, including a name containing "::".
      if (spec %in% nm) return(match(spec, nm))
      spec <- trimws(spec)
      if (spec %in% nm) return(match(spec, nm))
      if (!grepl("::", spec, fixed = TRUE))
        stop("Unknown lpa_var column: ", spec, call. = FALSE)
      ends <- trimws(strsplit(spec, "::", fixed = TRUE)[[1L]])
      # Reject ambiguous ranges and missing endpoints.
      if (length(ends) != 2L || !all(nzchar(ends)) ||
          startsWith(spec, "::") || endsWith(spec, "::"))
        stop("Invalid lpa_var range: ", spec, ". Use 'first::last'.", call. = FALSE)
      pos <- match(ends, nm)
      if (anyNA(pos))
        stop("Unknown lpa_var range endpoint: ", paste(ends[is.na(pos)], collapse = ", "), call. = FALSE)
      seq.int(pos[1L], pos[2L])
    }), use.names = FALSE)
  } else if (is.numeric(lpa_var) && !is.complex(lpa_var)) {
    if (any(!is.finite(lpa_var)) || any(lpa_var != floor(lpa_var)) ||
        any(lpa_var < 1 | lpa_var > length(nm)))
      stop("lpa_var column numbers must be integers between 1 and ncol(df).", call. = FALSE)
    idx <- as.integer(lpa_var)
  } else {
    stop("lpa_var must be NULL, a character vector, or a numeric column-number vector.", call. = FALSE)
  }
  if (anyDuplicated(idx))
    stop("lpa_var selects duplicate columns.", call. = FALSE)
  nm[idx]
}

# Plain auxiliary data must be representable as one scalar per participant.
.lpa_check_aux_columns <- function(data, label = "df") {
  valid <- vapply(data, function(v) is.atomic(v) && is.null(dim(v)) &&
                    (is.factor(v) || is.character(v) || is.logical(v) ||
                       (is.numeric(v) && !is.complex(v)) || inherits(v, c("Date", "POSIXct"))), logical(1))
  if (any(!valid)) stop(label, " has unsupported auxiliary columns: ",
                        paste(names(data)[!valid], collapse = ", "),
                        ". Convert list, matrix, complex, or other unsupported columns before fitting.", call. = FALSE)
  invisible(data)
}

# Suggested measurement type, not an automatic regression model.
# R factor/character/logical types are retained even when labels look numeric.
.lpa_covariate_info <- function(data, df_names) {
  if (!ncol(data)) return(data.frame(
    variable = character(), source = character(), r_class = character(),
    type = character(), n_unique = integer(), n_missing = integer(),
    eligible = logical(), stringsAsFactors = FALSE))
  do.call(rbind, lapply(names(data), function(nm) {
    v <- data[[nm]]
    missing <- is.na(v)
    numeric <- is.numeric(v) && !is.complex(v) && !inherits(v, c("Date", "POSIXt"))
    if (numeric) missing <- missing | !is.finite(v)
    if (is.character(v) || is.factor(v))
      missing <- missing | (!is.na(v) & !nzchar(trimws(as.character(v))))
    u <- length(unique(v[!missing]))
    type <- if (numeric && u > 10L) "continuous" else "categorical"
    # Exclude obvious identifiers and derived classification fields from
    # automatic regression candidates; retain them in the downloadable data.
    reserved <- grepl("^(id|index|row_id|LPA_row|LPA_class|LPA_name|LPA_probability|Posterior_[0-9]+|BCH_[0-9]+)$",
                      nm, ignore.case = TRUE)
    data.frame(variable = nm, source = if (nm %in% df_names) "df" else "aux_data",
               r_class = paste(class(v), collapse = "/"), type = type,
               n_unique = u, n_missing = sum(missing), eligible = !reserved && u >= 2L,
               stringsAsFactors = FALSE)
  }))
}

#' Latent Profile Analysis and Publication Report
#'
#' Fits a Gaussian mixture model using mclust and produces descriptive
#' profile tables, plots and an optional self-contained HTML report.
#' @param df Data frame or matrix. If lpa_var is NULL, every column is an
#'   LPA indicator (legacy behaviour). Otherwise df may contain mixed-type
#'   indicators and external variables, in their original participant order.
#' @param lpa_var NULL (default) uses all df columns as indicators. A character
#'   vector selects exact names, or an inclusive column range such as
#'   "SUN::GFA" (both endpoints must exist, in the input column order).
#'   A numeric vector selects positive 1-based column positions, e.g. 88:94.
#'   Selection order is respected; repeated, unknown or out-of-range columns
#'   are errors. Only selected indicators must be finite numeric columns.
#'   All unselected df columns are retained as row-aligned auxiliary data.
#' @param covariate_labels Optional named character vector of manuscript labels
#'   for external variables, e.g. c(parent_age_birth_grp = "Parent age at birth").
#'   Labels can also be edited in the browser's automatic APA report.
#' @param profile Positive integer number of profiles.
#' @param model Covariance model; defaults to EEE.
#' @param seed Random seed; caller RNG state is restored.
#' @param size_axis,size_strip Axis and facet label font sizes.
#' @param name_strip Optional profile names in original component order.
#' @param md Logical; return combined_data as a Markdown table.
#' @param web Logical; save an HTML report and open the external browser.
#' @param open_browser Logical; open the report after saving (default TRUE).
#' @param browser Optional browser executable passed to utils::browseURL.
#' @param file HTML file path; NULL creates a temporary file.
#' @param md_file Optional Markdown output path; defaults to the HTML basename.
#' @param font_family Plot font; NULL uses Malgun Gothic on Windows and sans elsewhere.
#' @param jjstat_plot Logical; additionally call legacy jjstat plotting.
#' @param plot Logical; display the combined plot.
#' @param width,height Report plot dimensions in inches.
#' @param raw_ylim,std_ylim Optional two-element display limits.
#' @param bw Logical; grayscale fills.
#' @param errorbar Error bars: none, sd or se (descriptive).
#' @param digits Decimal places in publication table.
#' @param fit_scale Fit on standardized (default) or raw indicators.
#' @param labels Named indicator-label mapping for line and bar plots.
#' @param y_limits Optional y-axis limits for the component-mean line plot.
#' @param line_types,line_colors Optional component-specific line types and colors.
#' @param aux_data Optional additional row-aligned auxiliary data. With
#'   lpa_var set, non-indicator df columns are collected automatically; this
#'   argument can still add more columns. All overlapping columns must agree
#'   and the number/order of participants must match. Omit confidential fields
#'   before calling lpa() because the full data are embedded in web reports.
#' @param cov_analysis Logical; perform signed BCH ANCOVA and regression.
#' @param outcomes Character names of continuous distal outcomes in df or aux_data.
#' @param covariates Character names of covariates in df or aux_data.
#' @param alpha Confidence interval significance level (default .05).
#' @param bch_mean_vars Character vector of additional numeric variables for
#'   descriptive signed BCH weighted means. Defaults to indicators and specified
#'   outcomes. Indicators are always included; the same row order is required.
#' @param bch_tolerance Minimum reciprocal condition number for BCH inversion.
#' @param web_editor Logical; add three interactive SVG chart editors and a combined chart to the
#'   offline HTML report, using the numeric means and descriptive SD/SE.
#'   All editable charts have mouse resize handles linked to physical output size.
#'   Browser colour/monochrome controls work on each chart and all charts.
#'   Original R images can be desaturated without changing the original PNG.
#'   Web reports always retain colour sources for reversible monochrome display.
#'   IndexedDB stores display settings; HTML exports embed a portable snapshot.
#'   Web covariates: modal multinomial logistic regression or conditional ML 3-step
#'   with a fixed classification error matrix. Non-indicator df columns and
#'   aux_data supply external variables. Missing covariates are excluded from
#'   each regression, not the original LPA. Factor, character and logical
#'   variables default to categorical; numeric variables with more than ten
#'   observed unique values default to continuous, with editable types.
#'   ML 3-step SEs are conditional on the first-stage model and error matrix.
#'   Large PNG outputs may use a lower effective DPI; SVG preserves vector sizes.
#'   Browser regression is independent of cov_analysis, which controls BCH ANCOVA.
#'   Each of the four covariate plots includes its underlying data table and
#'   Word/Excel/Markdown copy and full-precision CSV download buttons.
#'   The browser also constructs a local, deterministic APA-style Korean report
#'   with methods, coefficients, ORs, predicted probabilities and differences.
#'   The report distinguishes modal assignment and conditional ML 3-step.
#'   It does not perform global likelihood-ratio tests or inferential tests of
#'   prediction differences. Reports can be copied or downloaded as Markdown
#'   or standalone HTML without invoking a generative AI model.
#'   Web workflow is inspired by https://github.com/shoutjoy/stat_studio.
#'   ML 3-step: Vermunt, J. K. (2010). Latent class modeling with covariates:
#'   Two improved three-step approaches. Political Analysis, 18(4), 450-469.
#'   https://doi.org/10.1093/pan/mpq025
#' @param labels_on Logical; initially show supplied labels rather than codes.
#'   Labels are retained for the web editor even when this is FALSE.
#'   In HTML, profile names edited in the publication table are synchronized
#'   with the web charts, combined table, frequency table and classification
#'   viewer. Original R plots and R objects stay unchanged. Export the edited
#'   names as name_strip R code to regenerate the R plots if desired.
#' @param image_dpi Resolution of original PNG images in the report (default 300).
#' @param plot_margin Optional numeric vector of top, right, bottom, left
#'   ggplot plot margins in points. Browser white-space controls are independent.
#' @param csv_file Optional CSV path; with web=TRUE defaults to the HTML basename
#'   plus _BCH.csv.
#' @param ... Additional arguments to jjstat::lpa_profile_plot.
#' @return List containing original outputs plus profile_table, fit,
#'   classification, posterior, posterior_mean, plot_data, jjstat_result,
#'   jjstat_graph, html_file and markdown_file, plus line_plot,
#'   estimated_means_raw, BCH diagnostic objects, bch_data, profile_bch_table, profile_bch_wide_table,
#'   bch_means_raw and bch_means_std (profiles in rows, variables in columns),
#'   bch_proportion_change, bch_profile_change, bch_comparison_data,
#'   bch_comparison_report, bch_comparison_plot, bch_comparison_raw_plot,
#'   and bch_proportion_plot. The web report adds a BCH comparison directly
#'   below the wide publication table: signed weight mass / N, percentage-point
#'   differences, standardized score ranges and deterministic interpretation.
#'   Comparison graphs support before/after/overlay with fixed common axes,
#'   monochrome, five resize handles, SVG/PNG, table copy/CSV and saved settings.
#'   BCH comparison is descriptive, not an inferential test of profile stability.
#'   cov_results and csv_file. Also returns lpa_var (selected names), lpa_data,
#'   covariate_data (all external columns), covariate_info (suggested types,
#'   observed unique/missing counts, source and eligibility), categorical_vars
#'   and continuous_vars (eligible candidates by suggested type).
#'   The report includes all original rows and original df column order.
#'   The BCH ANCOVA is a continuous-outcome common-slope linear model
#'   with signed weights and individual-level sandwich covariance.
#'   Inference is conditional on estimated classification weights;
#'   it does not incorporate first-stage uncertainty.
#'   With web = TRUE, both UTF-8 files are saved and the HTML report opens
#'   in an external browser. HTML contains table copy tools, image resize
#'   handles and HTML/Markdown downloads, including embedded images.
#'   Markdown image display requires a renderer that allows inline HTML
#'   and data URI images.
#' @details Both score summaries use the same modal classification.
#' In the combined web chart, each raw/standardized panel can be resized
#' independently with its own width/height (cm) or five mouse handles.
#' Independent dimensions are re-rendered at the original text size; the
#' overall canvas expands as needed to prevent clipping. Panel settings are
#' saved with the web report and reflected in SVG and PNG exports.
#'   Standardization uses the full sample. Error bars do not account for
#'   classification uncertainty. Legacy jjstat plots independently refit.
#' @references Scrucca, L., Fop, M., Murphy, T. B., & Raftery, A. E. (2016).
#'   mclust 5: Clustering, classification and density estimation using Gaussian
#'   finite mixture models. The R Journal, 8(1), 289-317.
#'   https://doi.org/10.32614/RJ-2016-021
#' @references Asparouhov, T., & Muthen, B. (2021). Auxiliary variables in
#'   mixture modeling: Using the BCH method in Mplus to estimate a distal
#'   outcome model and an arbitrary secondary model. Mplus Web Notes 21.
#'   https://www.statmodel.com/examples/webnotes/webnote21.pdf
#' @importFrom rlang .data
#' @export
#' @examples
#' \dontrun{
#' res <- lpa(iris[, 1:4], profile = 3, model = "EEE")
#' res$profile_table
#' res$combined_plot
#' lpa(iris[, 1:4], profile = 3, web = TRUE, bw = TRUE)
#' # Select indicators from a full mixed-type data frame. Species is external.
#' res1 <- lpa(iris, lpa_var = "Sepal.Length::Petal.Width", profile = 3,
#'             model = "EEE", web = TRUE)
#' res2 <- lpa(iris, lpa_var = c("Sepal.Length", "Sepal.Width",
#'                              "Petal.Length", "Petal.Width"), profile = 3)
#' res3 <- lpa(iris, lpa_var = 1:4, profile = 3)
#' res1$lpa_var
#' res1$covariate_info
#' res1$covariate_data
#' # Nonconsecutive selection and mixed-type auto-collection:
#' res4 <- lpa(mtcars, lpa_var = c(1, 3, 4, 6), profile = 3, model = "EEE")
#' # Save both reports without opening a browser
#' res <- lpa(iris[, 1:4], profile = 3, web = TRUE,
#'            file = "iris_LPA.html", open_browser = FALSE, plot = FALSE)
#' res$html_file
#' res$markdown_file
#' res$bch_data
#' res$bch$summary
#' res$line_plot
#' # Simulated distal outcome and covariate for illustration
#' set.seed(123)
#' aux <- data.frame(age = rnorm(nrow(iris), 40, 5),
#'                   outcome = rnorm(nrow(iris), 10, 2))
#' adjusted <- lpa(iris[, 1:4], profile = 3, aux_data = aux,
#'   cov_analysis = TRUE, outcomes = "outcome", covariates = "age",
#'   web = TRUE, plot = FALSE, open_browser = FALSE)
#' adjusted$cov_results$outcome
#' lpa(iris[, 1:4], profile = 3, name_strip = c("A", "B", "C"),
#'     errorbar = "se", fit_scale = "raw", md = TRUE)
#' # Interactive publication figures with editable indicator names.
#' iris_labels <- c(Sepal.Length = "Sepal length", Sepal.Width = "Sepal width",
#'                  Petal.Length = "Petal length", Petal.Width = "Petal width")
#' report <- lpa(iris[, 1:4], profile = 3, model = "EEE", web = TRUE,
#'               web_editor = TRUE, labels = iris_labels, labels_on = TRUE,
#'               image_dpi = 300, plot = FALSE, open_browser = FALSE)
#' report$html_file
#' report$profile_bch_table
#' report$profile_bch_wide_table
#' report$bch_proportion_change
#' report$bch_profile_change
#' report$bch_comparison_data
#' cat(report$bch_comparison_report)
#' report$bch_comparison_plot
#' report$bch_comparison_raw_plot
#' report$bch_proportion_plot
#' # Pass row-aligned external variables for browser covariate analysis:
#' # report <- lpa(iris[, 1:4], profile = 3, model = "EEE",
#' #               aux_data = iris["Species"], web = TRUE, bw = TRUE)
#' report$bch_means_raw
#' report$bch_means_std
#' # Start with original variable codes; turn the labels on in the editor.
#' lpa(iris[, 1:4], profile = 3, web = TRUE, labels = iris_labels,
#'     labels_on = FALSE, bw = TRUE, plot = FALSE)
#' }
lpa <- function(df, profile = 4, model = "EEE", seed = 123,
                size_axis = 14, size_strip = 14, name_strip = NULL,
                md = FALSE, web = FALSE, file = NULL,
                jjstat_plot = FALSE, plot = TRUE, width = 12, height = 7,
                raw_ylim = NULL, std_ylim = NULL, bw = FALSE,
                errorbar = c("none", "sd", "se"), digits = 3,
                fit_scale = c("standardized", "raw"), ...,
                open_browser = TRUE, browser = NULL, md_file = NULL,
                font_family = NULL, labels = NULL, y_limits = NULL,
                line_types = NULL, line_colors = NULL, aux_data = NULL,
                cov_analysis = FALSE, outcomes = NULL, covariates = NULL,
                alpha = .05, bch_tolerance = 1e-8, csv_file = NULL,
                image_dpi = 300, plot_margin = NULL, web_editor = TRUE,
                labels_on = TRUE, bch_mean_vars = NULL, lpa_var = NULL,
                covariate_labels = NULL) {
  # 1. Validate input and dependencies
  if (!is.logical(web_editor) || length(web_editor) != 1L || is.na(web_editor))
    stop("web_editor must be TRUE or FALSE.")
  if (!is.logical(labels_on) || length(labels_on) != 1L || is.na(labels_on))
    stop("labels_on must be TRUE or FALSE.")
  if (!is.logical(cov_analysis) || length(cov_analysis)!=1L || is.na(cov_analysis))
    stop("cov_analysis must be TRUE or FALSE.")
  if (cov_analysis && (!is.character(outcomes) || !is.character(covariates) ||
                       anyNA(outcomes) || anyNA(covariates))) stop("outcomes and covariates must be character vectors.")
  if (!is.null(plot_margin) && (!is.numeric(plot_margin) || length(plot_margin)!=4L ||
                                any(!is.finite(plot_margin)) || any(plot_margin<0))) stop("plot_margin requires four nonnegative values: top, right, bottom, left.")
  if (!is.numeric(image_dpi) || length(image_dpi)!=1L || !is.finite(image_dpi) || image_dpi <= 0)
    stop("image_dpi must be positive and finite.")
  model <- match.arg(model, c("EII", "VII", "EEI", "VEI", "EVI", "VVI",
                              "EEE", "EVE", "VEE", "VVE", "EEV", "VEV", "EVV", "VVV"))
  errorbar <- match.arg(errorbar)
  fit_scale <- match.arg(fit_scale)
  pkgs <- c("mclust", "ggplot2", "cowplot", "tibble")
  if (md) pkgs <- c(pkgs, "knitr")
  if (web) pkgs <- c(pkgs, "base64enc", "jsonlite")
  if (jjstat_plot) pkgs <- c(pkgs, "jjstat")
  for (p in unique(pkgs)) if (!requireNamespace(p, quietly = TRUE))
    stop("Required package: ", p)
  # Split the full input into LPA indicators and external variables.
  # Keep original column order in dat, and selection order in x.
  selected_vars <- .lpa_select_columns(df, lpa_var)
  full_df <- as.data.frame(df, stringsAsFactors = FALSE)
  x <- full_df[, selected_vars, drop = FALSE]
  if (ncol(x) < 2L || nrow(x) < 3L)
    stop("Select at least two LPA indicators and three observations.")
  bad_type <- !vapply(x, function(v) is.numeric(v) && !is.complex(v) &&
                        is.null(dim(v)) && !inherits(v, c("Date", "POSIXt")), logical(1))
  if (any(bad_type)) stop("LPA indicators must be numeric: ",
                          paste(names(x)[bad_type], collapse = ", "))
  bad_missing <- !vapply(x, function(v) all(is.finite(v)), logical(1))
  if (any(bad_missing)) stop("LPA indicators contain missing/nonfinite values: ",
                             paste(names(x)[bad_missing], collapse = ", "),
                             ". Clean indicators first; auxiliary missing values are allowed.")
  .lpa_check_aux_columns(full_df[, setdiff(names(full_df), selected_vars), drop = FALSE])
  # Merge extra auxiliary columns before fitting, without duplicating df fields.
  dat <- full_df
  if (!is.null(aux_data)) {
    if (!is.data.frame(aux_data) && !is.matrix(aux_data))
      stop("aux_data must be a data frame or matrix.")
    aux_data <- as.data.frame(aux_data, stringsAsFactors = FALSE)
    if (nrow(aux_data) != nrow(dat) || anyNA(names(aux_data)) ||
        any(!nzchar(names(aux_data))) || anyDuplicated(names(aux_data)))
      stop("aux_data must have the same N rows and nonempty, unique names.")
    .lpa_check_aux_columns(aux_data, "aux_data")
    for (v in intersect(names(dat), names(aux_data))) {
      if (!isTRUE(all.equal(dat[[v]], aux_data[[v]], check.attributes = FALSE)))
        stop("Overlapping columns differ or rows are not aligned: ", v)
    }
    dat <- cbind(dat, aux_data[, setdiff(names(aux_data), names(dat)), drop = FALSE])
  }
  covariate_data <- dat[, setdiff(names(dat), selected_vars), drop = FALSE]
  covariate_info <- .lpa_covariate_info(covariate_data, names(full_df))
  if (!is.null(covariate_labels)) {
    if (!is.character(covariate_labels) || is.null(names(covariate_labels)) ||
        anyNA(names(covariate_labels)) || any(!nzchar(names(covariate_labels))) ||
        anyDuplicated(names(covariate_labels)) || anyNA(covariate_labels))
      stop("covariate_labels must be a named character vector with unique names and nonmissing labels.")
  }
  covariate_info$report_label <- covariate_info$variable
  if (length(covariate_labels)) {
    match_label <- match(covariate_info$variable, names(covariate_labels))
    has_label <- !is.na(match_label)
    covariate_info$report_label[has_label] <- unname(covariate_labels[match_label[has_label]])
    blank <- !nzchar(trimws(covariate_info$report_label))
    covariate_info$report_label[blank] <- covariate_info$variable[blank]
  }
  categorical_vars <- covariate_info$variable[covariate_info$eligible & covariate_info$type == "categorical"]
  continuous_vars <- covariate_info$variable[covariate_info$eligible & covariate_info$type == "continuous"]
  if (any(vapply(x, stats::sd, numeric(1)) <= 0)) stop("Constant indicator detected.")
  if (anyDuplicated(names(x)) || any(names(x) %in% c("Profile", "Freq", "prop", "data")))
    stop("Indicator names must be unique and not reserved.")
  if (length(profile) != 1L || !is.numeric(profile) || !is.finite(profile) ||
      profile != floor(profile) || profile < 1 || profile >= nrow(x)) stop("Invalid profile count.")
  if (length(digits) != 1L || !is.numeric(digits) || !is.finite(digits) ||
      digits != floor(digits) || digits < 0 || digits > 15) stop("Invalid digits.")
  if (is.null(font_family)) font_family <- if (.Platform$OS.type == "windows") "Malgun Gothic" else "sans"
  if (!is.character(font_family) || length(font_family) != 1L || is.na(font_family))
    stop("font_family must be a single font name.")
  # Register the selected font for Windows GDI devices; ragg uses system fonts.
  if (.Platform$OS.type == "windows" && !font_family %in% c("sans", "serif", "mono")) {
    do.call(grDevices::windowsFonts, stats::setNames(list(grDevices::windowsFont(font_family)), font_family))
  }
  if (!is.numeric(width) || length(width) != 1L || !is.finite(width) || width <= 0 ||
      !is.numeric(height) || length(height) != 1L || !is.finite(height) || height <= 0)
    stop("width and height must be positive finite numbers.")
  G <- as.integer(profile); N <- nrow(x); vars <- names(x)
  all_labels <- stats::setNames(.lpa_indicator_labels(vars, labels), vars)
  display_vars <- if (labels_on) unname(all_labels) else vars
  label_map <- stats::setNames(display_vars, vars)
  ids <- paste0("profile_", seq_len(G))
  if (is.null(name_strip)) name_strip <- rep("-", G)
  if (length(name_strip) != G || anyNA(name_strip)) stop("name_strip must contain one name per profile.")
  name_strip <- as.character(name_strip)
  # 2. Preserve RNG state and fit the model
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = .GlobalEnv)
  on.exit(if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv) else
    if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
      rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
  set.seed(seed)
  z <- as.data.frame(scale(x))
  fit <- mclust::Mclust(if (fit_scale == "raw") x else z,
                        G = G, modelNames = model, verbose = FALSE)
  if (is.null(fit) || is.null(fit$classification) || fit$G != G) stop("Model fitting failed.")
  cls <- fit$classification
  if (length(cls) != N || anyNA(cls) || !all(cls %in% seq_len(G))) stop("Invalid classification.")
  freq <- tabulate(cls, nbins = G)
  pf <- data.frame(Profile = ids, Freq = freq, prop = freq/N)
  # 3. Use identical classification for raw and standardized scores
  means <- function(dat) {
    m <- t(vapply(seq_len(G), function(g) {
      if (!freq[g]) rep(NA_real_, length(vars)) else colMeans(dat[cls == g, , drop = FALSE])
    }, numeric(length(vars))))
    colnames(m) <- vars
    m
  }
  rm <- means(x); sm <- means(z)
  raw <- data.frame(pf, rm, check.names = FALSE)
  std <- data.frame(pf, sm, check.names = FALSE)
  combined <- rbind(data.frame(data = "raw", raw, check.names = FALSE),
                    data.frame(data = "stand", std, check.names = FALSE))
  combined$prop <- NULL
  # 4. Transposed publication table
  fmt <- function(v, d) ifelse(is.na(v), "-", formatC(v, digits = d, format = "f"))
  values <- rbind(name_strip, as.character(freq), fmt(100*freq/N, 2),
                  matrix(fmt(t(rm), digits), nrow = length(vars), ncol = G),
                  matrix(fmt(t(sm), digits), nrow = length(vars), ncol = G))
  pt <- data.frame(Group = c("\uba85\uce6d", "\ubd84\ub958", "\ubd84\ub958", rep("\ube44\ud45c\uc900\ud654", length(vars)), rep("\ud45c\uc900\ud654", length(vars))),
                   Content = c("Name", "\ube48\ub3c4(n)", "\ube44\uc728(%)", display_vars, display_vars), values, check.names = FALSE)
  names(pt) <- c("\uad6c\ubd84", "\ub0b4\uc6a9", paste0("\ud504\ub85c\ud30c\uc77c", seq_len(G)))
  # 5. Descriptive statistics and error bars
  pd <- function(dat, m, type) do.call(rbind, lapply(seq_len(G), function(g) {
    s <- if (freq[g] > 1L) vapply(dat[cls == g, , drop = FALSE], stats::sd, numeric(1)) else rep(NA_real_, length(vars))
    data.frame(Scale = type, Profile = ids[g], Variable = vars, Mean = m[g, ], SD = s,
               SE = if (freq[g]) s/sqrt(freq[g]) else NA_real_, N = freq[g], row.names = NULL)
  }))
  plot_data <- rbind(pd(x, rm, "Raw"), pd(z, sm, "Std"))
  profile_labels <- ifelse(name_strip == "-", ids, paste(ids, name_strip, sep = ": "))
  plot_data$Profile <- factor(plot_data$Profile, levels = ids, labels = profile_labels)
  plot_data$Variable <- factor(plot_data$Variable, levels = vars)
  e <- switch(errorbar, none = 0, sd = plot_data$SD, se = plot_data$SE)
  plot_data$Lower <- plot_data$Mean - e; plot_data$Upper <- plot_data$Mean + e
  make_plot <- function(type, ylim, monochrome = bw) {
    d <- plot_data[plot_data$Scale == type, ]
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$Variable, y = .data$Mean, fill = .data$Variable, group = 1)) +
      ggplot2::geom_col(colour = "grey30", linewidth = .2) +
      ggplot2::geom_line(colour = "black", na.rm = TRUE) +
      ggplot2::geom_point(colour = "black", size = 2, na.rm = TRUE) +
      ggplot2::scale_x_discrete(labels = label_map) +
      ggplot2::facet_wrap(~Profile, ncol = 2, drop = FALSE) + ggplot2::theme_bw(base_family = font_family) +
      ggplot2::labs(title = if (type == "Raw") "Raw score of the average of LPA" else "Standardized score of the average of LPA",
                    x = NULL, y = if (type == "Raw") "Raw Score" else "Z-Score") +
      ggplot2::theme(strip.text = ggplot2::element_text(size = size_strip),
                     axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = .5, size = size_axis,
                                                         face = "bold", margin = ggplot2::margin(t = 4, b = 4)),
                     plot.margin = ggplot2::margin(t = 12, r = 16, b = 22, l = 16, unit = "pt"),
                     legend.position = "top", legend.title = ggplot2::element_blank())
    if (errorbar != "none") p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$Lower, ymax = .data$Upper), width = .15, na.rm = TRUE)
    if (type == "Std") p <- p + ggplot2::geom_hline(yintercept = 0, linetype = "dashed")
    if (monochrome) {
      p <- p + ggplot2::scale_fill_grey(start = .25, end = .9, labels = label_map)
    } else {
      p <- p + ggplot2::scale_fill_discrete(labels = label_map)
    }
    if (!is.null(ylim)) p <- p + ggplot2::coord_cartesian(ylim = ylim)
    p
  }
  raw_plot <- make_plot("Raw", raw_ylim); scaled_plot <- make_plot("Std", std_ylim)
  combined_plot <- cowplot::plot_grid(raw_plot, scaled_plot, labels = c("(a)", "(b)"), ncol = 2, align = "h")
  if (!is.null(plot_margin)) {
    mt <- ggplot2::theme(plot.margin = ggplot2::margin(t=plot_margin[1],r=plot_margin[2],
                                                       b=plot_margin[3],l=plot_margin[4],unit="pt"))
    combined_plot <- combined_plot + mt
    raw_plot <- raw_plot + mt
    scaled_plot <- scaled_plot + mt
  }
  if (plot) print(combined_plot)
  # 6. Optional legacy visualization (independent fit)
  legacy <- NULL
  if (jjstat_plot) legacy <- tryCatch(jjstat::lpa_profile_plot(data = x, n_profiles = G, model_name = model, seed = seed, ...),
                                      error = function(e) { warning("Legacy plot failed: ", conditionMessage(e)); NULL })
  # 7. Posterior probability and classification
  posterior <- matrix(fit$z, nrow = N, ncol = G, dimnames = list(NULL, ids))
  posterior_mean <- t(vapply(seq_len(G), function(g) if (freq[g]) colMeans(posterior[cls == g, , drop = FALSE]) else rep(NA_real_, G), numeric(G)))
  dimnames(posterior_mean) <- list(ids, ids)
  classification <- data.frame(Profile = ids[cls], Name = name_strip[cls], Probability = apply(posterior, 1, max))
  # 7b. Estimated component means in the original scale; no extra fitting.
  mu <- matrix(fit$parameters$mean, nrow = length(vars), ncol = G,
               dimnames = list(vars, ids))
  if (fit_scale == "standardized") {
    mu <- sweep(mu, 1L, vapply(x, stats::sd, numeric(1)), "*")
    mu <- sweep(mu, 1L, colMeans(x), "+")
  }
  line_plot <- lpa_mclust_plot(list(estimated_means_raw = mu, profile_names = name_strip),
                               labels = if (labels_on) labels else NULL, y_limits = if (is.null(y_limits)) raw_ylim else y_limits,
                               bw = bw, line_types = line_types, line_colors = line_colors,
                               font_family = font_family, size_axis = size_axis)
  if (!is.null(plot_margin)) line_plot <- line_plot + mt
  if (plot) print(line_plot)

  # 7c. Correct modal classification error and maintain original row order.
  bch <- lpa_bch_weights(fit, tolerance = bch_tolerance)
  # dat already contains the full df and optional extra auxiliary columns.
  # Class and posterior fields never overwrite input columns.
  posterior_export <- posterior
  colnames(posterior_export) <- paste0("Posterior_", seq_len(G))
  class_data <- data.frame(LPA_row = seq_len(N), LPA_class = cls,
                           LPA_name = name_strip[cls], LPA_probability = apply(posterior, 1L, max),
                           posterior_export, bch$weights, check.names = FALSE)
  if (length(intersect(names(dat), names(class_data)))) stop("Input contains reserved LPA/Posterior/BCH column names.")
  bch_data <- data.frame(dat, class_data, check.names = FALSE)
  cov_results <- NULL
  if (cov_analysis) {
    if (!length(outcomes) || !length(covariates))
      stop("For cov_analysis=TRUE, provide outcomes and covariates (column names in df or aux_data).")
    if (length(intersect(c(outcomes,covariates),vars)))
      warning("Indicators used to define profiles are included in the auxiliary model; interpret as exploratory, not independent distal effects.", call. = FALSE)
    if (bch$status != "ok") {
      cov_results <- stats::setNames(lapply(outcomes, function(y) list(status = bch$status)), outcomes)
    } else cov_results <- .lpa_bch_cov(dat, bch$weights, outcomes, covariates,
                                       alpha = alpha, tolerance = bch_tolerance)
  }

  # 7d. Classification-error corrected descriptive means with signed BCH weights.
  # Finite observations are selected per variable. A nonpositive or numerically
  # cancelling denominator is not estimable. These are not model parameter means.
  if (is.null(bch_mean_vars)) bch_mean_vars <- unique(c(vars, outcomes))
  if (!is.character(bch_mean_vars) || anyNA(bch_mean_vars) ||
      any(!bch_mean_vars %in% names(dat)))
    stop("bch_mean_vars must name numeric columns in df or aux_data.")
  bch_mean_vars <- unique(c(vars, bch_mean_vars))
  if (!all(vapply(dat[bch_mean_vars], is.numeric, logical(1))))
    stop("BCH mean variables must be numeric.")
  signed_means <- function(d) {
    ans <- matrix(NA_real_, nrow = G, ncol = ncol(d),
                  dimnames = list(ids, names(d)))
    if (!identical(bch$status, "ok")) return(ans)
    for (j in seq_along(d)) {
      v <- d[[j]]
      keep <- is.finite(v)
      if (!any(keep)) next
      w <- bch$weights[keep, , drop = FALSE]
      denom <- colSums(w)
      mass <- colSums(abs(w))
      ok <- is.finite(denom) & denom > 0 & denom > bch_tolerance * mass
      estimate <- drop(crossprod(w, v[keep]))
      ans[ok, j] <- estimate[ok] / denom[ok]
    }
    ans[!is.finite(ans)] <- NA_real_
    ans
  }
  bch_means_raw <- signed_means(dat[bch_mean_vars])
  bch_means_std <- signed_means(z)
  # Keep numeric means separately; the publication table shares the original
  # transposed table's formatted columns, profile order and profile name row.
  bch_rows <- function(group, content, values) {
    values <- as.matrix(values)
    a <- data.frame(group = rep(group, length(content)), content = content,
                    matrix(fmt(values, digits), nrow = length(content), ncol = G),
                    check.names = FALSE)
    names(a) <- names(pt)
    a
  }
  profile_bch_table <- rbind(
    pt,
    bch_rows("BCH weight", c("BCH_sum", "BCH_mean"),
             rbind(bch$summary$BCH_sum, bch$summary$BCH_mean)),
    bch_rows("BCH \ube44\ud45c\uc900\ud654", display_vars, t(bch_means_raw[, vars, drop = FALSE])),
    bch_rows("BCH \ud45c\uc900\ud654", display_vars, t(bch_means_std))
  )
  extra_bch_vars <- setdiff(bch_mean_vars, vars)
  if (length(extra_bch_vars)) {
    profile_bch_table <- rbind(profile_bch_table,
                               bch_rows("BCH Auxiliary", extra_bch_vars,
                                        t(bch_means_raw[, extra_bch_vars, drop = FALSE])))
  }
  # Covariate-adjusted means can be added if a secondary model was requested.
  if (length(cov_results)) {
    adjusted <- do.call(rbind, lapply(cov_results, function(a) {
      if (!identical(a$status, "ok")) return(rep(NA_real_, G))
      a$adjusted_means$Estimate[match(ids, a$adjusted_means$Term)]
    }))
    profile_bch_table <- rbind(profile_bch_table,
                               bch_rows("BCH Adjusted", names(cov_results), adjusted))
  }

  # Side-by-side publication view: the same indicator/scale is represented
  # exactly once, with modal means on the left and BCH estimates on the right.
  bch_panel <- rbind(name_strip, fmt(bch$summary$BCH_sum, digits),
                     fmt(100 * bch$summary$BCH_sum / N, 2),
                     matrix(fmt(t(bch_means_raw[, vars, drop = FALSE]), digits), nrow = length(vars), ncol = G),
                     matrix(fmt(t(bch_means_std), digits), nrow = length(vars), ncol = G))
  profile_bch_wide_table <- cbind(pt, as.data.frame(bch_panel, stringsAsFactors = FALSE))
  names(profile_bch_wide_table) <- c(names(pt), paste0("BCH ", names(pt)[-(1:2)]))
  # Extra right-hand-only rows are distinct from the indicator means.
  wide_extra <- function(group, content, right) {
    out <- data.frame(group, content, matrix("-", nrow = length(content), ncol = G),
                      matrix(fmt(right, digits), nrow = length(content), ncol = G), check.names = FALSE)
    names(out) <- names(profile_bch_wide_table)
    out
  }
  profile_bch_wide_table <- rbind(profile_bch_wide_table,
                                  wide_extra("BCH weight", "BCH_mean", matrix(bch$summary$BCH_mean, nrow = 1L)))
  if (length(extra_bch_vars)) profile_bch_wide_table <- rbind(profile_bch_wide_table,
                                                              wide_extra("BCH \ube44\ud45c\uc900\ud654 (\uc678\ubd80\ubcc0\uc218)", extra_bch_vars,
                                                                         t(bch_means_raw[, extra_bch_vars, drop = FALSE])))
  if (length(cov_results)) profile_bch_wide_table <- rbind(profile_bch_wide_table,
                                                           wide_extra("BCH \uc870\uc815\ud3c9\uade0", names(cov_results), adjusted))


  # 7e. BCH comparison on the identical sample and standardization scale.
  # Signed BCH weights are not case counts or independent observations.
  bch_proportion_change <- data.frame(Profile = ids, Name = name_strip,
                                      Modal_n = freq, BCH_sum = bch$summary$BCH_sum,
                                      Before_pct = 100 * freq / N, After_pct = 100 * bch$summary$BCH_sum / N)
  bch_proportion_change$Delta_pp <- with(bch_proportion_change, After_pct - Before_pct)
  safe_stat <- function(v, fun) if (length(v) && all(is.finite(v))) fun(v) else NA_real_
  top_vars <- function(v) {
    if (!all(is.finite(v))) return(NA_character_)
    paste(vars[abs(v - max(v)) <= 1e-8], collapse = ", ")
  }
  bch_profile_change <- do.call(rbind, lapply(seq_len(G), function(g) {
    a <- as.numeric(sm[g, ]); b <- as.numeric(bch_means_std[g, ])
    delta <- b - a
    data.frame(Profile = ids[g], Name = name_strip[g],
               Before_min = safe_stat(a, min), Before_max = safe_stat(a, max),
               After_min = safe_stat(b, min), After_max = safe_stat(b, max),
               Before_mean = safe_stat(a, mean), After_mean = safe_stat(b, mean),
               Top_before = top_vars(a), Top_after = top_vars(b),
               Max_abs_delta = safe_stat(abs(delta), max),
               Max_change_variable = if (all(is.finite(delta))) paste(vars[abs(abs(delta) - max(abs(delta))) <= 1e-8], collapse = ", ") else NA_character_)
  }))
  bch_comparison_data <- do.call(rbind, lapply(c("raw", "std"), function(sc) {
    a <- if (sc == "raw") rm else sm
    b <- if (sc == "raw") bch_means_raw[, vars, drop = FALSE] else bch_means_std
    do.call(rbind, lapply(seq_len(G), function(g) {
      data.frame(Profile = ids[g], Name = name_strip[g], Variable = vars,
                 Label = display_vars, Scale = sc, Before = as.numeric(a[g, ]),
                 After = as.numeric(b[g, ]), Delta = as.numeric(b[g, ] - a[g, ]))
    }))
  }))
  # Keep the compare plots separate from the existing profile plots.
  display_names <- paste0("P", seq_len(G), ifelse(name_strip == "-", "", paste0(" (", name_strip, ")")))
  compare_long <- do.call(rbind, lapply(c("Before", "After"), function(stage) {
    d <- bch_comparison_data
    d$Stage <- factor(stage, levels = c("Before", "After"))
    d$Mean <- d[[stage]]
    d$Variable <- factor(d$Variable, levels = vars)
    d$Group <- factor(display_names[match(d$Profile, ids)], levels = display_names)
    d
  }))
  share_long <- do.call(rbind, lapply(c("Before", "After"), function(stage) {
    data.frame(Profile = factor(display_names, levels = display_names),
               Stage = factor(stage, levels = c("Before", "After")),
               Percent = bch_proportion_change[[paste0(stage, "_pct")]])
  }))
  compare_plot <- function(sc) {
    d <- compare_long[compare_long$Scale == sc, ]
    p <- ggplot2::ggplot(d, ggplot2::aes(x = Variable, y = Mean,
                                         colour = Group, linetype = Stage, shape = Stage, group = interaction(Group, Stage))) +
      ggplot2::geom_line(na.rm = TRUE, linewidth = .8) +
      ggplot2::geom_point(na.rm = TRUE, size = 2.5, fill = "white") +
      ggplot2::scale_x_discrete(labels = stats::setNames(display_vars, vars)) +
      ggplot2::scale_linetype_manual(values = c(Before = "dashed", After = "solid")) +
      ggplot2::scale_shape_manual(values = c(Before = 1, After = 16)) +
      ggplot2::theme_bw(base_family = if (is.null(font_family)) "" else font_family) +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1),
                     plot.margin = ggplot2::margin(25, 30, 35, 30)) +
      ggplot2::labs(x = NULL, y = if (sc == "std") "Z-score" else "Raw score",
                    colour = "Profile", linetype = "BCH", shape = "BCH")
    if (sc == "std") p <- p + ggplot2::geom_hline(yintercept = 0, linetype = "dotted", colour = "grey50")
    if (bw) p <- p + ggplot2::scale_colour_grey(start = .15, end = .7)
    p
  }
  bch_comparison_plot <- compare_plot("std")
  bch_comparison_raw_plot <- compare_plot("raw")
  bch_proportion_plot <- ggplot2::ggplot(share_long, ggplot2::aes(Profile, Percent, fill = Stage)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = .8), width = .7, na.rm = TRUE) +
    ggplot2::scale_fill_manual(values = if (bw) c(Before = "grey75", After = "grey25") else c(Before = "#a4bdce", After = "#25708b")) +
    ggplot2::theme_bw(base_family = if (is.null(font_family)) "" else font_family) + ggplot2::labs(x = NULL, y = "Percent (%)", fill = "BCH") +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 20, hjust = 1),
                   plot.margin = ggplot2::margin(25, 30, 35, 30))
  # Text report uses full precision; no statistical equivalence test is implied.
  pp <- bch_proportion_change$Delta_pp
  bch_comparison_report <- if (all(is.finite(pp))) {
    paste0("BCH \uac00\uc911\uce58 \uc801\uc6a9 \ud6c4 ", sum(pp >= .005), "\uac1c \ud504\ub85c\ud30c\uc77c\uc758 \uac00\uc911 \ube44\uc728\uc774 \uc99d\uac00\ud558\uace0 ",
           sum(pp <= -.005), "\uac1c\uac00 \uac10\uc18c\ud558\uc600\ub2e4. \ucd5c\ub300 \uc808\ub300 \ubcc0\ud654\ub294 ",
           sprintf("%.2f", max(abs(pp))), "%p (", paste(display_names[abs(abs(pp)-max(abs(pp))) <= 1e-8], collapse = ", "), ")\uc774\ub2e4. ")
  } else "BCH \uac00\uc911 \ube44\uc728\uc744 \uc0b0\ucd9c\ud560 \uc218 \uc5c6\ub294 \ud504\ub85c\ud30c\uc77c\uc774 \uc788\ub2e4. "
  complete <- is.finite(bch_profile_change$Max_abs_delta)
  if (any(complete)) {
    stable <- sum(bch_profile_change$Top_before[complete] == bch_profile_change$Top_after[complete])
    bch_comparison_report <- paste0(bch_comparison_report,
                                    "\ube44\uad50 \uac00\ub2a5\ud55c ", sum(complete), "\uac1c \ud504\ub85c\ud30c\uc77c \uc911 ", stable,
                                    "\uac1c\uc5d0\uc11c \ucd5c\uace0 \ud3c9\uade0 \uc9c0\ud45c\uac00 \ub3d9\uc77c\ud558\uc600\ub2e4. \ucd5c\ub300 \uc808\ub300 \ud45c\uc900\ud654 \ud3c9\uade0 \ubcc0\ud654\ub294 ",
                                    sprintf("%.3f", max(bch_profile_change$Max_abs_delta[complete])), "\uc774\ub2e4. ")
  }
  bch_comparison_report <- paste0(bch_comparison_report,
                                  if (any(bch_proportion_change$BCH_sum <= 0, na.rm = TRUE))
                                    "0 \uc774\ud558\uc758 BCH \uac00\uc911\uce58 \ud569\uc774 \uc788\uc5b4 \ud574\ub2f9 \uac00\uc911 \ube44\uc728\uc740 \uc77c\ubc18\uc801\uc778 \ud655\ub960\ub85c \ud574\uc11d\ud560 \uc218 \uc5c6\ub2e4. " else "",
                                  "\uc774\ub294 \ub3d9\uc77c\ud55c \ud45c\ubcf8\uc5d0 \ub300\ud55c \uae30\uc220\uc801 \ube44\uad50\uc774\uba70, \ubcc0\ud654\uc758 \uc720\uc758\uc131\uc774\ub098 \ud504\ub85c\ud30c\uc77c\uc758 \ub3d9\uc77c\uc131\uc774 \uac80\uc99d\ub41c \uac83\uc740 \uc544\ub2c8\ub2e4.")

  # 8. Export a self-contained HTML report and a matching Markdown file.
  html_file <- markdown_file <- csv_path <- NULL
  if (web) {
    if (is.null(file)) file <- tempfile("LPA_", fileext = ".html")
    if (!is.character(file) || length(file) != 1L || is.na(file) || !nzchar(file))
      stop("file must be a nonempty HTML file path.")
    file <- path.expand(file)
    if (!grepl("\\.html?$", file, ignore.case = TRUE)) file <- paste0(file, ".html")
    if (is.null(md_file)) md_file <- paste0(tools::file_path_sans_ext(file), ".md")
    if (!is.character(md_file) || length(md_file) != 1L || is.na(md_file) || !nzchar(md_file))
      stop("md_file must be a nonempty Markdown file path.")
    md_file <- path.expand(md_file)
    if (!grepl("\\.md$", md_file, ignore.case = TRUE)) md_file <- paste0(md_file, ".md")
    if (is.null(csv_file)) csv_file <- paste0(tools::file_path_sans_ext(file), "_BCH.csv")
    if (!is.character(csv_file) || length(csv_file) != 1L || is.na(csv_file) || !nzchar(csv_file))
      stop("csv_file must be a nonempty CSV path.")
    csv_file <- path.expand(csv_file)
    if (!grepl("\\.csv$", csv_file, ignore.case = TRUE)) csv_file <- paste0(csv_file, ".csv")
    # Do not rely on the active Windows code page or on writeLines conversion.
    # The script contains ASCII-only literals with Unicode escapes for Korean.
    write_utf8 <- function(path, value) {
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      value <- enc2utf8(paste(value, collapse = "\n"))
      if (!validUTF8(value)) stop("Report contains invalid UTF-8 text.")
      con <- base::file(path, open = "wb")
      on.exit(close(con), add = TRUE)
      writeBin(c(as.raw(c(239L, 187L, 191L)), charToRaw(value)), con)
      invisible(path)
    }
    esc <- function(v) {
      v <- enc2utf8(as.character(v))
      v <- gsub("&", "&amp;", v, fixed = TRUE)
      v <- gsub("<", "&lt;", v, fixed = TRUE)
      v <- gsub(">", "&gt;", v, fixed = TRUE)
      v <- gsub('"', "&quot;", v, fixed = TRUE)
      v <- gsub("'", "&#39;", v, fixed = TRUE)
      v
    }
    # Render the same formatted cell values into HTML and Markdown.
    table_values <- function(d) {
      cells <- lapply(d, function(v) {
        if (is.numeric(v)) {
          v <- ifelse(is.na(v), "-", format(round(v, digits), trim = TRUE,
                                            scientific = FALSE, digits = 15))
        } else {
          v <- ifelse(is.na(v), "-", as.character(v))
        }
        enc2utf8(v)
      })
      ans <- do.call(cbind, unname(cells))
      colnames(ans) <- enc2utf8(names(d))
      ans
    }
    md_cell <- function(v) {
      v <- gsub("&", "&amp;", v, fixed = TRUE)
      v <- gsub("<", "&lt;", v, fixed = TRUE)
      v <- gsub(">", "&gt;", v, fixed = TRUE)
      v <- gsub("\\", "\\\\", v, fixed = TRUE)
      v <- gsub("|", "\\|", v, fixed = TRUE)
      v <- gsub("\r\n|\r|\n", "<br>", v)
      v
    }
    md_row <- function(v) paste0("| ", paste(md_cell(v), collapse = " | "), " |")
    md_table <- function(mat) {
      paste(c(md_row(colnames(mat)),
              paste0("| ", paste(rep("---", ncol(mat)), collapse = " | "), " |"),
              if (nrow(mat)) apply(mat, 1L, md_row)), collapse = "\n")
    }
    html_table <- function(mat, merge_first = FALSE, table_id = NULL) {
      row <- function(v, tag) paste0("<tr>", paste0("<", tag, ">", esc(v),
                                                    "</", tag, ">", collapse = ""), "</tr>")
      body <- if (!nrow(mat)) "" else if (!merge_first) paste(apply(mat,1L,row,tag="td"),collapse="") else {
        runs <- rle(mat[,1L]); starts <- cumsum(c(1L,utils::head(runs$lengths,-1L)))
        paste(vapply(seq_len(nrow(mat)),function(i) {
          k <- match(i,starts)
          first <- if (!is.na(k)) paste0('<td rowspan="',runs$lengths[k],'">',esc(mat[i,1L]),'</td>') else ""
          paste0("<tr>",first,paste0("<td>",esc(mat[i,-1L]),"</td>",collapse=""),"</tr>")
        },character(1)),collapse="")
      }
      paste0('<div class="table-tools"><button type="button" data-copy="rich">\ud45c \ubcf5\uc0ac (Word)</button>',
             '<button type="button" data-copy="tsv">\ud45c \ubcf5\uc0ac (Excel)</button>',
             '<button type="button" data-copy="md">Markdown \ubcf5\uc0ac</button>',
             '<span class="status" role="status" aria-live="polite"></span></div>',
             '<div class="table-scroll"><table', if (!is.null(table_id)) paste0(' id="', esc(table_id), '"') else "", '><thead>', row(colnames(mat), "th"),
             '</thead><tbody>', body, '</tbody></table></div>')
    }
    title <- "\uc7a0\uc7ac\ud504\ub85c\ud30c\uc77c \ubd84\uc11d \uacb0\uacfc"
    metadata <- paste0("\ubaa8\ud615: ", model, " | \ud504\ub85c\ud30c\uc77c \uc218: ", G, " | N = ", N,
                       " | \ucd94\uc815 \ucc99\ub3c4: ", fit_scale)
    html_parts <- character()
    md_parts <- c(paste0("# ", title), metadata)
    add_section <- function(heading, html, markdown) {
      html_parts <<- c(html_parts, paste0("<section><h2>", esc(heading), "</h2>", html, "</section>"))
      md_parts <<- c(md_parts, paste0("## ", heading), markdown)
    }
    add_table <- function(heading, d, merge_first = FALSE, table_id = NULL) {
      mat <- table_values(d)
      add_section(heading, html_table(mat, merge_first, table_id), md_table(mat))
    }
    summary_txt <- paste(utils::capture.output(summary(fit)), collapse = "\n")
    add_section("1. \ubaa8\ud615 \uc694\uc57d", paste0("<pre>", esc(summary_txt), "</pre>"),
                paste0("```text\n", summary_txt, "\n```"))
    name_note <- "\uba85\uce6d \ud589\uc744 \ud074\ub9ad\ud558\uc5ec \uc774\ub984\uc744 \uc785\ub825\ud558\uba74 \uc6f9 \ud3b8\uc9d1\ud615 \uadf8\ub798\ud504, \ube48\ub3c4\ud45c, \ud558\ub2e8 \ud1b5\ud569\ud45c\uc640 \uc6f9 \ub2e4\uc6b4\ub85c\ub4dc \ub370\uc774\ud130\uc5d0 \ubc18\uc601\ub429\ub2c8\ub2e4. R\uc5d0\uc11c \uba3c\uc800 \uc0dd\uc131\ud55c \uc6d0\ubcf8 \uadf8\ub9bc\uc740 \uadf8\ub300\ub85c \uc720\uc9c0\ub429\ub2c8\ub2e4."
    add_section("2. \ud504\ub85c\ud30c\uc77c\ubcc4 \ud2b9\uc131 (\ub17c\ubb38\uc6a9 \uc804\uce58\ud45c)",
                paste0('<p class="note">', esc(name_note), '</p>',
                       '<div class="profile-name-tools"><button id="profile-name-reset" type="button">\ubd84\uc11d \uc2dc \ud504\ub85c\ud30c\uc77c \uba85\uce6d \ubcf5\uc6d0</button>',
                       '<button id="profile-names-r" type="button">name_strip R \ucf54\ub4dc \uc800\uc7a5</button></div>',
                       html_table(table_values(pt), TRUE, "profile-table")),
                md_table(table_values(pt)))
    add_table("3. \ube48\ub3c4 \ubc0f \ube44\uc728", transform(pf, Name = name_strip, Percent = round(100 * prop, 2)), table_id = "profile-freq-table")
    named_profile_table <- function(d, id_col = "Profile") {
      name_col <- utils::tail(make.unique(c(names(d), "Profile_name")), 1L)
      d[[name_col]] <- name_strip[match(d[[id_col]], ids)]
      # Place the display name immediately after the original ID column.
      ord <- append(seq_len(ncol(d) - 1L), ncol(d), after = match(id_col, names(d)))
      d[, ord, drop = FALSE]
    }
    add_table("4. \uc6d0\uc810\uc218 \ud3c9\uade0", named_profile_table(raw))
    add_table("5. \ud45c\uc900\uc810\uc218 \ud3c9\uade0", named_profile_table(std))
    add_table("6. \uc6d0\uc810\uc218 \ubc0f \ud45c\uc900\uc810\uc218 \ubcd1\ud569\ud45c", named_profile_table(combined))
    add_table("7. \ud504\ub85c\ud30c\uc77c\ubcc4 \ud3c9\uade0 \uc0ac\ud6c4\ud655\ub960",
              named_profile_table(data.frame(Profile = ids, posterior_mean, check.names = FALSE)))
    # Use a high-resolution PNG; ragg supports system fonts when installed.
    # Encode each image only once and reuse it in both files.
    fig <- function(p, caption, w = width, h = height) {
      tmp <- tempfile(fileext = ".png")
      on.exit(unlink(tmp), add = TRUE)
      device <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"
      ggplot2::ggsave(tmp, plot = p, width = w, height = h, units = "in",
                      dpi = image_dpi, bg = "white", device = device, limitsize = FALSE)
      src <- base64enc::dataURI(file = tmp, mime = "image/png")
      # All four side handles plus the bottom-right corner. The page keeps
      # a fixed aspect ratio unless the reader explicitly unlocks it.
      dirs <- c("n", "s", "w", "e", "se")
      handle_labels <- c("\uc704\ucabd \ud06c\uae30 \uc870\uc808", "\uc544\ub798\ucabd \ud06c\uae30 \uc870\uc808", "\uc67c\ucabd \ud06c\uae30 \uc870\uc808",
                         "\uc624\ub978\ucabd \ud06c\uae30 \uc870\uc808", "\uc6b0\uce21 \ud558\ub2e8 \ud06c\uae30 \uc870\uc808")
      handles <- paste0('<button type="button" class="handle" data-dir="', dirs,
                        '" aria-label="', esc(handle_labels), '" title="', esc(handle_labels), '"></button>', collapse = "")
      ratio <- formatC(w / h, digits = 8, format = "f", decimal.mark = ".")
      iw <- round(w * 96); ih <- round(h * 96)
      image <- paste0('<img src="', src, '" alt="', esc(caption), '" draggable="false" style="filter:', if (bw) "grayscale(1)" else "none", '">')
      html <- paste0('<figure><figcaption>', esc(caption), '</figcaption>',
                     '<div class="figure-tools"><div class="tone-switch" role="group" aria-label="\uc6d0\ubcf8 \uadf8\ub9bc \uc0c9\uc0c1"><button type="button" data-figure-tone="color" aria-pressed="true" title="\uc804\uc1a1\ub41c \uceec\ub7ec \uc6d0\ubcf8\uc73c\ub85c \ubcf5\uc6d0">\uc6d0\ubcf8 \uc0c9\uc0c1</button><button type="button" data-figure-tone="gray" aria-pressed="false">\ud751\ubc31</button></div>',
                     '<label><input class="ratio" type="checkbox" checked> \ube44\uc728 \uc720\uc9c0</label>',
                     '<button class="reset-size" type="button">\ud06c\uae30 \ucd08\uae30\ud654</button>',
                     '<button class="png-original" type="button">PNG \uc6d0\ubcf8 \ub2e4\uc6b4\ub85c\ub4dc</button>',
                     '<button class="png-gray-original" type="button">PNG \ud751\ubc31 \uc6d0\ubcf8 \ud06c\uae30</button><span class="figure-tone-status" role="status"></span>',
                     '<button class="png-resized" type="button">PNG \ud604\uc7ac \ud06c\uae30 \ub2e4\uc6b4\ub85c\ub4dc</button>',
                     '<span class="dimension"></span><span>\ud14c\ub450\ub9ac \ud578\ub4e4\uc744 \ub4dc\ub798\uadf8\ud558\uc5ec \ud06c\uae30 \uc870\uc808</span></div>',
                     '<div class="margin-tools"><span class="margin-caption">\uc5ec\ubc31 (pt)</span>',
                     '<label>\uc704 <input class="margin-value" type="number" min="0" max="300" step="1" value="0"></label>',
                     '<label>\uc624\ub978\ucabd <input class="margin-value" type="number" min="0" max="300" step="1" value="0"></label>',
                     '<label>\uc544\ub798 <input class="margin-value" type="number" min="0" max="300" step="1" value="0"></label>',
                     '<label>\uc67c\ucabd <input class="margin-value" type="number" min="0" max="300" step="1" value="0"></label>',
                     '<button type="button" class="example-margin">\uc608\uc2dc 25/30/35/30</button>',
                     '<button type="button" class="reset-margin">\uc5ec\ubc31 \ucd08\uae30\ud654</button></div>',
                     '<div class="figure-scroll"><div class="image-frame" data-ratio="', ratio,
                     '" data-initial-width="', iw, '" data-dpi="', image_dpi, '" data-gray="', tolower(as.character(bw)), '" style="aspect-ratio:', ratio, '">',
                     image, handles, '</div></div></figure>')
      markdown <- paste0("**", caption, "**\n\n",
                         '<img src="', src, '" alt="', esc(caption), '" width="', iw, '" height="', ih, '">')
      list(html = html, markdown = markdown)
    }
    # Preserve returned R plots, but embed true colour sources for reversible web tones.
    web_raw <- raw_plot; web_std <- scaled_plot; web_combined <- combined_plot; web_line <- line_plot
    if (bw) {
      web_raw <- make_plot("Raw", raw_ylim, FALSE)
      web_std <- make_plot("Std", std_ylim, FALSE)
      web_combined <- cowplot::plot_grid(web_raw, web_std, labels = c("(a)", "(b)"), ncol = 2, align = "h")
      web_line <- lpa_mclust_plot(list(estimated_means_raw = mu, profile_names = name_strip),
                                  labels = if (labels_on) labels else NULL, y_limits = if (is.null(y_limits)) raw_ylim else y_limits,
                                  bw = FALSE, line_types = line_types, line_colors = NULL, font_family = font_family, size_axis = size_axis)
      if (!is.null(plot_margin)) {
        web_raw <- web_raw + mt; web_std <- web_std + mt
        web_combined <- web_combined + mt; web_line <- web_line + mt
      }
    }
    figures <- list(fig(web_combined, "\uadf8\ub9bc 1. \uc6d0\uc810\uc218 \ubc0f \ud45c\uc900\uc810\uc218 \ubcd1\ud569 \uadf8\ub798\ud504", w = max(14, width), h = max(8, height)),
                    fig(web_raw, "\uadf8\ub9bc 2. \uc6d0\uc810\uc218 \uadf8\ub798\ud504", w = max(9, width / 2), h = max(8, height)),
                    fig(web_std, "\uadf8\ub9bc 3. \ud45c\uc900\uc810\uc218 \uadf8\ub798\ud504", w = max(9, width / 2), h = max(8, height)),
                    fig(web_line, "\uadf8\ub9bc 4. \uc7a0\uc7ac\ud504\ub85c\ud30c\uc77c \ucd94\uc815\ud3c9\uade0 \uc120 \uadf8\ub798\ud504"))
    note <- paste0("\uc624\ucc28\ub9c9\ub300: ", errorbar, " (\uae30\uc220\ud1b5\uacc4 \uae30\uc900). \ud45c\uc900\ud654\ub294 \uc804\uccb4 \ud45c\ubcf8\uc744 \uae30\uc900\uc73c\ub85c \ud558\uc600\ub2e4.")
    add_section("8. \ud504\ub85c\ud30c\uc77c \uc2dc\uac01\ud654", paste0("<p class=\"note\">", esc(note), "</p>",
                                                                         paste(vapply(figures, `[[`, character(1), "html"), collapse = "")),
                c(note, vapply(figures, `[[`, character(1), "markdown")))
    # Interactive charts use existing numeric summaries, not the static PNGs or
    # a new fit. All arrays are exported in original component/indicator order.
    if (web_editor) {
      matrix_rows <- function(a) lapply(seq_len(nrow(a)), function(i) as.list(unname(a[i, ])))
      err_rows <- function(type, statistic) {
        d <- plot_data[plot_data$Scale == type, , drop = FALSE]
        matrix_rows(matrix(d[[statistic]], nrow = G, ncol = length(vars), byrow = TRUE))
      }
      css_colors <- if (is.null(line_colors) || bw) NULL else tryCatch({
        col <- grDevices::col2rgb(line_colors)
        as.list(grDevices::rgb(col[1, ], col[2, ], col[3, ], maxColorValue = 255))
      }, error = function(e) NULL)
      studio_data <- list(
        variables = as.list(vars), labels = as.list(unname(all_labels)),
        profiles = as.list(ids), raw = matrix_rows(rm), std = matrix_rows(sm),
        line = matrix_rows(t(mu)), rawSD = err_rows("Raw", "SD"), rawSE = err_rows("Raw", "SE"),
        stdSD = err_rows("Std", "SD"), stdSE = err_rows("Std", "SE"),
        defaults = list(labelsOn = labels_on && !is.null(labels), bw = bw, error = errorbar,
                        rawLimits = raw_ylim, stdLimits = std_ylim,
                        lineLimits = if (is.null(y_limits)) raw_ylim else y_limits,
                        dpi = image_dpi, font = font_family, axisPt = size_axis, stripPt = size_strip,
                        margin = plot_margin, lineTypes = if (is.null(line_types)) NULL else as.list(line_types),
                        lineColors = css_colors)
      )
      studio_json <- jsonlite::toJSON(studio_data, auto_unbox = TRUE, digits = NA, na = "null", null = "null")
      studio_payload <- base64enc::base64encode(charToRaw(enc2utf8(as.character(studio_json))))
      studio_html <- paste0('<div id="chart-studio"></div>',
                            '<script id="chart-studio-payload" type="application/octet-stream">', studio_payload, '</script>')
      studio_note <- "HTML\uc5d0\uc11c \ud3b8\uc9d1\ud615 \uc6d0\uc810\uc218\u00b7\ud45c\uc900\uc810\uc218\u00b7\ucd94\uc815\ud3c9\uade0 \uc120 \uadf8\ub798\ud504\ub97c \uc5f4 \uc218 \uc788\ub2e4. \uc815\uc801 Markdown\uc5d0\ub294 \uc704 R \uadf8\ub9bc\uc774 \uc720\uc9c0\ub418\uba70, \ube0c\ub77c\uc6b0\uc800\uc5d0\uc11c \ub2e4\uc6b4\ub85c\ub4dc\ud558\ub294 Markdown\uc5d0\ub294 \ud604\uc7ac \ud3b8\uc9d1\ud615 \uadf8\ub9bc\ub3c4 \ud3ec\ud568\ub41c\ub2e4."
      add_section("\ub17c\ubb38\uc6a9 \uadf8\ub798\ud504 \ud3b8\uc9d1\uae30 (\uc6f9 \uc571)", studio_html, studio_note)
    }

    if (jjstat_plot) {
      legacy_note <- "\uae30\uc874 jjstat \uc2dc\uac01\ud654\ub294 \ubcc4\ub3c4\ub85c \ubaa8\ud615\uc744 \uc7ac\ucd94\uc815\ud558\ubbc0\ub85c \ud504\ub85c\ud30c\uc77c \ubc88\ud638\uc640 \uc624\ucc28\ub9c9\ub300 \uc815\uc758\uac00 \ub2e4\ub97c \uc218 \uc788\ub2e4."
      extra <- if (!is.null(legacy$graph)) tryCatch(fig(legacy$graph, "\uadf8\ub9bc 5. \uae30\uc874 jjstat \uc2dc\uac01\ud654"),
                                                    error = function(e) {
                                                      warning("Legacy graph export failed: ", conditionMessage(e), call. = FALSE)
                                                      NULL
                                                    }) else NULL
      if (is.null(extra)) legacy_note <- paste(legacy_note, "\uae30\uc874 \uadf8\ub798\ud504 \uc0dd\uc131 \ub610\ub294 \uc800\uc7a5\uc5d0 \uc2e4\ud328\ud558\uc600\ub2e4. \uae30\ubcf8 \uadf8\ub798\ud504\ub97c \ud655\uc778\ud558\uc2ed\uc2dc\uc624.")
      add_section("9. \uae30\uc874 jjstat \uc2dc\uac01\ud654",
                  paste0("<p class=\"note\">", esc(legacy_note), "</p>", if (!is.null(extra)) extra$html),
                  c(legacy_note, if (!is.null(extra)) extra$markdown))
    }
    note_bch <- paste0("BCH\ub294 \uc7a0\uc7ac\uacc4\uce35\uacfc \ucd5c\ube48 \ubd84\ub958 \uac04 \uc624\ubd84\ub958\ud589\ub82c H\ub97c \ucd94\uc815\ud558\uace0, \ucd5c\ube48 \ubd84\ub958 \uc9c0\uc2dc\ud589\ub82c A\uc5d0 H\uc758 \uc5ed\ud589\ub82c\uc744 \uacf1\ud558\uc5ec \uc0b0\ucd9c\ud55c\ub2e4. ",
                       "\uc74c\uc218 \uac00\uc911\uce58\ub294 \uc815\uc0c1\uc801\uc778 \ubcf4\uc815 \uacb0\uacfc\uc77c \uc218 \uc788\uc73c\uba70 \ud655\ub960\uc774 \uc544\ub2c8\ub2e4. \ud589\ubcc4 \uac00\uc911\uce58 \ud569\uc740 1\uc774\uc5b4\uc57c \ud55c\ub2e4. ",
                       "\uc5ed\ud589\ub82c\uc744 \uc548\uc815\uc801\uc73c\ub85c \uad6c\ud560 \uc218 \uc5c6\uc73c\uba74 NA\ub85c \ubcf4\uace0\ud55c\ub2e4. ",
                       "Asparouhov & Muthen (2021): https://www.statmodel.com/examples/webnotes/webnote21.pdf")
    add_section("BCH \uac00\uc911\uce58 \uc0b0\ucd9c \ubc29\ubc95", paste0("<p>", esc(note_bch), "</p>"), note_bch)
    add_table("BCH \uc9c4\ub2e8 \uc815\ubcf4", bch$diagnostics)
    add_table("BCH \uc624\ubd84\ub958\ud589\ub82c H (\ud589: \uc7a0\uc7ac\uacc4\uce35, \uc5f4: \ucd5c\ube48 \ubd84\ub958)",
              named_profile_table(data.frame(Latent = ids, bch$error_matrix, check.names = FALSE), "Latent"))
    add_table("BCH \uc5ed\ud589\ub82c H^-1 (\ud589: \ucd5c\ube48 \ubd84\ub958, \uc5f4: \uc7a0\uc7ac\uacc4\uce35)",
              named_profile_table(data.frame(Modal = ids, bch$inverse, check.names = FALSE), "Modal"))
    add_table("\ud504\ub85c\ud30c\uc77c\ubcc4 BCH \uac00\uc911\uce58 \uc694\uc57d", named_profile_table(bch$summary))
    if (cov_analysis) {
      covnote <- paste0("BCH \ubcf4\uc815 \uacf5\ubd84\uc0b0\ubd84\uc11d\uc740 \uacf5\ud1b5 \ud68c\uadc0\uae30\uc6b8\uae30\ub97c \uac00\uc815\ud55c \uc5f0\uc18d\ud615 \uc885\uc18d\ubcc0\uc218\uc758 \uc120\ud615 \ucd94\uc815\ubc29\uc815\uc2dd\uc774\ub2e4. ",
                        "\uc74c\uc218 \uac00\uc911\uce58\ub97c \ud5c8\uc6a9\ud558\uba70 \uac1c\uc778 \ub2e8\uc704 \uc0cc\ub4dc\uc704\uce58 \ubd84\uc0b0\uc744 \uc0ac\uc6a9\ud55c\ub2e4. ",
                        "\uc870\uc815\ud3c9\uade0\uc740 \ubd84\uc11d \ud45c\ubcf8\uc758 \uacf5\ubcc0\ub7c9 \uc124\uacc4\ud589\ub82c \ud3c9\uade0\uc5d0\uc11c \uacc4\uc0b0\ud55c\ub2e4. ",
                        "\ud504\ub85c\ud30c\uc77c \uc804\uccb4 \ud6a8\uacfc\ub294 Wald \uce74\uc774\uc81c\uacf1, \uc30d\ubcc4 \ube44\uad50\ub294 Holm \ubcf4\uc815 p\uac12\uc73c\ub85c \ubcf4\uace0\ud55c\ub2e4. ",
                        "\ubaa8\ud615 \ucd94\uc815 \ubc0f H\uc758 \ucd94\uc815 \ubd88\ud655\uc2e4\uc131\uc744 \ubc18\uc601\ud558\uc9c0 \uc54a\uc740 \uc870\uac74\ubd80 \uadfc\uc0ac \ucd94\ub860\uc774\uba70 Mplus \uacf5\uc2dd BCH \ucd9c\ub825\uacfc \ub3d9\uc77c\ud558\uc9c0 \uc54a\ub2e4. ",
                        "\uae30\uc6b8\uae30 \ub3d9\uc77c\uc131 \uac80\uc815\uc774\ub098 \uc218\uce58 \uc548\uc815\uc131\uc774 \uc88b\uc9c0 \uc54a\uc740 \uacbd\uc6b0 \uacb0\uacfc\ub97c \uc2e0\uc911\ud788 \ud574\uc11d\ud55c\ub2e4.")
      add_section("BCH \uacf5\ubd84\uc0b0\ubd84\uc11d \ubc0f \ud68c\uadc0\ubd84\uc11d", paste0("<p>",esc(covnote),"</p>"), covnote)
      for (y in names(cov_results)) {
        a <- cov_results[[y]]
        if (!identical(a$status,"ok")) {
          add_section(paste(y,"\ubd84\uc11d \ubd88\uac00"),paste0("<p>",esc(a$status),"</p>"),a$status)
        } else {
          add_table(paste(y,"\ubd84\uc11d \ud45c\ubcf8 \ubc0f \uc9c4\ub2e8"),a$info)
          add_table(paste(y,"\uacf5\ubcc0\ub7c9 \uc911\uc2ec\uac12"),a$covariate_center)
          add_table(paste(y,"\uacf5\ubd84\uc0b0\ubd84\uc11d: \ud504\ub85c\ud30c\uc77c \uc804\uccb4\ud6a8\uacfc"),a$omnibus)
          add_table(paste(y,"\uc870\uc815\ud3c9\uade0 \ubc0f \uc2e0\ub8b0\uad6c\uac04"),named_profile_table(a$adjusted_means, "Term"))
          add_table(paste(y,"\ud68c\uadc0\uacc4\uc218 \ubc0f \uc2e0\ub8b0\uad6c\uac04"),a$regression)
          add_table(paste(y,"\ud504\ub85c\ud30c\uc77c \uc30d\ubcc4 \ube44\uad50 (Holm)"),a$pairwise)
          add_table(paste(y,"\ud68c\uadc0\uae30\uc6b8\uae30 \ub3d9\uc77c\uc131 \uc9c4\ub2e8"),a$slope_homogeneity)
        }
      }
    }

    reference <- paste0("Scrucca, L., Fop, M., Murphy, T. B., & Raftery, A. E. (2016). ",
                        "mclust 5: Clustering, classification and density estimation using Gaussian finite mixture models. ",
                        "The R Journal, 8(1), 289-317. https://doi.org/10.32614/RJ-2016-021")
    add_section("\ucc38\uace0\ubb38\ud5cc", paste0("<p>", esc(reference), "</p>"), reference)
    # Data viewer: Base64 JSON prevents HTML/script injection from cell text.
    # All rows and columns are kept client-side; no network service is used.
    data_note <- "\uc6d0\ubcf8 \ud589 \uc21c\uc11c \uae30\uc900. \ud654\uba74\uc758 \uc5f4 \uccb4\ud06c \ubc0f \ud589 \ud45c\uc2dc \uc635\uc158\uc740 \uc6d0\ubcf8 CSV\uc5d0 \uc601\ud5a5\uc744 \uc8fc\uc9c0 \uc54a\ub294\ub2e4. \uc804\uccb4 HTML\uacfc MD\uc5d0\ub294 \uac1c\uc778\ubcc4 \ubd84\uc11d \ub370\uc774\ud130\uac00 \ud3ec\ud568\ub418\ubbc0\ub85c \uc678\ubd80 \uacf5\uc720 \uc804 \ud655\uc778\ud558\uc2ed\uc2dc\uc624."
    # Serialize once per column to preserve types and make nonfinite external
    # numeric values missing in the browser (the R dataset remains unchanged).
    web_columns <- lapply(bch_data, function(v) {
      if (is.factor(v) || inherits(v, c("Date","POSIXt"))) v <- as.character(v)
      if (is.numeric(v)) v[!is.finite(v)] <- NA
      v
    })
    data_rows <- lapply(seq_len(nrow(bch_data)), function(i)
      unname(lapply(web_columns, function(v) v[i])))
    payload <- jsonlite::toJSON(list(columns=names(bch_data), rows=data_rows,
                                     focus=as.list(names(class_data)[!grepl("^Posterior_", names(class_data))]),
                                     indicators=as.list(vars), profiles=as.list(ids), bw=bw,
                                     model=as.character(fit$modelName), covariate_meta=covariate_info,
                                     bch_compare=list(n=N, freq=as.list(freq), weights=as.list(bch$summary$BCH_sum),
                                                      status=bch$status, labels=as.list(display_vars),
                                                      rawBefore=lapply(seq_len(G), function(i) as.list(as.numeric(rm[i, ]))),
                                                      rawAfter=lapply(seq_len(G), function(i) as.list(as.numeric(bch_means_raw[i, vars]))),
                                                      stdBefore=lapply(seq_len(G), function(i) as.list(as.numeric(sm[i, ]))),
                                                      stdAfter=lapply(seq_len(G), function(i) as.list(as.numeric(bch_means_std[i, ])))) ,
                                     H=lapply(seq_len(G), function(i) as.list(as.numeric(bch$error_matrix[i, ])))),
                                auto_unbox=TRUE, digits=NA, na="null", null="null")
    payload64 <- base64enc::base64encode(charToRaw(enc2utf8(as.character(payload))))
    viewer <- paste0('<p class="note">',esc(data_note),'</p>',
                     '<div id="data-viewer" class="data-viewer"><div class="data-actions">',
                     '<button type="button" id="csv-all" class="primary">\uc804\uccb4 \ub370\uc774\ud130 CSV \ub2e4\uc6b4\ub85c\ub4dc</button>',
                     '<button type="button" id="csv-selected">\uc120\ud0dd \uc5f4 CSV \ub2e4\uc6b4\ub85c\ub4dc</button>',
                     '<button type="button" id="data-all-cols">\ubaa8\ub4e0 \uc5f4</button>',
                     '<button type="button" id="data-focus-cols">\ubd84\ub958\uc815\ubcf4 + BCH</button></div>',
                     '<details class="column-picker" open><summary>\ud45c\uc2dc\ud560 \uc5f4 \uc120\ud0dd</summary><div id="data-columns"></div></details>',
                     '<div class="data-actions"><label>\ud589 \ud45c\uc2dc <select id="data-size">',
                     paste0('<option value="',seq(10,100,10),'">',seq(10,100,10),'\uc904</option>',collapse=""),
                     '<option value="all">\uc804\uccb4\ubcf4\uae30</option><option value="custom">\uc9c1\uc811 \uc785\ub825</option></select></label>',
                     '<input id="data-custom-size" type="number" min="1" max="',N,'" value="25" aria-label="\ud45c\uc2dc \uc904 \uc218" hidden>',
                     '<button type="button" id="data-prev">\uc774\uc804</button><button type="button" id="data-next">\ub2e4\uc74c</button>',
                     '<span id="data-count" role="status"></span></div>',
                     '<div class="table-scroll data-scroll"><table id="data-grid"><thead></thead><tbody></tbody></table></div>',
                     '<script id="data-payload" type="application/octet-stream">',payload64,'</script>',
                     '</div>')
    add_section("\uac1c\uc778\ubcc4 \ubd84\ub958\uc815\ubcf4 \ubc0f BCH \uac00\uc911\uce58 \ub370\uc774\ud130",viewer,
                c(data_note,md_table(table_values(bch_data))))

    # Final publication table includes BCH weighted means, not just the
    # mean of the weights. No extra fit or covariance adjustment is implied.
    bch_mean_note <- paste0("BCH \ube44\ud45c\uc900\ud654 \ubc0f BCH \ud45c\uc900\ud654\ub294 \uae30\uc874 \ucd5c\ube48\ubd84\ub958\uc758 \ud3c9\uade0\uacfc \uad6c\ubcc4\ub418\ub294 \ubd80\ud638 \uc788\ub294 BCH \uac00\uc911\ud3c9\uade0\uc774\ub2e4. ",
                            "BCH weight\uc758 BCH_mean\uc740 \uac00\uc911\uce58 \uc790\uccb4\uc758 \ud3c9\uade0\uc774\uba70 \uc810\uc218 \ud3c9\uade0\uc774 \uc544\ub2c8\ub2e4. ",
                            "\uc9c0\ud45c\uc758 BCH \ubcf4\uc815 \ud3c9\uade0\uc740 \uae30\uc220\uc801 \ucc38\uace0\uac12\uc774\uba70 \ub3c5\ub9bd\uc801\uc778 \uc678\ubd80 \uacb0\uacfc\ubcc0\uc218 \uac80\uc815\uc774 \uc544\ub2c8\ub2e4. ",
                            "BCH Auxiliary\ub294 \uc9c0\uc815\ud55c \ucd94\uac00 \uc218\uce58\ubcc0\uc218\uc758 \ubcf4\uc815 \ud3c9\uade0\uc774\uace0, BCH Adjusted\ub294 \uc694\uccad\ub41c \uacf5\ubcc0\ub7c9 \uc870\uc815\ubaa8\ud615\uc758 \ucd94\uc815\ud3c9\uade0\uc774\ub2e4. ",
                            "\uac00\uc911\uce58 \ud569\uc774 0 \uc774\ud558\uc774\uac70\ub098 \uc218\uce58\uc801\uc73c\ub85c \ubd88\uc548\uc815\ud558\uba74 \uacb0\uce21(-)\uc73c\ub85c \ud45c\uc2dc\ud55c\ub2e4. \uc74c\uc218 \uac00\uc911\uce58\ub294 \uc808\ub2e8\ud558\uc9c0 \uc54a\uc73c\ubbc0\ub85c \ubcf4\uc815\uac12\uc774 \uad00\uce21\ubc94\uc704\ub97c \ubc97\uc5b4\ub0a0 \uc218 \uc788\ub2e4.")
    add_section("\ud504\ub85c\ud30c\uc77c\ubcc4 \ud2b9\uc131 + BCH \ud3c9\uade0 (\ub17c\ubb38\uc6a9 \ud1b5\ud569 \uc804\uce58\ud45c)",
                paste0('<p class="note">', esc(bch_mean_note), '</p>',
                       '<div class="profile-name-tools"><button id="profile-bch-csv" type="button">\ud1b5\ud569\ud45c CSV \ub2e4\uc6b4\ub85c\ub4dc</button></div>',
                       html_table(table_values(profile_bch_table), TRUE, "profile-bch-table")),
                c(bch_mean_note, md_table(table_values(profile_bch_table))))

    wide_note <- paste0("\uc67c\ucabd\uc740 \ucd5c\ube48\ubd84\ub958 \uae30\uc220\ud1b5\uacc4, \uc624\ub978\ucabd\uc740 BCH \ubcf4\uc815\uac12\uc774\ub2e4. \ube44\ud45c\uc900\ud654\u00b7\ud45c\uc900\ud654 \uc9c0\ud45c\ub97c \ud55c \ubc88\ub9cc \ud45c\uc2dc\ud55c\ub2e4. ",
                        "BCH \ubd84\ub958 \ube48\ub3c4\ub294 \ubd80\ud638 \uc788\ub294 \uac00\uc911\uce58 \ud569(BCH_sum), \ube44\uc728\uc740 \uadf8 \ud569/N \u00d7 100\uc774\ub2e4. BCH_mean\uc740 \uac00\uc911\uce58 \uc790\uccb4\uc758 \ud3c9\uade0\uc774\ub2e4. ",
                        "BCH \ubcf4\uc815\ud3c9\uade0\uc740 \uad00\uce21\ud3c9\uade0 \ub610\ub294 \ucd94\uc815\ub41c \uc131\ubd84\ud3c9\uade0\uacfc \ub2e4\ub97c \uc218 \uc788\ub2e4.")
    add_section("\ud504\ub85c\ud30c\uc77c\ubcc4 \ud2b9\uc131 + BCH \ud3c9\uade0 (\ub17c\ubb38\uc6a9 \uac00\ub85c \ud1b5\ud569 \uc804\uce58\ud45c)",
                paste0('<p class="note">', esc(wide_note), '</p>',
                       '<div class="profile-name-tools"><button id="profile-bch-wide-csv" type="button">\uac00\ub85c \ud1b5\ud569\ud45c CSV \ub2e4\uc6b4\ub85c\ub4dc</button></div>',
                       html_table(table_values(profile_bch_wide_table), TRUE, "profile-bch-wide-table")),
                c(wide_note, md_table(table_values(profile_bch_wide_table))))
    # Original R Markdown contains the numeric tables and comparison figures.
    share_md <- data.frame(group=c("\uc2e4\uc81c \ubd84\ub958 \ube48\ub3c4", "BCH \uac00\uc911\uce58 \ud569", "\ubcf4\uc815 \uc804 \ube44\uc728(%)",
                                   "\ubcf4\uc815 \ud6c4 \uac00\uc911 \ube44\uc728(%)", "\ube44\uc728 \ucc28\uc774(%p)"),
                           rbind(as.character(freq), fmt(bch_proportion_change$BCH_sum, 3),
                                 fmt(bch_proportion_change$Before_pct, 2), fmt(bch_proportion_change$After_pct, 2),
                                 ifelse(is.finite(pp), sprintf("%+.2f", pp), "-")), check.names=FALSE)
    names(share_md) <- c("\uad6c\ubd84", display_names)
    ranges_md <- bch_profile_change[, c("Profile","Before_min","Before_max","After_min","After_max",
                                        "Top_before","Top_after","Max_abs_delta","Max_change_variable")]
    compare_fig_md <- lapply(list(bch_proportion_plot, bch_comparison_plot), function(p)
      tryCatch(fig(p, if (identical(p, bch_proportion_plot)) "BCH \ubd84\ub958 \ube44\uc728 \ube44\uad50" else "BCH \ud45c\uc900\ud654 \ud3c9\uade0 \ube44\uad50", w=10,h=6)$markdown,
               error=function(e) paste("Figure export failed:", conditionMessage(e))))
    add_section("BCH \ubcf4\uc815 \uc804\ud6c4 \ube44\uad50 \ubc0f \uc790\ub3d9 \ubcf4\uace0",
                '<div id="bch-compare-app"></div>',
                c("### \ud504\ub85c\ud30c\uc77c\ubcc4 \ubd84\ub958 \ube44\uc728\uc758 \ubcc0\ud654", md_table(table_values(share_md)),
                  "### \ud504\ub85c\ud30c\uc77c\ubcc4 \ud45c\uc900\ud654 \ud3c9\uade0 \ubcc0\ud654", md_table(table_values(ranges_md)),
                  bch_comparison_report, unlist(compare_fig_md)))
    add_section("\uacf5\ubcc0\ub7c9 \ubd84\uc11d (\uc6f9 \u00b7 ML 3-step / \ub2e4\ud56d \ub85c\uc9c0\uc2a4\ud2f1)",
                '<div id="covariate-app"></div>',
                "\uc6f9 \ubcf4\uace0\uc11c\uc5d0\uc11c \uc678\ubd80\ubcc0\uc218\uc5d0 \ub300\ud55c \uacf5\ubcc0\ub7c9 \ubd84\uc11d\uc744 \uc2e4\ud589\ud560 \uc218 \uc788\ub2e4. \ucd08\uae30 R Markdown\uc5d0\ub294 \uc6f9 \uc2e4\ud589 \uacb0\uacfc\uac00 \ud3ec\ud568\ub418\uc9c0 \uc54a\ub294\ub2e4.")

    # Short literals avoid the R parser's 10000-character Unicode escape limit on non-UTF-8 locales.
    css <- paste0(c(
      ":root{color-scheme:light;--ink:#17283b;--muted:#53677a;--line:#dce4e9;--accent:#185d77;--bg:#f2f5f7}\n*{box-sizing:border-box}body{margin:0;background:var(--bg);color:var(--ink);font:15px/1.6 \"Malgun Gothic\",\"Apple SD Gothic Neo\",\"Noto Sans KR\",Arial,sans-serif}\nmain{max-width:1500px;margin:0 auto;padding:28px 32px 60px}header{padding:24px 26px;background:#fff;border:1px solid var(--line);border-radius:12px;margin-bottom:18px}\nh1{font-size:27px;margin:0 0 6px}h2{font-size:19px;margin:0 0 12px}h3{",
      "font-size:16px;margin:18px 0 8px}\np{margin:6px 0 14px}header p,.note{color:var(--muted)}.toolbar,.table-tools,.figure-tools{display:flex;align-items:center;gap:8px;flex-wrap:wrap}\n.toolbar{margin-top:18px}button{font:inherit;font-size:13px;font-weight:600;border:1px solid #b8cbd5;border-radius:6px;padding:7px 12px;background:white;color:var(--accent);cursor:pointer;white-space:nowrap}\nbutton.primary{background:var(--accent);border-color:var(--accent);color:white}button:hover{background:#e9f2f6}b",
      "utton.primary:hover{background:#134b60}button:focus-visible,.handle:focus-visible{outline:3px solid #65b6da;outline-offset:2px}\nsection{background:white;border:1px solid var(--line);border-radius:10px;padding:20px 24px;margin-bottom:16px;min-width:0}\n.table-tools{margin:0 0 10px;justify-content:flex-end}.status{color:var(--muted);font-size:12px;min-height:1em}.table-scroll{overflow:auto}table{width:100%;border-collapse:collapse;font-variant-numeric:tabular-nums;font-size:14px}\nth,td{padding:9px ",
      "12px;border-bottom:1px solid var(--line);text-align:right;white-space:nowrap}th{background:#eef3f6;font-weight:700;border-top:2px solid #35495c;border-bottom:2px solid #35495c}td:first-child,th:first-child{text-align:left}tr:last-child td{border-bottom:2px solid #35495c}tbody tr:hover{background:#f5f9fa}\npre{padding:14px;background:#f7f9fa;border:1px solid var(--line);border-radius:6px;overflow:auto;white-space:pre-wrap;font:13px/1.5 Consolas,monospace}figure{margin:0 0 20px}figcaption{font-weig",
      "ht:600;margin-bottom:8px}\n.figure-tools{font-size:13px;color:var(--muted);margin-bottom:4px}.figure-tools label{display:flex;align-items:center;gap:5px}.figure-scroll{overflow:auto;padding:13px 13px 18px}\n.image-frame{position:relative;border:1px solid #9db3bf;display:block;background:white;width:100%;max-width:none;box-sizing:border-box}\n.image-frame img{display:block;width:100%;height:100%;object-fit:fill;user-select:none;pointer-events:none}\n.handle{position:absolute;background:white;border:2",
      "px solid var(--accent);width:13px;height:13px;border-radius:2px;touch-action:none;z-index:2;transform:translate(-50%,-50%);padding:0}\n.handle[data-dir=n]{left:50%;top:0;cursor:ns-resize}.handle[data-dir=s]{left:50%;top:100%;cursor:ns-resize}.handle[data-dir=w]{left:0;top:50%;cursor:ew-resize}.handle[data-dir=e]{left:100%;top:50%;cursor:ew-resize}.handle[data-dir=se]{left:100%;top:100%;cursor:nwse-resize;background:var(--accent);width:16px;height:16px}\n@media(max-width:650px){main{padding:12px}se",
      "ction,header{padding:16px}h1{font-size:23px}}\n@media print{body{background:white}main{max-width:none;padding:0}section,header{border:0;padding:12px 0}.toolbar,.table-tools,.figure-tools,.handle,.status{display:none!important}.table-scroll,.figure-scroll{overflow:visible;padding:0}.image-frame{border:0;width:100%!important;height:auto!important}.image-frame img{height:auto!important;max-width:100%}h2,figcaption{break-after:avoid}figure,table{break-inside:avoid}th,td{white-space:normal}}\n\n.data-ac",
      "tions{display:flex;flex-wrap:wrap;gap:8px;align-items:center;margin:12px 0}.data-actions input,.data-actions select{font:inherit;padding:5px 8px;border:1px solid #b8cbd5;border-radius:5px;background:white;color:var(--ink)}.data-actions input{width:100px}.column-picker{padding:12px;border:1px solid var(--line);border-radius:6px}.column-picker summary{cursor:pointer;font-weight:600}#data-columns{display:grid;grid-template-columns:repeat(auto-fit,minmax(155px,1fr));gap:6px 12px;max-height:220px;ove",
      "rflow:auto;margin-top:10px}#data-columns label{display:flex;align-items:center;gap:6px;overflow-wrap:anywhere;font-size:13px}#data-count{font-size:13px;color:var(--muted)}.data-scroll{max-height:680px;overflow:auto}#data-grid th{position:sticky;top:0;z-index:1}td[rowspan]{vertical-align:middle;border-right:1px solid var(--line)}button:disabled{opacity:.5;cursor:not-allowed}@media print{.data-actions,.column-picker{display:none}.data-scroll{max-height:none;overflow:visible}}\n\n.margin-tools{displa",
      "y:flex;align-items:center;gap:7px 10px;flex-wrap:wrap;margin:4px 0 8px;font-size:13px;color:var(--muted)}.margin-tools label{display:flex;align-items:center;gap:4px}.margin-value{width:66px;font:inherit;padding:4px;border:1px solid #b8cbd5;border-radius:5px;color:var(--ink)}.margin-caption{font-weight:600}@media print{.margin-tools{display:none}}\n\n/* Offline publication chart studio */\n#chart-studio{--st-border:#d8e2e8;--st-muted:#526b78}\n.st-note{color:var(--st-muted);font-size:13px;margin:0 0 ",
      "16px}\n.st-shared,.st-options details{border:1px solid var(--st-border);border-radius:8px;padding:9px 12px;background:#fbfcfd}\n.st-shared summary,.st-options summary{cursor:pointer;font-weight:650;font-size:14px;color:#294858}\n.st-shared-tools,.st-actions,.st-checks{display:flex;flex-wrap:wrap;align-items:center;gap:7px 12px;margin:10px 0}\n.st-labelgrid{display:grid;grid-template-columns:repeat(auto-fit,minmax(220px,1fr));gap:8px;margin:8px 0}\n.st-name{display:grid;grid-template-columns:auto minm",
      "ax(55px,auto) minmax(80px,1fr);align-items:center;gap:6px;border:1px solid #e1e9ed;background:white;border-radius:5px;padding:6px}\n.st-name span{font-size:12px;color:#405b6b;overflow-wrap:anywhere}\n.st-name input[type=text],.st-field input,.st-field select,.st-series-row select{width:100%;min-width:0;font:inherit;font-size:12px;padding:6px;border:1px solid #c2d3db;border-radius:4px;background:white;color:#19323f}\n.st-check{display:flex;align-items:center;gap:5px;font-size:12px;white-space:normal",
      "}\n.st-editor{margin:24px 0 12px;border:1px solid var(--st-border);border-radius:10px;overflow:hidden;background:#fff}\n.st-editor-header{display:flex;justify-content:space-between;flex-wrap:wrap;align-items:center;padding:12px 14px;background:#edf4f7;border-bottom:1px solid var(--st-border);gap:8px}\n.st-editor-header h3{margin:0;font-size:17px;color:#1d3b48}\n.st-editor-header .st-actions{margin:0}\n.st-workbench{display:grid;grid-template-columns:320px minmax(0,1fr);align-items:start;gap:14px;padd",
      "ing:12px}\n.st-options{display:flex;flex-direction:column;gap:8px}\n.st-options details{padding:8px}\n.st-fields{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:8px;margin-top:10px}\n.st-field{display:flex;flex-direction:column;gap:3px;color:#3e5b6b;font-size:12px}\n.st-margin-example{margin-top:8px;font-size:12px}\n.st-series-title{font-size:12px;font-weight:bold;color:#365563;margin:7px 0}\n.st-series-row{display:flex;gap:6px;align-items:center;margin:5px 0}\n.st-series-row span{flex:1;",
      "min-width:40px;font-size:12px;overflow-wrap:anywhere}\n.st-series-row input[type=color]{width:30px;height:24px;padding:0;background:transparent;border:1px solid #ccd9df;border-radius:3px;cursor:pointer}\n.st-series-row select{width:83px}\n.st-preview{min-width:0;border:1px solid var(--st-border);border-radius:6px;padding:12px;background:#f4f8fa;position:sticky;top:10px}\n.st-meta{font-variant-numeric:tabular-nums;font-size:12px;color:#285366;margin-bottom:6px}\n.st-warning{font-size:12px;color:#92522",
      "0;margin-bottom:6px;min-height:17px}\n.st-plot{background:white;overflow:auto;min-height:150px;border:1px solid #dce6ea;border-radius:3px}\n.st-exportstatus{font-size:12px;color:#38634a;margin-top:6px;overflow-wrap:anywhere}\n@media(max-width:1000px){.st-workbench{grid-template-columns:1fr}.st-options{display:grid;grid-template-columns:repeat(auto-fit,minmax(235px,1fr));align-items:start}.st-preview{position:static}}\n@media(max-width:550px){.st-options{display:block}.st-options details{margin-botto",
      "m:8px}.st-editor-header h3{font-size:15px}}\n@media print{.st-options,.st-actions,.st-shared,.st-exportstatus,.st-warning,.st-meta,.st-note{display:none!important}.st-workbench{display:block;padding:0}.st-preview{position:static;background:white;border:0}.st-plot{border:0}.st-editor{break-inside:avoid;border:0}}\n\n.st-chart-data{margin-top:8px;font-size:12px}.st-chart-data summary{cursor:pointer;color:#355b6b;font-weight:600;margin-bottom:8px}.st-chart-table{max-height:280px;margin-top:8px}.st-cha",
      "rt-table td,.st-chart-table th{font-size:11px;padding:5px;white-space:nowrap}@media print{.st-chart-data{display:none}}\n\n/* Editable profile name row and combined plots */\n.profile-name-tools{display:flex;gap:8px;align-items:center;flex-wrap:wrap;margin:8px 0}\n#profile-table .profile-name-edit{background:#f7fbfd;box-shadow:inset 0 0 0 1px #bfd4dd;cursor:text;min-width:90px;white-space:normal;overflow-wrap:anywhere;text-align:center}\n#profile-table .profile-name-edit:focus{outline:2px solid #1972",
      "8c;outline-offset:-2px;background:#fff}\n#profile-bch-table td[data-profile-name]{background:#f2f7f9;font-weight:600}\n.st-combined .st-note{margin:8px 0 0;font-size:12px}\n@media print{.profile-name-tools{display:none!important}#profile-table .profile-name-edit{box-shadow:none;background:white}}\n\n/* Pointer handles for every web-rendered SVG */\n.st-resize-tools{display:flex;flex-wrap:wrap;align-items:center;gap:6px 10px;color:#526b78;font-size:12px;margin:4px 0 9px}\n.st-resize-tools button{font-si",
      "ze:12px;padding:4px 8px}\n.st-preview-dim{font-variant-numeric:tabular-nums}\n.st-plot{padding:13px 13px 18px;overflow:auto;min-width:0}\n.st-resize-frame{position:relative;border:1px solid #9db3bf;max-width:none;background:white;flex:none;margin:0 auto}\n.st-resize-frame[hidden]{display:none}\n.st-svg-body{width:100%;height:100%;overflow:hidden;user-select:none}\n.st-size-handle{z-index:3;box-shadow:0 1px 2px #0002}\n.st-size-handle:hover{background:#d8eaf2}\n.st-size-handle[data-dir=se]:hover{backgrou",
      "nd:#134b60}\n@media print{.st-resize-tools{display:none!important}.st-plot{padding:0;overflow:visible;min-height:0}.st-resize-frame{width:100%!important;height:auto!important;border:0;overflow:visible}.st-svg-body{height:auto;overflow:visible}.st-svg-body svg{height:auto!important}}\n\n/* Easily reachable colour mode controls */\n.tone-switch{display:inline-flex;align-items:center;border:1px solid #b8cbd5;border-radius:6px;background:white;overflow:hidden;gap:0}\n.tone-switch button{border:0;border-r",
      "adius:0;box-shadow:none;padding:7px 10px}\n.tone-switch button+button{border-left:1px solid #b8cbd5}\n.tone-switch .tone-active{background:#185d77;color:white}\n.tone-switch .tone-active:hover{background:#134b60}\n.tone-switch button:focus-visible{outline-offset:-3px}\n.st-tone-label select{font:inherit;font-size:12px;padding:7px 8px;border:1px solid #b8cbd5;border-radius:6px;background:white;color:#294858}\n.figure-tone-status{font-size:12px;color:#526b78}\n@media print{.tone-switch,.st-tone-label,.fi",
      "gure-tone-status{display:none!important}}\n\n.png-ready-link{display:inline-block;padding:5px 9px;border:1px solid #185d77;border-radius:5px;color:#185d77;font-weight:700;background:white;cursor:pointer}\n.cv-controls{display:flex;align-items:center;flex-wrap:wrap;gap:8px;margin:12px 0}.cv-controls label{display:inline-flex;align-items:center;gap:5px;font-size:13px;color:#334e60}.cv-controls select,.cv-controls input:not([type=checkbox]),.cv-variables select{font:inherit;padding:5px 8px;border:1px ",
      "solid #b8cbd5;border-radius:5px;background:white;color:#17283b;max-width:240px}.cv-controls input[type=number]{width:86px}.cv-variables{max-height:360px;overflow:auto}.cv-variables th{position:sticky;top:0;z-index:1}.cv-chart{min-width:0;padding:14px;background:#f7f9fa;border:1px solid #dce4e9;border-radius:9px}.cv-chart .st-plot{overflow:auto}.cv-chart h3{margin:0 0 8px}#cv-grid{display:grid;gap:12px}#cv-slots{max-height:160px;overflow:auto}#cv-result table{font-size:13px}#report-storage-status",
      "{font-size:12px}\n@media(max-width:900px){#cv-grid{grid-template-columns:minmax(0,1fr)!important}}\n@media print{.cv-controls,.cv-variables,.png-ready-link{display:none!important}}\n\n.cv-figure-data{margin-top:14px;padding-top:10px;border-top:1px solid var(--line);min-width:0}.cv-figure-data h4{font-size:15px;margin:0 0 7px}.cv-figure-data .cv-controls{margin:6px 0}.cv-figure-data .table-scroll{background:white;border:1px solid var(--line);border-radius:6px}.cv-figure-data th,.cv-figure-data td{fon",
      "t-variant-numeric:tabular-nums;font-size:12px;padding:7px 9px;white-space:nowrap}.cv-apa{margin-top:25px;border-top:2px solid #bcced9;padding-top:20px}.cv-apa-content{border:1px solid var(--line);border-radius:8px;background:#fff;padding:24px;margin-top:12px;line-height:1.85;color:var(--ink)}.cv-apa-content h2{font-size:22px;margin:0 0 18px}.cv-apa-content h3{font-size:18px;margin:24px 0 10px}.cv-apa-content h4{font-size:15px;margin:17px 0 8px;color:#164b64}.cv-apa-content p{margin:0 0 13px}.cv-",
      "apa-content table{font-size:13px;margin:8px 0 16px}.cv-apa-content th,.cv-apa-content td{padding:7px 9px}.cv-report-settings{padding:8px 12px;border:1px solid var(--line);border-radius:6px;margin:10px 0}.cv-report-settings input{max-width:250px}@media(max-width:650px){.cv-apa-content{padding:12px}}@media print{.cv-report-settings,.cv-apa>.cv-controls,.cv-figure-data>.cv-controls{display:none!important}}\n#bch-compare-app h3{margin:22px 0 10px}#bch-compare-app>p{line-height:1.85}#bch-compare-app .",
      "table-scroll{margin:8px 0 12px}#bch-compare-app .bch-chart{margin:20px 0;padding:16px;min-width:0}#bch-compare-app .bch-chart h3{margin:0 0 12px}#bch-compare-app .cv-controls input[type=number]{width:94px}#bch-compare-app .bch-graph-data{margin-top:15px}#bch-compare-app .bch-graph-data h4{margin:6px 0}#bch-ranges td:last-child{text-align:left;white-space:normal;min-width:260px}#bch-share td:first-child{text-align:left;font-weight:500}#bch-compare-app td{font-variant-numeric:tabular-nums}@media p",
      "rint{#bch-compare-app .cv-controls,#bch-compare-app .st-resize-tools{display:none!important}}\n/* Independent panel resize controls: UI-only overlays, never included in SVG/PNG. */\n.st-panel-options{margin-top:9px}.st-panel-control{padding:8px 0;border-bottom:1px solid #d7e3e8;margin-bottom:8px}.st-panel-heading{display:flex;justify-content:space-between;gap:5px;align-items:center;font-size:12px;color:#29485b}.st-panel-heading button,.st-panels-auto{font-size:11px;padding:4px 7px}.st-panel-actual",
      "{font-size:11px;color:#56717f;margin:2px 0;font-variant-numeric:tabular-nums}.st-panel-resize{position:absolute;box-sizing:border-box;border:1px dashed #bd8636;pointer-events:none;z-index:2}.st-panel-resize[hidden]{display:none}.st-panel-std{border-color:#7767ab}.st-panel-resize-label{position:absolute;top:3px;left:4px;font-size:10px;line-height:1.3;color:#78591d;background:#fffdf5e8;padding:2px 4px;border-radius:3px;white-space:nowrap;max-width:calc(100% - 8px);overflow:hidden;text-overflow:ell",
      "ipsis}.st-panel-std .st-panel-resize-label{color:#67528e;background:#faf7ffe8}.st-panel-handle{pointer-events:auto;border-color:#bd8636;width:11px;height:11px;background:white;z-index:4}.st-panel-std .st-panel-handle{border-color:#7767ab}.st-panel-handle[data-dir=se]{background:#bd8636;width:13px;height:13px}.st-panel-std .st-panel-handle[data-dir=se]{background:#7767ab}.st-panel-handle[data-dir=n]{top:5px}.st-panel-handle[data-dir=s]{top:calc(100% - 5px)}.st-panel-handle[data-dir=w]{left:5px}.s",
      "t-panel-handle[data-dir=e]{left:calc(100% - 5px)}.st-panel-handle[data-dir=se]{left:calc(100% - 5px);top:calc(100% - 5px)}.st-panel-active{border-style:solid;box-shadow:0 0 0 1px #f1c06e88}.st-panel-std.st-panel-active{box-shadow:0 0 0 1px #a399d288}@media print{.st-panel-resize{display:none!important}}"
    ), collapse = "")
    # Short literals avoid the R parser's 10000-character Unicode escape limit on non-UTF-8 locales.
    js <- paste0(c(
      "(function(){\n\"use strict\";\nconst qs=(s, root=document)=>root.querySelector(s);\nconst qsa=(s, root=document)=>Array.from(root.querySelectorAll(s));\nconst byId=id=>document.getElementById(id);\nconst text=el=>el.textContent.trim();\nconst status=(el,msg)=>{if(el)el.textContent=msg;};\n// A single source of truth for profile names, independent of classification IDs.\nlet profileNames=[],originalProfileNames=[];\nconst profileNameListeners=[];\nconst normalizeProfileName=v=>String(v??\"\").replace(/[\\r\\n\\t]",
      "+/g,\" \").trim().slice(0,100);\nconst displayProfileName=i=>profileNames[i]&&profileNames[i]!==\"-\"?profileNames[i]:\"profile_\"+(i+1);\nfunction syncProfileNames(source){\n  qsa(\"[data-profile-name]\").forEach(el=>{\n    const i=Number(el.dataset.profileName),v=profileNames[i]||\"-\";\n    if(el!==source&&el.textContent!==v)el.textContent=v;\n  });\n  const table=byId(\"profile-table\");\n  if(table)table.dataset.profileNames=JSON.stringify(profileNames);\n  profileNameListeners.forEach(fn=>fn(source));\n}\nfuncti",
      "on changeProfileName(i,value,source){\n  if(!Number.isInteger(i)||i<0||i>=profileNames.length)return;\n  profileNames[i]=normalizeProfileName(value);\n  syncProfileNames(source);\n}\nfunction initProfileNames(){\n  const table=byId(\"profile-table\");if(!table)return;\n  const main=qsa(\"tbody tr:first-child td\",table).slice(2);\n  if(!main.length)return;\n  try{originalProfileNames=JSON.parse(table.dataset.originalNames||\"null\")||main.map(c=>normalizeProfileName(c.textContent));}\n  catch(e){originalProfile",
      "Names=main.map(c=>normalizeProfileName(c.textContent));}\n  table.dataset.originalNames=JSON.stringify(originalProfileNames);\n  let saved;try{saved=JSON.parse(table.dataset.profileNames||\"null\");}catch(e){}\n  profileNames=main.map((c,i)=>normalizeProfileName(saved?.[i]??c.textContent));\n  const assign=(id,editable)=>{\n    const t=byId(id);if(!t)return;\n    qsa(\"tbody tr:first-child td\",t).slice(2).forEach((cell,i)=>{\n      cell.dataset.profileName=i%profileNames.length;cell.textContent=profileNam",
      "es[i%profileNames.length]||\"-\";\n      if(!editable)return;\n      cell.contentEditable=\"plaintext-only\";cell.setAttribute(\"role\",\"textbox\");cell.setAttribute(\"aria-label\",\"\ud504\ub85c\ud30c\uc77c \"+(i+1)+\" \uba85\uce6d\");\n      cell.classList.add(\"profile-name-edit\");cell.tabIndex=0;\n      cell.title=\"\ud074\ub9ad\ud558\uc5ec \ud504\ub85c\ud30c\uc77c \uc774\ub984 \uc785\ub825\";\n      cell.addEventListener(\"focus\",()=>{if(cell.textContent.trim()===\"-\")cell.textContent=\"\";});\n      cell.addEventListener(\"input\",()=>changeProfileName(i,cell.textContent,cell));\n      cell.addEventListene",
      "r(\"blur\",()=>{changeProfileName(i,cell.textContent);});\n      cell.addEventListener(\"keydown\",e=>{if(e.key===\"Enter\"){e.preventDefault();cell.blur();}});\n      cell.addEventListener(\"paste\",e=>{\n        // Insert plain text only, retaining the user's selection.\n        e.preventDefault();const plain=normalizeProfileName(e.clipboardData?.getData(\"text/plain\")||\"\");\n        if(!document.execCommand(\"insertText\",false,plain)){cell.textContent=plain;changeProfileName(i,plain,cell);}\n      });\n    })",
      ";\n  };\n  assign(\"profile-table\",true);assign(\"profile-bch-table\",false);assign(\"profile-bch-wide-table\",false);\n  // Every profile-level table keeps the immutable ID and a separate name.\n  qsa(\"main table\").forEach(t=>{\n    const headers=qsa(\"thead th\",t).map(text);\n    const id=headers.findIndex(h=>[\"Profile\",\"Latent\",\"Modal\",\"Term\"].includes(h));\n    if(id<0)return;\n    const idx=t.id===\"profile-freq-table\"?headers.indexOf(\"Name\"):\n      /^Profile_name(?:\\.\\d+)?$/.test(headers[id+1]||\"\")?id+1:",
      "-1;\n    if(idx<0)return;\n    qsa(\"tbody tr\",t).forEach(r=>{\n      const match=/^profile_(\\d+)$/.exec(r.cells[id]?.textContent.trim()||\"\");\n      if(match&&r.cells[idx])r.cells[idx].dataset.profileName=Number(match[1])-1;\n    });\n  });\n  const reset=byId(\"profile-name-reset\");\n  if(reset)reset.addEventListener(\"click\",()=>{\n    profileNames=[...originalProfileNames];syncProfileNames();\n  });\n  for(const [button,tableId,suffix] of [[\"profile-bch-csv\",\"profile-bch-table\",\"_profile_BCH_means.csv\"],[",
      "\"profile-bch-wide-csv\",\"profile-bch-wide-table\",\"_profile_BCH_wide.csv\"]]){const csv=byId(button);\n  if(csv)csv.addEventListener(\"click\",()=>{\n    const t=byId(tableId);if(!t)return;\n    const rows=tableRows(t),columns=rows.shift();\n    // The first row contains profile names; later profile cells are numeric.\n    const numericRows=rows.map((row,i)=>row.map((v,j)=>\n      i>0&&j>=2&&String(v).trim()!==\"\"&&Number.isFinite(Number(v))?Number(v):v));\n    download(document.body.dataset.filename+suffix,",
      "\n      csvData({columns,rows:numericRows},columns.map((_,i)=>i)),\"text/csv\");\n  });\n  }\n  const downloadNames=byId(\"profile-names-r\");\n  if(downloadNames)downloadNames.addEventListener(\"click\",()=>{\n    const quoted=profileNames.map(v=>JSON.stringify(v||\"-\")).join(\", \");\n    download(document.body.dataset.filename+\"_profile_names.R\",\"name_strip <- c(\"+quoted+\")\\n\",\"text/plain\");\n  });\n  syncProfileNames();\n}\nfunction applyProfileNamesToData(data){\n  if(!data||!profileNames.length)return data;\n  ",
      "const name=data.columns.indexOf(\"LPA_name\"),cls=data.columns.indexOf(\"LPA_class\");\n  if(name>=0&&cls>=0)data.rows.forEach(r=>{\n    const i=Number(r[cls])-1;if(Number.isInteger(i)&&i>=0&&i<profileNames.length)r[name]=profileNames[i]||\"-\";\n  });\n  return data;\n}\n\nfunction tableRows(table){\n  const rows=[];\n  Array.from(table.rows).forEach((r,i)=>{\n    rows[i] ||= [];\n    let j=0;\n    Array.from(r.cells).forEach(c=>{\n      while(rows[i][j]!==undefined)j++;\n      for(let a=0;a<c.rowSpan;a++){rows[i+",
      "a] ||= [];for(let b=0;b<c.colSpan;b++)rows[i+a][j+b]=text(c);}\n      j+=c.colSpan;\n    });\n  });return rows;\n}\nfunction tsv(table){return tableRows(table).map(row=>row.map(v=>v.replace(/\\t/g,\" \").replace(/\\r?\\n/g,\" \")).join(\"\\t\")).join(\"\\n\");}\nfunction mdCell(v){return String(v).replace(/&/g,\"&amp;\").replace(/</g,\"&lt;\").replace(/>/g,\"&gt;\").replace(/\\\\/g,\"\\\\\\\\\").replace(/\\|/g,\"\\\\|\").replace(/\\r?\\n/g,\"<br>\");}\nfunction mdTable(table){\n  const rows=tableRows(table);\n  if(!rows.length)return \"\";\n ",
      " const row=r=>\"| \"+r.map(mdCell).join(\" | \")+\" |\";\n  return [row(rows[0]),row(rows[0].map(()=> \"---\")),...rows.slice(1).map(row)].join(\"\\n\");\n}\nfunction fallbackCopy(value,html){\n  const active=document.activeElement;\n  const node=document.createElement(html?\"div\":\"textarea\");\n  node.style.cssText=\"position:fixed;left:-10000px;top:0;opacity:0;white-space:pre\";\n  if(html){node.contentEditable=\"true\";node.innerHTML=value;}else{node.value=value;}\n  document.body.appendChild(node);\n  const selection",
      "=window.getSelection();\n  const ranges=[];if(selection)for(let i=0;i<selection.rangeCount;i++)ranges.push(selection.getRangeAt(i).cloneRange());\n  try{\n    if(html){node.focus();const range=document.createRange();range.selectNodeContents(node);selection.removeAllRanges();selection.addRange(range);}else{node.focus();node.select();}\n    return document.execCommand(\"copy\");\n  }catch(e){return false;}finally{node.remove();if(active&&active.focus)active.focus();if(selection){selection.removeAllRanges",
      "();ranges.forEach(r=>selection.addRange(r));}}\n}\nasync function copyTable(button){\n  const section=button.closest(\"section\");\n  const table=button.dataset.copyTarget?qs(\"table\",byId(button.dataset.copyTarget)):qs(\"table\",section),mode=button.dataset.copy,feedback=qs(\".status\",button.parentElement)||qs(\".status\",section);if(!table){status(feedback,\"\ubcf5\uc0ac\ud560 \ubd84\uc11d \uacb0\uacfc\uac00 \uc5c6\uc2b5\ub2c8\ub2e4.\");return;}\n  const plain=mode===\"md\"?mdTable(table):tsv(table);\n  let html=null;\n  if(mode===\"rich\"){\n    const clone=table.cloneNode",
      "(true);\n    qsa(\"[contenteditable]\",clone).forEach(c=>{c.removeAttribute(\"contenteditable\");c.removeAttribute(\"role\");c.removeAttribute(\"tabindex\");});\n    clone.style.cssText=\"border-collapse:collapse;font-family:Arial,Malgun Gothic,sans-serif;\";\n    qsa(\"th,td\",clone).forEach(cell=>{\n      cell.style.cssText=\"border-bottom:1px solid #b9c7d0;padding:6px 9px;\"+(cell.tagName===\"TH\"?\"font-weight:bold;background:#eef3f6;border-top:2px solid #35495c;\":\"\");\n    });\n    html=clone.outerHTML;\n  }\n  let",
      " ok=false;\n  try{\n    if(html&&navigator.clipboard&&window.ClipboardItem&&navigator.clipboard.write){\n      await navigator.clipboard.write([new ClipboardItem({\"text/html\":new Blob([html],{type:\"text/html\"}),\"text/plain\":new Blob([plain],{type:\"text/plain\"})})]);ok=true;\n    }else if(!html&&navigator.clipboard&&navigator.clipboard.writeText){await navigator.clipboard.writeText(plain);ok=true;}\n  }catch(e){}\n  if(!ok)ok=fallbackCopy(html||plain,Boolean(html));\n  let plainFallback=false;\n  if(!ok&",
      "&html){ok=fallbackCopy(plain,false);plainFallback=ok;}\n  status(feedback,ok?(plainFallback?\"\ud14d\uc2a4\ud2b8\ub85c \ubcf5\uc0ac \uc644\ub8cc\":\"\ubcf5\uc0ac \uc644\ub8cc\"):\"\ubcf5\uc0ac \uad8c\ud55c\uc774 \ucc28\ub2e8\ub418\uc5c8\uc2b5\ub2c8\ub2e4. \ud45c\ub97c \uc120\ud0dd\ud558\uc5ec Ctrl+C\ub97c \uc0ac\uc6a9\ud558\uc138\uc694.\");\n}\nfunction download(name,content,type){\n  const blob=new Blob([\"\\uFEFF\",content],{type:type+\";charset=utf-8\"});\n  const url=URL.createObjectURL(blob),a=document.createElement(\"a\");\n  a.href=url;a.download=name;document.body.appendChild(a);a.click();a.remove();\n  setTimeout(()=>URL.revokeObjectURL(url),30000);\n}\n// Global and per-figure colour",
      " modes; the original R PNG bytes are never changed.\nlet applyStudioTone=null;\nfunction figureIsGray(figure){return qs(\".image-frame\",figure)?.dataset.gray===\"true\";}\nfunction setFigureGray(figure,gray){\n  const frame=qs(\".image-frame\",figure),img=qs(\"img\",figure);\n  if(!frame||!img)return;\n  frame.dataset.gray=String(!!gray);\n  img.style.filter=gray?\"grayscale(1)\":\"none\";\n  qsa(\"[data-figure-tone]\",figure).forEach(b=>{\n    const active=b.dataset.figureTone===(gray?\"gray\":\"color\");\n    b.setAttri",
      "bute(\"aria-pressed\",String(active));b.classList.toggle(\"tone-active\",active);\n  });\n}\nfunction initFigureTone(figure){\n  qsa(\"[data-figure-tone]\",figure).forEach(b=>b.addEventListener(\"click\",()=>setFigureGray(figure,b.dataset.figureTone===\"gray\")));\n  setFigureGray(figure,figureIsGray(figure));\n}\nfunction setReportTone(gray){\n  qsa(\"figure\").forEach(f=>setFigureGray(f,gray));\n  if(applyStudioTone)applyStudioTone(gray);if(applyCovTone)applyCovTone(gray);if(applyBchTone)applyBchTone(gray);schedul",
      "eReportSave();\n}\n// Use the same luminance coefficients as the CSS grayscale filter. Process\n// rows in bounded strips rather than allocating an extra full-size image.\nfunction grayscaleCanvas(ctx,w,h){\n  for(let y=0;y<h;y+=128){\n    const rows=Math.min(128,h-y),im=ctx.getImageData(0,y,w,rows),d=im.data;\n    for(let i=0;i<d.length;i+=4){\n      const v=Math.round(.2126*d[i]+.7152*d[i+1]+.0722*d[i+2]);\n      d[i]=v;d[i+1]=v;d[i+2]=v;\n    }\n    ctx.putImageData(im,0,y);\n  }\n}\nfunction studioTone(s,",
      "kind,gray){\n  const v={...s,bw:!!gray};\n  // If all profile lines shared the same dash pattern, assign distinguishable\n  // patterns when entering monochrome mode. Respect existing custom patterns.\n  if(gray&&kind===\"line\"&&Array.isArray(v.dashes)&&new Set(v.dashes).size===1)\n    v.dashes=v.dashes.map((_,i)=>i%studioDashes.length);\n  return v;\n}\nfunction studioGrayColor(i,n){\n  const v=n<=1?85:Math.round(35+(214-35)*i/(n-1));\n  const hex=v.toString(16).padStart(2,\"0\");return \"#\"+hex+hex+hex;\n}\n\n",
      "// Neutralize decorative stroke and fill colours as well as plotted series.\nfunction monoSvgColors(svg){\n  return svg.replace(/(fill|stroke)=\"#([0-9a-f]{6})\"/gi,(_,a,hex)=>{\n    const r=parseInt(hex.slice(0,2),16),g=parseInt(hex.slice(2,4),16),b=parseInt(hex.slice(4,6),16);\n    const v=Math.round(.2126*r+.7152*g+.0722*b).toString(16).padStart(2,\"0\");\n    return a+'=\"#'+v+v+v+'\"';\n  });\n}\n\nfunction encodeStateSvg(v){const bytes=new TextEncoder().encode(v);let b=\"\";for(let i=0;i<bytes.length;i+=81",
      "92)b+=String.fromCharCode(...bytes.subarray(i,i+8192));return btoa(b);}\nfunction markdown(){\n  const blocks=[\"# \"+text(qs(\"h1\")),...qsa(\"header p\").map(text)];\n  qsa(\"main section\").forEach(section=>{\n    Array.from(section.children).forEach(el=>{\n      const tag=el.tagName;\n      if(tag===\"H2\"||tag===\"H3\")blocks.push((tag===\"H2\"?\"## \":\"### \")+text(el));\n      else if(tag===\"P\")blocks.push(text(el));\n      else if(tag===\"PRE\")blocks.push(\"```text\\n\"+el.textContent.trimEnd()+\"\\n```\");\n      else ",
      "if(el.id===\"chart-studio\"){blocks.push(...studioMarkdown(el));}\n      else if(el.id===\"bch-compare-app\"){blocks.push(...bchMarkdown(el));}\n      else if(el.id===\"covariate-app\"){const t=qs(\"#cv-result table\",el);if(t){blocks.push(text(qs(\"#cv-status\",el)),mdTable(t),text(qs(\"#cv-interpret\",el)));qsa(\".cv-chart\",el).forEach(ch=>{const svg=qs(\".st-svg-body svg\",ch),ft=qs(\".cv-figure-data table\",ch);if(svg)blocks.push(\"**\"+text(qs(\"h3\",ch))+\"**\",'<img src=\"data:image/svg+xml;base64,'+encodeStateSvg",
      "(svg.outerHTML)+'\" alt=\"Covariate plot\">');if(ft)blocks.push(text(qs(\".cv-figure-note\",ch)),mdTable(ft));});if(cvActiveReport)blocks.push(cvActiveReport.md);}}\n      else if(el.id===\"data-viewer\"){const data=getDataset();if(data)blocks.push(rowsMarkdown([data.columns,...data.rows]));}\n      else if(el.classList.contains(\"table-scroll\"))blocks.push(mdTable(qs(\"table\",el)));\n      else if(tag===\"FIGURE\"){\n        const image=qs(\"img\",el),frame=qs(\".image-frame\",el);\n        const cap=qs(\"figcaptio",
      "n\",el);\n        if(cap)blocks.push(\"**\"+text(cap)+\"**\");\n        const w=Number(frame.dataset.width)||Math.round(frame.clientWidth),h=Number(frame.dataset.height)||Math.round(frame.clientHeight);\n        const alt=image.alt.replace(/&/g,\"&amp;\").replace(/\"/g,\"&quot;\").replace(/</g,\"&lt;\").replace(/>/g,\"&gt;\");\n        const hasMargin=readMargin(frame).some(v=>v>0);\n        const src=hasMargin||figureIsGray(el)?figureCanvas(el).toDataURL(\"image/png\"):image.getAttribute(\"src\");\n        blocks.push",
      "('<img src=\"'+src+'\" alt=\"'+alt+'\" width=\"'+w+'\" height=\"'+h+'\">');\n      }\n    });\n  });\n  return blocks.join(\"\\n\\n\")+\"\\n\";\n}\n// Store settings only; the survey data stays in the report's embedded payload.\n// A report fingerprint prevents accidentally applying unrelated projects.\nlet reportDB=null,reportStorageKey=\"\",reportSaveTimer=0,reportStoreMode=\"\uc5c6\uc74c\";\nlet covState=null,resizePrefs={};\nconst stateJson=(v,f)=>{try{return JSON.parse(v||\"null\")??f;}catch(e){return f;}};\nfunction encodeState(v)",
      "{const bytes=new TextEncoder().encode(JSON.stringify(v));let s=\"\";for(let i=0;i<bytes.length;i+=8192)s+=String.fromCharCode(...bytes.subarray(i,i+8192));return btoa(s);}\nfunction decodeState(v){try{return JSON.parse(new TextDecoder().decode(Uint8Array.from(atob(v),c=>c.charCodeAt(0))));}catch(e){return null;}}\nfunction reportHash(s){\n  // Two independent 32-bit rolling hashes, based on payload bytes.\n  let a=2166136261,b=0x9e3779b9;for(let i=0;i<s.length;i++){const c=s.charCodeAt(i);a=Math.imul(",
      "a^c,16777619);b=Math.imul(b^c,2246822519);}\n  return (a>>>0).toString(16)+\"-\"+(b>>>0).toString(16);\n}\nfunction captureReportState(){\n  const table=byId(\"profile-table\"),studio=byId(\"chart-studio\"),viewer=byId(\"data-viewer\");\n  return {version:1,stamp:Date.now(),names:stateJson(table?.dataset.profileNames,null),\n    studio:stateJson(studio?.dataset.state,null),viewer:stateJson(viewer?.dataset.state,null),\n    figures:qsa(\"figure .image-frame\").map(f=>({width:f.dataset.width,height:f.dataset.heigh",
      "t,lock:f.dataset.lock,margin:f.dataset.margin,gray:f.dataset.gray})),\n    details:qsa(\"details\").filter(d=>!d.closest(\"#covariate-app\")).map(d=>d.open),\n    resizePrefs,cov:covState,bchCompare:bchCompareState};\n}\nfunction restoreReportState(s){\n  if(!s||s.version!==1)return;\n  const t=byId(\"profile-table\"),st=byId(\"chart-studio\"),v=byId(\"data-viewer\");\n  if(t&&Array.isArray(s.names))t.dataset.profileNames=JSON.stringify(s.names);\n  if(st&&s.studio)st.dataset.state=JSON.stringify(s.studio);\n  if(",
      "v&&s.viewer)v.dataset.state=JSON.stringify(s.viewer);\n  qsa(\"figure .image-frame\").forEach((f,i)=>{const r=s.figures?.[i];if(r)for(const k of [\"width\",\"height\",\"lock\",\"margin\",\"gray\"])if(r[k]!==undefined)f.dataset[k]=String(r[k]);});\n  covState=s.cov||null;bchCompareState=s.bchCompare||null;resizePrefs=s.resizePrefs&&typeof s.resizePrefs===\"object\"?s.resizePrefs:{};\n}\nfunction reportStorageStatus(msg){const el=byId(\"report-storage-status\");if(el)el.textContent=msg;}\nfunction idbOpen(){\n  return ",
      "new Promise((resolve,reject)=>{\n    if(!globalThis.indexedDB)return reject(Error(\"IndexedDB \ubbf8\uc9c0\uc6d0\"));\n    const req=indexedDB.open(\"jjstat-lpa-report\",1);\n    req.onupgradeneeded=()=>{if(!req.result.objectStoreNames.contains(\"settings\"))req.result.createObjectStore(\"settings\");};\n    req.onsuccess=()=>resolve(req.result);req.onerror=()=>reject(req.error);req.onblocked=()=>reject(Error(\"IndexedDB \ucc28\ub2e8\"));\n  });\n}\nfunction idbGet(db,key){return new Promise((resolve,reject)=>{const req=db.transaction(\"",
      "settings\",\"readonly\").objectStore(\"settings\").get(key);req.onsuccess=()=>resolve(req.result);req.onerror=()=>reject(req.error);});}\nfunction idbPut(db,key,value){return new Promise((resolve,reject)=>{const tx=db.transaction(\"settings\",\"readwrite\");tx.objectStore(\"settings\").put(value,key);tx.oncomplete=resolve;tx.onerror=()=>reject(tx.error);tx.onabort=()=>reject(tx.error);});}\nasync function loadReportState(){\n  const payload=(byId(\"data-payload\")?.textContent||\"\")+(byId(\"chart-studio-payload\")",
      "?.textContent||\"\");\n  const instance=document.body.dataset.reportInstance||\"original\";\n  reportStorageKey=\"lpa-v7-\"+reportHash(payload)+\"-\"+instance;\n  const embedded=decodeState(byId(\"report-state\")?.textContent||\"\");\n  let saved=null;\n  // file:// IndexedDB access is browser-dependent. Timeout prevents a blocked\n  // database request from stopping the report.\n  try{\n    reportDB=await Promise.race([idbOpen(),new Promise((_,reject)=>setTimeout(()=>reject(Error(\"IndexedDB \uc9c0\uc5f0\")),1500))]);\n    sav",
      "ed=await Promise.race([idbGet(reportDB,reportStorageKey),new Promise((_,reject)=>setTimeout(()=>reject(Error(\"IndexedDB \uc77d\uae30 \uc9c0\uc5f0\")),1500))]);\n    reportStoreMode=\"IndexedDB\";\n  }catch(e){\n    reportDB=null;\n    try{saved=stateJson(localStorage.getItem(reportStorageKey),null);localStorage.setItem(reportStorageKey+\"-probe\",\"1\");localStorage.removeItem(reportStorageKey+\"-probe\");reportStoreMode=\"localStorage\";}\n    catch(e){reportStoreMode=\"\uc5c6\uc74c\";}\n  }\n  const chosen=saved&&(!embedded||saved.stamp>=embe",
      "dded.stamp)?saved:embedded;\n  restoreReportState(chosen);\n  reportStorageStatus(reportStoreMode===\"\uc5c6\uc74c\"?\"\ub85c\uceec \uc800\uc7a5 \uc81c\ud55c\ub428 \u00b7 HTML \ub2e4\uc6b4\ub85c\ub4dc\ub85c \uc124\uc815 \ubcf4\uad00\":reportStoreMode+\" \uc124\uc815 \uc790\ub3d9 \uc800\uc7a5\"+(chosen?\" \u00b7 \ubcf5\uc6d0 \uc644\ub8cc\":\"\"));\n  return chosen;\n}\nasync function saveReportState(){\n  if(!reportStorageKey)return;\n  const record=captureReportState();\n  try{\n    if(reportDB)await idbPut(reportDB,reportStorageKey,record);\n    else if(reportStoreMode===\"localStorage\")localStorage.setItem(reportStorageKey,JSON.stringify(record));\n    else retu",
      "rn;\n    reportStorageStatus(reportStoreMode+\" \uc124\uc815 \uc800\uc7a5 \uc644\ub8cc\");\n  }catch(e){reportStorageStatus(\"\ub85c\uceec \uc800\uc7a5 \uc2e4\ud328 \u00b7 HTML \ub2e4\uc6b4\ub85c\ub4dc\ub85c \uc124\uc815\uc744 \ubcf4\uad00\ud558\uc138\uc694.\");}\n}\nfunction scheduleReportSave(){\n  clearTimeout(reportSaveTimer);reportSaveTimer=setTimeout(saveReportState,300);\n}\nfunction initReportAutosave(){\n  [\"input\",\"change\",\"click\",\"pointerup\",\"focusout\",\"toggle\"].forEach(type=>document.addEventListener(type,scheduleReportSave,true));\n  document.addEventListener(\"visibilitychange\",()=>{if(document.visibilityState===\"hidden\"){",
      "clearTimeout(reportSaveTimer);saveReportState();}});\n  window.addEventListener(\"pagehide\",()=>{clearTimeout(reportSaveTimer);saveReportState();});\n  const reset=byId(\"clear-report-settings\");\n  if(reset)reset.addEventListener(\"click\",async()=>{\n    if(!confirm(\"\uc774 \ubcf4\uace0\uc11c\uc758 \ub85c\uceec \uc124\uc815\uc744 \uc0ad\uc81c\ud558\uace0 \ucd08\uae30 \uc0c1\ud0dc\ub85c \ub2e4\uc2dc \uc5f4\uae4c\uc694?\"))return;\n    clearTimeout(reportSaveTimer);reportStorageKey && await (async()=>{try{if(reportDB){const tx=reportDB.transaction(\"settings\",\"readwrite\");tx.objectStore(\"settings\").delete(reportStorageKey);",
      "await new Promise((res,rej)=>{tx.oncomplete=res;tx.onerror=rej;});}else localStorage.removeItem(reportStorageKey);}catch(e){}})();\n    reportStorageKey=\"\";location.reload();\n  });\n}\nfunction htmlSnapshot(){\n  const state=captureReportState(),root=document.documentElement.cloneNode(true);\n  const snapshotBody=qs(\"body\",root);\n  // Export instance has its own storage key: the embedded snapshot wins when\n  // first opened, even if the source report has newer settings in IndexedDB.\n  snapshotBody.da",
      "taset.reportInstance=\"export-\"+Date.now()+\"-\"+Math.random().toString(36).slice(2,10);\n  let slot=qs(\"#report-state\",root);\n  if(!slot){slot=document.createElement(\"script\");slot.id=\"report-state\";slot.type=\"application/octet-stream\";snapshotBody.append(slot);}\n  slot.textContent=encodeState(state);\n  qsa(\"[data-ephemeral]\",root).forEach(el=>el.remove());\n  qsa(\".status,.st-exportstatus,.figure-tone-status\",root).forEach(el=>{el.textContent=\"\";delete el.dataset.busy;});\n  // Current ordinary form",
      " values and open/closed state also survive as HTML.\n  const old=qsa(\"input,select,textarea,details\",document),copy=qsa(\"input,select,textarea,details\",root);\n  old.forEach((el,i)=>{const x=copy[i];if(!x)return;\n    if(el.tagName===\"INPUT\"){if([\"checkbox\",\"radio\"].includes(el.type))x.toggleAttribute(\"checked\",el.checked);else x.setAttribute(\"value\",el.value);}\n    else if(el.tagName===\"SELECT\")Array.from(x.options).forEach((op,j)=>op.toggleAttribute(\"selected\",j===el.selectedIndex));\n    else if(",
      "el.tagName===\"TEXTAREA\")x.textContent=el.value;\n    else if(el.tagName===\"DETAILS\")x.toggleAttribute(\"open\",el.open);\n  });\n  return \"<!DOCTYPE html>\\n\"+root.outerHTML;\n}\n\nfunction initFigure(figure){\n  const frame=qs(\".image-frame\",figure), image=qs(\"img\",figure), lock=qs(\".ratio\",figure), dim=qs(\".dimension\",figure), scroll=qs(\".figure-scroll\",figure);\n  const ratio=Number(frame.dataset.ratio)||1.7;\n  const marginInputs=qsa(\".margin-value\",figure);\n  let marginPt=readMargin(frame);\n  function ",
      "applyMargin(){\n    const w=Number(frame.dataset.width)||frame.clientWidth,h=Number(frame.dataset.height)||frame.clientHeight;\n    const px=fitMargin(marginPt,w,h);\n    frame.style.padding=px.map(v=>v+\"px\").join(\" \");\n    frame.dataset.margin=JSON.stringify(marginPt);\n  }\n  marginInputs.forEach((input,i)=>{\n    input.value=marginPt[i];\n    input.addEventListener(\"input\",()=>{\n      marginPt[i]=Math.max(0,Math.min(300,Number(input.value)||0));applyMargin();\n    });\n  });\n  const resetMargin=qs(\".r",
      "eset-margin\",figure);\n  if(resetMargin)resetMargin.addEventListener(\"click\",()=>{\n    marginPt=[0,0,0,0];marginInputs.forEach(input=>input.value=0);applyMargin();\n  });\n  const example=qs(\".example-margin\",figure);\n  if(example)example.addEventListener(\"click\",()=>{\n    marginPt=[25,30,35,30];marginInputs.forEach((input,i)=>input.value=marginPt[i]);applyMargin();\n  });\n  const available=()=>Math.max(160,scroll.clientWidth-30);\n  const clamp=(v,min,max)=>Math.min(max,Math.max(min,v));\n  function ",
      "size(w,h){\n    w=Math.round(clamp(w,80,6000));h=Math.round(clamp(h,60,6000));\n    frame.style.width=w+\"px\";frame.style.height=h+\"px\";\n    frame.dataset.width=w;frame.dataset.height=h;\n    dim.textContent=w+\" \u00d7 \"+h+\" px\";applyMargin();\n  }\n  function reset(){const w=Math.min(available(),Number(frame.dataset.initialWidth)||1200);size(w,w/ratio);}\n  if(frame.dataset.width&&frame.dataset.height)size(Number(frame.dataset.width),Number(frame.dataset.height));else reset();\n  lock.checked=frame.dataset.",
      "lock!==\"false\";\n  lock.addEventListener(\"change\",()=>{frame.dataset.lock=String(lock.checked);if(lock.checked)size(Number(frame.dataset.width),Number(frame.dataset.width)/ratio);});\n  qs(\".reset-size\",figure).addEventListener(\"click\",reset);\n  function resize(dir,w,h,dx,dy){\n    let nw=w,nh=h;\n    if(dir.includes(\"e\"))nw=w+dx;\n    if(dir===\"w\")nw=w-dx;\n    if(dir.includes(\"s\"))nh=h+dy;\n    if(dir===\"n\")nh=h-dy;\n    if(lock.checked){\n      if(dir===\"n\"||dir===\"s\")nw=nh*ratio;\n      else if(dir===",
      "\"se\"&&Math.abs(dy)>Math.abs(dx)/ratio)nw=nh*ratio;\n      nw=clamp(nw,Math.max(80,60*ratio),Math.min(6000,6000*ratio));nh=nw/ratio;\n    }\n    size(nw,nh);\n  }\n  qsa(\".handle\",figure).forEach(handle=>{\n    let drag=null;\n    handle.addEventListener(\"pointerdown\",e=>{\n      e.preventDefault();handle.setPointerCapture(e.pointerId);\n      drag={x:e.clientX,y:e.clientY,w:Number(frame.dataset.width),h:Number(frame.dataset.height)};\n    });\n    handle.addEventListener(\"pointermove\",e=>{if(drag)resize(ha",
      "ndle.dataset.dir,drag.w,drag.h,e.clientX-drag.x,e.clientY-drag.y);});\n    [\"pointerup\",\"pointercancel\",\"lostpointercapture\"].forEach(event=>handle.addEventListener(event,()=>drag=null));\n    handle.addEventListener(\"keydown\",e=>{\n      const delta=e.shiftKey?40:10,dx=e.key===\"ArrowLeft\"?-delta:e.key===\"ArrowRight\"?delta:0,dy=e.key===\"ArrowUp\"?-delta:e.key===\"ArrowDown\"?delta:0;\n      if(dx||dy){e.preventDefault();resize(handle.dataset.dir,Number(frame.dataset.width),Number(frame.dataset.height),",
      "dx,dy);}\n    });\n  });\n}\nfunction getDataset(){\n  const el=byId(\"data-payload\");if(!el)return null;\n  return applyProfileNamesToData(JSON.parse(new TextDecoder().decode(Uint8Array.from(atob(el.textContent.trim()),ch=>ch.charCodeAt(0)))));\n}\nfunction rowsMarkdown(rows){\n  if(!rows.length)return \"\";\n  const row=r=>\"| \"+r.map(v=>mdCell(v==null?\"\":v)).join(\" | \")+\" |\";\n  return [row(rows[0]),row(rows[0].map(()=> \"---\")),...rows.slice(1).map(row)].join(\"\\n\");\n}\nfunction csvData(data,indices){\n  const",
      " cell=v=>{\n    if(v==null)return \"\";\n    let s=String(v);\n    // Keep numeric values numeric; prevent spreadsheet formula interpretation of text.\n    if(typeof v===\"string\" && /^\\s*[=+@-]./.test(s))s=\"'\"+s;\n    return '\"'+s.replace(/\"/g,'\"\"')+'\"';\n  };\n  return [indices.map(i=>cell(data.columns[i])).join(\",\"),...data.rows.map(r=>indices.map(i=>cell(r[i])).join(\",\"))].join(\"\\r\\n\")+\"\\r\\n\";\n}\nfunction initData(){\n  const data=getDataset();if(!data)return;\n  const cols=data.columns,all=cols.map((_,i",
      ")=>i),focus=new Set(data.focus);\n  const picker=byId(\"data-columns\"),select=byId(\"data-size\"),custom=byId(\"data-custom-size\"),\n    table=byId(\"data-grid\"),count=byId(\"data-count\"),prev=byId(\"data-prev\"),next=byId(\"data-next\");\n  const viewer=byId(\"data-viewer\"),saved=stateJson(viewer.dataset.state,{});\n  let chosen=new Set(Array.isArray(saved.cols)?saved.cols.filter(i=>all.includes(i)):all),page=Number(saved.page)||0;\n  if(saved.size&&Array.from(select.options).some(o=>o.value===saved.size))sele",
      "ct.value=saved.size;\n  if(saved.custom)custom.value=saved.custom;\n  picker.replaceChildren();\n  const checks=cols.map((c,i)=>{\n    const label=document.createElement(\"label\"),input=document.createElement(\"input\");\n    input.type=\"checkbox\";input.checked=chosen.has(i);input.addEventListener(\"change\",()=>{\n      if(input.checked)chosen.add(i);else chosen.delete(i);render();\n    });\n    label.append(input,document.createTextNode(c));picker.append(label);return input;\n  });\n  const selected=()=>all.",
      "filter(i=>chosen.has(i));\n  const pageSize=()=>select.value===\"all\"?Math.max(1,data.rows.length):\n    select.value===\"custom\"?Math.max(1,Math.min(data.rows.length||1,Math.floor(Number(custom.value)||1))):Number(select.value)||10;\n  const makeCell=(tag,value)=>{\n    const el=document.createElement(tag);\n    el.textContent=value==null?\"\":typeof value===\"number\"?String(Number(value.toPrecision(9))):String(value);\n    return el;\n  };\n  function render(){\n    const idx=selected(),size=pageSize(),maxP",
      "age=Math.max(0,Math.ceil(data.rows.length/size)-1);\n    page=Math.min(Math.max(0,page),maxPage);\n    const start=page*size,end=Math.min(start+size,data.rows.length);\n    const header=document.createElement(\"tr\");idx.forEach(i=>header.append(makeCell(\"th\",cols[i])));\n    table.tHead.replaceChildren(header);\n    const fragment=document.createDocumentFragment();\n    for(let i=start;i<end;i++){\n      const tr=document.createElement(\"tr\");idx.forEach(j=>tr.append(makeCell(\"td\",data.rows[i][j])));frag",
      "ment.append(tr);\n    }\n    table.tBodies[0].replaceChildren(fragment);\n    count.textContent=(data.rows.length?start+1:0)+\"\u2013\"+end+\" / \"+data.rows.length+\" \ud589 \u00b7 \"+idx.length+\" / \"+cols.length+\" \uc5f4\";\n    if(!idx.length)count.textContent+=\" \u00b7 \ud45c\uc2dc\ud560 \uc5f4\uc744 \uc120\ud0dd\ud558\uc138\uc694.\";\n    prev.disabled=page===0;next.disabled=page>=maxPage;byId(\"csv-selected\").disabled=!idx.length;\n    viewer.dataset.state=JSON.stringify({cols:idx,page,size:select.value,custom:custom.value});\n  }\n  function setColumns(indices){chosen=new Set(in",
      "dices);checks.forEach((c,i)=>c.checked=chosen.has(i));render();}\n  byId(\"data-all-cols\").addEventListener(\"click\",()=>setColumns(all));\n  byId(\"data-focus-cols\").addEventListener(\"click\",()=>setColumns(all.filter(i=>focus.has(cols[i]))));\n  select.addEventListener(\"change\",()=>{custom.hidden=select.value!==\"custom\";page=0;render();});\n  custom.addEventListener(\"input\",()=>{page=0;render();});\n  prev.addEventListener(\"click\",()=>{page--;render();});next.addEventListener(\"click\",()=>{page++;render",
      "();});\n  byId(\"csv-all\").addEventListener(\"click\",()=>download(document.body.dataset.filename+\"_BCH.csv\",csvData(data,all),\"text/csv\"));\n  byId(\"csv-selected\").addEventListener(\"click\",()=>download(document.body.dataset.filename+\"_selected.csv\",csvData(data,selected()),\"text/csv\"));\n  custom.hidden=select.value!==\"custom\";render();\n  profileNameListeners.push(()=>{applyProfileNamesToData(data);render();});\n}\nfunction readMargin(frame){\n  try{const values=JSON.parse(frame.dataset.margin||\"[0,0,0,",
      "0]\");if(Array.isArray(values)&&values.length===4)return values.map(v=>Math.max(0,Math.min(300,Number(v)||0)));}catch(e){}\n  return [0,0,0,0];\n}\nfunction fitMargin(pt,w,h){\n  const px=pt.map(v=>v*96/72);\n  const sx=Math.min(1,Math.max(0,w-40)/Math.max(1,px[1]+px[3]));\n  const sy=Math.min(1,Math.max(0,h-40)/Math.max(1,px[0]+px[2]));\n  return [px[0]*sy,px[1]*sx,px[2]*sy,px[3]*sx];\n}\nfunction figureCanvas(figure,originalSize=false,forceGray=false,size=null){\n  const img=qs(\"img\",figure),frame=qs(\".i",
      "mage-frame\",figure);\n  const canvas=document.createElement(\"canvas\");\n  canvas.width=size?.width??(originalSize?img.naturalWidth:Math.max(1,Number(frame.dataset.width)||frame.clientWidth));\n  canvas.height=size?.height??(originalSize?img.naturalHeight:Math.max(1,Number(frame.dataset.height)||frame.clientHeight));\n  if(!canvas.width||!canvas.height)throw Error(\"\uc774\ubbf8\uc9c0\uac00 \uc544\uc9c1 \ub85c\ub4dc\ub418\uc9c0 \uc54a\uc558\uc2b5\ub2c8\ub2e4.\");\n  if(canvas.width>16384||canvas.height>16384||canvas.width*canvas.height>100000000)throw Error(\"\uc774\ubbf8\uc9c0\uac00 \ub108\ubb34 \ud07d\ub2c8\ub2e4. \ud604\uc7ac \ud06c\uae30",
      " \ub2e4\uc6b4\ub85c\ub4dc \ub610\ub294 \uc6f9 \ud3b8\uc9d1\ud615 SVG\ub97c \uc0ac\uc6a9\ud558\uc138\uc694.\");\n  const [t,r,b,l]=originalSize?[0,0,0,0]:fitMargin(readMargin(frame),canvas.width,canvas.height);\n  const gray=forceGray||figureIsGray(figure);\n  const ctx=canvas.getContext(\"2d\",{willReadFrequently:gray});ctx.fillStyle=\"#fff\";ctx.fillRect(0,0,canvas.width,canvas.height);\n  ctx.drawImage(img,l,t,Math.max(1,canvas.width-l-r),Math.max(1,canvas.height-t-b));\n  if(gray)grayscaleCanvas(ctx,canvas.width,canvas.height);\n  return canvas;\n}\nasync function downloadImage(figur",
      "e,resized,grayOriginal=false){\n  const img=qs(\"img\",figure),frame=qs(\".image-frame\",figure),index=qsa(\"figure\").indexOf(figure)+1;\n  const feedback=qs(\".figure-tone-status\",figure),gray=grayOriginal||figureIsGray(figure);\n  if(feedback.dataset.busy===\"true\")return;feedback.dataset.busy=\"true\";\n  const name=document.body.dataset.filename+\"_figure_\"+index+(resized?\"_resized\":\"\")+(gray?\"_gray\":\"\")+\".png\";\n  try{\n    if(!img.complete||!img.naturalWidth)await img.decode();\n    if(!resized&&!gray){\n  ",
      "    const uri=img.getAttribute(\"src\"),bytes=Uint8Array.from(atob(uri.split(\",\")[1]),v=>v.charCodeAt(0));\n      pngLink(new Blob([bytes],{type:\"image/png\"}),name,feedback,\"\uc6d0\ubcf8 PNG \uc900\ube44 \uc644\ub8cc\");return;\n    }\n    const d=Number(frame.dataset.dpi)||300,w=resized?Number(frame.dataset.width)||frame.clientWidth:img.naturalWidth*96/d,\n      h=resized?Number(frame.dataset.height)||frame.clientHeight:img.naturalHeight*96/d;\n    let error=null;\n    for(const budget of [60000000,36000000,16000000,6000000]){\n     ",
      " const size=pngDimensions(w,h,resized?96:d,budget,budget===60000000?12000:budget===36000000?8192:budget===16000000?6000:4000);let c;\n      try{c=figureCanvas(figure,!resized,gray,size);const blob=await studioPngDpi(await pngCanvasBlob(c),size.dpi);\n        pngLink(blob,name,feedback,size.width+\" \u00d7 \"+size.height+\" px / \"+size.dpi.toFixed(2)+\" DPI\"+(size.dpi<size.requested?\" (\uc790\ub3d9 \ucd95\uc18c)\":\"\"));return;\n      }catch(e){error=e;}finally{if(c){c.width=1;c.height=1;}}\n    }throw error||Error(\"PNG \uc0dd\uc131 \uc2e4\ud328\");\n ",
      " }catch(e){status(feedback,\"PNG \uc800\uc7a5 \uc624\ub958: \"+e.message);}finally{feedback.dataset.busy=\"false\";}\n}\n\n// Offline publication chart studio. Values are immutable summaries from the R fit.\nconst studioPalette=[\"#4285a6\",\"#c38f42\",\"#4d9274\",\"#b36c98\",\"#6d84bd\",\"#9f654c\",\"#738548\",\"#6f5a9b\",\"#a05c5c\",\"#508c95\"];\nconst studioDashes=[\"\",\"8 5\",\"2 4\",\"10 4 2 4\",\"15 5\",\"8 3 2 3 2 3\"];\nconst studioDashNames=[\"\uc2e4\uc120\",\"\ud30c\uc120\",\"\uc810\uc120\",\"\uc77c\uc810\uc1c4\uc120\",\"\uae34 \ud30c\uc120\",\"\uc774\uc810\uc1c4\uc120\"];\nconst studioGray=[\"#202020\",\"#505050\",\"#777777\",\"#999999\",\"#b6b6b6\"",
      ",\"#d0d0d0\"];\nconst studioKinds=[\"raw\",\"std\",\"line\"];\nconst studioTitles={raw:\"\uc6d0\uc810\uc218 \uadf8\ub798\ud504\",std:\"\ud45c\uc900\uc810\uc218 \uadf8\ub798\ud504\",line:\"\uc7a0\uc7ac\ud504\ub85c\ud30c\uc77c \ucd94\uc815\ud3c9\uade0 \uc120 \uadf8\ub798\ud504\"};\nconst clampN=(v,a,b,f)=>{const n=Number(v);return Number.isFinite(n)?Math.max(a,Math.min(b,n)):f;};\nconst xesc=v=>String(v??\"\").replace(/&/g,\"&amp;\").replace(/</g,\"&lt;\").replace(/>/g,\"&gt;\").replace(/\"/g,\"&quot;\").replace(/'/g,\"&apos;\");\nconst validColor=(v,f)=>/^#[0-9a-f]{6}$/i.test(String(v))?v:f;\nconst finiteValue=v=>typeof v===\"number\"&&Number.isFinite(v);\nconst p",
      "tPx=v=>v*96/72;\nconst cmPx=v=>v*96/2.54;\nconst niceNum=x=>Number(x.toPrecision(10));\nfunction studioDefaults(data,kind){\n  const line=kind===\"line\";\n  const opt=data.defaults||{};\n  const lim=opt[kind+\"Limits\"];\n  return {\n    title:\"\",xTitle:\"\",yTitle:line?\"\ucd94\uc815 \ud3c9\uade0\":kind===\"raw\"?\"Raw score\":\"Z-score\",\n    width:line?24:25,height:line?14:20,dpi:opt.dpi||300,font:opt.font||\"Malgun Gothic\",\n    titlePt:15,axisPt:11,tickPt:opt.axisPt||10,stripPt:opt.stripPt||11,legendPt:10,angle:line?25:45,wrap:12,\n ",
      "   top:opt.margin?.[0]??12,right:opt.margin?.[1]??14,bottom:opt.margin?.[2]??14,left:opt.margin?.[3]??14,cols:Math.min(2,data.profiles.length),\n    ymin:Array.isArray(lim)?String(lim[0]):\"\",ymax:Array.isArray(lim)?String(lim[1]):\"\",\n    ticks:5,lineWidth:1.2,pointSize:3,barWidth:75,barAlpha:90,\n    bars:!line,lines:true,points:true,values:false,legend:true,grid:true,bw:!!opt.bw,\n    zero:kind!==\"line\",error:line?\"none\":opt.error||\"none\",\n    theme:\"classic\",bold:false,\n    colors:(line?data.prof",
      "iles:data.variables).map((_,i)=>line?validColor(opt.lineColors?.[i],studioPalette[i%studioPalette.length]):studioPalette[i%studioPalette.length]),\n    dashes:data.profiles.map((_,i)=>{\n      const d=opt.lineTypes?.[i];const t=[\"solid\",\"dashed\",\"dotted\",\"dotdash\",\"longdash\",\"twodash\"].indexOf(String(d));\n      return t>=0?t:opt.bw?i%studioDashes.length:0;\n    })\n  };\n}\nfunction studioNormalize(data,kind,input){\n  const d=studioDefaults(data,kind),s={...d,...(input||{})};\n  const limits={width:[8,",
      "100],height:[6,100],dpi:[72,600],titlePt:[6,36],axisPt:[6,32],tickPt:[6,30],stripPt:[6,30],legendPt:[6,30],angle:[0,90],wrap:[4,35],top:[0,120],right:[0,120],bottom:[0,120],left:[0,120],cols:[1,data.profiles.length],ticks:[2,12],lineWidth:[.2,6],pointSize:[0,10],barWidth:[20,95],barAlpha:[10,100]};\n  Object.keys(limits).forEach(k=>s[k]=clampN(s[k],limits[k][0],limits[k][1],d[k]));\n  s.cols=Math.round(s.cols);s.ticks=Math.round(s.ticks);s.wrap=Math.round(s.wrap);\n  [\"title\",\"xTitle\",\"yTitle\",\"fon",
      "t\"].forEach(k=>s[k]=String(s[k]??d[k]).slice(0,180));\n  [\"bars\",\"lines\",\"points\",\"values\",\"legend\",\"grid\",\"bw\",\"zero\",\"bold\"].forEach(k=>s[k]=!!s[k]);\n  s.colors=d.colors.map((c,i)=>validColor((s.colors||[])[i],c));\n  s.dashes=d.dashes.map((c,i)=>Math.round(clampN((s.dashes||[])[i],0,5,c)));\n  s.error=[\"sd\",\"se\",\"none\"].includes(s.error)?s.error:\"none\";\n  s.theme=[\"classic\",\"minimal\",\"boxed\"].includes(s.theme)?s.theme:\"classic\";\n  return s;\n}\nfunction studioTextSize(s,size,measure,bold=false){\n ",
      " return measure(String(s),size,bold);\n}\nfunction studioWrap(txt,limit){\n  const a=Array.from(String(txt).trim());\n  if(!a.length)return [\"\"];\n  const out=[];let line=\"\";\n  a.forEach(c=>{if(Array.from(line).length>=limit){out.push(line.trim());line=\"\";}line+=c;});\n  if(line||!out.length)out.push(line.trim());\n  return out;\n}\nfunction studioMeasure(font){\n  const ctx=document.createElement(\"canvas\").getContext(\"2d\");\n  return (text,size,bold=false)=>{ctx.font=(bold?\"bold \":\"\")+size+\"px \"+JSON.stri",
      "ngify(font)+', \"Malgun Gothic\", Arial, sans-serif';return ctx.measureText(text).width;};\n}\nfunction studioRange(values,errors,settings,kind){\n  const finite=values.flat().filter(finiteValue);\n  if(!finite.length)return {min:0,max:1,ticks:[0,.25,.5,.75,1],warning:\"\ud45c\uc2dc\ud560 \uc720\ud6a8\ud55c \uac12\uc774 \uc5c6\uc2b5\ub2c8\ub2e4.\"};\n  let low=Math.min(...finite),high=Math.max(...finite);\n  if(errors){values.forEach((row,i)=>row.forEach((v,j)=>{const e=errors[i]?.[j];if(finiteValue(v)&&finiteValue(e)){low=Math.min(low,v-e);high=Math.max(high,v+e)",
      ";}}));}\n  const dataLow=low,dataHigh=high;\n  if(settings.zero||settings.bars&&kind!==\"line\"){low=Math.min(low,0);high=Math.max(high,0);}\n  if(high<=low){const pad=Math.max(.5,Math.abs(low)*.1);low-=pad;high+=pad;}\n  const span=high-low;\n  const hasMin=String(settings.ymin??\"\").trim()!==\"\"&&Number.isFinite(Number(settings.ymin));\n  const hasMax=String(settings.ymax??\"\").trim()!==\"\"&&Number.isFinite(Number(settings.ymax));\n  const forceMin=Number(settings.ymin),forceMax=Number(settings.ymax);\n  le",
      "t a=hasMin?forceMin:low-(low<0||kind===\"line\"?span*.06:0);\n  let b=hasMax?forceMax:high+span*.07;\n  let warning=\"\";\n  if(!(a<b)){a=low;b=high;warning=\"Y\ucd95 \uc124\uc815\uc758 \ucd5c\uc19f\uac12\uacfc \ucd5c\ub313\uac12 \uc21c\uc11c\ub97c \ud655\uc778\ud558\uc2ed\uc2dc\uc624. \uc790\ub3d9 \ubc94\uc704\ub97c \uc0ac\uc6a9\ud588\uc2b5\ub2c8\ub2e4.\";}\n  const r=(b-a)/Math.max(2,settings.ticks-1);\n  const base=Math.pow(10,Math.floor(Math.log10(r)));\n  const step=[1,2,2.5,5,10].map(x=>x*base).find(x=>x>=r)||r;\n  if(!hasMin)a=Math.floor(a/step)*step;\n  if(!hasMax)b=Math.ceil(b/step)*step;\n  const ticks=[];\n  for(let i=0,t=Math.ceil((a-1e-10*step)/step)",
      "*step;i<60&&t<=b+step*1e-8;i++,t+=step)ticks.push(niceNum(Math.abs(t)<step*1e-8?0:t));\n  if(!ticks.length)ticks.push(niceNum(a),niceNum(b));\n  if(dataLow<a||dataHigh>b)warning+=(warning?\" \":\"\")+\"\uc77c\ubd80 \uac12 \ub610\ub294 \uc624\ucc28\ub9c9\ub300\uac00 \uc9c0\uc815\ud55c Y\ucd95 \ubc94\uc704\ub97c \ubc97\uc5b4\ub0a9\ub2c8\ub2e4.\";\n  if(kind!==\"line\"&&settings.bars&&(a>0||b<0))warning+=(warning?\" \":\"\")+\"\ub9c9\ub300 \uae30\uc900\uc120 0\uc774 \ucd95 \ubc94\uc704 \ubc16\uc5d0 \uc788\uc2b5\ub2c8\ub2e4(\uc808\ub2e8\ucd95).\";\n  return {min:a,max:b,ticks,warning};\n}\nfunction studioText(x,y,t,size,opt={}){\n  const a=opt.anchor||\"middle\",weight=opt.bold?\"700\":\"400\";\n  return '<text x=\"'+x+'\" y",
      "=\"'+y+'\" font-size=\"'+size+'\" font-weight=\"'+weight+'\" text-anchor=\"'+a+'\" fill=\"'+(opt.color||\"#222222\")+'\"'+(opt.rotate?' transform=\"rotate('+opt.rotate+' '+x+' '+y+')\"':\"\")+'>'+xesc(t)+'</text>';\n}\nfunction studioMultiline(cx,cy,lines,fs,angle,bold){\n  const lh=fs*1.2;\n  return '<g transform=\"translate('+cx+' '+cy+') rotate('+(-angle)+')\">'+\n    lines.map((t,k)=>studioText(0,(k-(lines.length-1)/2)*lh+fs*.34,t,fs,{bold})).join(\"\")+'</g>';\n}\nfunction studioMarker(x,y,r,idx,c,bw){\n  if(r<=0)retu",
      "rn \"\";\n  const k=idx%6,fill=bw&&k%2?\"#ffffff\":c,stroke=c;\n  if(k===1)return '<rect x=\"'+(x-r)+'\" y=\"'+(y-r)+'\" width=\"'+2*r+'\" height=\"'+2*r+'\" fill=\"'+fill+'\" stroke=\"'+stroke+'\" stroke-width=\"1.2\"/>';\n  if(k===2)return '<path d=\"M '+x+' '+(y-r*1.3)+' L '+(x+r*1.2)+' '+(y+r)+' L '+(x-r*1.2)+' '+(y+r)+' Z\" fill=\"'+fill+'\" stroke=\"'+stroke+'\" stroke-width=\"1.2\"/>';\n  if(k===3)return '<path d=\"M '+x+' '+(y-r*1.3)+' L '+(x+r*1.2)+' '+y+' L '+x+' '+(y+r*1.3)+' L '+(x-r*1.2)+' '+y+' Z\" fill=\"'+fill+'",
      "\" stroke=\"'+stroke+'\" stroke-width=\"1.2\"/>';\n  if(k===4)return '<path d=\"M '+(x-r)+' '+y+' H '+(x+r)+' M '+x+' '+(y-r)+' V '+(y+r)+'\" stroke=\"'+stroke+'\" stroke-width=\"1.5\" fill=\"none\"/>';\n  if(k===5)return '<path d=\"M '+(x-r)+' '+(y-r)+' L '+(x+r)+' '+(y+r)+' M '+(x-r)+' '+(y+r)+' L '+(x+r)+' '+(y-r)+'\" stroke=\"'+stroke+'\" stroke-width=\"1.5\" fill=\"none\"/>';\n  return '<circle cx=\"'+x+'\" cy=\"'+y+'\" r=\"'+r+'\" fill=\"'+fill+'\" stroke=\"'+stroke+'\" stroke-width=\"1.2\"/>';\n}\nfunction studioChart(data,ki",
      "nd,input,shared,measure){\n  const s=studioNormalize(data,kind,input);\n  const vi=data.variables.map((_,i)=>i).filter(i=>shared.variables[i]!==false);\n  const pi=data.profiles.map((_,i)=>i).filter(i=>shared.profiles[i]!==false);\n  if(!vi.length||!pi.length)return {svg:\"\",warning:\"\ubcc0\uc218\uc640 \ud504\ub85c\ud30c\uc77c\uc744 \uac01\uac01 \ud558\ub098 \uc774\uc0c1 \uc120\ud0dd\ud558\uc2ed\uc2dc\uc624.\"};\n  const line=kind===\"line\";\n  const matrix=data[kind],errMatrix=!line&&s.error!==\"none\"?data[kind+(s.error===\"sd\"?\"SD\":\"SE\")]:null;\n  const values=pi.map(i=>vi.map(j=>matrix[i]?.[j]));\n  con",
      "st errors=errMatrix?pi.map(i=>vi.map(j=>errMatrix[i]?.[j])):null;\n  const range=studioRange(values,errors,s,kind);\n  const labels=vi.map(i=>shared.labelsOn?(shared.labels[i]||data.variables[i]):data.variables[i]);\n  const profileLabels=pi.map(i=>shared.profileNames[i]||data.profiles[i]);\n  const fs=ptPx(s.tickPt),as=ptPx(s.axisPt),ss=ptPx(s.stripPt),ls=ptPx(s.legendPt),ts=ptPx(s.titlePt);\n  const angle=s.angle*Math.PI/180;\n  const wrapped=labels.map(v=>studioWrap(v,s.wrap));\n  const met=wrapped.",
      "map(lines=>{\n    const w=Math.max(...lines.map(t=>studioTextSize(t,fs,measure,s.bold)))+4;\n    const h=lines.length*fs*1.2+4;\n    return {w:w*Math.cos(angle)+h*Math.sin(angle),h:w*Math.sin(angle)+h*Math.cos(angle)};\n  });\n  const maxLW=Math.max(...met.map(m=>m.w)),maxLH=Math.max(...met.map(m=>m.h));\n  const ytickW=Math.max(...range.ticks.map(v=>measure(String(v),fs,false)),15);\n  const yaxisSpace=ytickW+20;\n  const cols=line?1:Math.min(s.cols,pi.length),rows=line?1:Math.ceil(pi.length/cols);\n  c",
      "onst margin={l:ptPx(s.left)+14,r:ptPx(s.right)+14,t:ptPx(s.top)+14,b:ptPx(s.bottom)+14};\n  const titleLines=s.title?studioWrap(s.title,60):[],titleH=titleLines.length?titleLines.length*ts*1.25+12:0;\n  const xTitleLines=s.xTitle?studioWrap(s.xTitle,65):[],xTitleH=xTitleLines.length?xTitleLines.length*as*1.2+12:0,yTitleW=s.yTitle?as*1.5+10:0;\n  const legendNames=line?profileLabels:labels,legendItems=s.legend?legendNames.map((name,i)=>{\n    const lines=studioWrap(name,20);return {lines,w:Math.max(.",
      "..lines.map(t=>measure(t,ls)))+38,h:Math.max(ls*1.3,lines.length*ls*1.2)+8,i};\n  }):[];\n  const stripLines=profileLabels.map(v=>studioWrap(v,30));\n  const stripH=line?0:Math.max(...stripLines.map(v=>v.length))*ss*1.2+10;\n  const stripMin=line?0:Math.max(...stripLines.flat().map(v=>measure(v,ss,true)))+20;\n  const gapX=26,gapY=24;\n  // Every label gets its measured rotated footprint; the canvas grows instead of clipping.\n  const minPanelPlot=Math.max(180,vi.length*(maxLW+8),stripMin);\n  const min",
      "Width=margin.l+margin.r+yTitleW+cols*(yaxisSpace+minPanelPlot+8)+(cols-1)*gapX;\n  const titleMin=Math.max(0,...titleLines.map(v=>measure(v,ts,true)))+margin.l+margin.r+10;\n  const xTitleMin=Math.max(0,...xTitleLines.map(v=>measure(v,as)))+margin.l+margin.r+10;\n  const legendMin=Math.max(0,...legendItems.map(v=>v.w))+margin.l+margin.r+10;\n  const W=Math.ceil(Math.max(cmPx(s.width),minWidth,titleMin,xTitleMin,legendMin));\n  // Legend is wrapped BEFORE panel height and y-axis are calculated.\n  let ",
      "legendRows=[],lr=[],used=0;\n  const legendAvail=W-margin.l-margin.r;\n  legendItems.forEach(it=>{if(lr.length&&used+it.w>legendAvail){legendRows.push(lr);lr=[];used=0;}lr.push(it);used+=it.w;});\n  if(lr.length)legendRows.push(lr);\n  const legendH=legendRows.reduce((n,r)=>n+Math.max(...r.map(x=>x.h)),0)+(legendRows.length?10:0);\n  const panelLabelSpace=maxLH+18;\n  const ytitleMin=s.yTitle?measure(s.yTitle,as)+margin.t+margin.b+titleH+legendH+xTitleH+16:0;\n  const minHeight=margin.t+margin.b+titleH",
      "+legendH+xTitleH+rows*(stripH+140+panelLabelSpace)+(rows-1)*gapY;\n  const H=Math.ceil(Math.max(cmPx(s.height),minHeight,ytitleMin));\n  const startY=margin.t+titleH+legendH,availableW=W-margin.l-margin.r-yTitleW-(cols-1)*gapX;\n  const panelW=availableW/cols,availableH=H-startY-margin.b-xTitleH-(rows-1)*gapY;\n  const panelH=availableH/rows,plotW=panelW-yaxisSpace-8,plotH=panelH-stripH-panelLabelSpace;\n  const font=xesc(s.font)+', Malgun Gothic, Arial, sans-serif';\n  const parts=['<svg xmlns=\"http:",
      "//www.w3.org/2000/svg\" width=\"'+W+'\" height=\"'+H+'\" viewBox=\"0 0 '+W+' '+H+'\" font-family=\"'+font+'\" role=\"img\"><title>'+xesc(s.title||studioTitles[kind])+'</title><rect width=\"'+W+'\" height=\"'+H+'\" fill=\"white\"/>'];\n  const colorVar=j=>s.bw?studioGrayColor(j,data.variables.length):s.colors[j% s.colors.length];\n  const colorProfile=i=>s.bw?\"#202020\":s.colors[i%s.colors.length];\n  const dash=i=>studioDashes[s.dashes[i]]||\"\";\n  titleLines.forEach((t,i)=>parts.push(studioText(W/2,margin.t+ts*(i+1),",
      "t,ts,{bold:true})));\n  let ly=margin.t+titleH;\n  legendRows.forEach(r=>{\n    const total=r.reduce((n,it)=>n+it.w,0),rh=Math.max(...r.map(it=>it.h));let lx=(W-total)/2;\n    r.forEach(it=>{\n      const c=line?colorProfile(pi[it.i]):colorVar(vi[it.i]),cy=ly+rh/2;\n      if(line){parts.push('<path d=\"M '+(lx+3)+' '+cy+' h 25\" stroke=\"'+c+'\" stroke-width=\"'+ptPx(s.lineWidth)+'\" stroke-dasharray=\"'+dash(pi[it.i])+'\"/>');parts.push(studioMarker(lx+15,cy,3,pi[it.i],c,s.bw));}\n      else parts.push('<rect",
      " x=\"'+(lx+3)+'\" y=\"'+(cy-6)+'\" width=\"15\" height=\"12\" fill=\"'+c+'\" stroke=\"#333\"/>');\n      it.lines.forEach((v,k)=>parts.push(studioText(lx+32,cy+(k-(it.lines.length-1)/2)*ls*1.2+ls*.33,v,ls,{anchor:\"start\"})));\n      lx+=it.w;\n    });ly+=rh;\n  });\n  if(s.yTitle)parts.push(studioText(margin.l+as*.55,startY+availableH/2,s.yTitle,as,{rotate:-90,bold:s.bold}));\n  xTitleLines.forEach((t,i)=>parts.push(studioText(W/2,H-margin.b-xTitleH+as*(i+1),t,as,{bold:s.bold})));\n  const plotCount=line?1:pi.leng",
      "th;\n  for(let k=0;k<plotCount;k++){\n    const row=Math.floor(k/cols),col=k%cols;\n    const bx=margin.l+yTitleW+col*(panelW+gapX),by=startY+row*(panelH+gapY);\n    const x=bx+yaxisSpace,y=by+stripH,pw=plotW,ph=plotH,maxX=x+pw,maxY=y+ph;\n    const clip=\"studio-\"+kind+\"-clip-\"+k;\n    const posY=v=>y+ph*(range.max-v)/(range.max-range.min);\n    const xs=j=>x+pw*(j+.5)/vi.length;\n    if(!line){\n      parts.push('<rect x=\"'+x+'\" y=\"'+by+'\" width=\"'+pw+'\" height=\"'+stripH+'\" fill=\"#f1f3f5\" stroke=\"#b9bfc",
      "4\"/>');\n      stripLines[k].forEach((v,i)=>parts.push(studioText(x+pw/2,by+stripH/2+(i-(stripLines[k].length-1)/2)*ss*1.2+ss*.34,v,ss,{bold:true})));\n    }\n    parts.push('<rect x=\"'+x+'\" y=\"'+y+'\" width=\"'+pw+'\" height=\"'+ph+'\" fill=\"'+(s.theme===\"minimal\"?\"#fafafa\":\"#ffffff\")+'\"/>');\n    range.ticks.forEach(t=>{const ty=posY(t);\n      if(s.grid)parts.push('<line x1=\"'+x+'\" x2=\"'+maxX+'\" y1=\"'+ty+'\" y2=\"'+ty+'\" stroke=\"#d9dfe3\" stroke-width=\".8\"/>');\n      parts.push('<line x1=\"'+(x-5)+'\" x2=\"'",
      "+x+'\" y1=\"'+ty+'\" y2=\"'+ty+'\" stroke=\"#444\"/>');\n      parts.push(studioText(x-9,ty+fs*.34,t,fs,{anchor:\"end\",bold:s.bold}));\n    });\n    if(s.grid&&line)vi.forEach((_,j)=>parts.push('<line x1=\"'+xs(j)+'\" x2=\"'+xs(j)+'\" y1=\"'+y+'\" y2=\"'+maxY+'\" stroke=\"#e9edf0\"/>'));\n    if(s.zero&&range.min<=0&&range.max>=0)parts.push('<line x1=\"'+x+'\" x2=\"'+maxX+'\" y1=\"'+posY(0)+'\" y2=\"'+posY(0)+'\" stroke=\"#555\" stroke-width=\"1\" stroke-dasharray=\"5 3\"/>');\n    parts.push('<defs><clipPath id=\"'+clip+'\"><rect x=",
      "\"'+x+'\" y=\"'+y+'\" width=\"'+pw+'\" height=\"'+ph+'\"/></clipPath></defs><g clip-path=\"url(#'+clip+')\">');\n    const series=line?values:[values[k]],base=posY(Math.min(range.max,Math.max(range.min,0))),barW=pw/vi.length*s.barWidth/100;\n    series.forEach((rowValues,seriesIndex)=>{\n      const gi=line?pi[seriesIndex]:pi[k],c=line?colorProfile(gi):\"#202020\",strokeWidth=ptPx(s.lineWidth);\n      if(!line&&s.bars)rowValues.forEach((v,j)=>{if(!finiteValue(v))return;const py=posY(v);parts.push('<rect x=\"'+(x",
      "s(j)-barW/2)+'\" y=\"'+Math.min(base,py)+'\" width=\"'+barW+'\" height=\"'+Math.max(.3,Math.abs(base-py))+'\" fill=\"'+colorVar(vi[j])+'\" fill-opacity=\"'+s.barAlpha/100+'\" stroke=\"#444\" stroke-width=\".65\"><title>'+xesc(labels[j]+\": \"+v)+'</title></rect>');});\n      if(!line&&errors)rowValues.forEach((v,j)=>{\n        const e=errors[k]?.[j];if(!finiteValue(v)||!finiteValue(e))return;\n        const top=posY(v+e),bottom=posY(v-e),xx=xs(j),cap=Math.min(8,barW*.18);\n        parts.push('<path d=\"M '+(xx-cap)+'",
      " '+top+' H '+(xx+cap)+' M '+xx+' '+top+' V '+bottom+' M '+(xx-cap)+' '+bottom+' H '+(xx+cap)+'\" fill=\"none\" stroke=\"#252525\" stroke-width=\"1.2\"/>');\n      });\n      if(s.lines){let path=\"\",run=false;\n        rowValues.forEach((v,j)=>{if(!finiteValue(v)){run=false;return;}path+=(run?\" L \":\" M \")+xs(j)+\" \"+posY(v);run=true;});\n        parts.push('<path d=\"'+path.trim()+'\" fill=\"none\" stroke=\"'+c+'\" stroke-width=\"'+strokeWidth+'\" stroke-linejoin=\"round\" stroke-dasharray=\"'+(line?dash(gi):\"\")+'\"/>')",
      ";\n      }\n      if(s.points)rowValues.forEach((v,j)=>{if(finiteValue(v))parts.push(\"<g><title>\"+xesc(labels[j]+\": \"+v)+\"</title>\"+studioMarker(xs(j),posY(v),ptPx(s.pointSize)/1.8,line?gi:0,c,s.bw)+\"</g>\");});\n    });\n    parts.push(\"</g>\");\n    // Place value labels inside the plotting rectangle rather than clipping them.\n    if(s.values)series.forEach((r,si)=>r.forEach((v,j)=>{if(!finiteValue(v)||v<range.min||v>range.max)return;const c=line?colorProfile(pi[si]):\"#333\";\n      const yy=Math.max(y",
      "+fs,Math.min(maxY-4,posY(v)-7-si*fs*.78));\n      parts.push(studioText(xs(j),yy,Number(v.toFixed(2)),Math.max(8,fs*.85),{color:c}));\n    }));\n    parts.push(s.theme===\"boxed\"?'<rect x=\"'+x+'\" y=\"'+y+'\" width=\"'+pw+'\" height=\"'+ph+'\" fill=\"none\" stroke=\"#333\"/>':'<path d=\"M '+x+' '+y+' V '+maxY+' H '+maxX+'\" fill=\"none\" stroke=\"#333\"/>');\n    wrapped.forEach((lines,j)=>{\n      parts.push('<line x1=\"'+xs(j)+'\" x2=\"'+xs(j)+'\" y1=\"'+maxY+'\" y2=\"'+(maxY+5)+'\" stroke=\"#333\"/>');\n      parts.push(studi",
      "oMultiline(xs(j),maxY+9+met[j].h/2,lines,fs,s.angle,s.bold));\n    });\n  }\n  parts.push(\"</svg>\");\n  const adjusted=W>Math.ceil(cmPx(s.width))+1||H>Math.ceil(cmPx(s.height))+1;\n  const svg=parts.join(\"\");return {svg:s.bw?monoSvgColors(svg):svg,W,H,dpi:s.dpi,warning:range.warning,adjusted,range};\n}\nfunction studioLoad(){\n  const p=byId(\"chart-studio-payload\");\n  if(!p)return null;\n  return JSON.parse(new TextDecoder().decode(Uint8Array.from(atob(p.textContent.trim()),c=>c.charCodeAt(0))));\n}\nfunct",
      "ion studioSaveBlob(name,blob){\n  const url=URL.createObjectURL(blob),a=document.createElement(\"a\");\n  a.href=url;a.download=name;document.body.append(a);a.click();a.remove();setTimeout(()=>URL.revokeObjectURL(url),30000);\n}\nfunction studioSvgExport(render){\n  // Export physical dimensions explicitly; the viewBox retains the layout coordinates.\n  const cm=n=>(n*2.54/96).toFixed(4);\n  return render.svg.replace(/ width=\"[0-9]+\" height=\"[0-9]+\"/,' width=\"'+cm(render.W)+'cm\" height=\"'+cm(render.H)+'c",
      "m\"');\n}\nfunction studioCRC(bytes){\n  let c=0xffffffff;\n  for(const b of bytes){c^=b;for(let k=0;k<8;k++)c=(c>>>1)^((c&1)?0xedb88320:0);}\n  return (c^0xffffffff)>>>0;\n}\nasync function studioPngDpi(blob,dpi){\n  // Canvas exports normally use a default PNG physical-resolution tag.\n  // Replace pHYs with the requested journal resolution, without re-encoding pixels.\n  const src=new Uint8Array(await blob.arrayBuffer()),dv=new DataView(src.buffer),chunk=new Uint8Array(21),view=new DataView(chunk.buffer",
      ");\n  view.setUint32(0,9);chunk.set([112,72,89,115],4);\n  const ppm=Math.round(dpi/.0254);view.setUint32(8,ppm);view.setUint32(12,ppm);chunk[16]=1;\n  view.setUint32(17,studioCRC(chunk.subarray(4,17)));\n  const parts=[src.subarray(0,8)];\n  for(let pos=8;pos+12<=src.length;){\n    const n=dv.getUint32(pos),end=pos+12+n;if(end>src.length)break;\n    const type=String.fromCharCode(...src.subarray(pos+4,pos+8));\n    if(type!==\"pHYs\")parts.push(src.subarray(pos,end));\n    if(type===\"IHDR\")parts.push(chun",
      "k);pos=end;\n  }\n  return new Blob(parts,{type:\"image/png\"});\n}\n// Canvas limits vary by browser/GPU. Keep physical dimensions and explicitly\n// report any lower effective DPI; prefer SVG for exact very large output.\nfunction pngDimensions(W,H,dpi,maxPx=36000000,maxSide=8192){\n  const requested=Number(dpi)||300;\n  const scale=Math.min(requested/96,maxSide/W,maxSide/H,Math.sqrt(maxPx/(W*H)));\n  const effective=Math.min(requested,Math.floor(scale*96*100)/100);\n  return {width:Math.max(1,Math.floor(",
      "W*effective/96)),height:Math.max(1,Math.floor(H*effective/96)),dpi:effective,requested};\n}\nfunction pngLink(blob,name,feedback,message){\n  if(!blob||!blob.size)throw Error(\"PNG \ub370\uc774\ud130\uac00 \uc0dd\uc131\ub418\uc9c0 \uc54a\uc558\uc2b5\ub2c8\ub2e4.\");\n  const url=URL.createObjectURL(blob),a=document.createElement(\"a\");\n  a.href=url;a.download=name;a.textContent=\"PNG \ub2e4\uc6b4\ub85c\ub4dc (\ud074\ub9ad)\";a.className=\"png-ready-link\";a.dataset.ephemeral=\"true\";\n  if(feedback._pngUrl)URL.revokeObjectURL(feedback._pngUrl);\n  feedback._pngUrl=url;feedback.replaceChildren(document.",
      "createTextNode(message+\" \u00b7 \"),a);\n  // A visible real link also works when an asynchronous automatic click is blocked.\n  try{a.click();}catch(e){}\n}\nasync function pngCanvasBlob(canvas){\n  let blob=null;\n  if(typeof canvas.toBlob===\"function\"){\n    try{blob=await new Promise((resolve,reject)=>{const timer=setTimeout(()=>reject(Error(\"PNG \uc778\ucf54\ub529 \uc2dc\uac04 \ucd08\uacfc\")),20000);canvas.toBlob(b=>{clearTimeout(timer);resolve(b);},\"image/png\");});}catch(e){}\n  }\n  if(blob?.size)return blob;\n  const uri=canvas.toDataURL",
      "(\"image/png\");\n  if(!uri.startsWith(\"data:image/png;base64,\"))throw Error(\"\ube0c\ub77c\uc6b0\uc800\uac00 PNG \uce94\ubc84\uc2a4\ub97c \uc0dd\uc131\ud558\uc9c0 \ubabb\ud588\uc2b5\ub2c8\ub2e4.\");\n  const encoded=uri.split(\",\")[1],bytes=Uint8Array.from(atob(encoded),v=>v.charCodeAt(0));\n  return new Blob([bytes],{type:\"image/png\"});\n}\nasync function svgImage(svg){\n  // Serialize the SVG as UTF-8. The data URI fallback is useful with file://\n  // and browsers that reject blob-backed inline SVG image decoding.\n  const raw=new Blob([svg],{type:\"image/svg+xml;charset=utf-8\"}),url=URL.creat",
      "eObjectURL(raw);\n  const load=src=>new Promise((resolve,reject)=>{\n    const im=new Image();const timer=setTimeout(()=>reject(Error(\"SVG \uc774\ubbf8\uc9c0 \ub85c\ub4dc \uc2dc\uac04 \ucd08\uacfc\")),12000);\n    im.onload=()=>{clearTimeout(timer);resolve(im);};im.onerror=()=>{clearTimeout(timer);reject(Error(\"SVG \ub80c\ub354\ub9c1 \uc2e4\ud328\"));};im.src=src;\n  });\n  try{return {image:await load(url),release:()=>URL.revokeObjectURL(url)};}\n  catch(e){URL.revokeObjectURL(url);return {image:await load(\"data:image/svg+xml;charset=utf-8,\"+encodeURIComponent(svg)),rele",
      "ase:()=>{}};}\n}\nasync function studioExportPng(render,name,feedback){\n  if(feedback.dataset.busy===\"true\")return;\n  feedback.dataset.busy=\"true\";feedback.textContent=\"PNG \uc0dd\uc131 \uc911\u2026\";\n  let loaded=null,err=null;\n  try{\n    if(!render?.svg||!(render.W>0&&render.H>0))throw Error(\"\uc800\uc7a5\ud560 \uadf8\ub798\ud504\uac00 \uc5c6\uc2b5\ub2c8\ub2e4.\");\n    loaded=await svgImage(render.svg);\n    // Retry at successively smaller canvas budgets if a browser refuses a size.\n    for(const budget of [60000000,36000000,16000000,6000000]){\n      const size=pngDimen",
      "sions(render.W,render.H,render.dpi,budget,budget===60000000?12000:budget===36000000?8192:budget===16000000?6000:4000);\n      let c=null;\n      try{\n        c=document.createElement(\"canvas\");c.width=size.width;c.height=size.height;\n        const ctx=c.getContext(\"2d\");if(!ctx)throw Error(\"\uce94\ubc84\uc2a4 \uc0dd\uc131 \uc2e4\ud328\");\n        ctx.fillStyle=\"#fff\";ctx.fillRect(0,0,size.width,size.height);ctx.drawImage(loaded.image,0,0,size.width,size.height);\n        let blob=await pngCanvasBlob(c);blob=await studioPngDpi(blob,si",
      "ze.dpi);\n        const changed=size.dpi+0.01<size.requested;\n        pngLink(blob,changed?name.replace(/\\.png$/i,\"_\"+size.dpi.toFixed(2)+\"dpi.png\"):name,feedback,\n          size.width+\" \u00d7 \"+size.height+\" px / \"+size.dpi.toFixed(2)+\" DPI\"+(changed?\" (\ube0c\ub77c\uc6b0\uc800 \uba54\ubaa8\ub9ac \ud55c\ub3c4\ub85c \ucd95\uc18c, \uc815\ud655\ud55c \ud06c\uae30\ub294 SVG \uad8c\uc7a5)\":\"\")+\" \u00b7 \ud30c\uc77c \uc900\ube44 \uc644\ub8cc\");\n        return;\n      }catch(e){err=e;}\n      finally{if(c){c.width=1;c.height=1;}}\n    }\n    throw err||Error(\"PNG \ubcc0\ud658 \uc2e4\ud328\");\n  }catch(e){feedback.textContent=\"PNG \ub0b4\ubcf4\ub0b4\uae30 \uc624\ub958: \"+e.message+\" \u00b7 SVG \uc800\uc7a5 \ub610",
      "\ub294 \ucd9c\ub825 \ud06c\uae30/DPI\ub97c \uc904\uc774\uc138\uc694.\";}\n  finally{if(loaded)loaded.release();feedback.dataset.busy=\"false\";}\n}\n\nfunction studioNumber(label,k,min,max,step=1){\n  return '<label class=\"st-field\"><span>'+label+'</span><input type=\"number\" data-setting=\"'+k+'\" min=\"'+min+'\" max=\"'+max+'\" step=\"'+step+'\"></label>';\n}\nfunction studioSelect(label,k,options){\n  return '<label class=\"st-field\"><span>'+label+'</span><select data-setting=\"'+k+'\">'+options.map(o=>'<option value=\"'+xesc(o[0])+'\">'+xesc(o[1])+'</option>').join",
      "(\"\")+'</select></label>';\n}\nfunction studioInput(label,k,placeholder=\"\"){\n  return '<label class=\"st-field\"><span>'+label+'</span><input type=\"text\" maxlength=\"180\" data-setting=\"'+k+'\" placeholder=\"'+xesc(placeholder)+'\"></label>';\n}\nfunction studioToggle(label,k){\n  return '<label class=\"st-check\"><input type=\"checkbox\" data-setting=\"'+k+'\">'+label+'</label>';\n}\nfunction studioDataRows(data,kind,shared){\n  const header=[\"\ud504\ub85c\ud30c\uc77c\",\"\ubcc0\uc218 \ucf54\ub4dc\",\"\ud45c\uc2dc \ubcc0\uc218\uba85\",\"\ud3c9\uade0\"];\n  if(kind!==\"line\")header.push(\"SD\",\"SE\");\n",
      "  const rows=[];\n  data.profiles.forEach((p,i)=>{\n    if(shared.profiles[i]===false)return;\n    data.variables.forEach((v,j)=>{\n      if(shared.variables[j]===false)return;\n      const row=[shared.profileNames[i]||p,v,shared.labelsOn?(shared.labels[j]||v):v,data[kind][i]?.[j]];\n      if(kind!==\"line\")row.push(data[kind+\"SD\"][i]?.[j],data[kind+\"SE\"][i]?.[j]);\n      rows.push(row);\n    });\n  });\n  return {header,rows};\n}\nfunction studioDataTable(data,kind,shared){\n  const d=studioDataRows(data,kin",
      "d,shared),f=v=>finiteValue(v)?String(Number(v.toPrecision(8))):v==null?\"\":String(v);\n  return \"<table><thead><tr>\"+d.header.map(v=>\"<th>\"+xesc(v)+\"</th>\").join(\"\")+\"</tr></thead><tbody>\"+d.rows.map(r=>\"<tr>\"+r.map(v=>\"<td>\"+xesc(f(v))+\"</td>\").join(\"\")+\"</tr>\").join(\"\")+\"</tbody></table>\";\n}\nfunction studioEditor(kind){\n  const l=kind===\"line\";\n  return '<article class=\"st-editor\" data-kind=\"'+kind+'\"><div class=\"st-editor-header\"><h3>'+studioTitles[kind]+' \u00b7 \uc6f9 \ud3b8\uc9d1\ud615</h3><div class=\"st-actions\"><d",
      "iv class=\"tone-switch\" role=\"group\" aria-label=\"\uadf8\ub798\ud504 \uc0c9\uc0c1\"><button type=\"button\" data-studio-tone=\"color\" aria-pressed=\"true\">\uceec\ub7ec</button><button type=\"button\" data-studio-tone=\"gray\" aria-pressed=\"false\">\ud751\ubc31</button></div><button type=\"button\" class=\"st-svg\">SVG \uc800\uc7a5</button><button type=\"button\" class=\"st-png primary\">PNG \uc800\uc7a5</button><button type=\"button\" class=\"st-reset\">\uc774 \uadf8\ub798\ud504 \ucd08\uae30\ud654</button></div></div>'+\n    '<div class=\"st-workbench\"><div class=\"st-options\">'+\n    '<details open><summary>\ud06c\uae30 \ubc0f \ucd9c\ub825</sum",
      "mary><div class=\"st-fields\">'+\n    studioNumber(\"\ub108\ube44 (cm)\",\"width\",8,100,.01)+studioNumber(\"\ub192\uc774 (cm)\",\"height\",6,100,.01)+\n    studioNumber(\"PNG \ud574\uc0c1\ub3c4 (DPI)\",\"dpi\",72,600,1)+\n    (!l?studioNumber(\"\ud328\ub110 \uc5f4 \uc218\",\"cols\",1,20):\"\")+ '</div><div class=\"st-fields\">'+\n    studioNumber(\"\uc0c1\ub2e8 \uc5ec\ubc31 (pt)\",\"top\",0,120)+studioNumber(\"\uc6b0\uce21 \uc5ec\ubc31 (pt)\",\"right\",0,120)+studioNumber(\"\ud558\ub2e8 \uc5ec\ubc31 (pt)\",\"bottom\",0,120)+studioNumber(\"\uc88c\uce21 \uc5ec\ubc31 (pt)\",\"left\",0,120)+\n    '</div><button type=\"button\" class=\"st-margin-example\">25 / 30 / 35 / 30 pt \uc801",
      "\uc6a9</button></details>'+\n    '<details open><summary>\ubb38\uc790 \ubc0f \ucd95 \uc124\uc815</summary><div class=\"st-fields\">'+\n    studioInput(\"\uadf8\ub9bc \uc81c\ubaa9\",\"title\",\"\uc81c\ubaa9 \uc5c6\uc74c\")+studioInput(\"X\ucd95 \uc81c\ubaa9\",\"xTitle\")+studioInput(\"Y\ucd95 \uc81c\ubaa9\",\"yTitle\")+\n    studioInput(\"\uae00\uaf34 (\uc2dc\uc2a4\ud15c \uae00\uaf34\uba85)\",\"font\",\"Malgun Gothic\")+\n    studioNumber(\"\uc81c\ubaa9 \ud06c\uae30 (pt)\",\"titlePt\",6,36)+studioNumber(\"\ucd95 \uc81c\ubaa9 (pt)\",\"axisPt\",6,32)+\n    studioNumber(\"\ucd95 \ub208\uae08\u00b7\ubcc0\uc218\uba85 (pt)\",\"tickPt\",6,30)+studioNumber(\"\ubc94\ub840 (pt)\",\"legendPt\",6,30)+\n    (!l?studioNumber(\"\ud328\ub110 \uc81c\ubaa9 (pt)\",\"stripPt\",6,30):\"\")+\n    studioSelec",
      "t(\"\ubcc0\uc218\uba85 \ud68c\uc804\",\"angle\",[[0,\"0\u00b0\"],[15,\"15\u00b0\"],[25,\"25\u00b0\"],[30,\"30\u00b0\"],[45,\"45\u00b0\"],[60,\"60\u00b0\"],[90,\"90\u00b0\"]])+\n    studioNumber(\"\uc790\ub3d9 \uc904\ubc14\uafc8 (\uae00\uc790)\",\"wrap\",4,35)+studioInput(\"Y\ucd95 \ucd5c\uc19f\uac12\",\"ymin\",\"\uc790\ub3d9\")+studioInput(\"Y\ucd95 \ucd5c\ub313\uac12\",\"ymax\",\"\uc790\ub3d9\")+\n    studioNumber(\"Y\ucd95 \ub208\uae08 \uc218\",\"ticks\",2,12)+\n    '</div><div class=\"st-checks\">'+studioToggle(\"\ucd95 \uae00\uc790 \uad75\uac8c\",\"bold\")+studioToggle(\"0 \uae30\uc900\uc120\",\"zero\")+'</div></details>'+\n    '<details open><summary>\uadf8\ub798\ud504 \uc2a4\ud0c0\uc77c</summary><div class=\"st-fields\">'+\n    studioSelect(\"\ud14c\ub9c8\",\"theme\",[[\"classic\",\"\ub17c\ubb38\uc6a9 \uae30\ubcf8\"],[\"minima",
      "l\",\"\ud68c\uc0c9 \ubc30\uacbd\"],[\"boxed\",\"\ud14c\ub450\ub9ac\"]])+\n    studioNumber(\"\uc120 \ub450\uaed8 (pt)\",\"lineWidth\",.2,6,.2)+studioNumber(\"\uc810 \ud06c\uae30\",\"pointSize\",0,10,.5)+\n    (!l?studioNumber(\"\ub9c9\ub300 \ub108\ube44 (%)\",\"barWidth\",20,95,5)+studioNumber(\"\ub9c9\ub300 \ubd88\ud22c\uba85\ub3c4 (%)\",\"barAlpha\",10,100,5)+studioSelect(\"\uc624\ucc28\ub9c9\ub300\",\"error\",[[\"none\",\"\uc5c6\uc74c\"],[\"sd\",\"\ud3c9\uade0 \u00b1 SD\"],[\"se\",\"\ud3c9\uade0 \u00b1 SE\"]]):\"\")+\n    '</div><div class=\"st-checks\">'+(!l?studioToggle(\"\ub9c9\ub300\",\"bars\"):\"\")+studioToggle(\"\uc120\",\"lines\")+studioToggle(\"\uc810\",\"points\")+studioToggle(\"\uc218\uce58 \ud45c\uc2dc\",\"values\")+studioToggle(\"\ubc94\ub840\",\"legend\")+studioTogg",
      "le(\"\uaca9\uc790\uc120\",\"grid\")+studioToggle(\"\ud751\ubc31 \ub17c\ubb38\uc6a9\",\"bw\")+'</div>'+\n    '<div class=\"st-series\"></div></details></div>'+\n    '<div class=\"st-preview\"><div class=\"st-meta\"></div><div class=\"st-warning\" role=\"status\"></div><div class=\"st-plot\" aria-label=\"'+studioTitles[kind]+'\"></div><div class=\"st-exportstatus\" role=\"status\"></div><details class=\"st-chart-data\"><summary>\uadf8\ub798\ud504 \uc0ac\uc6a9 \ub370\uc774\ud130 (\uc77d\uae30 \uc804\uc6a9)</summary><button type=\"button\" class=\"st-chart-csv\">\ud604\uc7ac \uadf8\ub798\ud504 \ub370\uc774\ud130 CSV</button><div class=\"st-chart-table table-scroll\"></div",
      "></details></div></div></article>';\n}\n// Compose current vector renders without recalculating their chart settings.\nconst combinedDefaults={colorMode:\"inherit\",layout:\"columns\",width:\"\",height:\"\",dpi:300,gap:0.6,rawScale:100,stdScale:100,margin:0.2,equalCross:false,letters:true,letterPt:12,rawWidth:\"\",rawHeight:\"\",stdWidth:\"\",stdHeight:\"\",rawLock:true,stdLock:true};\nconst combinedPanelKeys=[\"raw\",\"std\"];\nconst combinedHasPanelSize=s=>combinedPanelKeys.some(k=>[\"Width\",\"Height\"].some(d=>String(s[",
      "k+d]??\"\").trim()!==\"\"));\nconst panelCm=n=>Math.round(n*2.54/96*100)/100;\nfunction combinedFreezePanels(s,result){\n  // Capture visible physical sizes when switching to independent sizing.\n  // This keeps the other panel fixed even when the previous layout was fit.\n  if(!combinedHasPanelSize(s)&&result?.panels){\n    combinedPanelKeys.forEach(k=>{\n      const p=result.panels[k];\n      if(p){s[k+\"Width\"]=String(panelCm(p.w));s[k+\"Height\"]=String(panelCm(p.h));}\n    });\n  }\n  return s;\n}\nfunction co",
      "mbinedNormalize(input){\n  const s={...combinedDefaults,...(input||{})};\n  s.layout=s.layout===\"rows\"?\"rows\":\"columns\";\n  s.colorMode=[\"inherit\",\"color\",\"gray\"].includes(s.colorMode)?s.colorMode:\"inherit\";\n  for(const k of [\"width\",\"height\"]){\n    const v=String(s[k]??\"\").trim();\n    s[k]=v===\"\"?\"\":String(clampN(v,5,160,25));\n  }\n  for(const k of combinedPanelKeys)for(const dim of [\"Width\",\"Height\"]){\n    const key=k+dim,v=String(s[key]??\"\").trim();\n    s[key]=v===\"\"?\"\":String(clampN(v,dim===\"Wid",
      "th\"?8:6,100,25));\n  }\n  s.rawLock=s.rawLock!==false;s.stdLock=s.stdLock!==false;\n  for(const [k,min,max] of [[\"dpi\",72,600],[\"gap\",0,5],[\"margin\",0,5],[\"rawScale\",25,200],[\"stdScale\",25,200],[\"letterPt\",6,30]])s[k]=clampN(s[k],min,max,combinedDefaults[k]);\n  s.letters=!!s.letters;s.equalCross=!!s.equalCross;return s;\n}\n// Real chart-size handles. The displayed preview is scaled for the screen,\n// while dragging changes requested physical output dimensions (cm).\nfunction studioResizeDimensions(st",
      "art,dir,dx,dy,lock){\n  const zoom=Math.max(.0001,start.zoom),rw=start.w,rh=start.h,ratio=rw/rh;\n  let w=rw,h=rh;\n  if(dir===\"e\"||dir===\"se\")w+=dx/zoom;\n  else if(dir===\"w\")w-=dx/zoom;\n  if(dir===\"s\"||dir===\"se\")h+=dy/zoom;\n  else if(dir===\"n\")h-=dy/zoom;\n  if(lock){\n    if(dir===\"n\"||dir===\"s\")w=h*ratio;\n    else if(dir===\"se\"&&Math.abs(dy)>Math.abs(dx)/ratio)w=h*ratio;\n    w=Math.max(40,w);h=w/ratio;\n  }\n  const cm=n=>Math.round(Math.max(40,n)*2.54/96*100)/100;\n  return {width:cm(w),height:cm(h",
      "),changeWidth:lock||[\"e\",\"w\",\"se\"].includes(dir),\n    changeHeight:lock||[\"n\",\"s\",\"se\"].includes(dir)};\n}\nfunction installStudioResize(ed,update,panelResize=null){\n  const plot=qs(\".st-plot\",ed);\n  const handles=[[\"n\",\"\uc704\ucabd\"],[\"s\",\"\uc544\ub798\ucabd\"],[\"w\",\"\uc67c\ucabd\"],[\"e\",\"\uc624\ub978\ucabd\"],[\"se\",\"\uc6b0\uce21 \ud558\ub2e8\"]];\n  const tools=document.createElement(\"div\");tools.className=\"st-resize-tools\";\n  tools.innerHTML='<label class=\"st-check\"><input type=\"checkbox\" class=\"st-size-lock\"> \ube44\uc728 \uc720\uc9c0</label><button type=\"button\" class=\"st-fit-preview\"",
      ">\ud654\uba74\uc5d0 \ub9de\ucda4</button><span class=\"st-preview-dim\"></span><span>\ud14c\ub450\ub9ac \ud578\ub4e4\uc744 \ub4dc\ub798\uadf8\ud558\uc5ec \uc2e4\uc81c \ucd9c\ub825 \ud06c\uae30 \uc870\uc808</span>';\n  plot.before(tools);\n  plot.innerHTML='<div class=\"st-resize-frame\"><div class=\"st-svg-body\"></div>'+\n    handles.map(([dir,label])=>'<button type=\"button\" class=\"handle st-size-handle\" data-dir=\"'+dir+'\" aria-label=\"'+label+' \uadf8\ub798\ud504 \ud06c\uae30 \uc870\uc808\" title=\"'+label+' \uadf8\ub798\ud504 \ud06c\uae30 \uc870\uc808\"></button>').join(\"\")+'</div>';\n  const frame=qs(\".st-resize-frame\",plot),body=qs(\".st-svg-body\",frame),lock=qs(\".st-size-lock\",tools),dim=qs",
      "(\".st-preview-dim\",tools);\n  const panelNodes={};\n  if(panelResize){\n    for(const k of combinedPanelKeys){\n      const node=document.createElement(\"div\"),name=k===\"raw\"?\"\uc6d0\uc810\uc218\":\"\ud45c\uc900\uc810\uc218\";\n      node.className=\"st-panel-resize st-panel-\"+k;node.hidden=true;node.dataset.panel=k;\n      node.innerHTML='<span class=\"st-panel-resize-label\">'+name+'</span>'+handles.map(([dir,label])=>'<button type=\"button\" class=\"handle st-panel-handle\" data-dir=\"'+dir+'\" aria-label=\"'+name+' '+label+' \ud06c\uae30 \uc870\uc808\" title=\"'+name",
      "+' '+label+' \ud06c\uae30 \uc870\uc808\"></button>').join(\"\");\n      frame.append(node);panelNodes[k]=node;\n    }\n  }\n  const key=ed.id||ed.dataset.kind||\"combined\";\n  let render=null,zoom=resizePrefs[key]?.zoom??null,actualZoom=1,drag=null,pending=null,raf=0;\n  lock.checked=!!resizePrefs[key]?.lock;\n  const savePrefs=()=>{resizePrefs[key]={zoom,lock:lock.checked};scheduleReportSave();};\n  lock.addEventListener(\"change\",savePrefs);\n  function sizePreview(){\n    if(!render?.svg){frame.hidden=true;dim.textContent=\"\";r",
      "eturn;}\n    frame.hidden=false;\n    const avail=Math.max(100,(plot.clientWidth||800)-30);\n    actualZoom=zoom??Math.min(1,avail/render.W);\n    const w=Math.max(1,render.W*actualZoom),h=Math.max(1,render.H*actualZoom);\n    frame.style.width=w+\"px\";frame.style.height=h+\"px\";\n    dim.textContent=Math.round(w)+\" \u00d7 \"+Math.round(h)+\" px (\ud654\uba74)\";\n    Object.entries(panelNodes).forEach(([k,node])=>{\n      const p=render.panels?.[k];node.hidden=!p;\n      if(p){\n        node.style.left=(p.x/render.W*100)+\"%",
      "\";node.style.top=(p.y/render.H*100)+\"%\";\n        node.style.width=(p.w/render.W*100)+\"%\";node.style.height=(p.h/render.H*100)+\"%\";\n        qs(\".st-panel-resize-label\",node).textContent=(k===\"raw\"?\"\uc6d0\uc810\uc218\":\"\ud45c\uc900\uc810\uc218\")+\" \u00b7 \"+panelCm(p.w).toFixed(2)+\" \u00d7 \"+panelCm(p.h).toFixed(2)+\" cm\";\n      }\n    });\n  }\n  function show(r){\n    render=r;\n    body.innerHTML=r?.svg||\"\";\n    const svg=qs(\"svg\",body);\n    if(svg)svg.style.cssText=\"display:block;width:100%;height:100%;max-width:none\";\n    sizePreview();\n  }\n ",
      " qs(\".st-fit-preview\",tools).addEventListener(\"click\",()=>{zoom=null;sizePreview();savePrefs();});\n  if(typeof ResizeObserver!==\"undefined\") {\n    // Fit mode follows the browser width; a manually resized preview retains\n    // its display zoom and may be scrolled to reveal every handle.\n    const observer=new ResizeObserver(()=>{if(zoom===null&&render?.svg)sizePreview();});\n    observer.observe(plot);\n  }\n  const flush=()=>{if(raf){cancelAnimationFrame(raf);raf=0;}if(pending){const v=pending;pe",
      "nding=null;update(v);}};\n  function queue(v){pending=v;if(!raf)raf=requestAnimationFrame(()=>{raf=0;flush();});}\n  qsa(\".st-size-handle\",frame).forEach(h=>{\n    h.addEventListener(\"pointerdown\",e=>{\n      if(!render?.svg)return;\n      e.preventDefault();h.setPointerCapture(e.pointerId);zoom=actualZoom;\n      drag={x:e.clientX,y:e.clientY,w:render.W,h:render.H,zoom:actualZoom,lock:lock.checked};\n    });\n    h.addEventListener(\"pointermove\",e=>{\n      if(drag)queue(studioResizeDimensions(drag,h.da",
      "taset.dir,e.clientX-drag.x,e.clientY-drag.y,drag.lock));\n    });\n    [\"pointerup\",\"pointercancel\",\"lostpointercapture\"].forEach(type=>h.addEventListener(type,e=>{\n      if(drag){if(type===\"pointerup\")pending=studioResizeDimensions(drag,h.dataset.dir,e.clientX-drag.x,e.clientY-drag.y,drag.lock);drag=null;flush();savePrefs();}\n    }));\n    h.addEventListener(\"keydown\",e=>{\n      if(!render?.svg)return;\n      const step=e.shiftKey?40:10,dx=e.key===\"ArrowLeft\"?-step:e.key===\"ArrowRight\"?step:0,dy=e.",
      "key===\"ArrowUp\"?-step:e.key===\"ArrowDown\"?step:0;\n      if(!dx&&!dy)return;e.preventDefault();zoom=actualZoom;\n      update(studioResizeDimensions({w:render.W,h:render.H,zoom:actualZoom},h.dataset.dir,dx,dy,lock.checked));savePrefs();\n    });\n  });\n  if(panelResize){\n    let panelDrag=null,panelPending=null,panelRaf=0;\n    const flushPanel=()=>{if(panelRaf){cancelAnimationFrame(panelRaf);panelRaf=0;}if(panelPending){const [k,v]=panelPending;panelPending=null;panelResize.update(k,v);}};\n    const",
      " queuePanel=(k,v)=>{panelPending=[k,v];if(!panelRaf)panelRaf=requestAnimationFrame(()=>{panelRaf=0;flushPanel();});};\n    Object.entries(panelNodes).forEach(([k,node])=>qsa(\".st-panel-handle\",node).forEach(h=>{\n      h.addEventListener(\"pointerdown\",e=>{\n        const p=render?.panels?.[k];if(!p)return;\n        e.preventDefault();e.stopPropagation();h.setPointerCapture(e.pointerId);zoom=actualZoom;\n        panelDrag={k,x:e.clientX,y:e.clientY,w:p.w,h:p.h,zoom:actualZoom,lock:panelResize.lock(k)}",
      ";\n        node.classList.add(\"st-panel-active\");\n      });\n      h.addEventListener(\"pointermove\",e=>{if(panelDrag?.k===k){e.stopPropagation();queuePanel(k,studioResizeDimensions(panelDrag,h.dataset.dir,e.clientX-panelDrag.x,e.clientY-panelDrag.y,panelDrag.lock));}});\n      [\"pointerup\",\"pointercancel\",\"lostpointercapture\"].forEach(type=>h.addEventListener(type,e=>{\n        if(panelDrag?.k!==k)return;\n        if(type===\"pointerup\")panelPending=[k,studioResizeDimensions(panelDrag,h.dataset.dir,e.",
      "clientX-panelDrag.x,e.clientY-panelDrag.y,panelDrag.lock)];\n        panelDrag=null;node.classList.remove(\"st-panel-active\");flushPanel();savePrefs();\n      }));\n      h.addEventListener(\"keydown\",e=>{\n        const p=render?.panels?.[k];if(!p)return;\n        const step=e.shiftKey?40:10,dx=e.key===\"ArrowLeft\"?-step:e.key===\"ArrowRight\"?step:0,dy=e.key===\"ArrowUp\"?-step:e.key===\"ArrowDown\"?step:0;\n        if(!dx&&!dy)return;e.preventDefault();e.stopPropagation();zoom=actualZoom;\n        panelResiz",
      "e.update(k,studioResizeDimensions({w:p.w,h:p.h,zoom:actualZoom},h.dataset.dir,dx,dy,panelResize.lock(k)));savePrefs();\n      });\n    }));\n  }\n  return {show,fit:()=>{zoom=null;sizePreview();savePrefs();}};\n}\n\nfunction studioCombine(raw,std,input){\n  if(!raw?.svg||!std?.svg)return {svg:\"\",warning:\"\uc6d0\uc810\uc218\uc640 \ud45c\uc900\uc810\uc218 \uadf8\ub798\ud504\ub97c \ubaa8\ub450 \ud45c\uc2dc\ud574\uc57c \ubcd1\ud569\ud560 \uc218 \uc788\uc2b5\ub2c8\ub2e4.\"};\n  const s=combinedNormalize(input),cols=s.layout===\"columns\";\n  const gap=cmPx(s.gap),margin=cmPx(s.margin),lh=s.letters?ptPx(s.letterPt)*1.6:0;\n  const independent",
      "=combinedHasPanelSize(s);\n  const ref=cols?Math.max(raw.H,std.H):Math.max(raw.W,std.W);\n  const sa=independent?1:s.rawScale/100*(s.equalCross?ref/(cols?raw.H:raw.W):1);\n  const sb=independent?1:s.stdScale/100*(s.equalCross?ref/(cols?std.H:std.W):1);\n  const a={w:raw.W*sa,h:raw.H*sa},b={w:std.W*sb,h:std.H*sb};\n  const naturalW=2*margin+(cols?a.w+gap+b.w:Math.max(a.w,b.w));\n  const naturalH=2*margin+(cols?Math.max(a.h,b.h)+lh:a.h+b.h+gap+2*lh);\n  // Scale the whole composition uniformly to fit the",
      " requested physical box.\n  // A single supplied dimension fixes that dimension; both make a fixed page.\n  const requestedW=s.width===\"\"?null:cmPx(Number(s.width)),requestedH=s.height===\"\"?null:cmPx(Number(s.height));\n  const scale=independent?1:requestedW&&requestedH?Math.min(requestedW/naturalW,requestedH/naturalH):\n    requestedW?requestedW/naturalW:requestedH?requestedH/naturalH:1;\n  const W=Math.ceil(independent?Math.max(requestedW||0,naturalW):requestedW||naturalW*scale),\n        H=Math.cei",
      "l(independent?Math.max(requestedH||0,naturalH):requestedH||naturalH*scale);\n  const ox=(W-naturalW*scale)/2,oy=(H-naturalH*scale)/2;\n  const xA=cols?margin:margin+(Math.max(a.w,b.w)-a.w)/2,\n        xB=cols?margin+a.w+gap:margin+(Math.max(a.w,b.w)-b.w)/2;\n  const yA=margin+lh,yB=cols?margin+lh:margin+lh+a.h+gap+lh;\n  function nested(render,box,x,y,prefix){\n    // Distinct IDs are essential when combined and individual SVGs coexist.\n    return render.svg.replace(/ id=\"([^\"]+)\"/g,(_,id)=>' id=\"'+pr",
      "efix+id+'\"')\n      .replace(/url\\(#([^)]+)\\)/g,(_,id)=>'url(#'+prefix+id+')')\n      .replace(/^<svg\\b([^>]*)>/,(_,attrs)=>'<svg'+attrs.replace(/ width=\"[^\"]+\"/,' width=\"'+box.w+'\"').replace(/ height=\"[^\"]+\"/,' height=\"'+box.h+'\"')+' x=\"'+x+'\" y=\"'+y+'\" preserveAspectRatio=\"xMidYMid meet\">');\n  }\n  const tag=(x,y,t)=>s.letters?studioText(x+4,y-lh*.24,t,ptPx(s.letterPt),{anchor:\"start\",bold:true}):\"\";\n  const svg='<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"'+W+'\" height=\"'+H+'\" viewBox=\"0 0 '+",
      "W+' '+H+'\" font-family=\"Malgun Gothic, Arial, sans-serif\" role=\"img\"><title>\uc6d0\uc810\uc218 \ubc0f \ud45c\uc900\uc810\uc218 \ubcd1\ud569 \uadf8\ub798\ud504</title><rect width=\"'+W+'\" height=\"'+H+'\" fill=\"white\"/><g transform=\"translate('+ox+' '+oy+') scale('+scale+')\">'+\n    tag(xA,yA,\"(a)\")+nested(raw,a,xA,yA,\"combined-raw-\")+tag(xB,yB,\"(b)\")+nested(std,b,xB,yB,\"combined-std-\")+\"</g></svg>\";\n  const box=(x,y,p)=>({x:ox+x*scale,y:oy+y*scale,w:p.w*scale,h:p.h*scale});\n  const panels={raw:box(xA,yA,a),std:box(xB,yB,b)};\n  const notes=[raw.warning,std.warning",
      "];\n  if(independent){\n    if(raw.adjusted||std.adjusted)notes.push(\"\uae00\uc790 \uc798\ub9bc \ubc29\uc9c0\ub97c \uc704\ud574 \ud574\ub2f9 \ub0b4\ubd80 \uadf8\ub798\ud504\uc758 \ucd5c\uc18c \ud06c\uae30\ub97c \uc801\uc6a9\ud588\uc2b5\ub2c8\ub2e4.\");\n    if((requestedW&&naturalW>requestedW+1)||(requestedH&&naturalH>requestedH+1))notes.push(\"\ub0b4\ubd80 \uadf8\ub798\ud504\uac00 \uc798\ub9ac\uc9c0 \uc54a\ub3c4\ub85d \uc804\uccb4 \uce94\ubc84\uc2a4\ub97c \uc790\ub3d9 \ud655\uc7a5\ud588\uc2b5\ub2c8\ub2e4.\");\n  }\n  return {svg,W,H,dpi:s.dpi,scale,warning:notes.filter(Boolean).join(\" \"),panels,independent};\n}\nfunction combinedEditor(){\n  const num=(label,key,min,max,step=1,placeholder=\"\")=>'<label class=\"st-field\">'+label+'<input type=\"number\" data-combined=\"'+key+'",
      "\" min=\"'+min+'\" max=\"'+max+'\" step=\"'+step+'\" placeholder=\"'+placeholder+'\"></label>';\n  return '<article class=\"st-editor st-combined\" id=\"studio-combined\"><div class=\"st-editor-header\"><h3>\uc6d0\uc810\uc218\u00b7\ud45c\uc900\uc810\uc218 \ubcd1\ud569 \uadf8\ub798\ud504 \u00b7 \uc6f9 \ud3b8\uc9d1\ud615</h3><div class=\"st-actions\"><label class=\"st-check st-tone-label\">\uc0c9\uc0c1 <select aria-label=\"\ubcd1\ud569 \uadf8\ub798\ud504 \uc0c9\uc0c1\" data-combined=\"colorMode\"><option value=\"inherit\">\uac1c\ubcc4 \uc124\uc815 \uc720\uc9c0</option><option value=\"color\">\uceec\ub7ec</option><option value=\"gray\">\ud751\ubc31</option></select></label><button type=\"button\" class=\"st-comb",
      "ined-svg\">SVG \uc800\uc7a5</button><button type=\"button\" class=\"st-combined-png primary\">PNG \uc800\uc7a5</button><button type=\"button\" class=\"st-combined-reset\">\ubcd1\ud569 \uc124\uc815 \ucd08\uae30\ud654</button></div></div>'+\n    '<div class=\"st-workbench\"><div class=\"st-options\"><details open><summary>\ubcd1\ud569 \ubc30\uce58 \ubc0f \ucd9c\ub825</summary><div class=\"st-fields\">'+\n    '<label class=\"st-field\">\ubc30\uce58<select data-combined=\"layout\"><option value=\"columns\">2\uc5f4 (\uc88c\uc6b0)</option><option value=\"rows\">1\uc5f4 (\uc0c1\ud558)</option></select></label>'+\n    num(\"PNG \ud574\uc0c1\ub3c4 (DPI)\",\"dpi\",72,600)+num(",
      "\"\uc804\uccb4 \ub108\ube44 (cm)\",\"width\",5,160,.01,\"\uc790\ub3d9\")+num(\"\uc804\uccb4 \ub192\uc774 (cm)\",\"height\",5,160,.01,\"\uc790\ub3d9\")+\n    num(\"\uc6d0\uc810\uc218 \ud06c\uae30 (%)\",\"rawScale\",25,200,5)+num(\"\ud45c\uc900\uc810\uc218 \ud06c\uae30 (%)\",\"stdScale\",25,200,5)+num(\"\uadf8\ub9bc \uac04\uaca9 (cm)\",\"gap\",0,5,.1)+num(\"\ubc14\uae65 \uc5ec\ubc31 (cm)\",\"margin\",0,5,.1)+\n    num(\"\ud328\ub110 \uae30\ud638 \ud06c\uae30 (pt)\",\"letterPt\",6,30)+\n    '</div><div class=\"st-checks\"><label class=\"st-check\"><input type=\"checkbox\" data-combined=\"letters\"> (a), (b) \ud328\ub110 \uae30\ud638</label><label class=\"st-check\"><input type=\"checkbox\" data-combined=\"equalCross\"> \uc88c\uc6b0 \ub192\uc774 / \uc0c1\ud558 \ub108\ube44 \ub9de\ucda4</label></di",
      "v><p class=\"st-note\">\uac1c\ubcc4 \ud06c\uae30\uac00 \uc790\ub3d9\uc77c \ub54c \uc804\uccb4 \ud06c\uae30\uc640 \ubc31\ubd84\uc728\ub85c \ubcd1\ud569 \ubc30\uce58\ub97c \uc870\uc808\ud569\ub2c8\ub2e4.</p></details>'+\n    '<details open class=\"st-panel-options\"><summary>\ub0b4\ubd80 \uadf8\ub798\ud504 \uac1c\ubcc4 \ud06c\uae30</summary>'+\n    combinedPanelKeys.map(k=>'<div class=\"st-panel-control\"><div class=\"st-panel-heading\"><strong>'+(k===\"raw\"?\"(a) \uc6d0\uc810\uc218\":\"(b) \ud45c\uc900\uc810\uc218\")+'</strong><button type=\"button\" data-panel-reset=\"'+k+'\">\uc6d0\ubcf8 \ud06c\uae30</button></div>'+\n      '<div class=\"st-fields\">'+num(\"\ub108\ube44 (cm)\",k+\"Width\",8,100,.01,\"\uc790\ub3d9\")+num(\"\ub192\uc774 (cm)\",k+\"Height\",6,100,.01,\"\uc790\ub3d9\")+'</div>'+\n      '<di",
      "v class=\"st-checks\"><label class=\"st-check\"><input type=\"checkbox\" data-combined=\"'+k+'Lock\"> \ub4dc\ub798\uadf8 \ube44\uc728 \uc720\uc9c0</label></div><p class=\"st-panel-actual\" data-panel-actual=\"'+k+'\"></p></div>').join(\"\")+\n    '<button type=\"button\" class=\"st-panels-auto\">\ub450 \uadf8\ub798\ud504 \ud06c\uae30 \uc790\ub3d9</button><p class=\"st-note\" id=\"st-panel-note\">\uc548\ucabd \ud14c\ub450\ub9ac\uc758 \ud578\ub4e4\uc774\ub098 cm \uc785\ub825\uc73c\ub85c \uac01 \uadf8\ub798\ud504\ub97c \ub3c5\ub9bd\uc801\uc73c\ub85c \uc870\uc808\ud569\ub2c8\ub2e4. \uc6d0\ubcf8 \uadf8\ub798\ud504 \uc124\uc815\uc740 \uc720\uc9c0\ub429\ub2c8\ub2e4.</p></details></div>'+\n    '<div class=\"st-preview\"><div class=\"st-meta\"></div><div class=\"st-warning\" role=\"status\"></div><div class=\"st-plo",
      "t\" aria-label=\"\uc6d0\uc810\uc218 \ubc0f \ud45c\uc900\uc810\uc218 \ubcd1\ud569 \uadf8\ub798\ud504\"></div><div class=\"st-exportstatus\" role=\"status\"></div></div></div></article>';\n}\n\nfunction initChartStudio(){\n  const root=byId(\"chart-studio\"),data=studioLoad();if(!root||!data)return;\n  let saved={};try{saved=JSON.parse(root.dataset.state||\"{}\");}catch(e){}\n  const shared={\n    labelsOn:saved.shared?.labelsOn??!!data.defaults?.labelsOn,\n    labels:data.variables.map((v,i)=>String(saved.shared?.labels?.[i]??data.labels?.[i]??v)),\n    variables:data.variables.m",
      "ap((_,i)=>saved.shared?.variables?.[i]!==false),\n    profiles:data.profiles.map((_,i)=>saved.shared?.profiles?.[i]!==false),\n    profileNames:data.profiles.map((v,i)=>profileNames.length?displayProfileName(i):String(saved.shared?.profileNames?.[i]??v))\n  };\n  const settings=Object.fromEntries(studioKinds.map(k=>[k,studioNormalize(data,k,saved.settings?.[k])]));\n  let combinedSettings=combinedNormalize(saved.combinedSettings||{dpi:data.defaults?.dpi||300});\n  let combinedResult=null,combinedEl=nu",
      "ll,combinedResize=null;\n  root.innerHTML='<p class=\"st-note\">\uc6d0\ub798 R \uadf8\ub798\ud504\uc640 \ubcc4\uac1c\uc758 \ud3b8\uc9d1\uc6a9 \uadf8\ub798\ud504\uc785\ub2c8\ub2e4. \uc6d0\uc810\uc218\uc640 \ud45c\uc900\uc810\uc218\ub294 \ucd5c\ube48 \ubd84\ub958\ubcc4 \uad00\uce21\ud3c9\uade0, \uc120 \uadf8\ub798\ud504\ub294 \ubaa8\ud615\uc758 \ucd94\uc815\ud3c9\uade0(\uc6d0\uc810\uc218 \ucc99\ub3c4)\uc744 \uc0ac\uc6a9\ud569\ub2c8\ub2e4. \uc544\ub798 \uc124\uc815\uc740 \uc5f0\uad6c \ub370\uc774\ud130\ub098 \ucd94\uc815 \ubaa8\ud615\uc744 \ubc14\uafb8\uc9c0 \uc54a\uc2b5\ub2c8\ub2e4.</p>'+\n    '<details class=\"st-shared\" open><summary>\uacf5\ud1b5 \ubcc0\uc218\uba85 \ubc0f \ud504\ub85c\ud30c\uc77c \uc120\ud0dd</summary><div class=\"st-shared-tools\"><label class=\"st-check\"><input type=\"checkbox\" id=\"studio-label-on\"> \ud55c\uae00\u00b7\uc0ac\uc6a9\uc790 \ubcc0\uc218\uba85 \uc801\uc6a9 ON/OFF</label><button type=\"button\" id=\"studio-label-reset\">\ubd84\uc11d \uc2dc \ubcc0\uc218\uba85 \ubcf5\uc6d0</button><button type=\"button\" id=\"studio-select-all\">\ubaa8\ub450 \uc120\ud0dd</but",
      "ton></div>'+\n    '<div class=\"st-labelgrid\" id=\"studio-labelgrid\"></div><div class=\"st-labelgrid\" id=\"studio-profilegrid\"></div></details>'+\n    studioEditor(\"raw\")+studioEditor(\"std\")+combinedEditor()+studioEditor(\"line\");\n  const editors={};\n  const persist=()=>{root.dataset.state=JSON.stringify({shared,settings,combinedSettings});if(redrawBchLabels)redrawBchLabels();scheduleReportSave();};\n  const labelOn=qs(\"#studio-label-on\",root);labelOn.checked=shared.labelsOn;\n  const makeNameRow=(contai",
      "ner,code,val,show,onText,onToggle)=>{\n    const label=document.createElement(\"div\");label.className=\"st-name\";\n    const cb=document.createElement(\"input\");cb.type=\"checkbox\";cb.checked=show;cb.title=\"\uadf8\ub798\ud504 \ud45c\uc2dc\";\n    const tag=document.createElement(\"span\");tag.textContent=code;\n    const inp=document.createElement(\"input\");inp.type=\"text\";inp.maxLength=100;inp.value=val;inp.setAttribute(\"aria-label\",code+\" \ud45c\uc2dc \uc774\ub984\");\n    inp.addEventListener(\"input\",()=>onText(inp.value,inp));cb.addEventListener(\"ch",
      "ange\",()=>onToggle(cb.checked));label.append(cb,tag,inp);container.append(label);\n    return {inp,cb};\n  };\n  function redrawAll(){studioKinds.forEach(draw);persist();}\n  const variableRows=data.variables.map((v,i)=>makeNameRow(qs(\"#studio-labelgrid\",root),v,shared.labels[i],shared.variables[i],\n    t=>{shared.labels[i]=t;redrawAll();},b=>{shared.variables[i]=b;redrawAll();}));\n  const profileRows=data.profiles.map((v,i)=>makeNameRow(qs(\"#studio-profilegrid\",root),\"\ud504\ub85c\ud30c\uc77c \"+(i+1),profileNames[i]||",
      "\"\",shared.profiles[i],\n    (t,source)=>{changeProfileName(i,t,source);},b=>{shared.profiles[i]=b;redrawAll();}));\n  profileNameListeners.push(source=>{\n    shared.profileNames=data.profiles.map((v,i)=>displayProfileName(i));\n    profileRows.forEach((r,i)=>{if(r.inp!==source)r.inp.value=profileNames[i]||\"\";});\n    redrawAll();\n  });\n  labelOn.addEventListener(\"change\",()=>{shared.labelsOn=labelOn.checked;redrawAll();});\n  qs(\"#studio-label-reset\",root).addEventListener(\"click\",()=>{\n    shared.la",
      "bels=data.variables.map((v,i)=>data.labels?.[i]??v);shared.labelsOn=!!data.defaults?.labelsOn;labelOn.checked=shared.labelsOn;\n    variableRows.forEach((r,i)=>r.inp.value=shared.labels[i]);redrawAll();\n  });\n  qs(\"#studio-select-all\",root).addEventListener(\"click\",()=>{\n    shared.variables.fill(true);shared.profiles.fill(true);[...variableRows,...profileRows].forEach(r=>r.cb.checked=true);redrawAll();\n  });\n  function sync(kind){\n    const ed=editors[kind],s=settings[kind];\n    qsa(\"[data-setti",
      "ng]\",ed.el).forEach(el=>{const k=el.dataset.setting;if(el.type===\"checkbox\")el.checked=!!s[k];else el.value=String(s[k]??\"\");});\n    qsa(\"[data-color]\",ed.el).forEach(el=>{el.value=s.colors[Number(el.dataset.color)];el.disabled=!!s.bw;});\n    qsa(\"[data-studio-tone]\",ed.el).forEach(b=>{\n      const active=b.dataset.studioTone===(s.bw?\"gray\":\"color\");\n      b.setAttribute(\"aria-pressed\",String(active));b.classList.toggle(\"tone-active\",active);\n    });\n    qsa(\"[data-dash]\",ed.el).forEach(el=>el.v",
      "alue=String(s.dashes[Number(el.dataset.dash)]));\n  }\n  function updateSeriesNames(kind){\n    const ed=editors[kind];qsa(\"[data-series-name]\",ed.el).forEach(el=>{\n      const i=Number(el.dataset.seriesName);el.textContent=kind===\"line\"?shared.profileNames[i]:(shared.labelsOn?(shared.labels[i]||data.variables[i]):data.variables[i]);\n    });\n  }\n  function draw(kind){\n    const ed=editors[kind];if(!ed)return;\n    try{\n      const s=settings[kind]=studioNormalize(data,kind,settings[kind]);\n      con",
      "st chart=studioChart(data,kind,s,shared,studioMeasure(s.font));ed.result=chart;\n      ed.resize.show(chart);\n      const meta=qs(\".st-meta\",ed.el),warn=qs(\".st-warning\",ed.el);\n      if(chart.svg){\n        const pxw=Math.round(chart.W*chart.dpi/96),pxh=Math.round(chart.H*chart.dpi/96);\n        meta.textContent=\"\uc2e4\uc81c \ucd9c\ub825 \"+(chart.W*2.54/96).toFixed(2)+\" \u00d7 \"+(chart.H*2.54/96).toFixed(2)+\" cm \u00b7 \"+pxw+\" \u00d7 \"+pxh+\" px / \"+chart.dpi+\" DPI\";\n        warn.textContent=(chart.adjusted?\"\uae00\uc790 \uc798\ub9bc \ubc29\uc9c0\ub97c \uc704\ud574 \ud544\uc694\ud55c \uce94\ubc84\uc2a4\ub97c \uc790",
      "\ub3d9 \ud655\uc7a5\ud588\uc2b5\ub2c8\ub2e4. \":\"\")+chart.warning;\n      }else{meta.textContent=\"\";warn.textContent=chart.warning;}\n      qs(\".st-svg\",ed.el).disabled=!chart.svg;qs(\".st-png\",ed.el).disabled=!chart.svg;\n      updateSeriesNames(kind);qs(\".st-chart-table\",ed.el).innerHTML=studioDataTable(data,kind,shared);\n    }catch(e){ed.result=null;ed.resize.show(null);qs(\".st-warning\",ed.el).textContent=\"\uadf8\ub798\ud504 \ub80c\ub354\ub9c1 \uc624\ub958: \"+e.message;qs(\".st-svg\",ed.el).disabled=true;qs(\".st-png\",ed.el).disabled=true;}\n    if(kind===\"raw\"||kind===\"std\"",
      ")drawCombined();\n  }\n  studioKinds.forEach(kind=>{\n    const el=qs('.st-editor[data-kind=\"'+kind+'\"]',root);\n    const ed=editors[kind]={el,result:null};\n    ed.resize=installStudioResize(el,v=>{\n      if(v.changeWidth)settings[kind].width=v.width;\n      if(v.changeHeight)settings[kind].height=v.height;\n      draw(kind);sync(kind);persist();\n    });\n    const series=qs(\".st-series\",el),names=kind===\"line\"?data.profiles:data.variables;\n    series.innerHTML='<div class=\"st-series-title\">'+(kind===",
      "\"line\"?\"\ud504\ub85c\ud30c\uc77c\ubcc4 \uc0c9\uc0c1 \ubc0f \uc120 \uc885\ub958\":\"\ubcc0\uc218\ubcc4 \ub9c9\ub300 \uc0c9\uc0c1\")+'</div>'+\n      names.map((_,i)=>'<div class=\"st-series-row\"><span data-series-name=\"'+i+'\"></span><input type=\"color\" data-color=\"'+i+'\" aria-label=\"\uc0c9\uc0c1 '+(i+1)+'\">'+\n        (kind===\"line\"?'<select data-dash=\"'+i+'\" aria-label=\"\uc120 \uc885\ub958 '+(i+1)+'\">'+studioDashNames.map((v,j)=>'<option value=\"'+j+'\">'+v+'</option>').join(\"\")+'</select>':\"\")+'</div>').join(\"\");\n    qsa(\"[data-setting]\",el).forEach(input=>input.addEventListener(\"input\",()=>{\n      const k=input.da",
      "taset.setting;\n      if(k===\"bw\"){settings[kind]=studioTone(settings[kind],kind,input.checked);sync(kind);}\n      else settings[kind][k]=input.type===\"checkbox\"?input.checked:input.value;\n      draw(kind);persist();\n    }));\n    qsa(\"[data-studio-tone]\",el).forEach(b=>b.addEventListener(\"click\",()=>{\n      settings[kind]=studioTone(settings[kind],kind,b.dataset.studioTone===\"gray\");sync(kind);draw(kind);persist();\n    }));\n    qsa(\"[data-color]\",el).forEach(input=>input.addEventListener(\"input\",",
      "()=>{settings[kind].colors[Number(input.dataset.color)]=input.value;draw(kind);persist();}));\n    qsa(\"[data-dash]\",el).forEach(input=>input.addEventListener(\"change\",()=>{settings[kind].dashes[Number(input.dataset.dash)]=Number(input.value);draw(kind);persist();}));\n    qs(\".st-reset\",el).addEventListener(\"click\",()=>{settings[kind]=studioDefaults(data,kind);ed.resize.fit();sync(kind);draw(kind);persist();});\n    qs(\".st-margin-example\",el).addEventListener(\"click\",()=>{Object.assign(settings[k",
      "ind],{top:25,right:30,bottom:35,left:30});sync(kind);draw(kind);persist();});\n    const prefix=()=>document.body.dataset.filename+\"_web_\"+kind;\n    qs(\".st-svg\",el).addEventListener(\"click\",()=>{if(ed.result?.svg){studioSaveBlob(prefix()+\".svg\",new Blob([studioSvgExport(ed.result)],{type:\"image/svg+xml;charset=utf-8\"}));qs(\".st-exportstatus\",el).textContent=\"SVG \uc800\uc7a5 \uc694\uccad\";}});\n    qs(\".st-png\",el).addEventListener(\"click\",()=>{if(ed.result?.svg)studioExportPng(ed.result,prefix()+\".png\",qs(\".st-expo",
      "rtstatus\",el));});\n    qs(\".st-chart-csv\",el).addEventListener(\"click\",()=>{const d=studioDataRows(data,kind,shared);download(prefix()+\"_data.csv\",csvData({columns:d.header,rows:d.rows},d.header.map((_,i)=>i)),\"text/csv\");});\n    sync(kind);draw(kind);\n  });\n  combinedEl=byId(\"studio-combined\");\n  combinedResize=installStudioResize(combinedEl,v=>{\n    // Freeze both physical page dimensions on first drag (the untouched\n    // dimension stays at its previous actual size in unlocked mode).\n    com",
      "binedSettings.width=v.width;\n    combinedSettings.height=v.height;\n    drawCombined();syncCombined();persist();\n  },{\n    lock:k=>combinedSettings[k+\"Lock\"],\n    update:(k,v)=>{\n      combinedFreezePanels(combinedSettings,combinedResult);\n      if(v.changeWidth)combinedSettings[k+\"Width\"]=v.width;\n      if(v.changeHeight)combinedSettings[k+\"Height\"]=v.height;\n      drawCombined();syncCombined();persist();\n    }\n  });\n  function syncCombined(){\n    qsa(\"[data-combined]\",combinedEl).forEach(el=>{\n",
      "      const value=combinedSettings[el.dataset.combined];\n      if(el.type===\"checkbox\")el.checked=!!value;else el.value=String(value??\"\");\n    });\n    const manual=combinedHasPanelSize(combinedSettings);\n    for(const k of [\"rawScale\",\"stdScale\",\"equalCross\"])qs('[data-combined=\"'+k+'\"]',combinedEl).disabled=manual;\n    qs(\"#st-panel-note\",combinedEl).textContent=manual?\n      \"\uac1c\ubcc4 \ud06c\uae30 \uc801\uc6a9 \uc911 \u00b7 \ub0b4\ubd80 \ud06c\uae30\ub97c \uc720\uc9c0\ud558\uba70 \uc804\uccb4 \ub108\ube44/\ub192\uc774\ub294 \ucd5c\uc18c \uce94\ubc84\uc2a4 \ud06c\uae30\ub85c \uc801\uc6a9\ub429\ub2c8\ub2e4. \uc6d0\ubcf8 \ud06c\uae30\ub85c \ub3cc\uc544\uac00\ub824\uba74 \uac1c\ubcc4 \ud06c\uae30\ub97c \ube44\uc6b0\uac70\ub098 \u2018\ub450 \uadf8\ub798\ud504 \ud06c\uae30 \uc790\ub3d9\u2019\uc744 \ub204\ub974\uc138\uc694.\":\n      \"\uc548\ucabd \ud14c\ub450\ub9ac\uc758 \ud578\ub4e4\uc774",
      "\ub098 cm \uc785\ub825\uc73c\ub85c \uac01 \uadf8\ub798\ud504\ub97c \ub3c5\ub9bd\uc801\uc73c\ub85c \uc870\uc808\ud569\ub2c8\ub2e4. \uc6d0\ubcf8 \uadf8\ub798\ud504 \uc124\uc815\uc740 \uc720\uc9c0\ub429\ub2c8\ub2e4.\";\n  }\n  function drawCombined(){\n    if(!combinedEl)return;\n    try{\n      combinedSettings=combinedNormalize(combinedSettings);\n      const sources=combinedPanelKeys.map(k=>{\n        if(!editors[k]?.result?.svg)return editors[k]?.result;\n        const w=combinedSettings[k+\"Width\"],h=combinedSettings[k+\"Height\"],sizeOverride=w!==\"\"||h!==\"\";\n        if(!sizeOverride&&combinedSettings.colorMode===\"inherit\")return editors[k]?.result;\n        const ove",
      "rride=combinedSettings.colorMode===\"inherit\"?{...settings[k]}:studioTone(settings[k],k,combinedSettings.colorMode===\"gray\");\n        if(w!==\"\")override.width=Number(w);\n        if(h!==\"\")override.height=Number(h);\n        return studioChart(data,k,override,shared,studioMeasure(override.font));\n      });\n      combinedResult=studioCombine(sources[0],sources[1],combinedSettings);\n      const meta=qs(\".st-meta\",combinedEl),warn=qs(\".st-warning\",combinedEl);\n      combinedResize.show(combinedResult)",
      ";\n      const r=combinedResult;\n      meta.textContent=r.svg?\"\uc2e4\uc81c \ucd9c\ub825 \"+(r.W*2.54/96).toFixed(2)+\" \u00d7 \"+(r.H*2.54/96).toFixed(2)+\" cm \u00b7 \"+Math.round(r.W*r.dpi/96)+\" \u00d7 \"+Math.round(r.H*r.dpi/96)+\" px / \"+r.dpi+\" DPI\":\"\";\n      warn.textContent=r.warning||\"\";\n      for(const k of combinedPanelKeys){\n        const p=r.panels?.[k],el=qs('[data-panel-actual=\"'+k+'\"]',combinedEl);\n        el.textContent=p?\"\uc2e4\uc81c \ucd9c\ub825: \"+panelCm(p.w).toFixed(2)+\" \u00d7 \"+panelCm(p.h).toFixed(2)+\" cm\":\"\";\n      }\n    }catch(e){comb",
      "inedResult=null;combinedResize.show(null);qs(\".st-warning\",combinedEl).textContent=\"\ubcd1\ud569 \uc624\ub958: \"+e.message;}\n    qs(\".st-combined-svg\",combinedEl).disabled=!combinedResult?.svg;\n    qs(\".st-combined-png\",combinedEl).disabled=!combinedResult?.svg;\n  }\n  qsa(\"[data-combined]\",combinedEl).forEach(el=>{\n    const key=el.dataset.combined,dimension=/^(raw|std)(Width|Height)$/.test(key);\n    // Commit dimensions on change rather than rewriting a value mid-typing.\n    el.addEventListener(dimension?\"change\":",
      "\"input\",()=>{\n      const value=el.type===\"checkbox\"?el.checked:el.value;\n      if(dimension&&String(value).trim()!==\"\")combinedFreezePanels(combinedSettings,combinedResult);\n      combinedSettings[key]=value;\n      drawCombined();if(dimension)syncCombined();persist();\n    });\n  });\n  qsa(\"[data-panel-reset]\",combinedEl).forEach(b=>b.addEventListener(\"click\",()=>{\n    const k=b.dataset.panelReset;\n    combinedSettings[k+\"Width\"]=\"\";combinedSettings[k+\"Height\"]=\"\";\n    drawCombined();syncCombined",
      "();persist();\n  }));\n  qs(\".st-panels-auto\",combinedEl).addEventListener(\"click\",()=>{\n    combinedPanelKeys.forEach(k=>{combinedSettings[k+\"Width\"]=\"\";combinedSettings[k+\"Height\"]=\"\";});\n    // Recompute the canvas from the original graphs rather than retain a dragged oversized page.\n    combinedSettings.width=\"\";combinedSettings.height=\"\";\n    combinedResize.fit();drawCombined();syncCombined();persist();\n  });\n  qs(\".st-combined-reset\",combinedEl).addEventListener(\"click\",()=>{\n    combinedSet",
      "tings=combinedNormalize({dpi:data.defaults?.dpi||300});\n    combinedResize.fit();syncCombined();drawCombined();persist();\n  });\n  const comboName=()=>document.body.dataset.filename+\"_web_combined\";\n  qs(\".st-combined-svg\",combinedEl).addEventListener(\"click\",()=>{\n    if(combinedResult?.svg)studioSaveBlob(comboName()+\".svg\",new Blob([studioSvgExport(combinedResult)],{type:\"image/svg+xml;charset=utf-8\"}));\n  });\n  qs(\".st-combined-png\",combinedEl).addEventListener(\"click\",()=>{\n    if(combinedRes",
      "ult?.svg)studioExportPng(combinedResult,comboName()+\".png\",qs(\".st-exportstatus\",combinedEl));\n  });\n  syncCombined();drawCombined();persist();\n  applyStudioTone=gray=>{\n    studioKinds.forEach(k=>{settings[k]=studioTone(settings[k],k,gray);sync(k);});\n    combinedSettings.colorMode=\"inherit\";syncCombined();\n    redrawAll();\n  };\n}\nfunction studioMarkdown(el){\n  const out=[];\n  qsa(\".st-editor\",el).forEach(ed=>{\n    const svg=qs(\".st-plot svg\",ed);if(!svg)return;\n    // Embed the current chart i",
      "n browser-downloaded Markdown.\n    const s=svg.cloneNode(true);s.removeAttribute(\"style\");\n    const str=new XMLSerializer().serializeToString(s),bytes=new TextEncoder().encode(str);\n    let bin=\"\";for(let i=0;i<bytes.length;i+=8192)bin+=String.fromCharCode(...bytes.subarray(i,i+8192));\n    const title=ed.id===\"studio-combined\"?\"\uc6d0\uc810\uc218\u00b7\ud45c\uc900\uc810\uc218 \ubcd1\ud569 \uadf8\ub798\ud504\":studioTitles[ed.dataset.kind];\n    out.push(\"**\"+title+\" (\uc6f9 \ud3b8\uc9d1\ud615)**\\n\\n\"+'<img src=\"data:image/svg+xml;base64,'+btoa(bin)+'\" alt=\"'+title+'\">');\n  });ret",
      "urn out;\n}\n\n// Standalone, fixed first-stage covariate analysis. Inspired by Stat Studio's\n// workflow, not dependent on its runtime. All calculation stays in this page.\nconst cvNum=v=>v===null||v===undefined||String(v).trim()===\"\"?null:(Number.isFinite(Number(v))?Number(v):null);\nconst cvCat=v=>v===null||v===undefined||String(v).trim()===\"\"?null:String(v);\nconst cvUnique=a=>Array.from(new Set(a.filter(v=>v!==null))).sort((a,b)=>String(a).localeCompare(String(b),\"ko\",{numeric:true}));\nconst cvDo",
      "t=(a,b)=>a.reduce((s,v,j)=>s+v*b[j],0);\nconst cvZeros=n=>Array(n).fill(0);\nconst cvMat=n=>Array.from({length:n},()=>cvZeros(n));\nfunction cvPrepare(data,specs,reference){\n  const G=data.profiles.length,ci=data.columns.indexOf(\"LPA_class\");\n  if(G<2||ci<0||!specs.length)throw Error(\"2\uac1c \uc774\uc0c1 \ud504\ub85c\ud30c\uc77c\uacfc \uacf5\ubcc0\ub7c9\uc744 \uc120\ud0dd\ud558\uc138\uc694.\");\n  if(!Number.isInteger(reference)||reference<0||reference>=G)throw Error(\"\uae30\uc900 \ud504\ub85c\ud30c\uc77c\uc744 \ud655\uc778\ud558\uc138\uc694.\");\n  const indices=specs.map(s=>data.columns.indexOf(s.name));\n  if(indices.some(i=>i<0))throw Error",
      "(\"\uacf5\ubcc0\ub7c9\uc774 \ub370\uc774\ud130\uc5d0 \uc5c6\uc2b5\ub2c8\ub2e4.\");\n  const records=[],indicatorIndices=(data.indicators||[]).map(v=>data.columns.indexOf(v));\n  if(indicatorIndices.some(i=>i<0))throw Error(\"LPA \uc9c0\ud45c\uac00 \ub370\uc774\ud130\uc5d0 \uc5c6\uc2b5\ub2c8\ub2e4.\");\n  let excludedLpa=0,excludedClass=0,excludedCovariates=0;\n  data.rows.forEach((row,i)=>{\n    if(indicatorIndices.some(j=>cvNum(row[j])===null)){excludedLpa++;return;}\n    const label=Number(row[ci])-1;\n    if(!Number.isInteger(label)||label<0||label>=G){excludedClass++;return;}\n    const values=specs.map((s,j)=>s.kin",
      "d===\"continuous\"?cvNum(row[indices[j]]):cvCat(row[indices[j]]));\n    if(values.includes(null)){excludedCovariates++;return;}\n    records.push({label,values,row,index:i});\n  });\n  const n=records.length;if(n<3)throw Error(\"\uc644\uc804 \uc790\ub8cc\uac00 \ubd80\uc871\ud569\ub2c8\ub2e4.\");\n  const classes=[reference,...Array.from({length:G},(_,i)=>i).filter(i=>i!==reference)];\n  const terms=[{variable:\"\uc808\ud3b8\",level:\"\",reference:\"\",kind:\"intercept\"}];let sparse=false;\n  specs.forEach((s,j)=>{\n    const vals=records.map(r=>r.values[j]);\n    if(s.kind=",
      "==\"continuous\"){\n      const mean=vals.reduce((a,b)=>a+b,0)/n,sd=Math.sqrt(vals.reduce((a,v)=>a+(v-mean)**2,0)/(n-1));\n      if(!(sd>1e-12))throw Error(s.name+\": \ubcc0\ub3d9\uc774 \uc5c6\ub294 \uc5f0\uc18d\ud615 \ubcc0\uc218\uc785\ub2c8\ub2e4.\");\n      terms.push({variable:s.name,level:\"1\ub2e8\uc704 \uc99d\uac00\",reference:\"\u2014\",kind:\"continuous\",j,mean,sd});\n    }else{\n      const levels=cvUnique(vals);if(levels.length<2||levels.length>30)throw Error(s.name+\": \ubc94\uc8fc\uac00 2~30\uac1c\uc5ec\uc57c \ud569\ub2c8\ub2e4.\");\n      const ref=String(s.reference);if(!levels.includes(ref))throw Error(s.name+\": \uae30\uc900\ubc94\uc8fc\uac00 \uc644\uc804 \uc790\ub8cc\uc5d0 \uc5c6\uc2b5\ub2c8",
      "\ub2e4.\");\n      levels.filter(v=>v!==ref).forEach(v=>terms.push({variable:s.name,level:v,reference:ref,kind:\"categorical\",j}));\n      for(const l of levels)for(const c of classes)if(records.filter(r=>r.label===c&&r.values[j]===l).length<5)sparse=true;\n    }\n  });\n  const encode=values=>terms.map(t=>t.kind===\"intercept\"?1:t.kind===\"continuous\"?(values[t.j]-t.mean)/t.sd:Number(values[t.j]===t.level));\n  const X=records.map(r=>encode(r.values)),y=records.map(r=>classes.indexOf(r.label)),q=terms.length*",
      "(G-1);\n  if(q>=n||q>80||classes.some((_,j)=>!y.includes(j)))throw Error(\"\uacc4\uc218 \uc218\uac00 \ub9ce\uac70\ub098 \uc644\uc804 \uc790\ub8cc\uc5d0 \ube48 \ud504\ub85c\ud30c\uc77c\uc774 \uc788\uc2b5\ub2c8\ub2e4. \uacf5\ubcc0\ub7c9\uc744 \uc904\uc774\uc138\uc694.\");\n  return {X,y,terms,classes,records,specs,encode,n,nInput:data.rows.length,excluded:data.rows.length-n,excludedLpa,excludedClass,excludedCovariates,sparse};\n}\nfunction cvSoftmax(beta,x,G){\n  const p=x.length,eta=[0,...Array.from({length:G-1},(_,g)=>cvDot(x,beta.slice(g*p,(g+1)*p)))],m=Math.max(...eta),e=eta.map(v=>Math.exp(v-m)),sum=e.reduce((a,b)=>a+b,0);\n  return e.map(v=>v/sum",
      ");\n}\n// Positive-definite solve and inverse; no ridge term in reported likelihood.\nfunction cvChol(A){\n  const n=A.length,L=cvMat(n),scale=Math.max(1,...A.map((r,i)=>Math.abs(r[i])));\n  for(let i=0;i<n;i++)for(let j=0;j<=i;j++){\n    let v=A[i][j];for(let k=0;k<j;k++)v-=L[i][k]*L[j][k];\n    if(i===j){if(!(v>scale*1e-12)||!Number.isFinite(v))return null;L[i][j]=Math.sqrt(v);}\n    else L[i][j]=v/L[j][j];\n  }return L;\n}\nfunction cvSolve(L,b){\n  const n=b.length,u=cvZeros(n),v=cvZeros(n);\n  for(let i",
      "=0;i<n;i++){let s=b[i];for(let k=0;k<i;k++)s-=L[i][k]*u[k];u[i]=s/L[i][i];}\n  for(let i=n-1;i>=0;i--){let s=u[i];for(let k=i+1;k<n;k++)s-=L[k][i]*v[k];v[i]=s/L[i][i];}return v;\n}\nfunction cvEval(X,y,G,H,beta,info=true){\n  const p=X[0].length,q=p*(G-1),grad=cvZeros(q),I=info?cvMat(q):null;let ll=0;\n  for(let i=0;i<X.length;i++){\n    const x=X[i],prob=cvSoftmax(beta,x,G),weighted=prob.map((v,g)=>v*H[g][y[i]]),den=weighted.reduce((a,b)=>a+b,0);\n    if(!(den>0))return {ll:-Infinity,grad,I};ll+=Math.",
      "log(den);\n    const r=weighted.map(v=>v/den);\n    for(let c=1;c<G;c++)for(let a=0;a<p;a++){\n      const u=(c-1)*p+a;grad[u]+=x[a]*(r[c]-prob[c]);\n      if(info)for(let d=1;d<G;d++){\n        const w=prob[c]*(Number(c===d)-prob[d])-r[c]*(Number(c===d)-r[d]);\n        for(let b=0;b<p;b++)I[u][(d-1)*p+b]+=x[a]*x[b]*w;\n      }\n    }\n  }return {ll,grad,I};\n}\nfunction cvFit(prep,originalH,method){\n  const {X,y,classes}=prep,G=classes.length,p=X[0].length,q=p*(G-1);\n  const H=method===\"modal\"?Array.from(",
      "{length:G},(_,i)=>Array.from({length:G},(_,j)=>Number(i===j))):classes.map(i=>classes.map(j=>originalH?.[i]?.[j]));\n  if(H.some(r=>r.some(v=>typeof v!==\"number\"||!Number.isFinite(v)||v<0)||Math.abs(r.reduce((a,b)=>a+b,0)-1)>1e-4))\n    throw Error(\"ML 3-step\uc5d0 \uc720\ud6a8\ud55c \ubd84\ub958\uc624\ucc28\ud589\ub82c H\uac00 \ud544\uc694\ud569\ub2c8\ub2e4.\");\n  let beta=cvZeros(q),iteration=0,converged=false,cur;\n  for(;iteration<120;iteration++){\n    cur=cvEval(X,y,G,H,beta);\n    if(!Number.isFinite(cur.ll))throw Error(\"\uc720\ud6a8\ud55c \uc6b0\ub3c4\ub97c \ud3c9\uac00\ud560 \uc218 \uc5c6\uc2b5\ub2c8\ub2e4.\");\n    if(Math.max(...cur.grad.m",
      "ap(Math.abs))<1e-6){converged=true;break;}\n    let L=null,damp=0,diag=Math.max(1,...cur.I.map((r,j)=>Math.abs(r[j])));\n    for(let attempt=0;attempt<14;attempt++){\n      L=cvChol(cur.I.map((r,i)=>r.map((v,j)=>v+(i===j?damp:0))));\n      if(L)break;damp=damp===0?diag*1e-6:damp*10;\n    }\n    if(!L)throw Error(\"\uc815\ubcf4\ud589\ub82c\uc774 \ud2b9\uc774\ud569\ub2c8\ub2e4. \uacf5\uc120\uc131\u00b7\ud76c\uc18c \ubc94\uc8fc\ub97c \ud655\uc778\ud558\uc138\uc694.\");\n    const delta=cvSolve(L,cur.grad),slope=cvDot(delta,cur.grad);let step=1,candidate=null;\n    while(step>1e-9){\n      const trial=beta.map((v,j)=>v+step*del",
      "ta[j]),next=cvEval(X,y,G,H,trial,false);\n      if(Number.isFinite(next.ll)&&next.ll>=cur.ll+Math.min(1e-4*step*slope,1e-7)-1e-11){candidate=trial;break;}step/=2;\n    }\n    if(!candidate)throw Error(\"\ucd5c\uc801\ud654\uac00 \uba48\ucdc4\uc2b5\ub2c8\ub2e4. \ubd84\ub9ac \ub610\ub294 \uc57d\ud55c \ubd84\ub958\ub97c \ud655\uc778\ud558\uc138\uc694.\");\n    beta=candidate;if(beta.some(v=>!Number.isFinite(v)||Math.abs(v)>35))throw Error(\"\uc644\uc804\ubd84\ub9ac \ub610\ub294 \ubd88\uc548\uc815\ud55c \ucd94\uc815\uc785\ub2c8\ub2e4.\");\n  }\n  if(!converged)throw Error(\"120\ud68c \uc774\ub0b4 \uc218\ub834\ud558\uc9c0 \uc54a\uc558\uc2b5\ub2c8\ub2e4.\");\n  cur=cvEval(X,y,G,H,beta);const L=cvChol(cur.I);\n  if(!L)throw Error(\"\uc218\ub834\uc810\uc758 \uad00\uce21\uc815\ubcf4\ud589\ub82c\uc774 \uc591\uc758 \uc815\ubd80\ud638\uac00 \uc544\ub2d9\ub2c8\ub2e4. \ud45c\uc900\uc624\ucc28",
      "\ub97c \ubcf4\uace0\ud558\uc9c0 \uc54a\uc2b5\ub2c8\ub2e4.\");\n  const V=Array.from({length:q},(_,j)=>cvSolve(L,Array.from({length:q},(_,i)=>Number(i===j))));\n  if(V.some((r,i)=>!(r[i]>0&&r[i]<1e8)))throw Error(\"\ud45c\uc900\uc624\ucc28\uac00 \ubd88\uc548\uc815\ud569\ub2c8\ub2e4.\");\n  return {beta,V,ll:cur.ll,iterations:iteration+1};\n}\nfunction cvP(z){\n  const x=Math.abs(z);if(!Number.isFinite(x))return 0;const t=1/(1+0.2316419*x);\n  return Math.min(1,2*Math.exp(-x*x/2)/Math.sqrt(2*Math.PI)*t*(.319381530+t*(-.356563782+t*(1.781477937+t*(-1.821255978+t*1.330274429)))));\n}\nfunction cvCoefficients(",
      "prep,fit){\n  const p=prep.terms.length,rows=[];\n  for(let c=1;c<prep.classes.length;c++)for(let j=0;j<p;j++){\n    const t=prep.terms[j],w=cvZeros(p);w[j]=t.kind===\"continuous\"?1/t.sd:1;\n    if(j===0)prep.terms.forEach((v,i)=>{if(v.kind===\"continuous\")w[i]=-v.mean/v.sd;});\n    const off=(c-1)*p,B=cvDot(w,fit.beta.slice(off,off+p));\n    let variance=0;for(let a=0;a<p;a++)for(let b=0;b<p;b++)variance+=w[a]*w[b]*fit.V[off+a][off+b];\n    const SE=Math.sqrt(variance),z=B/SE;\n    if(!Number.isFinite(SE",
      ")||!(SE>0))throw Error(\"\uacc4\uc218\uc758 \ud45c\uc900\uc624\ucc28\ub97c \uacc4\uc0b0\ud560 \uc218 \uc5c6\uc2b5\ub2c8\ub2e4.\");\n    rows.push({class:prep.classes[c],ref:prep.classes[0],variable:t.variable,kind:t.kind,level:t.level,baseline:t.reference,B,SE,z,p:cvP(z),OR:Math.exp(B),lower:Math.exp(B-1.95996398454*SE),upper:Math.exp(B+1.95996398454*SE)});\n  }return rows;\n}\nfunction cvPredict(prep,fit,focal){\n  const spec=prep.specs[focal],values=prep.records.map(r=>r.values[focal]);\n  const lo=spec.kind===\"continuous\"?values.reduce((a,b)=>Math.min(a,b),Infinity):0,hi=spec.ki",
      "nd===\"continuous\"?values.reduce((a,b)=>Math.max(a,b),-Infinity):0;\n  const grid=spec.kind===\"continuous\"?Array.from({length:11},(_,i)=>i===10?hi:lo+(hi-lo)*i/10):[String(spec.reference),...cvUnique(values).filter(v=>v!==String(spec.reference))];\n  const matrix=prep.classes.map(()=>[]);\n  grid.forEach(v=>{\n    const av=cvZeros(prep.classes.length);\n    prep.records.forEach(r=>{const x=[...r.values];x[focal]=v;const pr=cvSoftmax(fit.beta,prep.encode(x),prep.classes.length);pr.forEach((k,i)=>av[i]+",
      "=k/prep.n);});\n    av.forEach((x,i)=>matrix[prep.classes[i]].push(x));\n  });\n  return {grid,matrix};\n}\nfunction cvSample(data,prep,standard){\n  const vars=data.indicators,G=data.profiles.length,indices=vars.map(v=>data.columns.indexOf(v));\n  const freq=cvZeros(G),means=Array.from({length:G},()=>cvZeros(vars.length));\n  const total=cvZeros(vars.length),sd=cvZeros(vars.length);\n  for(const r of prep.records){freq[r.label]++;indices.forEach((j,i)=>{const v=Number(r.row[j]);means[r.label][i]+=v;tota",
      "l[i]+=v;});}\n  total.forEach((v,i)=>total[i]=v/prep.n);\n  for(const r of prep.records)indices.forEach((j,i)=>sd[i]+=(Number(r.row[j])-total[i])**2);\n  sd.forEach((v,i)=>sd[i]=Math.sqrt(v/(prep.n-1)));\n  means.forEach((r,g)=>r.forEach((v,j)=>r[j]=standard?(sd[j]>0?(v/freq[g]-total[j])/sd[j]:null):v/freq[g]));\n  return {freq,means};\n}\nconst cvHeaders=[\"\ube44\uad50 \ud504\ub85c\ud30c\uc77c\",\"\uacf5\ubcc0\ub7c9\",\"\ubc94\uc8fc\",\"\uae30\uc900\ubc94\uc8fc\",\"B\",\"SE\",\"z\",\"p\",\"OR\",\"OR 95% \ud558\ud55c\",\"OR 95% \uc0c1\ud55c\"];\nconst cvFmt=x=>typeof x!==\"number\"?String(x??\"\"):Number.isFinite(x)?(x!=",
      "=0&&Math.abs(x)<.0001?x.toExponential(3):x.toFixed(4)):\"-\";\nconst cvRow=r=>[displayProfileName(r.class)+\" / \"+displayProfileName(r.ref),r.variable,r.level,r.baseline,r.B,r.SE,r.z,r.p,r.OR,r.lower,r.upper];\nfunction cvTable(rows){return \"<table><thead><tr>\"+cvHeaders.map(v=>\"<th>\"+xesc(v)+\"</th>\").join(\"\")+\"</tr></thead><tbody>\"+rows.map(r=>\"<tr>\"+cvRow(r).map(v=>\"<td>\"+xesc(cvFmt(v))+\"</td>\").join(\"\")+\"</tr>\").join(\"\")+\"</tbody></table>\";}\nfunction cvRenderBase(W,H,title,parts,bw,dpi){\n  W=Math.",
      "ceil(W);H=Math.ceil(H);const svg='<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"'+W+'\" height=\"'+H+'\" viewBox=\"0 0 '+W+' '+H+'\" font-family=\"Malgun Gothic, Arial, sans-serif\"><title>'+xesc(title)+'</title><rect width=\"'+W+'\" height=\"'+H+'\" fill=\"white\"/>'+parts.join(\"\")+\"</svg>\";\n  return {svg:bw?monoSvgColors(svg):svg,W,H,dpi,warning:\"\"};\n}\nfunction cvSizeGraph(freq,settings){\n  const G=freq.length,fs=14,W=Math.max(cmPx(settings.width),G*130+100),H=Math.max(cmPx(settings.height),280),L=55,R=25",
      ",T=57,B=65,pw=W-L-R,ph=H-T-B,max=Math.max(...freq,1),N=freq.reduce((a,b)=>a+b,0);\n  const parts=[studioText(W/2,25,\"\ubd84\uc11d \ud45c\ubcf8 \u00b7 \ucd5c\ube48\ubd84\ub958 \ube48\ub3c4\",20,{bold:true})];\n  for(let i=0;i<=4;i++){const v=max*i/4,y=T+ph*(1-i/4);parts.push('<line x1=\"'+L+'\" x2=\"'+(W-R)+'\" y1=\"'+y+'\" y2=\"'+y+'\" stroke=\"#dddddd\"/>',studioText(L-8,y+4,Math.round(v),fs,{anchor:\"end\"}));}\n  freq.forEach((v,i)=>{const x=L+pw*(i+.5)/G,y=T+ph*(1-v/max),w=pw/G*.55,color=settings.bw?studioGrayColor(i,G):studioPalette[i%studioPalette.length];par",
      "ts.push('<rect x=\"'+(x-w/2)+'\" y=\"'+y+'\" width=\"'+w+'\" height=\"'+(T+ph-y)+'\" fill=\"'+color+'\" stroke=\"#333333\"/>',studioText(x,y-8,v+\" (\"+(100*v/N).toFixed(1)+\"%)\",fs),studioText(x,H-B+22,displayProfileName(i),fs));});\n  return cvRenderBase(W,H,\"\ubd84\uc11d \ud45c\ubcf8 \ud06c\uae30\",parts,settings.bw,settings.dpi);\n}\nfunction cvForest(rows,settings){\n  rows=cvForestRows(rows);\n  if(!rows.length)return {svg:\"\",warning:\"\ud45c\uc2dc \uac00\ub2a5\ud55c \uc624\uc988\ube44\uac00 \uc5c6\uc2b5\ub2c8\ub2e4.\"};\n  const W=Math.max(cmPx(settings.width),850),H=Math.max(cmPx(settings.height),100+row",
      "s.length*49),L=Math.max(240,W*.32),R=175,T=55,B=48,pw=W-L-R,ph=H-T-B;\n  const mn=Math.min(0,...rows.map(r=>Math.log(r.lower))),mx=Math.max(0,...rows.map(r=>Math.log(r.upper))),span=Math.max(.1,mx-mn),lo=mn-.06*span,hi=mx+.06*span,x=v=>L+(Math.log(v)-lo)/(hi-lo)*pw;\n  const parts=[studioText(W/2,27,\"\uacf5\ubcc0\ub7c9\ubcc4 \ud504\ub85c\ud30c\uc77c \uc18c\uc18d \uc624\uc988\ube44 (95% CI)\",20,{bold:true}),'<line x1=\"'+x(1)+'\" x2=\"'+x(1)+'\" y1=\"'+T+'\" y2=\"'+(H-B)+'\" stroke=\"#777777\" stroke-dasharray=\"6 4\"/>'];\n  rows.forEach((r,i)=>{const y=T+(i+.5)*ph/rows.len",
      "gth,c=settings.bw?\"#222222\":studioPalette[r.class%studioPalette.length];if(i%2)parts.push('<rect x=\"8\" y=\"'+(T+i*ph/rows.length)+'\" width=\"'+(W-16)+'\" height=\"'+(ph/rows.length)+'\" fill=\"#f5f5f5\"/>');\n    const label=r.variable+\" \u00b7 \"+r.level+(r.baseline!==\"\u2014\"?\" / \"+r.baseline:\"\");\n    parts.push(studioText(14,y-4,label.length>30?label.slice(0,28)+\"\u2026\":label,13,{anchor:\"start\"}),studioText(14,y+13,displayProfileName(r.class)+\" / \"+displayProfileName(r.ref),12,{anchor:\"start\"}),'<line x1=\"'+x(r.low",
      "er)+'\" x2=\"'+x(r.upper)+'\" y1=\"'+y+'\" y2=\"'+y+'\" stroke=\"'+c+'\" stroke-width=\"2\"/>','<circle cx=\"'+x(r.OR)+'\" cy=\"'+y+'\" r=\"5\" fill=\"'+(r.p<.05?c:\"white\")+'\" stroke=\"'+c+'\" stroke-width=\"2\"/>',studioText(W-R+10,y+4,r.OR.toFixed(2)+\" [\"+r.lower.toFixed(2)+\", \"+r.upper.toFixed(2)+\"]\",12,{anchor:\"start\"}));});\n  parts.push('<line x1=\"'+x(1)+'\" x2=\"'+x(1)+'\" y1=\"'+T+'\" y2=\"'+(H-B)+'\" stroke=\"#777777\" stroke-dasharray=\"6 4\"/>',studioText(x(1),H-22,\"1\",13),studioText(W/2,H-4,\"OR (\ub85c\uadf8 \ucc99\ub3c4)\",12));\n  retur",
      "n cvRenderBase(W,H,\"\uacf5\ubcc0\ub7c9 \uc624\uc988\ube44\",parts,settings.bw,settings.dpi);\n}\n// Deterministic, local reporting; no prompts, network requests, or generated claims.\nconst cvIsIntercept=r=>r.kind===\"intercept\"||(r.kind===undefined&&r.variable===\"\uc808\ud3b8\");\nconst cvForestRows=rows=>rows.filter(r=>!cvIsIntercept(r)&&Number.isFinite(r.OR)&&r.OR>0&&Number.isFinite(r.lower)&&r.lower>0&&Number.isFinite(r.upper)&&r.upper>0);\nconst cvApaN=(v,d=2,small=false)=>{\n  if(!Number.isFinite(v))return \"\u2014\";\n  if(small&&v!==0&&Math.ab",
      "s(v)<.5*Math.pow(10,-d))return v.toExponential(d);\n  const s=v.toFixed(d);return Number(s)===0?(0).toFixed(d):s;\n};\nconst cvApaP=p=>!Number.isFinite(p)?\"\u2014\":p<.001?\"< .001\":p.toFixed(3).replace(/^0/,\"\");\nconst cvApaCI=r=>\"[\"+cvApaN(r.lower,2,true)+\", \"+cvApaN(r.upper,2,true)+\"]\";\nconst cvPct=p=>cvApaN(p*100)+\"%\";\nconst cvSubject=v=>{const t=String(v),c=t.charCodeAt(t.length-1);return t+(c>=0xAC00&&c<=0xD7A3?((c-0xAC00)%28?\"\uc774\":\"\uac00\"):\"\uc758 \uac12\uc774\");};\nconst cvDiff=p=>(Math.abs(p)<.00005?\"0.00\":(p>0?\"+\":\"\u2212\"",
      ")+cvApaN(Math.abs(p)*100))+\"%p\";\nconst cvFullFmt=v=>typeof v!==\"number\"?String(v??\"\"):Number.isFinite(v)?(v!==0&&Math.abs(v)<.000001?v.toExponential(6):v.toFixed(6)):\"\u2014\";\nfunction cvGridTable(tbl,format=cvFullFmt){\n  return '<table><thead><tr>'+tbl.columns.map(v=>'<th scope=\"col\">'+xesc(v)+'</th>').join(\"\")+'</tr></thead><tbody>'+\n    tbl.rows.map(r=>'<tr>'+r.map((v,j)=>'<td>'+xesc(format(v,j))+'</td>').join(\"\")+'</tr>').join(\"\")+'</tbody></table>';\n}\nfunction cvFigureTable(kind,sample,labels,st",
      "andard,pred,spec,forest,names){\n  if(kind===\"profile\")return {columns:[\"\ud504\ub85c\ud30c\uc77c\",\"N\",...labels.map(v=>v+(standard?\" (z)\":\" (\ube44\ud45c\uc900\ud654)\"))],\n    rows:sample.means.map((r,i)=>[names[i],sample.freq[i],...r]),\n    note:\"\uacf5\ubcc0\ub7c9 \ubd84\uc11d \ud45c\ubcf8\uc758 \ucd5c\ub300 \uc0ac\ud6c4\ud655\ub960 \ubd84\ub958\ubcc4 \uad00\uce21 \uc9c0\ud45c \ud3c9\uade0\"+(standard?\". \ud45c\uc900\ud654 \uae30\uc900\uc740 \ub3d9\uc77c\ud55c \ubd84\uc11d \ud45c\ubcf8 \uc804\uccb4\uc758 \ud3c9\uade0 \ubc0f \ud45c\ubcf8 \ud45c\uc900\ud3b8\ucc28\uc774\ub2e4.\":\". \ube44\ud45c\uc900\ud654 \uc6d0\uc810\uc218\uc758 \ud3c9\uade0\uc774\ub2e4.\"),\n    format:(v,j)=>j===1?String(v):cvFullFmt(v)};\n  if(kind===\"size\"){\n    const N=sample.freq.reduce((a,b)=>a+b,0);\n    return {columns:[\"\ud504\ub85c\ud30c\uc77c\",\"\ube48\ub3c4 (n)\",\"\ube44\uc728 (%)\",\"\uc804\uccb4 N\"],rows:sample.fre",
      "q.map((v,i)=>[names[i],v,N?100*v/N:null,N]),\n      note:\"\uacf5\ubcc0\ub7c9 \ubd84\uc11d \ud45c\ubcf8\uc758 \ucd5c\ube48\ubd84\ub958 \ube48\ub3c4 \ubc0f \ube44\uc728\uc774\ub2e4. \ucd94\uc815\ub41c \uc7a0\uc7ac\ud504\ub85c\ud30c\uc77c \ud63c\ud569\ube44\uc728\uacfc \ub2e4\ub97c \uc218 \uc788\ub2e4.\",format:(v,j)=>j===1||j===3?String(v):cvFullFmt(v)};\n  }\n  if(kind===\"prediction\")return {columns:[spec.name,...names.map(v=>v+\" \uc608\uce21\ud655\ub960\")],rows:pred.grid.map((x,j)=>[x,...pred.matrix.map(r=>r[j])]),\n    note:\"\uacf5\ubcc0\ub7c9 \uc870\uac74\ubcc4 \ud3c9\uade0 \uc608\uce21\ud655\ub960(0\u20131)\uc774\ub2e4. \uacf5\ub3d9 \ubd84\uc11d\uc740 \ub098\uba38\uc9c0 \uacf5\ubcc0\ub7c9\uc758 \uad00\uce21\ubd84\ud3ec\uc5d0 \ub300\ud574 \ud3c9\uade0\ud654\ud558\uc600\ub2e4. \ud655\ub960\uc758 \uc2e0\ub8b0\uad6c\uac04\uc740 \uc0b0\ucd9c\ud558\uc9c0 \uc54a\uc558\ub2e4.\",\n    format:(v,j)=>j===0?String(v):cvFullFmt(v)};\n  return {columns:cvHeaders,rows:cvForestRows(forest).m",
      "ap(cvRow),\n    note:\"\ud604\uc7ac Forest Plot\uc5d0 \ud45c\uc2dc\ub41c \ube44\uc808\ud3b8 \ud68c\uadc0\uacc4\uc218 \ubc0f \uc624\uc988\ube44\uc774\ub2e4. OR=1\uc774 \uae30\uc900\uc774\uba70, \uc2e0\ub8b0\uad6c\uac04\uc740 95% Wald \uc2e0\ub8b0\uad6c\uac04\uc774\ub2e4.\",format:cvFullFmt};\n}\n// Build one representation for HTML, Markdown, plain text and Word clipboard.\nfunction cvMakeReport(data,result,labels={}){\n  const {prep,fit,rows,slot}=result,ml3=slot.method===\"ml3\",names=data.profiles.map((_,i)=>displayProfileName(i)),ref=names[prep.classes[0]],multiple=prep.specs.length>1;\n  const blocks=[], em=v=>({text:String(v),style:\"em\"}),strong=v=>({text:String(v),style:",
      "\"strong\"});\n  const parts=xs=>xs.map(v=>typeof v===\"object\"&&v!==null?v:{text:String(v),style:\"\"});\n  const para=(...xs)=>blocks.push({kind:\"p\",parts:parts(xs)});\n  const heading=(level,v)=>blocks.push({kind:\"h\",level,parts:parts([v])});\n  const table=(columns,rs)=>blocks.push({kind:\"table\",table:{columns,rows:rs}});\n  const label=n=>Object.hasOwn(labels,n)&&String(labels[n]).trim()?String(labels[n]).trim():n;\n  const descriptor=s=>label(s.name)+(label(s.name)!==s.name?\" (\"+s.name+\")\":\"\")+(s.kin",
      "d===\"categorical\"?\" (\uae30\uc900\ubc94\uc8fc: \"+s.reference+\")\":\" (\uc5f0\uc18d\ud615)\");\n  const model=String(data.model??\"\").trim(),modelText=model?\"\uc120\ud0dd\ud55c \"+model+\" \ubaa8\ud615\uc758 \":\"\uc120\ud0dd\ud55c \ubaa8\ud615\uc758 \";\n  const method=ml3?\"ML 3-step (\ubd84\ub958\uc624\ucc28 \ubcf4\uc815)\":\"\ucd5c\ube48\ubd84\ub958 \ub2e4\ud56d \ub85c\uc9c0\uc2a4\ud2f1 \ud68c\uadc0\";\n  heading(2,\"\uacf5\ubcc0\ub7c9\uc5d0 \ub530\ub978 \ud504\ub85c\ud30c\uc77c \uc18c\uc18d \uc608\uce21\");\n  para(modelText+names.length+\"\uac1c \ud504\ub85c\ud30c\uc77c\uc744 \ub300\uc0c1\uc73c\ub85c \"+(ml3?\n    \"\ucd5c\ub300 \uc0ac\ud6c4\ud655\ub960 \ubd84\ub958\ub97c \uad00\uce21 \ubd84\ub958\uc815\ubcf4\ub85c \uc0ac\uc6a9\ud558\uace0, 1\ub2e8\uacc4 \ubaa8\ud615\uc5d0\uc11c \ucd94\uc815\ud55c \ubd84\ub958\uc624\ucc28\ud589\ub82c H\ub97c \uace0\uc815\ud55c ML 3-step \uacf5\ubcc0\ub7c9 \ubd84\uc11d\uc744 \uc2e4\uc2dc\ud558\uc600\ub2e4.\":\"\ucd5c\ub300 \uc0ac\ud6c4\ud655\ub960 \ubd84\ub958\ub97c \uc885\uc18d\ubcc0\uc218\ub85c \ud558\uc5ec \ub2e4\ud56d \ub85c\uc9c0\uc2a4\ud2f1 \ud68c\uadc0\ubd84\uc11d\uc744 \uc2e4\uc2dc\ud558\uc600\ub2e4.\"),\n    \" \ubd84\uc11d \ud45c\ubcf8\uc740 \",em(\"N\"),\" = \"+prep.n+\"\uc774\uba70, \ud604\uc7ac \uc804\ub2ec\ub41c \ub370\uc774\ud130 \"+(prep.nInput??data.",
      "rows.length)+\"\uba85 \uc911 LPA \uc9c0\ud45c \uacb0\uce21 \ub610\ub294 \ube44\uc720\ud55c \uac12\uc73c\ub85c \"+(prep.excludedLpa??0)+\"\uba85, \uc720\ud6a8\ud55c \ubd84\ub958\uc815\ubcf4 \ubd80\uc7ac\ub85c \"+(prep.excludedClass??0)+\"\uba85, \uc120\ud0dd \uacf5\ubcc0\ub7c9 \uacb0\uce21 \ub610\ub294 \uc720\ud6a8\ud558\uc9c0 \uc54a\uc740 \uac12\uc73c\ub85c \"+(prep.excludedCovariates??prep.excluded)+\"\uba85\uc774 \uc21c\ucc28\uc801\uc73c\ub85c \uc81c\uc678\ub418\uc5c8\ub2e4. \uae30\uc900 \ud504\ub85c\ud30c\uc77c\uc740 \"+ref+\"\uc774\uc5c8\ub2e4. \uacf5\ubcc0\ub7c9\uc740 \"+prep.specs.map(descriptor).join(\"; \")+\"\uc774\uba70, \ubc94\uc8fc\ud615\uc740 \uae30\uc900\ubc94\uc8fc\ub97c \uc81c\uc678\ud55c \ub354\ubbf8\ubcc0\uc218\ub85c, \uc5f0\uc18d\ud615\uc758 \uacc4\uc218\ub294 \uc6d0\ucc99\ub3c4 1\ub2e8\uc704 \uc99d\uac00\ub97c \uae30\uc900\uc73c\ub85c \ubcf4\uace0\ud558\uc600\ub2e4.\");\n  para(multiple?\"\uc120\ud0dd\ud55c \"+prep.specs.length+\"\uac1c\uc758 \uacf5\ubcc0\ub7c9\uc744 \ub3d9\uc77c \ubaa8\ud615\uc5d0 \ub3d9\uc2dc\uc5d0 \ud22c\uc785\ud558\uc5ec \uac01 \uacf5\ubcc0\ub7c9\uc758 \uacc4\uc218\ub294 \ub2e4\ub978 \uc120\ud0dd \uacf5\ubcc0\ub7c9\uc744 \ud1b5\uc81c\ud55c \uc5f0\uad00\uc131\uc73c\ub85c \ud574\uc11d\ud558\uc600\ub2e4.\":\"\uacf5\ubcc0\ub7c9 \ud558\ub098\ub97c \uc0ac\uc6a9\ud55c \uac1c\ubcc4 \ubd84\uc11d\uc73c\ub85c, \ub2e4\ub978 \uacf5\ubcc0\ub7c9\uc740 \ud1b5\uc81c\ud558\uc9c0 \uc54a\uc558\ub2e4.\");\n  para(\"\ud68c\uadc0\ubaa8\ud615\uc740 \"+(ml3?\"\ubd84\ub958\uc624\ucc28\ud589",
      "\ub82c\uc744 \uace0\uc815\ud55c \uc870\uac74\ubd80 \ucd5c\ub300\uc6b0\ub3c4\ubc95\":\"\ucd5c\ub300\uc6b0\ub3c4\ubc95\")+\"\uc73c\ub85c \ucd94\uc815\ud558\uc600\uc73c\uba70 \"+fit.iterations+\"\ud68c \ubc18\ubcf5 \ud3c9\uac00\uc5d0\uc11c \uc218\ub834\ud558\uc600\ub2e4. \uac01 \uacc4\uc218\uc758 \uc720\uc758\uc131\uc740 \uc591\uce21 Wald \",em(\"z\"),\" \uac80\uc815\uc73c\ub85c \ud3c9\uac00\ud558\uc600\ub2e4. \uc624\uc988\ube44(OR)\uc640 95% \uc2e0\ub8b0\uad6c\uac04\uc740 \uac01\uac01 exp(\",em(\"B\"),\")\uc640 exp(\",em(\"B\"),\" \u00b1 1.96 \u00d7 \",em(\"SE\"),\")\ub85c \uc0b0\ucd9c\ud558\uc600\ub2e4.\"+(ml3?\" \ud45c\uc900\uc624\ucc28\uc5d0\ub294 1\ub2e8\uacc4 \ubaa8\ud615 \ubc0f H \ucd94\uc815\uc758 \ubd88\ud655\uc2e4\uc131\uc774 \ud3ec\ud568\ub418\uc9c0 \uc54a\ub294\ub2e4. \ub2e8\uc77c \ucd08\uae30\uac12\uc73c\ub85c \ucd94\uc815\ub41c \uacb0\uacfc\uc784\uc5d0 \uc720\uc758\ud55c\ub2e4.\":\"\"));\n  heading(3,\"\uacc4\uc218\ubcc4 \uacb0\uacfc\");\n  prep.classes.slice(1).forEach(g=>{\n    heading(4,names[g]+\" / \"+ref+\" \u00b7 \"+ref+\" \ub300\ube44 \"+names[g]+\" \uc18c\uc18d\");\n    para(names[g]+\" / \"+ref+\"\uc740 \"+ref+\"\uc744 \uae30\uc900\uc73c\ub85c \"+names[g]+\"\uc5d0 \uc18c\uc18d\ub420 \uc0c1\ub300\uc801 \uc624\uc988(\ub450 \ud504\ub85c\ud30c\uc77c\uc758 \uc18c\uc18d \ud655\ub960\uc758 \ube44)\ub97c \ube44\uad50\ud55c\ub2e4",
      ".\");\n    rows.filter(r=>r.class===g&&!cvIsIntercept(r)).forEach(r=>{\n      const sp=prep.specs.find(s=>s.name===r.variable),sig=r.p<.05;\n      const lead=sp?.kind===\"continuous\"?cvSubject(label(r.variable))+\" 1\ub2e8\uc704 \uc99d\uac00\ud560 \ub54c\":cvSubject(label(r.variable))+\" \"+r.level+\"\uc778 \uc9d1\ub2e8\uc740 \"+r.baseline+\"\uc778 \uc9d1\ub2e8\uc5d0 \ube44\ud574\";\n      const conclusion=sig?(r.B>0?\"\uc0c1\ub300\uc801 \uc624\uc988\uac00 \uc720\uc758\ud558\uac8c \ub192\uc558\uc74c\uc744\":r.B<0?\"\uc0c1\ub300\uc801 \uc624\uc988\uac00 \uc720\uc758\ud558\uac8c \ub0ae\uc558\uc74c\uc744\":\"\uc720\uc758\ud55c \ucc28\uc774\uac00 \ub098\ud0c0\ub0ac\uc74c\uc744\"):\n        \"\uc0c1\ub300\uc801 \uc624\uc988\uc758 \ucc28\uc774\uac00 \ud1b5\uacc4\uc801\uc73c\ub85c \uc720\uc758\ud558\uc9c0 \uc54a\uc558\uc74c\uc744\";\n      para(lead+ (multiple?\" (\ub2e4\ub978 \uc120\ud0dd \uacf5\ubcc0\ub7c9 \ud1b5\uc81c \uc2dc) \":\" \")+ref+\" \ub300\ube44 \"+names[",
      "g]+\"\uc5d0 \uc18c\uc18d\ub420 \uc0c1\ub300\uc801 \uc624\uc988\uac00 \"+cvApaN(r.OR,2,true)+\"\ubc30\ub85c \ub098\ud0c0\ub0ac\ub2e4 (\",em(\"B\"),\" = \"+cvApaN(r.B)+\", \",em(\"SE\"),\" = \"+cvApaN(r.SE)+\", \",em(\"z\"),\" = \"+cvApaN(r.z)+\", \",em(\"p\"),(r.p<.001?\" \"+cvApaP(r.p):\" = \"+cvApaP(r.p))+\", OR = \"+cvApaN(r.OR,2,true)+\", 95% CI \"+cvApaCI(r)+\"). \uc774\ub294 \"+conclusion+\" \uc758\ubbf8\ud55c\ub2e4.\");\n    });\n  });\n  heading(3,\"\ud45c 1\");\n  para(em(\"\ud504\ub85c\ud30c\uc77c \uc18c\uc18d\uc5d0 \ub300\ud55c \uacf5\ubcc0\ub7c9\uc758 \ud68c\uadc0\uacc4\uc218\uc640 \uc624\uc988\ube44\"));\n  table([\"\ube44\uad50 \ud504\ub85c\ud30c\uc77c\",\"\uacf5\ubcc0\ub7c9\",\"\ubc94\uc8fc\",\"\uae30\uc900\ubc94\uc8fc\",\"B\",\"SE\",\"z\",\"p\",\"OR\",\"95% CI\"],\n    rows.map(r=>[names[r.class]+\" / \"+names[r.ref],r.variable,r.level,",
      "r.baseline,cvApaN(r.B),cvApaN(r.SE),cvApaN(r.z),cvApaP(r.p),cvApaN(r.OR,2,true),cvApaCI(r)]));\n  para(em(\"\uc8fc.\"),\" \ubc94\uc8fc\ud615\uc758 OR\ub294 \uae30\uc900\ubc94\uc8fc \ub300\ube44 \ube44\uad50\ubc94\uc8fc, \uc5f0\uc18d\ud615\uc758 OR\ub294 1\ub2e8\uc704 \uc99d\uac00\uc5d0 \ub300\ud55c \uac83\uc774\ub2e4. \uc808\ud3b8\uc740 \ubc94\uc8fc\ud615\uc774 \uae30\uc900\ubc94\uc8fc\uc774\uace0 \uc5f0\uc18d\ud615\uc774 0\uc77c \ub54c\uc758 \ud504\ub85c\ud30c\uc77c \uac04 \ub85c\uadf8 \uc624\uc988\uc774\ub2e4. OR\ub294 \ud655\ub960\ube44 \ub610\ub294 \ud655\ub960 \ucc28\uc774\uac00 \uc544\ub2c8\uba70, \uad00\ucc30\ub41c \uc5f0\uad00\uc131\uc744 \uc778\uacfc\ud6a8\uacfc\ub85c \ud574\uc11d\ud560 \uc218 \uc5c6\ub2e4. \uc720\uc758\uc131 \ud310\ub2e8\uc5d0\ub294 \ubc18\uc62c\ub9bc \uc804 p\uac12\uacfc \uc591\uce21 \uc720\uc758\uc218\uc900 .05\ub97c \uc0ac\uc6a9\ud558\uc600\ub2e4. \ubcc0\uc218 \uc804\uccb4\uc5d0 \ub300\ud55c \ucd1d\uad04 \uac80\uc815 \ubc0f \ubaa8\ud615 \uc804\uccb4\uc758 \uc6b0\ub3c4\ube44 \uac80\uc815\uc740 \uc218\ud589\ud558\uc9c0 \uc54a\uc558\uc73c\uba70, \ub2e4\uc911\ube44\uad50 \ubcf4\uc815\uc744 \uc801\uc6a9\ud558\uc9c0 \uc54a\uc558\ub2e4. \"+(ml3?\"\ubd84\ub958\uc624\ucc28\ub294 \uace0\uc815\ub41c H\ub97c \ud1b5\ud574 \ubcf4\uc815\ud558\uc600\uc73c\uba70, \ud45c\uc900\uc624\ucc28\ub294 1\ub2e8\uacc4 \ucd94\uc815 \ubd88\ud655\uc2e4\uc131\uc744 \ud3ec\ud568\ud558\uc9c0 \uc54a\ub294\ub2e4.\":\"\ucd5c\ub300 \uc0ac\ud6c4\ud655\ub960 \ubd84\ub958\uc5d0 \ub530\ub978 \ubd84\ub958\uc624\ucc28\ub294 \ubcf4\uc815\ud558\uc9c0 \uc54a\uc558\ub2e4.\"));\n  if(prep.sparse)para(strong(\"\ud574\uc11d \uc8fc\uc758:\"),\" \uad00\uce21 \ubc94\uc8fc\u00d7\ucd5c",
      "\ube48\ubd84\ub958 \ud504\ub85c\ud30c\uc77c \ube48\ub3c4\uac00 5 \ubbf8\ub9cc\uc778 \uc140\uc774 \uc788\uc5b4 \uacc4\uc218\uc640 \uc2e0\ub8b0\uad6c\uac04\uc758 \ucd94\uc815\uc774 \ubd88\uc548\uc815\ud560 \uc218 \uc788\ub2e4.\");\n  heading(3,\"\ud504\ub85c\ud30c\uc77c \uc18c\uc18d \uc608\uce21\ud655\ub960\uc758 \ud574\uc11d\");\n  para(\"\uc608\uce21\ud655\ub960\uc740 \uac01 \uc870\uac74\uc5d0\uc11c \"+(ml3?\"\ubd84\ub958\uc624\ucc28\ub97c \ubcf4\uc815\ud55c \uc7a0\uc7ac\ud504\ub85c\ud30c\uc77c\":\"\ucd5c\ube48\ubd84\ub958 \ud504\ub85c\ud30c\uc77c\")+\" \uac01\uac01\uc5d0 \uc18c\uc18d\ub420 \ubaa8\ud615 \uc608\uce21\ud655\ub960\uc774\uba70, \ud55c \uc870\uac74\uc758 \ubaa8\ub4e0 \ud504\ub85c\ud30c\uc77c \ud655\ub960 \ud569\uc740 \ubc18\uc62c\ub9bc \uc804 100%\uc774\ub2e4. \uc704 OR\ub294 \uae30\uc900 \ud504\ub85c\ud30c\uc77c \ub300\ube44 \uc0c1\ub300\uc801 \uc624\uc988\uc758 \ube44\uc728\uc774\uace0, \uc544\ub798 \uac12\uc740 \uac01 \ud504\ub85c\ud30c\uc77c \uc790\uccb4\uc758 \uc18c\uc18d \uc608\uce21\ud655\ub960\uc774\ub2e4.\");\n  para(\"\ubc18\uc62c\ub9bc \uc804 \ud68c\uadc0\uacc4\uc218\uc640 \ubd84\uc11d \ud45c\ubcf8\uc744 \uc0ac\uc6a9\ud558\uc600\ub2e4. \uad00\uc2ec \uacf5\ubcc0\ub7c9\uc758 \uac12\uc744 \ubaa8\ub4e0 \ubd84\uc11d \uc0ac\ub840\uc5d0 \ub3d9\uc77c\ud558\uac8c \uc801\uc6a9\ud55c \ud6c4 \uc0ac\ub840\ubcc4 \ud655\ub960\uc744 \ud3c9\uade0\ud558\uc600\ub2e4. \"+(multiple?\"\ub2e4\ub978 \uacf5\ubcc0\ub7c9\uc740 \uac01 \uc0ac\ub840\uc758 \uad00\uce21\uac12\uc744 \uc720\uc9c0\ud558\uc5ec \uad00\uce21\ubd84\ud3ec\uc5d0 \ub300\ud574 \ud3c9\uade0\ud654\ud558\uc600\ub2e4.\":\"\ub2e4\ub978 \uacf5\ubcc0\ub7c9\uc740 \ud1b5\uc81c\ud558\uc9c0 \uc54a\uc558\ub2e4.\")+\" \ud655\ub960 \ucc28\uc774\ub294 \ube44\uad50 \uc870\uac74\uc5d0\uc11c \uae30\uc900 \uc870\uac74\uc744 \ube80 \ud37c\uc13c\ud2b8\ud3ec\uc778\ud2b8(%p)\uc774\ub2e4.\");\n  prep.specs.forEach((spec,j)=>{\n    ",
      "const pred=result.predictions?.[j]??cvPredict(prep,fit,j),grid=pred.grid;\n    heading(4,label(spec.name));\n    const baseline=spec.kind===\"categorical\"?grid.findIndex(v=>String(v)===String(spec.reference)):0;\n    if(baseline<0||grid.length<2){para(\"\ube44\uad50\ud560 \uc218 \uc788\ub294 \uc870\uac74\uc774 \ubd80\uc871\ud558\ub2e4.\");return;}\n    if(spec.kind===\"continuous\")para(\"\uc5f0\uc18d\ud615 \uacf5\ubcc0\ub7c9\uc740 \uad00\uce21 \ucd5c\uc19f\uac12\ubd80\ud130 \ucd5c\ub313\uac12\uae4c\uc9c0\uc758 11\uac1c \uc870\uac74\uc744 \ud3c9\uac00\ud558\uc600\uc73c\uba70, \uc544\ub798 \ube44\uad50\ub294 \ucd5c\uc19f\uac12\uacfc \ucd5c\ub313\uac12 \uac04 \ucc28\uc774\uc774\ub2e4. 1\ub2e8\uc704 \uc99d\uac00\uc5d0 \ub530\ub978 \ud655\ub960 \ucc28\uc774\ub85c \ud574\uc11d\ud558\uc9c0 \uc54a\ub294\ub2e4.\");\n    const compare=spec.kind===\"categorical\"?grid.map((_,i)=>i).filter(i=>i!==baseline):",
      "[grid.length-1];\n    compare.forEach(i=>{\n      const lo=grid[baseline],hi=grid[i],start=String(lo),end=String(hi);\n      para(strong(start+\" \u2192 \"+end));\n      table([\"\ud504\ub85c\ud30c\uc77c\",start+(spec.kind===\"categorical\"?\" (\uae30\uc900\ubc94\uc8fc)\":\" (\uad00\uce21 \ucd5c\uc19f\uac12)\"),end+(spec.kind===\"categorical\"?\" (\ube44\uad50\ubc94\uc8fc)\":\" (\uad00\uce21 \ucd5c\ub313\uac12)\"),\"\ud655\ub960 \ucc28\uc774 (%p)\"],\n        names.map((n,g)=>[n,cvPct(pred.matrix[g][baseline]),cvPct(pred.matrix[g][i]),cvDiff(pred.matrix[g][i]-pred.matrix[g][baseline])]));\n      names.forEach((n,g)=>{\n        const a=pred.matrix[g][ba",
      "seline],b=pred.matrix[g][i],d=b-a;\n        para(n+\" \uc18c\uc18d \uc608\uce21\ud655\ub960\uc740 \"+cvPct(a)+\"\uc5d0\uc11c \"+cvPct(b)+\"\ub85c \"+(Math.abs(d)<.00005?\"\ud45c\uc2dc \uc815\ubc00\ub3c4\uc5d0\uc11c \ucc28\uc774\uac00 \uac70\uc758 \uc5c6\uc5c8\ub2e4.\":cvApaN(Math.abs(d)*100)+\"%p \"+(d>0?\"\ub192\uac8c\":\"\ub0ae\uac8c\")+\" \ub098\ud0c0\ub0ac\ub2e4.\"));\n      });\n    });\n  });\n  para(\"\uc774 \ucc28\uc774\ub294 \ubaa8\ud615\uc774 \uc608\uce21\ud55c \uc5f0\uad00\uc131\uc744 \uc124\uba85\ud558\uba70 \uc778\uacfc\ud6a8\uacfc\ub97c \ub73b\ud558\uc9c0 \uc54a\ub294\ub2e4. \uc608\uce21\ud655\ub960 \ubc0f \ud655\ub960 \ucc28\uc774\uc758 \uc2e0\ub8b0\uad6c\uac04\uacfc \uc720\uc758\uc131 \uac80\uc815\uc740 \uc0b0\ucd9c\ud558\uc9c0 \uc54a\uc558\uc73c\ubbc0\ub85c, \uc704 \ud68c\uadc0\uacc4\uc218\uc758 p\uac12\ub9cc\uc73c\ub85c \ud655\ub960 \ucc28\uc774\uac00 \ud1b5\uacc4\uc801\uc73c\ub85c \uc720\uc758\ud558\ub2e4\uace0 \ud574\uc11d\ud558\uc9c0 \uc54a\ub294\ub2e4.\");\n  const mdSafe=v=>mdCell(v).replace(/([*_\\x60\\[\\]#])/g,\"\\\\$1\");\n  const htmlPart=p=>p.style?\"<\"+p.style+\">\"+xesc(p.text)+\"</\"+p.style+\">\":xesc(p.text)",
      ";\n  const mdPart=p=>p.style===\"em\"?\"*\"+mdSafe(p.text)+\"*\":p.style===\"strong\"?\"**\"+mdSafe(p.text)+\"**\":mdSafe(p.text);\n  const html=blocks.map(b=>b.kind===\"table\"?'<div class=\"table-scroll\">'+cvGridTable(b.table,String)+'</div>':b.kind===\"h\"?\"<h\"+b.level+\">\"+b.parts.map(htmlPart).join(\"\")+\"</h\"+b.level+\">\":\"<p>\"+b.parts.map(htmlPart).join(\"\")+\"</p>\").join(\"\");\n  const md=blocks.map(b=>b.kind===\"table\"?rowsMarkdown([b.table.columns,...b.table.rows]):(b.kind===\"h\"?\"#\".repeat(b.level)+\" \":\"\")+b.part",
      "s.map(mdPart).join(\"\")).join(\"\\n\\n\")+\"\\n\";\n  const plain=blocks.map(b=>b.kind===\"table\"?[b.table.columns,...b.table.rows].map(r=>r.join(\"\\t\")).join(\"\\n\"):b.parts.map(p=>p.text).join(\"\")).join(\"\\n\\n\");\n  return {html,md,plain,method,blocks};\n}\nlet cvActiveReport=null;\nasync function cvCopyReport(report,mode,feedback){\n  if(!report){status(feedback,\"\uba3c\uc800 \uacf5\ubcc0\ub7c9 \ubd84\uc11d\uc744 \uc2e4\ud589\ud558\uc138\uc694.\");return;}\n  let ok=false,html=null;\n  if(mode===\"word\"){\n    const container=document.createElement(\"div\");container.innerHTML=repo",
      "rt.html;\n    qsa(\"table\",container).forEach(t=>t.style.cssText=\"border-collapse:collapse;font-family:Arial,Malgun Gothic,sans-serif\");\n    qsa(\"th,td\",container).forEach(c=>c.style.cssText=\"padding:5px 7px;border-bottom:1px solid #b9c7d0;\"+(c.tagName===\"TH\"?\"border-top:2px solid #35495c;font-weight:bold\":\"\"));\n    html=container.innerHTML;\n  }\n  const plain=mode===\"md\"?report.md:report.plain;\n  try{\n    if(html&&navigator.clipboard?.write&&window.ClipboardItem){await navigator.clipboard.write([n",
      "ew ClipboardItem({\"text/html\":new Blob([html],{type:\"text/html\"}),\"text/plain\":new Blob([plain],{type:\"text/plain\"})})]);ok=true;}\n    else if(!html&&navigator.clipboard?.writeText){await navigator.clipboard.writeText(plain);ok=true;}\n  }catch(e){}\n  if(!ok)ok=fallbackCopy(html||plain,!!html);\n  if(!ok&&html)ok=fallbackCopy(plain,false);\n  status(feedback,ok?\"\ubcf4\uace0\uc11c \ubcf5\uc0ac \uc644\ub8cc\":\"\ubcf5\uc0ac \uad8c\ud55c\uc774 \ucc28\ub2e8\ub418\uc5c8\uc2b5\ub2c8\ub2e4. Markdown \ub2e4\uc6b4\ub85c\ub4dc\ub97c \uc774\uc6a9\ud558\uc138\uc694.\");\n}\n\nlet applyCovTone=null;\n// Explicit indicator/external-variable roles and R types t",
      "ravel with the data.\nfunction cvCandidates(data){\n  const excluded=new Set([...data.indicators,\"LPA_row\",\"LPA_class\",\"LPA_name\",\"LPA_probability\"]);\n  const meta=new Map(Array.isArray(data.covariate_meta)?data.covariate_meta.map(m=>[m.variable,m]):[]);\n  return data.columns.map((name,i)=>({name,i,meta:meta.get(name),values:data.rows.map(r=>r[i]).filter(v=>cvCat(v)!==null)}))\n    .filter(c=>!excluded.has(c.name)&&!/^Posterior_\\d+$|^BCH_\\d+$|^(id|index|row_id)$/i.test(c.name)&&c.meta?.eligible!==f",
      "alse)\n    .map(c=>{const levels=cvUnique(c.values.map(cvCat)),numeric=c.values.every(v=>cvNum(v)!==null);\n      return {...c,levels,numeric,defaultKind:c.meta?.type===\"categorical\"?\"categorical\":c.meta?.type===\"continuous\"&&numeric?\"continuous\":numeric&&levels.length>10?\"continuous\":\"categorical\"};\n    }).filter(c=>c.levels.length>=2);\n}\nfunction initCovariates(){\n  const root=byId(\"covariate-app\"),data=getDataset();if(!root||!data?.profiles)return;\n  const G=data.profiles.length,candidates=cvCa",
      "ndidates(data);\n  const prior=covState||{};\n  covState={method:prior.method===\"modal\"?\"modal\":\"ml3\",reference:Number.isInteger(prior.reference)&&prior.reference<G?prior.reference:0,\n    filter:prior.filter||\"categorical\",search:prior.search||\"\",selected:Object.assign(Object.create(null),prior.selected||{}),specs:Object.assign(Object.create(null),prior.specs||{}),slots:Array.isArray(prior.slots)?prior.slots:[],active:prior.active??-1,\n    layout:prior.layout===\"2\"?\"2\":\"1\",scale:prior.scale===\"raw",
      "\"?\"raw\":\"std\",focal:prior.focal||\"\",forest:prior.forest||\"all\",bw:prior.bw??!!data.bw,figs:prior.figs||{},reportLabels:Object.assign(Object.create(null),prior.reportLabels||{})};\n  candidates.forEach(c=>{if(!Object.hasOwn(covState.reportLabels,c.name))covState.reportLabels[c.name]=String(c.meta?.report_label||c.name);});\n  const keys=[\"profile\",\"size\",\"prediction\",\"forest\"],titles={profile:\"\u2460 \ud504\ub85c\ud30c\uc77c \ud2b9\uc131\",size:\"\u2461 \ud45c\ubcf8 \ud06c\uae30\",prediction:\"\u2462 \uc18c\uc18d \uc608\uce21\ud655\ub960\",forest:\"\u2463 Odds Ratio \u00b7 Forest Plot\"};\n  const def=k=>({wi",
      "dth:26,height:k===\"forest\"?12:15,dpi:300});\n  keys.forEach(k=>covState.figs[k]={...def(k),...(covState.figs[k]||{})});\n  root.innerHTML='<div class=\"note\"><strong>LPA \uc9c0\ud45c ('+data.indicators.length+'\uac1c)</strong>: '+data.indicators.map(xesc).join(\", \")+'<br><strong>\uacf5\ubcc0\ub7c9 \ud6c4\ubcf4 ('+candidates.length+'\uac1c)</strong> \u00b7 \ubc94\uc8fc\ud615 '+candidates.filter(c=>c.defaultKind===\"categorical\").length+'\uac1c \u00b7 \uc5f0\uc18d\ud615 '+candidates.filter(c=>c.defaultKind===\"continuous\").length+'\uac1c</div><p class=\"note\">LPA \ubaa8\ud615\uc740 \uace0\uc815\ud558\uace0, \ubd84\ub958\uc815\ubcf4\uc640 \uc6f9\uc5d0 \uc804\ub2ec\ub41c \uc678\ubd80\ubcc0\uc218\ub9cc \uc0ac\uc6a9\ud569\ub2c8",
      "\ub2e4. LPA \uc9c0\ud45c\uc640 BCH\u00b7\uc0ac\ud6c4\ud655\ub960 \uc5f4\uc740 \uc81c\uc678\ud569\ub2c8\ub2e4. lpa_var \uc9c0\uc815 \uc2dc df\uc758 \ub098\uba38\uc9c0 \uc5f4\uacfc aux_data\uac00 \uc790\ub3d9 \uc218\uc9d1\ub429\ub2c8\ub2e4. R\uc758 factor\u00b7\ubb38\uc790\ud615\u00b7\ub17c\ub9ac\ud615\uc740 \ubc94\uc8fc\ud615\uc73c\ub85c \uc81c\uc548\ub418\uba70, \uc218\uce58\ud615\uc758 \ubd84\uc11d \uc720\ud615\uc740 \ubcc0\uacbd\ud560 \uc218 \uc788\uc2b5\ub2c8\ub2e4.</p>'+\n    '<div class=\"cv-controls\"><label>\ubd84\uc11d \ubc29\ubc95 <select id=\"cv-method\"><option value=\"ml3\">ML 3-step (\ubd84\ub958\uc624\ucc28 \ubcf4\uc815)</option><option value=\"modal\">\ucd5c\ube48\ubd84\ub958 \ub2e4\ud56d \ub85c\uc9c0\uc2a4\ud2f1 (Stat Studio \ubc29\uc2dd)</option></select></label><label>\uae30\uc900 \ud504\ub85c\ud30c\uc77c <select id=\"cv-reference\"></select></label><button id=\"cv-run-individual\" type=\"button\">\uc120\ud0dd \ubcc0\uc218\ubcc4 \uac1c\ubcc4 \ubd84\uc11d</button><button id=\"cv-run-joint\" class=\"primary\" type=\"bu",
      "tton\">\uc120\ud0dd \uacf5\ubcc0\ub7c9 \ud568\uaed8 \ubd84\uc11d</button></div>'+\n    '<div class=\"cv-controls\"><label>\ubcc0\uc218 \uc720\ud615 <select id=\"cv-filter\"><option value=\"categorical\">\ubc94\uc8fc\ud615 (\uae30\ubcf8)</option><option value=\"continuous\">\uc5f0\uc18d\ud615</option><option value=\"all\">\uc804\uccb4\ubcf4\uae30</option></select></label><input id=\"cv-search\" type=\"search\" placeholder=\"\uacf5\ubcc0\ub7c9 \uac80\uc0c9\"><span id=\"cv-count\"></span></div>'+\n    '<div class=\"table-scroll cv-variables\"><table><thead><tr><th>\uc120\ud0dd</th><th>\uacf5\ubcc0\ub7c9</th><th>\ubd84\uc11d \uc720\ud615</th><th>\uace0\uc720\uac12 \uc218</th><th>\uae30\uc900\ubc94\uc8fc</th></tr></thead><tbody id=\"cv-variables\"></tbody",
      "></table></div>'+\n    '<div class=\"cv-controls\" id=\"cv-slots\"></div><p id=\"cv-status\" role=\"status\" class=\"note\"></p><div class=\"cv-controls\"><button type=\"button\" id=\"cv-csv\">\ud68c\uadc0\uacb0\uacfc CSV \uc800\uc7a5</button><button type=\"button\" data-copy=\"rich\" data-copy-target=\"cv-result\">\ud45c \ubcf5\uc0ac (Word)</button><button type=\"button\" data-copy=\"tsv\" data-copy-target=\"cv-result\">\ud45c \ubcf5\uc0ac (Excel)</button><button type=\"button\" data-copy=\"md\" data-copy-target=\"cv-result\">Markdown \ubcf5\uc0ac</button><span class=\"status\"></span></div><div cla",
      "ss=\"table-scroll\" id=\"cv-result\"></div><p id=\"cv-interpret\" class=\"note\"></p>'+\n    '<div id=\"cv-figures\" hidden><div class=\"cv-controls\"><label>\ubc30\uce58 <select id=\"cv-layout\"><option value=\"1\">1\uc5f4 (\uc0c1\ud558)</option><option value=\"2\">2\uc5f4 (\uc88c\uc6b0)</option></select></label><label>\ud504\ub85c\ud30c\uc77c \uc810\uc218 <select id=\"cv-scale\"><option value=\"std\">\ud45c\uc900\ud654</option><option value=\"raw\">\ube44\ud45c\uc900\ud654</option></select></label><label>\uc608\uce21\ud655\ub960 <select id=\"cv-focal\"></select></label><label>Forest Plot <select id=\"cv-forest\"></select></label><label><input i",
      "d=\"cv-bw\" type=\"checkbox\"> \ud751\ubc31</label></div><div id=\"cv-grid\">'+keys.map(k=>'<article class=\"cv-chart\" id=\"cv-chart-'+k+'\"><h3>'+titles[k]+'</h3><div class=\"cv-controls\"><label>\ub108\ube44(cm) <input type=\"number\" data-cv-fig=\"width\" min=\"8\" max=\"120\" step=\".1\"></label><label>\ub192\uc774(cm) <input type=\"number\" data-cv-fig=\"height\" min=\"6\" max=\"120\" step=\".1\"></label><label>DPI <input type=\"number\" data-cv-fig=\"dpi\" min=\"72\" max=\"600\"></label><button type=\"button\" class=\"cv-svg\">SVG \uc800\uc7a5</button><button type=\"butto",
      "n\" class=\"cv-png\">PNG \uc800\uc7a5</button></div><div class=\"st-plot\"></div><div class=\"st-exportstatus\" role=\"status\"></div><div class=\"cv-figure-data\"><h4>\ub370\uc774\ud130\ud45c</h4><p class=\"note cv-figure-note\"></p><div class=\"cv-controls\"><button type=\"button\" class=\"cv-data-csv\">\ub370\uc774\ud130 CSV \uc800\uc7a5</button><button type=\"button\" data-copy=\"rich\" data-copy-target=\"cv-data-'+k+'\">\ud45c \ubcf5\uc0ac (Word)</button><button type=\"button\" data-copy=\"tsv\" data-copy-target=\"cv-data-'+k+'\">\ud45c \ubcf5\uc0ac (Excel)</button><button type=\"button\" data-copy=\"md\" da",
      "ta-copy-target=\"cv-data-'+k+'\">Markdown \ubcf5\uc0ac</button><span class=\"status\" role=\"status\"></span></div><div class=\"table-scroll\" id=\"cv-data-'+k+'\"></div></div></article>').join(\"\")+'</div></div>'+\n    '<div id=\"cv-apa\" class=\"cv-apa\" hidden><h2>\uacf5\ubcc0\ub7c9 \ubd84\uc11d \u00b7 APA \ud615\uc2dd \uc77c\ubc18 \ubcf4\uace0\uc11c (AI \uc5c6\uc774 \uc790\ub3d9 \uc791\uc131)</h2><p class=\"note\">\ud604\uc7ac \ubd84\uc11d \uc2ac\ub86f\uc758 \uc218\uce58 \uacb0\uacfc\uc5d0\uc11c \uaddc\uce59 \uae30\ubc18\uc73c\ub85c \uc0dd\uc131\ud55c \ubcf4\uace0\uc11c\uc785\ub2c8\ub2e4.</p><details class=\"cv-report-settings\"><summary>\ubcf4\uace0\uc11c \ubcc0\uc218\uba85 \ud3b8\uc9d1</summary><div id=\"cv-report-labels\" class=\"cv-controls\"></div></details><div class=\"cv-controls\"><button",
      " type=\"button\" id=\"cv-report-copy\" class=\"primary\">\uc804\uccb4 \ubcf4\uace0\uc11c \ubcf5\uc0ac (Word)</button><button type=\"button\" id=\"cv-report-copy-md\">Markdown \ubcf5\uc0ac</button><button type=\"button\" id=\"cv-report-md\">\ubcf4\uace0\uc11c MD \ub2e4\uc6b4\ub85c\ub4dc</button><button type=\"button\" id=\"cv-report-html\">\ubcf4\uace0\uc11c HTML \ub2e4\uc6b4\ub85c\ub4dc</button><span id=\"cv-report-status\" class=\"status\" role=\"status\"></span></div><div id=\"cv-apa-content\" class=\"cv-apa-content\"></div></div>';\n  const $=id=>byId(id),sel=(id,options,val)=>{const el=$(id);el.replaceChildren(...options.map(([x,t])",
      "=>{const o=document.createElement(\"option\");o.value=x;o.textContent=t;return o;}));el.value=String(val);};\n  let result=null;const figures={};cvActiveReport=null;\n  function clearApa(){$(\"cv-apa\").hidden=true;$(\"cv-apa-content\").replaceChildren();cvActiveReport=null;}\n  function renderReportLabels(){\n    const div=$(\"cv-report-labels\");div.replaceChildren();\n    if(!result)return;\n    result.prep.specs.forEach(spec=>{\n      const label=document.createElement(\"label\"),input=document.createElement",
      "(\"input\");input.type=\"text\";input.value=covState.reportLabels[spec.name]||spec.name;input.maxLength=120;\n      label.append(document.createTextNode(spec.name+\" \"),input);div.append(label);\n      input.onchange=()=>{covState.reportLabels[spec.name]=input.value.trim()||spec.name;renderReport();scheduleReportSave();};\n    });\n  }\n  function renderReport(){\n    if(!result){clearApa();return;}\n    cvActiveReport=cvMakeReport(data,result,covState.reportLabels);$(\"cv-apa-content\").innerHTML=cvActiveRep",
      "ort.html;$(\"cv-apa\").hidden=false;\n  }\n  $(\"cv-report-copy\").onclick=()=>cvCopyReport(cvActiveReport,\"word\",$(\"cv-report-status\"));\n  $(\"cv-report-copy-md\").onclick=()=>cvCopyReport(cvActiveReport,\"md\",$(\"cv-report-status\"));\n  $(\"cv-report-md\").onclick=()=>{if(cvActiveReport)download(document.body.dataset.filename+\"_cov_APA.md\",cvActiveReport.md,\"text/markdown\");};\n  $(\"cv-report-html\").onclick=()=>{if(cvActiveReport)download(document.body.dataset.filename+\"_cov_APA.html\",'<!doctype html><html ",
      "lang=\"ko\"><head><meta charset=\"UTF-8\"><title>\uacf5\ubcc0\ub7c9 \ubd84\uc11d \uacb0\uacfc</title><style>body{font-family:Malgun Gothic,Arial,sans-serif;max-width:1100px;margin:30px auto;padding:16px;line-height:1.75;color:#17283b}table{border-collapse:collapse;width:100%;font-size:14px}th,td{padding:7px 10px;text-align:left;border-bottom:1px solid #ccc}th{border-top:2px solid #345}.table-scroll{overflow:auto}h2,h3,h4{margin-top:24px}</style></head><body>'+cvActiveReport.html+'</body></html>',\"text/html\");};\n  function refOptions(",
      "){sel(\"cv-reference\",Array.from({length:G},(_,i)=>[i,displayProfileName(i)]),covState.reference);}\n  refOptions();$(\"cv-method\").value=covState.method;$(\"cv-filter\").value=covState.filter;$(\"cv-search\").value=covState.search;\n  function ensure(c){return covState.specs[c.name]||(covState.specs[c.name]={kind:c.defaultKind,reference:c.levels[0]||\"\"});}\n  function variables(){\n    const search=$(\"cv-search\").value.toLowerCase(),tb=$(\"cv-variables\");tb.replaceChildren();\n    const list=candidates.fil",
      "ter(c=>(covState.filter===\"all\"||ensure(c).kind===covState.filter)&&c.name.toLowerCase().includes(search));\n    $(\"cv-count\").textContent=list.length+\" / \"+candidates.length+\" \ubcc0\uc218 \u00b7 \uc120\ud0dd \"+candidates.filter(c=>covState.selected[c.name]).length;\n    for(const c of list){\n      const spec=ensure(c),tr=document.createElement(\"tr\"),tds=Array.from({length:5},()=>document.createElement(\"td\")),chk=document.createElement(\"input\");chk.type=\"checkbox\";chk.checked=!!covState.selected[c.name];\n      chk.onchan",
      "ge=()=>{covState.selected[c.name]=chk.checked;variables();scheduleReportSave();};tds[0].append(chk);tds[1].textContent=c.name;\n      if(c.meta)tds[1].title=\"R \uc720\ud615: \"+c.meta.r_class+\" \u00b7 \ucd9c\ucc98: \"+c.meta.source+\" \u00b7 \uacb0\uce21: \"+c.meta.n_missing;\n      const kind=document.createElement(\"select\");for(const [v,t] of [[\"categorical\",\"\ubc94\uc8fc\ud615\"],[\"continuous\",\"\uc5f0\uc18d\ud615\"]]){if(v===\"continuous\"&&!c.numeric)continue;const o=document.createElement(\"option\");o.value=v;o.textContent=t;kind.append(o);}kind.value=spec.kind;\n      k",
      "ind.onchange=()=>{spec.kind=kind.value;variables();scheduleReportSave();};tds[2].append(kind);tds[3].textContent=c.levels.length;\n      if(spec.kind===\"categorical\"){const ref=document.createElement(\"select\");c.levels.slice(0,300).forEach(v=>{const o=document.createElement(\"option\");o.value=v;o.textContent=v;ref.append(o);});ref.value=spec.reference;ref.onchange=()=>{spec.reference=ref.value;scheduleReportSave();};tds[4].append(ref);}else tds[4].textContent=\"\u2014\";\n      tr.append(...tds);tb.append",
      "(tr);\n    }\n  }\n  const currentSpecs=()=>candidates.filter(c=>covState.selected[c.name]).map(c=>({name:c.name,...ensure(c)}));\n  function runSlot(slot,silent=false){\n    try{\n      const prep=cvPrepare(data,slot.specs,slot.reference),fit=cvFit(prep,data.H,slot.method),rows=cvCoefficients(prep,fit);\n      result={prep,fit,rows,slot,predictions:prep.specs.map((_,j)=>cvPredict(prep,fit,j)),samples:{raw:cvSample(data,prep,false),std:cvSample(data,prep,true)}};$(\"cv-result\").innerHTML=cvTable(rows);r",
      "enderReportLabels();\n      $(\"cv-status\").textContent=\"\ubd84\uc11d \uc644\ub8cc \u00b7 \"+prep.n+\"\uba85 (LPA \uc9c0\ud45c \uc81c\uc678 \"+prep.excludedLpa+\"\uba85 \u00b7 \ubd84\ub958\uc815\ubcf4 \uc81c\uc678 \"+prep.excludedClass+\"\uba85 \u00b7 \uacf5\ubcc0\ub7c9 \uacb0\uce21/\uc720\ud6a8\ud558\uc9c0 \uc54a\uc740 \uac12 \uc81c\uc678 \"+prep.excludedCovariates+\"\uba85) \u00b7 \"+fit.iterations+\"\ud68c \ubc18\ubcf5 \u00b7 logLik \"+fit.ll.toFixed(3)+(prep.sparse?\" \u00b7 \ud76c\uc18c \ubc94\uc8fc\u00d7\ud504\ub85c\ud30c\uc77c \uc140(<5) \uc8fc\uc758\":\"\");\n      $(\"cv-interpret\").textContent=(slot.method===\"ml3\"?\"ML 3-step: H \uace0\uc815 \uc870\uac74\ubd80 \ucd5c\ub300\uc6b0\ub3c4. 1\ub2e8\uacc4 \ubaa8\ud615 \ubc0f H \ucd94\uc815\uc758 \ubd88\ud655\uc2e4\uc131\uc740 SE\uc5d0 \ud3ec\ud568\ub418\uc9c0 \uc54a\uc2b5\ub2c8\ub2e4. \ub2e8\uc77c \ucd08\uae30\uac12\uc758 \uc218\uce58 \ucd5c\uc801\ud654 \uacb0\uacfc\uc774\ubbc0\ub85c \ubcc4\ub3c4 \ud1b5\uacc4 \ud504\ub85c\uadf8\ub7a8\uc5d0\uc11c \uad50\ucc28\uac80\uc99d\ud558\uc2ed\uc2dc\uc624. \":\"\ucd5c\ube48\ubd84\ub958 \ub2e4\ud56d \ub85c\uc9c0\uc2a4\ud2f1: \ubd84\ub958\uc624\ucc28\ub97c \ubcf4\uc815\ud558\uc9c0 \uc54a\uc2b5\ub2c8\ub2e4. \")+\n       ",
      " \"\uae30\uc900 \ud504\ub85c\ud30c\uc77c \ub300\ube44 OR, \uc591\uce21 Wald p \ubc0f 95% CI\uc785\ub2c8\ub2e4. \uac1c\ubcc4 \ubd84\uc11d\uc740 \ub2e4\ub978 \uacf5\ubcc0\ub7c9\uc744 \ud1b5\uc81c\ud558\uc9c0 \uc54a\uc73c\uba70 \ud568\uaed8 \ubd84\uc11d\uc740 \uc120\ud0dd \uacf5\ubcc0\ub7c9\uc744 \ub3d9\uc2dc\uc5d0 \ud22c\uc785\ud569\ub2c8\ub2e4. \uc608\uce21\ud655\ub960\uc740 \ub2e4\ub978 \uacf5\ubcc0\ub7c9\uc758 \uad00\uce21\ubd84\ud3ec\ub85c \ud3c9\uade0\ud654\ud55c \uc5f0\uad00\uc131\uc774\uba70 \uc778\uacfc\ud6a8\uacfc\uac00 \uc544\ub2d9\ub2c8\ub2e4.\";\n      const opts=prep.specs.map(s=>[s.name,s.name]);if(!opts.some(x=>x[0]===covState.focal))covState.focal=opts[0][0];if(covState.forest!==\"all\"&&!opts.some(x=>x[0]===covState.forest))covState.forest=\"all\";\n      sel(\"cv-focal\",opts,covState.focal);sel(\"cv-forest\",[[\"all\",\"\uc804\uccb4 \uacf5\ubcc0\ub7c9\"],...opts],covState.forest);$(\"cv-figures\").hidden=false;$(\"cv-csv\").disabled=false;",
      "drawAll();\n    }catch(e){result=null;clearApa();$(\"cv-result\").replaceChildren();$(\"cv-figures\").hidden=true;$(\"cv-csv\").disabled=true;$(\"cv-status\").textContent=\"\ubd84\uc11d \ubd88\uac00: \"+e.message;$(\"cv-interpret\").textContent=\"\";}\n    if(!silent)scheduleReportSave();\n  }\n  function slots(){\n    const div=$(\"cv-slots\");div.replaceChildren();covState.slots.forEach((slot,i)=>{\n      const b=document.createElement(\"button\");b.type=\"button\";b.textContent=(i+1)+\". \"+slot.mode+\" \u00b7 \"+slot.specs.map(s=>s.name).join(\",",
      " \")+\" \u00b7 \"+(slot.method===\"ml3\"?\"ML3\":\"\ucd5c\ube48\ubd84\ub958\");b.className=i===covState.active?\"primary\":\"\";b.onclick=()=>{covState.active=i;slots();runSlot(slot);};\n      const x=document.createElement(\"button\");x.type=\"button\";x.textContent=\"\u00d7\";x.title=\"\uc2ac\ub86f \uc0ad\uc81c\";x.onclick=()=>{covState.slots.splice(i,1);covState.active=covState.slots.length?Math.min(i,covState.slots.length-1):-1;slots();if(covState.active>=0)runSlot(covState.slots[covState.active]);else{result=null;clearApa();$(\"cv-result\").replaceChildren();$(\"c",
      "v-figures\").hidden=true;$(\"cv-status\").textContent=\"\";$(\"cv-interpret\").textContent=\"\";$(\"cv-csv\").disabled=true;}scheduleReportSave();};\n      div.append(b,x);\n    });\n  }\n  function add(mode,specs){if(!specs.length){$(\"cv-status\").textContent=\"\uacf5\ubcc0\ub7c9\uc744 \uc120\ud0dd\ud558\uc138\uc694.\";return;}\n    const slot={mode,specs,method:covState.method,reference:covState.reference},signature=JSON.stringify(slot);let i=covState.slots.findIndex(v=>JSON.stringify(v)===signature);\n    if(i<0){covState.slots.push(slot);i=covState.slots.",
      "length-1;}covState.active=i;slots();runSlot(slot);}\n  function chartLine(matrix,labels,title,yTitle,s,limits){\n    const d={variables:labels.map(String),labels:labels.map(String),profiles:data.profiles,line:matrix,defaults:{bw:covState.bw,font:\"Malgun Gothic\",lineLimits:limits,lineTypes:[\"solid\",\"dashed\",\"dotted\",\"dotdash\",\"longdash\",\"twodash\"]}};\n    const sh={labelsOn:true,labels:d.labels,profileNames:data.profiles.map((_,i)=>displayProfileName(i)),variables:labels.map(()=>true),profiles:data.",
      "profiles.map(()=>true)};\n    const render=studioChart(d,\"line\",{...studioDefaults(d,\"line\"),width:s.width,height:s.height,dpi:s.dpi,title,yTitle,bw:covState.bw,dashes:data.profiles.map((_,i)=>i%studioDashes.length)},sh,studioMeasure(\"Malgun Gothic\"));\n    return {...render,svg:render.svg.replace(/studio-line-clip-/g,limits?\"cv-prediction-clip-\":\"cv-profile-clip-\")};\n  }\n  function draw(k){\n    if(!result)return;\n    const s=covState.figs[k],opts={...s,bw:covState.bw},prep=result.prep,sample=resu",
      "lt.samples[covState.scale],names=data.profiles.map((_,i)=>displayProfileName(i));\n    const shared=stateJson(byId(\"chart-studio\")?.dataset.state,{}).shared,labels=shared?(shared.labelsOn?shared.labels:data.indicators):studioLoad()?.labels||data.indicators;\n    const i=Math.max(0,prep.specs.findIndex(t=>t.name===covState.focal)),pred=result.predictions[i],spec=prep.specs[i];\n    const forest=cvForestRows(result.rows.filter(r=>covState.forest===\"all\"||r.variable===covState.forest));\n    let r;\n   ",
      " if(k===\"profile\")r=chartLine(sample.means,labels,\"\ubd84\uc11d \ud45c\ubcf8 \u00b7 \ud504\ub85c\ud30c\uc77c\ubcc4 \uc9c0\ud45c \ud3c9\uade0\",covState.scale===\"std\"?\"\ud45c\uc900\ud654 \uc810\uc218\":\"\ube44\ud45c\uc900\ud654 \uc810\uc218\",s,null);\n    if(k===\"size\")r=cvSizeGraph(sample.freq,opts);\n    if(k===\"prediction\")r=chartLine(pred.matrix,pred.grid.map(v=>typeof v===\"number\"?Number(v.toPrecision(8)):v),spec.name+\" \u00b7 \uc18c\uc18d \uc608\uce21\ud655\ub960\",\"\uc608\uce21\ud655\ub960\",s,[0,1]);\n    if(k===\"forest\")r=cvForest(forest,opts);\n    const f=figures[k],tbl=cvFigureTable(k,sample,labels,covState.scale===\"std\",pred,spec,forest,names);\n    f.result=r;f.table=",
      "tbl;f.resize.show(r);qs(\".cv-svg\",f.el).disabled=!r?.svg;qs(\".cv-png\",f.el).disabled=!r?.svg;\n    $(\"cv-data-\"+k).innerHTML=cvGridTable(tbl,tbl.format);\n    qs(\".cv-figure-note\",f.el).textContent=tbl.note;\n    qs(\".cv-data-csv\",f.el).disabled=!tbl.rows.length;\n    const msg=qs(\".st-exportstatus\",f.el);if(!msg.querySelector(\".png-ready-link\"))msg.textContent=r?.svg?(r.W*2.54/96).toFixed(2)+\" \u00d7 \"+(r.H*2.54/96).toFixed(2)+\" cm\":r?.warning||\"\";\n  }\n  function syncFig(k){qsa(\"[data-cv-fig]\",figures[k",
      "].el).forEach(el=>el.value=covState.figs[k][el.dataset.cvFig]);}\n  function drawAll(){for(const k of keys)draw(k);$(\"cv-grid\").style.gridTemplateColumns=covState.layout===\"2\"?\"repeat(2,minmax(0,1fr))\":\"minmax(0,1fr)\";renderReport();}\n  keys.forEach(k=>{\n    const el=$(\"cv-chart-\"+k),f=figures[k]={el,result:null,table:null};\n    qs(\".cv-figure-data h4\",el).textContent=\"\uadf8\ub9bc \"+(keys.indexOf(k)+1)+\" \ub370\uc774\ud130\ud45c\";\n    qs(\".cv-data-csv\",el).onclick=()=>{if(f.table?.rows.length)download(document.body.dataset.f",
      "ilename+\"_cov_\"+k+\"_data.csv\",csvData(f.table,f.table.columns.map((_,i)=>i)),\"text/csv\");};\n    f.resize=installStudioResize(el,v=>{if(v.changeWidth)covState.figs[k].width=Math.max(8,Math.min(120,v.width));if(v.changeHeight)covState.figs[k].height=Math.max(6,Math.min(120,v.height));syncFig(k);draw(k);scheduleReportSave();});\n    qsa(\"[data-cv-fig]\",el).forEach(x=>x.onchange=()=>{const field=x.dataset.cvFig;covState.figs[k][field]=clampN(x.value,Number(x.min),Number(x.max),def(k)[field]);syncFig(",
      "k);draw(k);scheduleReportSave();});\n    qs(\".cv-svg\",el).onclick=()=>{if(f.result?.svg)studioSaveBlob(document.body.dataset.filename+\"_cov_\"+k+\".svg\",new Blob([studioSvgExport(f.result)],{type:\"image/svg+xml;charset=utf-8\"}));};\n    qs(\".cv-png\",el).onclick=()=>{if(f.result?.svg)studioExportPng(f.result,document.body.dataset.filename+\"_cov_\"+k+\".png\",qs(\".st-exportstatus\",el));};syncFig(k);\n  });\n  $(\"cv-method\").onchange=()=>{covState.method=$(\"cv-method\").value;scheduleReportSave();};\n  $(\"cv-",
      "reference\").onchange=()=>{covState.reference=Number($(\"cv-reference\").value);scheduleReportSave();};\n  $(\"cv-filter\").onchange=()=>{covState.filter=$(\"cv-filter\").value;variables();};$(\"cv-search\").oninput=()=>{covState.search=$(\"cv-search\").value;variables();scheduleReportSave();};\n  $(\"cv-run-individual\").onclick=()=>{const specs=currentSpecs();if(!specs.length)add(\"\uac1c\ubcc4\",[]);else specs.forEach(s=>add(\"\uac1c\ubcc4\",[s]));};\n  $(\"cv-run-joint\").onclick=()=>add(\"\uacf5\ub3d9\",currentSpecs());\n  $(\"cv-csv\").onclick=(",
      ")=>{if(result){const rows=result.rows.map(cvRow);download(document.body.dataset.filename+\"_covariate.csv\",csvData({columns:cvHeaders,rows},cvHeaders.map((_,i)=>i)),\"text/csv\");}};\n  for(const [id,key] of [[\"cv-layout\",\"layout\"],[\"cv-scale\",\"scale\"],[\"cv-focal\",\"focal\"],[\"cv-forest\",\"forest\"],[\"cv-bw\",\"bw\"]]){const el=$(id);if(el.type===\"checkbox\")el.checked=covState[key];else if(key!==\"focal\"&&key!==\"forest\")el.value=covState[key];el.onchange=()=>{covState[key]=el.type===\"checkbox\"?el.checked:el",
      ".value;drawAll();scheduleReportSave();};}\n  applyCovTone=gray=>{covState.bw=!!gray;$(\"cv-bw\").checked=!!gray;drawAll();};\n  profileNameListeners.push(()=>{refOptions();if(result){$(\"cv-result\").innerHTML=cvTable(result.rows);drawAll();}});\n  qsa(\"[data-copy]\",root).forEach(b=>b.addEventListener(\"click\",()=>copyTable(b)));\n  variables();slots();$(\"cv-csv\").disabled=true;\n  if(!candidates.length)$(\"cv-status\").textContent=\"\ubd84\uc11d \uac00\ub2a5\ud55c \uc678\ubd80 \uacf5\ubcc0\ub7c9 \uc5c6\uc74c: lpa(df = \uc804\uccb4\uc790\ub8cc, lpa_var = \uc120\ud0dd\uc9c0\ud45c) \ub610\ub294 aux_data \uc635\uc158\uc73c\ub85c \uc804\ub2ec\ud558\uc138\uc694.\";\n",
      "  else if(covState.active>=0&&covState.slots[covState.active])runSlot(covState.slots[covState.active],true);\n}\n\n// BCH audit: real modal classifications versus signed, classification-error\n// corrected means on the same sample scale. No refit or new standardization.\nlet bchCompareState=null,applyBchTone=null,redrawBchLabels=null;\nconst bchFinite=v=>typeof v===\"number\"&&Number.isFinite(v);\nconst bchFmt=(v,d=3)=>bchFinite(v)?v.toFixed(d):\"\u2014\";\nconst bchSigned=(v,d=2)=>!bchFinite(v)?\"\u2014\":(Math.abs(v)",
      "<.5*10**(-d)?\"0.\"+(\"0\".repeat(d)): (v>0?\"+\":\"\u2212\")+Math.abs(v).toFixed(d));\nconst bchName=(i,names)=>\"P\"+(i+1)+(names[i]&&names[i]!==\"-\"&&names[i]!==\"profile_\"+(i+1)?\" \u00b7 \"+names[i]:\"\");\nfunction bchCompareMetrics(p,names,labels){\n  const N=p.n, G=p.freq.length, all=(a)=>a.length>0&&a.every(bchFinite);\n  const names2=names.map((_,i)=>bchName(i,names));\n  const before=p.freq.map(n=>100*n/N),after=p.weights.map(n=>bchFinite(n)?100*n/N:null);\n  const delta=after.map((v,i)=>bchFinite(v)?v-before[i]:nul",
      "l);\n  const share={columns:[\"\uad6c\ubd84\",...names2],rows:[[\"\uc2e4\uc81c \ubd84\ub958 \ube48\ub3c4\",...p.freq],[\"BCH \uac00\uc911\uce58 \ud569\",...p.weights],[\"\ubcf4\uc815 \uc804 \ube44\uc728(%)\",...before],[\"\ubcf4\uc815 \ud6c4 \uac00\uc911 \ube44\uc728(%)\",...after],[\"\ube44\uc728 \ucc28\uc774(%p)\",...delta]]};\n  const shareDisplay={...share,rows:share.rows.map((r,i)=>r.map((v,j)=>j===0?v:i===0?String(v):i===4?bchSigned(v):bchFmt(v,i===1?3:2)))};\n  const ok=all(delta), max=ok?Math.max(...delta.map(Math.abs)):null;\n  const changed=(fn)=>names2.filter((_,i)=>bchFinite(delta[i])&&fn(delta[i])).join(\", \");\n  const bad=p.weights.som",
      "e(v=>bchFinite(v)&&v<=0);\n  const increase=changed(v=>v>=.005),decrease=changed(v=>v<=-.005),unchanged=changed(v=>Math.abs(v)<.005);\n  const shareText=ok?(\"BCH \uac00\uc911\uce58\ub97c \uc801\uc6a9\ud55c \uacb0\uacfc, \"+[increase?increase+\"\uc758 \uac00\uc911 \ube44\uc728\uc740 \uc99d\uac00\ud558\uc600\ub2e4\":null,decrease?decrease+\"\uc758 \uac00\uc911 \ube44\uc728\uc740 \uac10\uc18c\ud558\uc600\ub2e4\":null,unchanged?unchanged+\"\uc758 \ube44\uc728\uc740 \uc18c\uc218\uc810 \ub458\uc9f8 \uc790\ub9ac \uae30\uc900 \ubcc0\ud654\uac00 \uc5c6\uc5c8\ub2e4\":null].filter(Boolean).join(\". \")+\".\"+\" \ucd5c\ub300 \uc808\ub300 \ube44\uc728 \ubcc0\ud654\ub294 \"+bchFmt(max,2)+\"%p (\"+changed(v=>Math.abs(Math.abs(v)-max)<1e-8)+\")\ub85c \ub098\ud0c0\ub0ac\ub2e4.\"): \"BCH \uac00\uc911\uce58\uac00 \uc0b0\ucd9c\ub418\uc9c0 \uc54a\uc544 \uc804\uccb4 \ubcf4\uc815 \uc804\ud6c4 \ube44\uc728\uc744 \ube44\uad50\ud560 \uc218 \uc5c6\ub2e4.\";\n  const range=(a)=>al",
      "l(a)?bchFmt(Math.min(...a))+\" ~ \"+bchFmt(Math.max(...a)):\"\u2014\";\n  const tops=(a)=>a.map((x,j)=>Math.abs(x-Math.max(...a))<=1e-8?j:-1).filter(j=>j>=0);\n  let valid=0,stable=0,largest=0,sign=0,nSign=0;\n  const rangeRows=[],profileRows=[];\n  for(let g=0;g<G;g++){\n    const a=p.stdBefore[g],b=p.stdAfter[g];let detail=\"\ube44\uad50 \ubd88\uac00\",meanA=null,meanB=null,largestG=null,topA=\"\",topB=\"\";\n    if(all(a)&&all(b)){\n      valid++;meanA=a.reduce((s,x)=>s+x,0)/a.length;meanB=b.reduce((s,x)=>s+x,0)/b.length;\n      const",
      " d=b.map((x,j)=>x-a[j]);largestG=Math.max(...d.map(Math.abs));largest=Math.max(largest,largestG);\n      a.forEach((x,j)=>{nSign++;if(Math.sign(x)===Math.sign(b[j]))sign++;});\n      const ta=tops(a),tb=tops(b),same=JSON.stringify(ta)===JSON.stringify(tb);if(same)stable++;\n      topA=ta.map(j=>labels[j]).join(\", \");topB=tb.map(j=>labels[j]).join(\", \");\n      let pattern=a.every(v=>v<0)&&b.every(v=>v<0)?\"\uc804 \uc9c0\ud45c 0 \ubbf8\ub9cc \uc720\uc9c0\":a.every(v=>v>0)&&b.every(v=>v>0)?\"\uc804 \uc9c0\ud45c 0 \ucd08\uacfc \uc720\uc9c0\":\"\";\n      const dm=meanB-meanA,tr",
      "end=Math.abs(dm)<.0005?\"\ud3c9\uade0 \ubcc0\ud654 \ubbf8\ubbf8\":dm>0?\"\ud3c9\uade0 \uc0c1\uc2b9\":\"\ud3c9\uade0 \ud558\ub77d\";\n      const strength=pattern&&Math.abs(dm)>=.0005?(pattern.includes(\"\ubbf8\ub9cc\")?(dm<0?\"\uc0c1\ub300\uc801 \uc800\uc810\uc218 \ud2b9\uc131 \uac15\ud654\":\"\uc0c1\ub300\uc801 \uc800\uc810\uc218 \ud2b9\uc131 \uc644\ud654\"):(dm>0?\"\uc0c1\ub300\uc801 \uace0\uc810\uc218 \ud2b9\uc131 \uac15\ud654\":\"\uc0c1\ub300\uc801 \uace0\uc810\uc218 \ud2b9\uc131 \uc644\ud654\")):\"\";\n      detail=[pattern,strength,trend+\" (\"+bchSigned(dm,3)+\")\",same?\"\ucd5c\uace0 \uc9c0\ud45c \"+topA+\" \uc720\uc9c0\":\"\ucd5c\uace0 \uc9c0\ud45c \"+topA+\" \u2192 \"+topB,\"\ucd5c\ub300 |\u0394z| \"+bchFmt(largestG)+\" (\"+d.map((v,j)=>Math.abs(Math.abs(v)-largestG)<=1e-8?labels[j]:null).filter(Boolean).join(\", \")+\")\"].filter(Boolean).join(\" \u00b7 \");\n    }\n    range",
      "Rows.push([names2[g],range(a),range(b),detail]);\n    profileRows.push([names2[g],all(a)?Math.min(...a):null,all(a)?Math.max(...a):null,all(b)?Math.min(...b):null,all(b)?Math.max(...b):null,meanA,meanB,topA,topB,largestG,detail]);\n  }\n  const ranges={columns:[\"\ud504\ub85c\ud30c\uc77c\",\"\ubcf4\uc815 \uc804 z \ubc94\uc704\",\"BCH \ubcf4\uc815 \ud6c4 z \ubc94\uc704\",\"\uc8fc\uc694 \ubcc0\ud654\"],rows:rangeRows};\n  const rangeCsv={columns:[\"\ud504\ub85c\ud30c\uc77c\",\"\ubcf4\uc815 \uc804 z \ucd5c\uc18c\",\"\ubcf4\uc815 \uc804 z \ucd5c\ub300\",\"\ubcf4\uc815 \ud6c4 z \ucd5c\uc18c\",\"\ubcf4\uc815 \ud6c4 z \ucd5c\ub300\",\"\ubcf4\uc815 \uc804 \uc804\uccb4 \uc9c0\ud45c \ud3c9\uade0\",\"\ubcf4\uc815 \ud6c4 \uc804\uccb4 \uc9c0\ud45c \ud3c9\uade0\",\"\ubcf4\uc815 \uc804 \ucd5c\uace0 \uc9c0\ud45c\",\"\ubcf4\uc815 \ud6c4 \ucd5c\uace0 \uc9c0\ud45c\",\"\ucd5c\ub300 \uc808\ub300 \ubcc0\ud654\",\"\uc8fc\uc694 \ubcc0\ud654\"],rows:profileRows};\n ",
      " const zText=valid?\"\ub3d9\uc77c\ud55c \uc804\uccb4 \ud45c\ubcf8\uc758 \ud3c9\uade0\uacfc \ud45c\uc900\ud3b8\ucc28\ub97c \uae30\uc900\uc73c\ub85c \ud45c\uc900\ud654\ud55c \uc9c0\ud45c\ub97c \ube44\uad50\ud558\uc600\ub2e4. \ube44\uad50 \uac00\ub2a5\ud55c \"+valid+\"\uac1c \ud504\ub85c\ud30c\uc77c \uc911 \"+stable+\"\uac1c\uc5d0\uc11c \ucd5c\uace0 \ud3c9\uade0 \uc9c0\ud45c\uac00 \ub3d9\uc77c\ud558\uc600\uace0, \"+nSign+\"\uac1c \uc9c0\ud45c-\ud504\ub85c\ud30c\uc77c \uc870\ud569 \uc911 \"+sign+\"\uac1c\uc5d0\uc11c z\uc758 \ubd80\ud638\uac00 \uc720\uc9c0\ub418\uc5c8\ub2e4. \ucd5c\ub300 \uc808\ub300 \ud45c\uc900\ud654 \ud3c9\uade0 \ubcc0\ud654\ub294 \"+bchFmt(largest)+\"\uc774\ub2e4.\":\"\ubcf4\uc815 \uc804\ud6c4 \ud45c\uc900\ud654 \ud3c9\uade0\uc744 \ubaa8\ub450 \uc0b0\ucd9c\ud560 \uc218 \uc5c6\uc5b4 \ud328\ud134\uc744 \ube44\uad50\ud560 \uc218 \uc5c6\ub2e4.\";\n  const note=\"BCH \uac00\uc911 \ube44\uc728\uc740 \ubd80\ud638 \uc788\ub294 \uac00\uc911\uce58 \ud569\uc744 \uc804\uccb4 N = \"+N+\"\uc73c\ub85c \ub098\ub208 \uae30\uc220\uc801 \ucd94\uc815\uce58\uc774\uba70 \uc2e4\uc81c \ubd84\ub958 \ube48\ub3c4\ub098 \uac1c\ubcc4 \uc18c\uc18d\ud655\ub960\uc774 \uc544\ub2c8\ub2e4. \"+(p.status!==\"ok\"?\"\ubcf4\uc815 \ubd88\uac00: \"+p.status+\" \":\"\")+(bad?\"0 \uc774\ud558\uc758 \uac00\uc911\uce58 \ud569\uc774 \uc788\uc5b4 \ud574\ub2f9 \ube44\uc728\uc744 \uc77c\ubc18\uc801\uc778 \ud655\ub960\ub85c \ud574\uc11d\ud560 \uc218 \uc5c6\ub2e4. \":\"\")+\"\ubcc0\ud654\ub7c9\uc740 \ubc18\uc62c\ub9bc \uc804 \uc218\uce58\ub85c \uacc4\uc0b0\ud558\uc600\ub2e4. \uc774 \ube44\uad50\ub294 \uc720\uc758\uc131 \uac80\uc815 \ub610\ub294 \ud504\ub85c\ud30c\uc77c \ub3d9\uc77c\uc131 \uac80\uc815\uc774 \uc544\ub2c8\ub2e4.\";",
      "\n  return {names:names2,before,after,delta,share,shareDisplay,ranges,rangeCsv,shareText,zText,note};\n}\nfunction bchMarker(x,y,r,i,color,after){\n  const fill=after?color:\"#ffffff\",s=' fill=\"'+fill+'\" stroke=\"'+color+'\" stroke-width=\"1.8\"/>';\n  switch(i%4){\n    case 1:return '<rect x=\"'+(x-r)+'\" y=\"'+(y-r)+'\" width=\"'+(2*r)+'\" height=\"'+(2*r)+'\"'+s;\n    case 2:return '<path d=\"M '+x+' '+(y-r*1.3)+' L '+(x+r)+' '+(y+r)+' L '+(x-r)+' '+(y+r)+' Z\"'+s;\n    case 3:return '<path d=\"M '+x+' '+(y-r*1.3)+'",
      " L '+(x+r*1.2)+' '+y+' L '+x+' '+(y+r*1.3)+' L '+(x-r*1.2)+' '+y+' Z\"'+s;\n    default:return '<circle cx=\"'+x+'\" cy=\"'+y+'\" r=\"'+r+'\"'+s;\n  }\n}\nfunction bchChart(p,m,labels,kind,s,measure){\n  const isLine=kind===\"means\",std=s.scale!==\"raw\",a=isLine?(std?p.stdBefore:p.rawBefore):[m.before],b=isLine?(std?p.stdAfter:p.rawAfter):[m.after];\n  const cats=isLine?labels:m.names,G=m.names.length,visible=s.mode===\"before\"?[0]:s.mode===\"after\"?[1]:[0,1],both=[a,b];\n  const domain=studioRange([...a,...b],nu",
      "ll,{zero:!isLine||std,ticks:6},isLine?\"line\":\"raw\");\n  const fs=Math.max(9,Math.min(30,Number(s.font)||13)),pad=24;\n  const widthLabel=Math.max(...cats.map(v=>measure(v,fs)),20);\n  const chartTitle=isLine?(std?\"BCH \uac00\uc911\uce58 \uc801\uc6a9 \uc804\ud6c4 \ud45c\uc900\ud654 \ud3c9\uade0 \ube44\uad50\":\"BCH \uac00\uc911\uce58 \uc801\uc6a9 \uc804\ud6c4 \ube44\ud45c\uc900\ud654 \ud3c9\uade0 \ube44\uad50\"):\"\ud504\ub85c\ud30c\uc77c\ubcc4 \ubd84\ub958 \ube44\uc728\uc758 \ubcc0\ud654\";\n  const steps=Math.max(65,Math.min(180,widthLabel*.65+18)),axisLeft=Math.max(78,widthLabel*.85-steps/2+24),W=Math.ceil(Math.max(cmPx(s.width),axisLeft+pad+cats.length*steps,360,measure(chartTitle,fs+3,true)+2*pad,2*(m",
      "easure(\"BCH \ubcf4\uc815 \ud6c4\",fs)+62)+2*pad,...m.names.map(v=>measure(v,fs)+2*pad+48)));\n  const legendNames=isLine?m.names:[],legendWidths=legendNames.map(v=>measure(v,fs)+48);\n  let rows=1,used=0;legendWidths.forEach(w=>{if(used+w>W-2*pad&&used){rows++;used=0;}used+=w;});\n  let top=isLine?75+rows*(fs+13):88;\n  const bottom=Math.max(78, Math.sin(35*Math.PI/180)*widthLabel+fs*2+22),H=Math.ceil(Math.max(cmPx(s.height),top+bottom+170));\n  const left=axisLeft,right=W-pad,base=H-bottom,plotW=right-left,plotH=ba",
      "se-top;\n  const Y=v=>base-(v-domain.min)/(domain.max-domain.min)*plotH;\n  const X=j=>left+plotW*(j+.5)/cats.length;\n  const color=i=>{if(!s.bw)return studioPalette[i%studioPalette.length];const v=Math.round(30+110*i/Math.max(1,G-1)).toString(16).padStart(2,\"0\");return \"#\"+v+v+v;};\n  const parts=['<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"'+W+'\" height=\"'+H+'\" viewBox=\"0 0 '+W+' '+H+'\" font-family=\"Malgun Gothic, Apple SD Gothic Neo, Noto Sans KR, Arial, sans-serif\"><rect width=\"100%\" height",
      "=\"100%\" fill=\"white\"/>'];\n  const line=(x1,y1,x2,y2,c,w=1,d=\"\")=>'<line x1=\"'+x1+'\" y1=\"'+y1+'\" x2=\"'+x2+'\" y2=\"'+y2+'\" stroke=\"'+c+'\" stroke-width=\"'+w+'\"'+(d?' stroke-dasharray=\"'+d+'\"':\"\")+'/>';\n  parts.push(studioText(W/2,27,chartTitle,fs+3,{bold:true}));\n  const legendStage=(x,y,phase)=>{\n    if(isLine)return line(x,y,x+27,y,\"#555\",2,phase===0?\"6 4\":\"\")+bchMarker(x+13,y,4,0,\"#555\",phase===1)+studioText(x+34,y+fs*.32,phase===0?\"\ubcf4\uc815 \uc804\":\"BCH \ubcf4\uc815 \ud6c4\",fs,{anchor:\"start\"});\n    return '<rect x=\"'+x+",
      "'\" y=\"'+(y-7)+'\" width=\"23\" height=\"14\" fill=\"'+(phase===0?\"white\":\"#555\")+'\" stroke=\"#555\" stroke-width=\"1.5\"'+(phase===0?' stroke-dasharray=\"4 2\"':\"\")+'/>'+studioText(x+30,y+fs*.32,phase===0?\"\ubcf4\uc815 \uc804\":\"BCH \ubcf4\uc815 \ud6c4\",fs,{anchor:\"start\"});\n  };\n  visible.forEach((phase,i)=>parts.push(legendStage(pad+i*(measure(\"BCH \ubcf4\uc815 \ud6c4\",fs)+62),52,phase)));\n  if(isLine){let x=pad,y=76;legendNames.forEach((n,i)=>{if(x+legendWidths[i]>W-pad&&x>pad){x=pad;y+=fs+13;}parts.push(line(x,y,x+24,y,color(i),2),bchMarker(x+12,y,",
      "4,i,color(i),true),studioText(x+30,y+fs*.32,n,fs,{anchor:\"start\"}));x+=legendWidths[i];});}\n  for(const v of domain.ticks){parts.push(line(left,Y(v),right,Y(v),v===0?\"#959595\":\"#e3e7e9\",v===0?1.3:1,v===0?\"5 4\":\"\"),studioText(left-9,Y(v)+fs*.32,String(v),fs,{anchor:\"end\"}));}\n  parts.push(line(left,top,left,base,\"#555\"),line(left,base,right,base,\"#555\"));\n  parts.push(studioText(18,(top+base)/2,isLine?(std?\"\ud45c\uc900\ud654 \ud3c9\uade0 (z)\":\"\ube44\ud45c\uc900\ud654 \ud3c9\uade0\"):\"\ube44\uc728 (%)\",fs,{rotate:-90}));\n  cats.forEach((v,j)=>parts.push(studio",
      "Text(X(j),base+fs+10,v,fs,{rotate:-35,anchor:\"end\"})));\n  if(isLine){\n    // Draw before and after as separate series; missing observations break lines.\n    visible.forEach(phase=>both[phase].forEach((row,g)=>{\n      const c=color(g);let prev=null;\n      row.forEach((v,j)=>{if(!bchFinite(v)){prev=null;return;}const x=X(j),y=Y(v);if(prev)parts.push(line(prev[0],prev[1],x,y,c,phase===0?2:2.5,phase===0?\"7 5\":\"\"));prev=[x,y];});\n    }));\n    visible.forEach(phase=>both[phase].forEach((row,g)=>row.fo",
      "rEach((v,j)=>{if(bchFinite(v))parts.push(bchMarker(X(j),Y(v),phase===0?5:3.5,g,color(g),phase===1));})));\n  }else{\n    const bw=Math.min(48,plotW/cats.length*.31);\n    visible.forEach(phase=>both[phase][0].forEach((v,j)=>{if(!bchFinite(v))return;const x=X(j)+(visible.length===2?(phase===0?-bw/2-2:bw/2+2):0),y=Y(v),zero=Y(0),h=Math.abs(y-zero),c=color(j);parts.push('<rect x=\"'+(x-bw/2)+'\" y=\"'+Math.min(y,zero)+'\" width=\"'+bw+'\" height=\"'+h+'\" fill=\"'+(phase===0?\"#fff\":c)+'\" stroke=\"'+c+'\" stroke-",
      "width=\"1.8\"'+(phase===0?' stroke-dasharray=\"4 2\"':\"\")+'/>');}));\n  }\n  parts.push(\"</svg>\");\n  return {svg:parts.join(\"\"),W,H,dpi:s.dpi,range:domain,warning:!both[1].flat().some(bchFinite)?\"BCH \ubcf4\uc815\uac12\uc774 \uc5c6\uc2b5\ub2c8\ub2e4.\":\"\"};\n}\nfunction bchTableTools(id){return '<div class=\"cv-controls\"><button type=\"button\" data-bch-csv=\"'+id+'\">CSV \uc800\uc7a5</button>'+[[\"rich\",\"\ud45c \ubcf5\uc0ac (Word)\"],[\"tsv\",\"\ud45c \ubcf5\uc0ac (Excel)\"],[\"md\",\"Markdown \ubcf5\uc0ac\"]].map(([v,t])=>'<button type=\"button\" data-copy=\"'+v+'\" data-copy-target=\"'+id+'\">'+t+'</button>').",
      "join(\"\")+'<span class=\"status\" role=\"status\"></span></div><div class=\"table-scroll\" id=\"'+id+'\"></div>';}\nfunction bchMarkdown(root){\n  const blocks=[];\n  for(const id of [\"bch-share\",\"bch-ranges\"]){\n    const el=byId(id),t=el&&qs(\"table\",el);if(t)blocks.push(\"### \"+(id===\"bch-share\"?\"\ud504\ub85c\ud30c\uc77c\ubcc4 \ubd84\ub958 \ube44\uc728\uc758 \ubcc0\ud654\":\"\ud504\ub85c\ud30c\uc77c\ubcc4 \ud45c\uc900\ud654 \ud3c9\uade0 \ubcc0\ud654\"),mdTable(t),text(byId(id+\"-report\")));\n  }\n  blocks.push(text(byId(\"bch-note\")));\n  qsa(\".bch-chart\",root).forEach(ch=>{const svg=qs(\".st-svg-body svg\",ch),t=qs(\".bch-graph-data t",
      "able\",ch);if(svg)blocks.push(\"### \"+text(qs(\"h3\",ch)),'<img src=\"data:image/svg+xml;base64,'+encodeStateSvg(svg.outerHTML)+'\" alt=\"BCH comparison\">');if(t)blocks.push(mdTable(t));});\n  return blocks;\n}\nfunction initBchCompare(){\n  const root=byId(\"bch-compare-app\"),data=getDataset(),p=data?.bch_compare;if(!root||!p)return;\n  const defaults=k=>({mode:\"both\",scale:\"std\",width:25,height:15,dpi:300,font:13,bw:!!data.bw});\n  bchCompareState={share:{...defaults(\"share\"),...bchCompareState?.share},mean",
      "s:{...defaults(\"means\"),...bchCompareState?.means}};\n  const keys=[\"share\",\"means\"],title={share:\"\ud504\ub85c\ud30c\uc77c\ubcc4 \ubd84\ub958 \ube44\uc728 \ube44\uad50\",means:\"BCH \uac00\uc911\uce58 \uc801\uc6a9 \uc804\ud6c4 \ud3c9\uade0 \ube44\uad50\"},tables={},figs={};\n  root.innerHTML='<h3>\ud504\ub85c\ud30c\uc77c\ubcc4 \ubd84\ub958 \ube44\uc728\uc758 \ubcc0\ud654</h3>'+bchTableTools(\"bch-share\")+'<p id=\"bch-share-report\"></p><h3>\ud504\ub85c\ud30c\uc77c\ubcc4 \ud45c\uc900\ud654 \ud3c9\uade0 \ubcc0\ud654</h3>'+bchTableTools(\"bch-ranges\")+'<p id=\"bch-ranges-report\"></p><p class=\"note\" id=\"bch-note\"></p><div class=\"cv-controls\"><button type=\"button\" id=\"bch-report-md\">\ube44\uad50 \ubcf4\uace0\uc11c MD \uc800\uc7a5</button><button type=\"button\" id=\"bch-r",
      "eport-copy\">\ube44\uad50 \ubcf4\uace0\uc11c \ubcf5\uc0ac</button><span class=\"status\"></span></div>'+\n    keys.map(k=>'<article class=\"bch-chart cv-chart\" id=\"bch-chart-'+k+'\"><h3>'+title[k]+'</h3><div class=\"cv-controls bch-mode\" role=\"group\" aria-label=\"\ube44\uad50 \ubaa8\ub4dc\">'+[[\"before\",\"\ubcf4\uc815 \uc804\"],[\"after\",\"\ubcf4\uc815 \ud6c4\"],[\"both\",\"\uc804\ud6c4 \ube44\uad50\"]].map(([v,t])=>'<button type=\"button\" data-bch-mode=\"'+v+'\">'+t+'</button>').join(\"\")+(k===\"means\"?'<label>\uc810\uc218 <select data-bch-field=\"scale\"><option value=\"std\">\ud45c\uc900\ud654</option><option value=\"raw\">\ube44\ud45c\uc900\ud654</option></select></l",
      "abel>':\"\")+'<label><input type=\"checkbox\" data-bch-field=\"bw\"> \ud751\ubc31</label></div><div class=\"cv-controls\">'+[[\"width\",\"\ub108\ube44(cm)\",8,120,0.1],[\"height\",\"\ub192\uc774(cm)\",6,120,.1],[\"dpi\",\"PNG DPI\",96,1200,1],[\"font\",\"\uae00\uc790 \ud06c\uae30(px)\",9,30,1]].map(([v,t,lo,hi,step])=>'<label>'+t+' <input type=\"number\" data-bch-field=\"'+v+'\" min=\"'+lo+'\" max=\"'+hi+'\" step=\"'+step+'\"></label>').join(\"\")+'<button type=\"button\" class=\"bch-reset\">\ucd08\uae30\ud654</button><button type=\"button\" class=\"bch-svg\">SVG \uc800\uc7a5</button><button type=\"button\" class=",
      "\"primary bch-png\">PNG \uc800\uc7a5</button></div><div class=\"st-plot\"></div><div class=\"st-exportstatus\" role=\"status\"></div><div class=\"bch-graph-data\"><h4>\uadf8\ub9bc \ub370\uc774\ud130\ud45c</h4>'+bchTableTools(\"bch-data-\"+k)+'</div></article>').join(\"\");\n  const labelsNow=()=>{const shared=stateJson(byId(\"chart-studio\")?.dataset.state,{}).shared;return data.indicators.map((v,j)=>shared?(shared.labelsOn?shared.labels[j]||v:v):(p.labels?.[j]||v));};\n  let metrics,labels;\n  const renderTable=(id,t,display=t)=>{tables[id]=t;byId(id).",
      "innerHTML=cvGridTable(display,v=>v??\"\u2014\");};\n  function report(){\n    labels=labelsNow();metrics=bchCompareMetrics(p,data.profiles.map((_,i)=>displayProfileName(i)),labels);\n    renderTable(\"bch-share\",metrics.share,metrics.shareDisplay);renderTable(\"bch-ranges\",metrics.rangeCsv,metrics.ranges);\n    byId(\"bch-share-report\").textContent=metrics.shareText;byId(\"bch-ranges-report\").textContent=metrics.zText;byId(\"bch-note\").textContent=metrics.note;\n  }\n  function sync(k){const f=figs[k],s=bchCompar",
      "eState[k];qsa(\"[data-bch-field]\",f.el).forEach(el=>{const v=s[el.dataset.bchField];if(el.type===\"checkbox\")el.checked=!!v;else el.value=v;});qsa(\"[data-bch-mode]\",f.el).forEach(el=>{const active=el.dataset.bchMode===s.mode;el.classList.toggle(\"primary\",active);el.setAttribute(\"aria-pressed\",String(active));});}\n  function draw(k){\n    const f=figs[k],s=bchCompareState[k],r=bchChart(p,metrics,labels,k,s,studioMeasure(\"Malgun Gothic\"));f.result=r;f.resize.show(r);\n    const status=qs(\".st-exportst",
      "atus\",f.el);if(!status.querySelector(\".png-ready-link\"))status.textContent=(r.W*2.54/96).toFixed(2)+\" \u00d7 \"+(r.H*2.54/96).toFixed(2)+\" cm / \"+r.dpi+\" DPI \"+r.warning;\n    const mode=s.mode,phase=(x,y)=>mode===\"before\"?[x]:mode===\"after\"?[y]:[x,y,y===null||x===null?null:y-x],cols=mode===\"before\"?[\"\ubcf4\uc815 \uc804\"]:mode===\"after\"?[\"BCH \ubcf4\uc815 \ud6c4\"]:[\"\ubcf4\uc815 \uc804\",\"BCH \ubcf4\uc815 \ud6c4\",\"\ucc28\uc774\"];\n    let t;\n    if(k===\"share\")t={columns:[\"\ud504\ub85c\ud30c\uc77c\",...cols.map(v=>v+(v===\"\ucc28\uc774\"?\" (%p)\":\" (%)\"))],rows:metrics.names.map((n,i)=>[n,...phase(metrics",
      ".before[i],metrics.after[i])])};\n    else {const a=s.scale===\"raw\"?p.rawBefore:p.stdBefore,b=s.scale===\"raw\"?p.rawAfter:p.stdAfter;t={columns:[\"\ud504\ub85c\ud30c\uc77c\",\"\uc9c0\ud45c\",...cols],rows:metrics.names.flatMap((n,i)=>labels.map((v,j)=>[n,v,...phase(a[i][j],b[i][j])]))};}\n    renderTable(\"bch-data-\"+k,t,{...t,rows:t.rows.map(row=>row.map(v=>bchFinite(v)?v.toFixed(6):v??\"\u2014\"))});\n  }\n  function redraw(){report();keys.forEach(draw);}\n  report();\n  keys.forEach(k=>{\n    const el=byId(\"bch-chart-\"+k),f=figs[k]={el,resul",
      "t:null};\n    f.resize=installStudioResize(el,v=>{const s=bchCompareState[k];if(v.changeWidth)s.width=clampN(v.width,8,120,25);if(v.changeHeight)s.height=clampN(v.height,6,120,15);sync(k);draw(k);scheduleReportSave();});\n    qsa(\"[data-bch-mode]\",el).forEach(b=>b.onclick=()=>{bchCompareState[k].mode=b.dataset.bchMode;sync(k);draw(k);scheduleReportSave();});\n    qsa(\"[data-bch-field]\",el).forEach(inp=>inp.onchange=()=>{const field=inp.dataset.bchField;bchCompareState[k][field]=inp.type===\"checkbox",
      "\"?inp.checked:inp.type===\"number\"?clampN(inp.value,Number(inp.min),Number(inp.max),defaults(k)[field]):inp.value;sync(k);draw(k);scheduleReportSave();});\n    qs(\".bch-reset\",el).onclick=()=>{bchCompareState[k]=defaults(k);sync(k);draw(k);scheduleReportSave();};\n    qs(\".bch-svg\",el).onclick=()=>studioSaveBlob(document.body.dataset.filename+\"_BCH_\"+k+\".svg\",new Blob([studioSvgExport(f.result)],{type:\"image/svg+xml;charset=utf-8\"}));\n    qs(\".bch-png\",el).onclick=()=>studioExportPng(f.result,docum",
      "ent.body.dataset.filename+\"_BCH_\"+k+\".png\",qs(\".st-exportstatus\",el));\n    sync(k);draw(k);\n  });\n  qsa(\"[data-bch-csv]\",root).forEach(el=>el.onclick=()=>{const id=el.dataset.bchCsv,t=tables[id];if(t)download(document.body.dataset.filename+\"_\"+id+\".csv\",csvData(t,t.columns.map((_,i)=>i)),\"text/csv\");});\n  qsa(\"[data-copy]\",root).forEach(el=>el.onclick=()=>copyTable(el));\n  byId(\"bch-report-md\").onclick=()=>download(document.body.dataset.filename+\"_BCH_report.md\",bchMarkdown(root).join(\"\\n\\n\"),\"t",
      "ext/markdown\");\n  byId(\"bch-report-copy\").onclick=async()=>{const content=bchMarkdown(root).filter(v=>!v.startsWith(\"<img\")).join(\"\\n\\n\");try{await navigator.clipboard.writeText(content);status(qs(\".status\",byId(\"bch-report-copy\").parentElement),\"\ubcf5\uc0ac \uc644\ub8cc\");}catch(e){status(qs(\".status\",byId(\"bch-report-copy\").parentElement),fallbackCopy(content,null)?\"\ubcf5\uc0ac \uc644\ub8cc\":\"\ubcf5\uc0ac \uc2e4\ud328 \u00b7 MD \uc800\uc7a5\uc744 \uc774\uc6a9\ud558\uc138\uc694.\");}};\n  applyBchTone=gray=>{keys.forEach(k=>{bchCompareState[k].bw=!!gray;sync(k);draw(k);});};\n  redrawBchLabels=redr",
      "aw;profileNameListeners.push(redraw);\n}\n\nasync function init(){\n  const restored=await loadReportState();\n  qsa(\"button[data-copy]\").forEach(b=>b.addEventListener(\"click\",()=>copyTable(b)));\n  qsa(\"figure\").forEach(figure=>{\n    initFigure(figure);initFigureTone(figure);\n    const orig=qs(\".png-original\",figure),resize=qs(\".png-resized\",figure),grayOrig=qs(\".png-gray-original\",figure);\n    if(grayOrig)grayOrig.addEventListener(\"click\",()=>downloadImage(figure,false,true));\n    if(orig)orig.addEv",
      "entListener(\"click\",()=>downloadImage(figure,false));\n    if(resize)resize.addEventListener(\"click\",()=>downloadImage(figure,true));\n  });\n  initProfileNames();\n  initData();\n  initChartStudio();\n  initBchCompare();\n  initCovariates();\n  if(restored?.details)qsa(\"details\").filter(d=>!d.closest(\"#covariate-app\")).forEach((el,i)=>{if(restored.details[i]!==undefined)el.open=restored.details[i];});\n  initReportAutosave();\n  byId(\"all-graphs-color\")?.addEventListener(\"click\",()=>setReportTone(false))",
      ";\n  byId(\"all-graphs-gray\")?.addEventListener(\"click\",()=>setReportTone(true));\n  byId(\"download-html\").addEventListener(\"click\",()=>download(document.body.dataset.filename+\".html\",htmlSnapshot(),\"text/html\"));\n  byId(\"download-md\").addEventListener(\"click\",()=>download(document.body.dataset.filename+\".md\",markdown(),\"text/markdown\"));\n}\nif(document.readyState===\"loading\")document.addEventListener(\"DOMContentLoaded\",init);else init();\n})();\n"
    ), collapse = "")
    # Offline buttons use Blob downloads and clipboard APIs with a fallback
    # for file:// pages. The saved HTML includes the current figure sizes.
    base_name <- tools::file_path_sans_ext(basename(file))
    report <- paste0('<!DOCTYPE html>\n<html lang="ko"><head><meta charset="UTF-8">',
                     '<meta http-equiv="Content-Type" content="text/html; charset=UTF-8">',
                     '<meta name="viewport" content="width=device-width,initial-scale=1">',
                     '<title>', esc(title), '</title><style>', css, '</style></head>',
                     '<body data-filename="', esc(base_name), '"><main><header><h1>', esc(title),
                     '</h1><p>', esc(metadata), '</p><div class="toolbar">',
                     '<div class="tone-switch" role="group" aria-label="\ubaa8\ub4e0 \uadf8\ub798\ud504 \uc0c9\uc0c1"><button id="all-graphs-color" type="button" title="R \uc804\uc1a1 \uceec\ub7ec \uc18c\uc2a4 \ubc0f \uc6f9 \ud3b8\uc9d1\ud615\uc744 \uceec\ub7ec\ub85c \uc804\ud658">\uc804\uccb4 \uadf8\ub798\ud504 \uceec\ub7ec</button><button id="all-graphs-gray" type="button">\uc804\uccb4 \uadf8\ub798\ud504 \ud751\ubc31</button></div>',
                     '<button id="download-html" class="primary" type="button">\uc804\uccb4 HTML \ub2e4\uc6b4\ub85c\ub4dc</button>',
                     '<button id="clear-report-settings" type="button">\ub85c\uceec \uc124\uc815 \ucd08\uae30\ud654</button><span id="report-storage-status" class="note" role="status">\uc124\uc815 \ud655\uc778 \uc911</span>',
                     '<button id="download-md" type="button">\uc804\uccb4 MD \ub2e4\uc6b4\ub85c\ub4dc</button>',
                     '</div></header>', paste(html_parts, collapse = "\n"),
                     '</main><script>', js, '</script></body></html>')
    write_utf8(file, report)
    write_utf8(md_file, paste(md_parts, collapse = "\n\n"))
    # Excel-safe CSV: protect formula-like text, leave all numeric weights unchanged.
    csv_data <- bch_data
    for (j in seq_along(csv_data)) {
      v <- csv_data[[j]]
      if (is.factor(v) || inherits(v,c("Date","POSIXt"))) v <- as.character(v)
      if (is.character(v)) {
        protect <- !is.na(v) & grepl("^[[:space:]]*[=+@-].",v)
        v[protect] <- paste0("'",v[protect])
      }
      csv_data[[j]] <- v
    }
    csv_text <- utils::capture.output(utils::write.table(csv_data, file="", sep=",",
                                                         row.names=FALSE, col.names=TRUE, na="", quote=TRUE, qmethod="double"))
    write_utf8(csv_file, paste(csv_text, collapse="\r\n"))
    csv_path <- normalizePath(csv_file, winslash="/", mustWork=TRUE)
    html_file <- normalizePath(file, winslash = "/", mustWork = TRUE)
    markdown_file <- normalizePath(md_file, winslash = "/", mustWork = TRUE)
    message("HTML report: ", html_file)
    message("Markdown report: ", markdown_file)
    message("BCH CSV: ", csv_path)
    if (isTRUE(open_browser)) {
      tryCatch({
        if (is.null(browser)) {
          utils::browseURL(html_file)
        } else {
          utils::browseURL(html_file, browser = browser)
        }
      }, error = function(e) {
        warning("Could not open external browser: ", conditionMessage(e),
                "\nOpen the saved report manually: ", html_file, call. = FALSE)
      })
    }
  }
  # 9. Preserve original return objects and add report paths
  list(summary_table = raw, scaled_summary_table = std, profile_frequencies = tibble::as_tibble(pf),
       combined_data = if (md) knitr::kable(combined, format = "pipe", digits = digits) else tibble::as_tibble(combined),
       mclust_object = summary(fit), raw_plot = raw_plot, scaled_plot = scaled_plot, combined_plot = combined_plot,
       profile_table = pt, fit = fit, classification = classification, posterior = posterior, posterior_mean = posterior_mean,
       plot_data = plot_data, jjstat_result = legacy, jjstat_graph = legacy$graph, html_file = html_file, markdown_file = markdown_file,
       line_plot = line_plot, estimated_means_raw = mu, profile_names = name_strip, indicator_labels = all_labels, labels_on = labels_on,
       bch = bch, bch_weights = bch$weights, bch_data = bch_data,
       bch_means_raw = bch_means_raw, bch_means_std = bch_means_std,
       profile_bch_table = profile_bch_table, profile_bch_wide_table = profile_bch_wide_table,
       bch_proportion_change = bch_proportion_change, bch_profile_change = bch_profile_change,
       bch_comparison_data = bch_comparison_data, bch_comparison_report = bch_comparison_report,
       bch_comparison_plot = bch_comparison_plot, bch_comparison_raw_plot = bch_comparison_raw_plot,
       bch_proportion_plot = bch_proportion_plot,
       cov_results = cov_results, csv_file = csv_path,
       lpa_var = selected_vars, lpa_data = x, covariate_data = covariate_data,
       covariate_info = covariate_info, categorical_vars = categorical_vars,
       continuous_vars = continuous_vars)
}
