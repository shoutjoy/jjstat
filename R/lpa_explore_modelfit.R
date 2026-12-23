#' Explore Gaussian mixture models for latent profile analysis
#'
#' By default uses conventional BIC (-mclust BIC), where smaller is better.
#' Set raw = TRUE to use original mclust BIC, where larger is better.
#' Optionally opens an interactive, self-contained HTML dashboard with
#' model-selection summary, raw BIC switching, ranking pagination, original
#' mclust output, fullscreen chart size, font, axis-number, line and point controls, and selectable multi-panel BIC
#' figures with a shared, adjustable Y-axis, plot-height controls, and PNG/SVG downloads.
#' Markdown reports embed all rendered graphs as self-contained HTML images.
#' No additional fits, Shiny, internet connection or JS dependencies are required.
#' @param df Numeric data frame or matrix without missing or infinite values.
#' @param n_profiles_range Positive integer vector of candidate profile counts.
#' @param modelNames Character vector of mclust covariance models.
#' @param chk Logical; mark the best profile count within each covariance model.
#' @param basic Logical; restrict candidates to EII, EEE, VII and EEI.
#' @param set_n_profile Deprecated alias overriding research_profile_N when supplied.
#' @param na2zero Logical; replace missing BIC values with zero for display only.
#' @param research_profile_N Positive integer specifying the research profile count.
#' @param digits Number of decimal places for displayed results (0 to 15).
#' @param output Return all results, table, summary, or ranking.
#' @param raw Logical; FALSE uses conventional BIC, TRUE uses original mclust BIC.
#' @param web Logical; generate and open a standalone interactive HTML dashboard.
#' @param verbose Logical; print model selection summary.
#' @param ... Additional arguments passed to mclust::mclustBIC().
#' @return A tibble or a list containing table, summary, ranking, best_model,
#'   research_model, bic, raw and html_file. The bic object always preserves
#'   original mclust values for reuse. Selection uses unrounded BIC values.
#' @references Scrucca, L., Fop, M., Murphy, T. B., & Raftery, A. E. (2016).
#'   mclust 5: Clustering, classification and density estimation using Gaussian
#'   finite mixture models. The R Journal, 8(1), 289-317.
#'   \doi{10.32614/RJ-2016-021}
#' @export
#' @examples
#' \dontrun{
#' x <- iris[, 1:4]
#' res <- lpa_explore_modelfit(x, 1:6, research_profile_N = 4)
#' res$table
#' res$summary
#' res$ranking
#' lpa_explore_modelfit(x, 1:5, output = "table")
#' lpa_explore_modelfit(x, 1:5, chk = TRUE, basic = TRUE)
#' lpa_explore_modelfit(x, 1:5, raw = TRUE)
#' lpa_explore_modelfit(x, 1:5, raw = FALSE, web = TRUE)
#' res <- lpa_explore_modelfit(
#'   x, 1:6, research_profile_N = 4, web = TRUE,
#'   modelNames = c("EEI", "VVI", "EEE", "VVV")
#' )
#' utils::browseURL(res$html_file)
#' # Browser switches raw without changing the R result object.
#' # Raw mclust BIC stays available for subsequent Mclust fitting:
#' print(res$bic)
#' # No need to rerun lpa_BIC_plot() to visualize these results.
#' }
lpa_explore_modelfit <- function(
    df, n_profiles_range = 1:9,
    modelNames = c("EEV", "EEI", "EEE", "EII", "VVI", "VII", "VVV"),
    chk = FALSE, basic = FALSE, set_n_profile = NULL,
    na2zero = FALSE, research_profile_N = 4, digits = 3,
    output = c("all", "table", "summary", "ranking"),
    web = FALSE, verbose = TRUE, raw = FALSE, ...) {
  output <- match.arg(output)
  # 1. Validate inputs and validate the BIC convention option.
  if (!requireNamespace("mclust", quietly = TRUE)) stop("Install mclust.")
  if (!requireNamespace("tibble", quietly = TRUE)) stop("Install tibble.")
  if (!is.data.frame(df) && !is.matrix(df)) stop("df must be a data frame or matrix.")
  x <- as.matrix(df)
  if (!is.numeric(x) || nrow(x) < 2L || ncol(x) < 2L || any(!is.finite(x)))
    stop("df must contain at least two numeric rows and columns, without NA/Inf.")
  if (any(apply(x, 2, stats::var) == 0)) stop("Constant variables are not allowed.")
  positive_integer <- function(z) is.numeric(z) && length(z) > 0L &&
    all(is.finite(z) & z >= 1 & z == floor(z))
  if (!positive_integer(n_profiles_range)) stop("Invalid profile range.")
  if (!is.null(set_n_profile)) research_profile_N <- set_n_profile
  if (!positive_integer(research_profile_N) || length(research_profile_N) != 1L)
    stop("research_profile_N must be one positive integer.")
  if (!is.numeric(digits) || length(digits) != 1L || !is.finite(digits) ||
      digits < 0 || digits > 15 || digits != floor(digits)) stop("Invalid digits.")
  for (flag in list(chk, basic, na2zero, web, verbose, raw))
    if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) stop("Invalid logical option.")
  G <- sort(unique(n_profiles_range))
  if (max(G) > nrow(x)) stop("Profile counts cannot exceed sample size.")
  models <- unique(modelNames)
  if (basic) models <- intersect(models, c("EII", "EEE", "VII", "EEI"))
  if (!length(models) || !is.character(models) || anyNA(models)) stop("Invalid modelNames.")
  if (!research_profile_N %in% G) warning("Research profile count is outside the candidate range.")
  bic <- mclust::mclustBIC(x, G = G, modelNames = models, ...)
  b <- matrix(as.numeric(bic), nrow = nrow(bic), dimnames = dimnames(bic))
  # Convert displayed BIC; retain the original mclust object unchanged.
  if (!raw) b <- -b
  direction <- if (raw) -1 else 1
  optimum <- if (raw) max else min
  b[!is.finite(b)] <- NA_real_
  if (all(is.na(b))) stop("No estimable model.")
  # 2. Rank estimable models using full precision, retaining ties.
  r <- as.data.frame(as.table(b), stringsAsFactors = FALSE)
  names(r) <- c("n_profiles", "Model", "BIC")
  r$n_profiles <- as.integer(as.character(r$n_profiles))
  r <- r[!is.na(r$BIC), , drop = FALSE]
  r <- r[order(direction * r$BIC, r$n_profiles, r$Model), , drop = FALSE]
  r$delta_BIC <- direction * (r$BIC - optimum(r$BIC))
  r$rank <- rank(direction * r$BIC, ties.method = "min")
  best <- r[r$rank == 1, , drop = FALSE]
  research <- r[r$n_profiles == research_profile_N, , drop = FALSE]
  if (nrow(research)) {
    research <- research[research$BIC == optimum(research$BIC), , drop = FALSE]
  } else {
    warning("No estimable model for research_profile_N.")
  }
  # 3. Build the wide comparison table and independent selection markers.
  tab <- data.frame(n_profiles = as.integer(rownames(b)), b, check.names = FALSE)
  tab$row_best <- apply(b, 1, function(v) if (all(is.na(v))) NA_real_ else optimum(v, na.rm = TRUE))
  tab$row_model <- vapply(seq_len(nrow(b)), function(i) {
    if (is.na(tab$row_best[i])) return(".")
    paste(colnames(b)[which(b[i, ] == tab$row_best[i])], collapse = ", ")
  }, character(1))
  tab$delta_BIC <- direction * (tab$row_best - optimum(r$BIC))
  mark <- function(s) {
    list(value = vapply(tab$n_profiles, function(g) {
      v <- s$BIC[s$n_profiles == g]; if (length(v)) v[1] else NA_real_
    }, numeric(1)), model = vapply(tab$n_profiles, function(g) {
      v <- s$Model[s$n_profiles == g]; if (length(v)) paste(v, collapse = ", ") else "."
    }, character(1)))
  }
  a <- mark(best); z <- mark(research)
  tab$final <- a$value; tab$sig <- a$model
  tab$res_final <- z$value; tab$res_sig <- z$model
  if (chk) for (m in colnames(b)) {
    v <- b[, m]; tab[[paste0(m, "_chk")]] <- if (all(is.na(v))) rep(".", length(v)) else
      ifelse(!is.na(v) & v == optimum(v, na.rm = TRUE), "*", ".")
  }
  if (na2zero) for (m in colnames(b)) tab[[m]][is.na(tab[[m]])] <- 0
  summary <- rbind(cbind(Selection = rep("Global_best", nrow(best)), best),
                   cbind(Selection = rep("Research_best", nrow(research)), research))
  display <- function(d) {
    for (nm in names(d)) if (is.numeric(d[[nm]])) d[[nm]] <- round(d[[nm]], digits)
    tibble::as_tibble(d)
  }
  result <- list(table = display(tab), summary = display(summary), ranking = display(r),
                 best_model = tibble::as_tibble(best), research_model = tibble::as_tibble(research),
                 bic = bic, raw = raw, html_file = NULL)
  if (verbose) print(result$summary)
  # 4. Generate an offline report without Shiny or a web server.
  if (web) {
    result$html_file <- .lpa_modelfit_html(
      result, research_profile_N, digits, na2zero, chk, nrow(x), ncol(x)
    )
    if (interactive()) utils::browseURL(result$html_file)
    if (verbose) message("HTML report: ", result$html_file)
  }
  if (output == "all") return(result)
  ans <- result[[output]]
  if (web) attr(ans, "html_file") <- result$html_file
  ans
}


# Internal helper: generate a self-contained dashboard from the existing BIC object.
# Browser mode changes the displayed sign only; no model estimation is repeated.
.lpa_modelfit_html <- function(result, research_N, digits, na2zero, chk, n, p) {
  # 1. Preserve the unrounded original mclust matrix.
  a <- result$bic
  b <- matrix(as.numeric(a), nrow = nrow(a), dimnames = dimnames(a))
  b[!is.finite(b)] <- NA_real_
  # Covariance model identifiers in mclust are ASCII letters.
  if (any(!grepl("^[A-Za-z0-9]+$", colnames(b)))) {
    stop("Unexpected covariance model identifier.")
  }
  # 2. Build the embedded data payload with base R, independent of jsonlite.
  number <- function(v) {
    ifelse(is.finite(v),
           trimws(formatC(v, digits = 17, format = "g", decimal.mark = ".")),
           "null")
  }
  array <- function(x) paste0("[", paste(x, collapse = ","), "]")
  bool <- function(x) if (x) "true" else "false"
  models <- array(paste0('"', colnames(b), '"'))
  gs <- array(number(as.numeric(rownames(b))))
  values <- array(vapply(seq_len(nrow(b)), function(i) {
    array(number(b[i, ]))
  }, character(1)))
  payload <- paste0(
    '{"G":', gs, ',"models":', models, ',"b":', values,
    ',"research":', number(research_N), ',"raw":', bool(result$raw),
    ',"digits":', number(digits), ',"na2zero":', bool(na2zero),
    ',"chk":', bool(chk), ',"n":', number(n), ',"p":', number(p),
    ',"limit":10}'
  )
  # 3. Include the exact original mclust console output as escaped text.
  esc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  raw_print <- esc(paste(utils::capture.output(print(a)), collapse = "\n"))
  # 4. Include CSS, JavaScript charts, copy controls and offline downloads.
  template <- paste(c(
    "<!doctype html>",
    "<html lang=\"ko\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width,initial-scale=1\"><title>LPA · 모형 적합도 분석</title>",
    "<style>",
    ":root{--bg:#f4f6f9;--card:#fff;--text:#14243a;--muted:#536578;--border:#dbe3eb;--blue:#245fca;--green:#00875e;--orange:#b45b11}*{box-sizing:border-box}",
    "body{margin:0;background:var(--bg);color:var(--text);font:15px/1.55 system-ui,\"Malgun Gothic\",sans-serif}",
    "main{max-width:1380px;margin:auto;padding:24px 28px 50px}header{display:flex;justify-content:space-between;align-items:flex-start;gap:20px;flex-wrap:wrap;margin-bottom:20px}h1{font-size:28px;margin:0 0 3px;letter-spacing:-.7px}h2{font-size:19px;margin:0 0 7px}h3{font-size:15px;margin:0 0 4px}p{margin:5px 0}.muted{color:var(--muted);font-size:13px}.toolbar,.actions,.line{display:flex;gap:8px;align-items:center;flex-wrap:wrap}.space{justify-content:space-between}.card{background:var(--card);border:1px solid var(--border);border-radius:12px;padding:20px;margin:14px 0;box-shadow:0 2px 5px #162b4010}.grid{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:12px}.two{display:grid;grid-template-columns:1fr 1fr;gap:14px}.metric{border:1px solid var(--border);border-top:4px solid #8f9dad;border-radius:9px;padding:15px;min-width:0}.metric.global{border-top-color:var(--green)}.metric.research{border-top-color:var(--blue)}.big{font-size:24px;font-weight:750;letter-spacing:-.5px;overflow-wrap:anywhere}.value{font-variant-numeric:tabular-nums;font-size:19px;font-weight:650}button,select{font:inherit;border:1px solid #bfcddb;background:white;color:var(--text);padding:7px 12px;border-radius:6px;cursor:pointer}button:hover{background:#e9f0fc}button:focus-visible,select:focus-visible,summary:focus-visible{outline:3px solid #80aaff;outline-offset:2px}button.primary,button[aria-pressed=true]{color:white;background:var(--blue);border-color:var(--blue)}button:disabled{opacity:.45;cursor:default}.status{min-height:24px;color:var(--green);font-size:13px}.tip{background:#edf4ff;border-left:4px solid var(--blue);padding:10px 14px;margin-top:12px}.scroll{overflow:auto;margin-top:10px}table{border-collapse:collapse;width:100%;font-size:13px;font-variant-numeric:tabular-nums}th,td{border-bottom:1px solid var(--border);padding:8px 12px;text-align:right;white-space:nowrap}th{background:#eaf0f6;color:#263e57;font-weight:650}td:first-child,th:first-child{text-align:left}tr.global td{background:#e7f7ef}tr.research td{background:#eef4ff}tr.global.research td{background:#e1f3f4}td.best{font-weight:750;color:#007653!important;outline:1px solid #98d2bb;outline-offset:-1px}td.chosen{font-weight:750;color:var(--blue)!important;outline:1px solid #aec7f5;outline-offset:-1px}tr:hover td{filter:brightness(.98)}.legend{display:flex;gap:12px;flex-wrap:wrap;padding:6px 0}.swatch{width:10px;height:10px;border-radius:3px;display:inline-block;margin-right:5px}.smallgrid{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:12px;margin-top:12px}.mini{border:1px solid var(--border);border-radius:9px;padding:10px;min-width:0}.chart{min-width:0}.chart>svg{display:block;width:100%;height:auto}.chart caption{font-size:12px}.savegraph{font-size:12px;padding:4px 8px}.mono{font:13px/1.5 ui-monospace,Consolas,monospace;overflow:auto;background:#f5f7fa;padding:14px;border-radius:6px;white-space:pre}.jump{display:flex;gap:14px;flex-wrap:wrap;margin:10px 0}.jump a{font-size:13px;color:var(--blue);text-decoration:none}.jump a:hover{text-decoration:underline}.rankfooter{margin-top:10px}.dot{display:inline-block;width:10px;height:10px;border-radius:50%;margin-right:5px}.scroll td[data-heat]{background:var(--heat)}.legend label{font-weight:500}.pill{display:inline-block;font-size:12px;padding:4px 8px;border-radius:20px;background:#eef3fb;color:#375779}details summary{cursor:pointer;font-weight:650}#rawprint{max-height:400px}.note{font-size:12px;color:var(--muted)}footer{color:var(--muted);font-size:12px}a{color:var(--blue)}@media(max-width:920px){.grid{grid-template-columns:1fr 1fr}.smallgrid{grid-template-columns:1fr 1fr}.two{grid-template-columns:1fr}}@media(max-width:580px){main{padding:14px}.grid,.smallgrid{grid-template-columns:1fr}.card{padding:14px}.big{font-size:21px}}@media print{body{background:white}main{max-width:none;padding:0}button,select,.jump,.status{display:none!important}.card{box-shadow:none;break-inside:avoid;overflow:visible}.scroll{overflow:visible}th,td{padding:3px;font-size:9px}}",
    "/* Shared editor and selected matrix. */",
    ".editgraph{font-size:12px;padding:4px 8px;border-color:#9db9e7;color:#245fca;font-weight:600}",
    ".chart>svg{width:100%;height:auto;display:block}.chart#matrixchart>svg{max-width:1050px;margin:0 auto}",
    ".mini .select-model{display:flex;gap:7px;align-items:center;cursor:pointer;color:#536578;font-size:12px;padding:4px 0}",
    ".select-model input,.lock-check input{accent-color:#245fca;width:16px;height:16px}",
    ".order-badge{background:#245fca;color:white;font-weight:650;border-radius:50%;width:20px;height:20px;display:inline-grid;place-items:center;font-size:11px}",
    ".order-badge[hidden]{display:none}.matrix-panel{background:#f7f9fc;border:1px solid #dbe3eb;border-radius:9px;padding:14px;margin:14px 0}.matrix-panel h3{margin-bottom:3px}.matrix-controls{display:flex;gap:10px;flex-wrap:wrap;align-items:center;margin:10px 0}",
    ".matrix-controls label{display:flex;align-items:center;gap:5px}.empty-merge{padding:26px 12px;text-align:center;color:#536578;border:1px dashed #c7d4e2;border-radius:8px;background:white}",
    ".graph-editor{width:min(1200px,95vw);max-height:94vh;border:1px solid #dbe3eb;border-radius:12px;padding:0;background:#fff;color:var(--text);box-shadow:0 18px 60px #14243a40;overflow:auto}.graph-editor::backdrop{background:#14243a66}.graph-editor .editor-head,.graph-editor .editor-footer{display:flex;justify-content:space-between;align-items:center;gap:10px;flex-wrap:wrap;padding:15px 20px}.editor-head{border-bottom:1px solid var(--border)}.editor-footer{border-top:1px solid var(--border)}.editor-footer>div:first-child{flex:1;min-width:220px}.editor-controls{padding:14px 20px;display:flex;flex-wrap:wrap;align-items:end;gap:14px;background:#f7f9fc}.editor-controls label{font-size:12px;display:flex;flex-direction:column;gap:3px;font-weight:600;color:var(--muted)}.editor-controls input[type=number]{width:100px;font:inherit;border:1px solid #bfcddb;color:var(--text);background:#fff;padding:7px 9px;border-radius:6px}.editor-controls .lock-check{flex-direction:row;align-items:center;align-self:center;gap:4px}.font-control label{display:block}.font-control input[type=range]{accent-color:var(--blue);width:110px}.font-control button{padding:3px 10px}.editor-stage{background:#edf1f6;overflow:auto;min-height:180px;max-height:48vh;padding:22px;position:relative;border-bottom:1px solid var(--border)}.editor-frame{position:relative;border:1px solid #7194cb;background:white;box-shadow:0 2px 9px #14243a18;box-sizing:content-box;user-select:none}.editor-frame #editorImage{width:100%;height:100%;overflow:hidden;pointer-events:none}.editor-frame #editorImage>svg{display:block;width:100%;height:100%}.handle{position:absolute;background:#fff;border:1px solid #245fca;width:12px;height:12px;box-shadow:0 1px 3px #14243a33;touch-action:none;z-index:2}.handle.north{top:-7px;left:calc(50% - 6px);cursor:ns-resize}.handle.south{bottom:-7px;left:calc(50% - 6px);cursor:ns-resize}.handle.west{left:-7px;top:calc(50% - 6px);cursor:ew-resize}.handle.east{right:-7px;top:calc(50% - 6px);cursor:ew-resize}.handle.southeast{right:-8px;bottom:-8px;width:15px;height:15px;cursor:nwse-resize;background:#245fca;border:2px solid white;outline:1px solid #245fca}",
    "@media(max-width:580px){.editor-stage{max-height:38vh}.editor-controls{gap:8px;padding:10px}.graph-editor .editor-head,.graph-editor .editor-footer{padding:10px}.matrix-controls{gap:6px}.font-control input[type=range]{width:90px}}",
    "@media print{.editgraph,.select-model,.matrix-controls,.graph-editor{display:none!important}}",
    "",
    "/* Full-viewport chart editor. Browser chrome remains outside the document. */",
    ".graph-editor{position:fixed;inset:0;margin:0;width:100vw;height:100vh;height:100dvh;max-width:none;max-height:none;border:0;border-radius:0;padding:0;box-shadow:none;overflow:hidden}",
    ".graph-editor[open]{display:flex;flex-direction:column}",
    ".graph-editor .editor-head,.graph-editor .editor-footer{flex:0 0 auto;padding:10px 18px}",
    ".graph-editor .editor-controls{flex:0 0 auto;padding:10px 18px;gap:12px;max-height:35vh;overflow:auto;align-items:center}",
    ".graph-editor .editor-stage{display:flex;flex-direction:column;flex:1 1 0;min-height:0;max-height:none;padding:22px;overflow:auto;overscroll-behavior:contain}",
    ".graph-editor .editor-frame{flex:none;margin:auto}",
    ".graph-editor .style-control{min-width:144px;display:flex;flex-direction:column;gap:4px}",
    ".graph-editor .style-control label{display:flex;flex-direction:row;justify-content:space-between;gap:8px}",
    ".graph-editor .style-control .actions{flex-wrap:nowrap;gap:5px}",
    ".graph-editor .style-control input[type=range]{width:94px;accent-color:var(--blue)}",
    ".graph-editor .style-control button{padding:3px 8px}",
    ".graph-editor .edit-tools{display:flex;gap:6px;flex-wrap:wrap;align-items:center}",
    ".graph-editor .edit-tools button{font-size:12px;padding:6px 10px}",
    ".graph-editor .axis-controls{display:flex;align-items:end;flex-wrap:wrap;gap:8px;padding:8px 10px;border:1px solid #dbe3eb;border-radius:7px;background:white;flex:1 1 480px}",
    ".graph-editor .axis-controls[hidden],.graph-editor .plot-control[hidden]{display:none!important}",
    ".graph-editor .axis-controls input[type=number]{width:104px;padding:5px 7px}",
    ".graph-editor .axis-controls button{font-size:12px;padding:5px 9px}",
    ".graph-editor .axis-note{flex:1 1 100%;font-size:12px;color:#536578;margin:0}",
    ".graph-editor .editor-footer p{margin:2px 0}.graph-editor .editor-footer>div:first-child{min-width:200px}",
    "@media(max-width:580px){.graph-editor .editor-head,.graph-editor .editor-footer{padding:8px 10px}.graph-editor .editor-controls{padding:8px 10px;gap:8px}.graph-editor .style-control{min-width:130px}.graph-editor .style-control input[type=range]{width:80px}}",
    "</style></head>",
    "<body><main>",
    "<header><div><div class=\"muted\">jjstat · Latent Profile Analysis</div><h1>잠재프로파일 모형 적합도 분석</h1><p class=\"muted\" id=\"meta\"></p></div><div class=\"actions\"><button onclick=\"copyReport()\">전체 텍스트 복사</button><button id=\"mdPNGButton\" onclick=\"saveMDPNG()\">MD 저장 (PNG 그림)</button><button onclick=\"saveMD()\">MD (SVG 그림)</button><button class=\"primary\" onclick=\"saveHTML()\">HTML 저장</button></div></header>",
    "<nav class=\"jump\"><a href=\"#overview\">모형 선정</a><a href=\"#charts\">BIC 그래프</a><a href=\"#individual\">모형별 그래프</a><a href=\"#comparison\">BIC 비교표</a><a href=\"#ranking\">모형 순위</a><a href=\"#original\">원본 BIC</a></nav>",
    "<section class=\"card\" id=\"overview\"><div class=\"line space\"><div><h2>최적 모형 선정</h2><p id=\"note\" class=\"muted\"></p></div><div class=\"toolbar\" role=\"group\" aria-label=\"BIC 산출 방식\"><button id=\"rawfalse\" onclick=\"setRaw(false)\">raw = FALSE</button><button id=\"rawtrue\" onclick=\"setRaw(true)\">raw = TRUE</button></div></div><div id=\"metrics\" class=\"grid\"></div><div class=\"tip\" id=\"interpret\"></div><div class=\"line space\" style=\"margin-top:15px\"><h3>Model selection summary</h3><button onclick=\"copyTable('summary')\">표 복사</button></div><div class=\"scroll\" id=\"summary\"></div></section>",
    "<section class=\"card\" id=\"charts\"><div class=\"line space\"><div><h2>공분산 모형별 BIC 변화</h2><p class=\"muted\">동일 축에서 비교 · 최적 프로파일 수와 BIC는 그래프와 아래 범례에 표시</p></div><div class=\"actions\"><button class=\"editgraph\" onclick=\"openEditor('allchart')\">크기·글자 조절</button><button class=\"savegraph\" onclick=\"saveGraph('allchart','png')\">PNG</button><button class=\"savegraph\" onclick=\"saveGraph('allchart','svg')\">SVG</button></div></div><div id=\"allchart\" class=\"chart\"></div></section>",
    "<div class=\"two\"><section class=\"card\"><div class=\"line space\"><h2>프로파일 수별 최적 BIC</h2><div class=\"actions\"><button class=\"editgraph\" onclick=\"openEditor('rowchart')\">크기·글자 조절</button><button class=\"savegraph\" onclick=\"saveGraph('rowchart','png')\">PNG</button><button class=\"savegraph\" onclick=\"saveGraph('rowchart','svg')\">SVG</button></div></div><p class=\"muted\">각 프로파일 수에서 가장 적합한 공분산 모형</p><div class=\"chart\" id=\"rowchart\"></div></section><section class=\"card\"><div class=\"line space\"><h2>연구자 지정 모형 비교</h2><div class=\"actions\"><button class=\"editgraph\" onclick=\"openEditor('researchchart')\">크기·글자 조절</button><button class=\"savegraph\" onclick=\"saveGraph('researchchart','png')\">PNG</button><button class=\"savegraph\" onclick=\"saveGraph('researchchart','svg')\">SVG</button></div></div><p class=\"muted\" id=\"researchcaption\"></p><div class=\"chart\" id=\"researchchart\"></div></section></div>",
    "<section class=\"card\" id=\"individual\"><h2>공분산 구조별 BIC 그래프</h2><p class=\"muted\">각 모형의 BIC 변화 및 최적 프로파일 수 · 개별 그래프의 세로축 범위는 서로 다를 수 있음</p><div class=\"matrix-panel\"><div class=\"line space\"><div><h3>선택 그래프 병합</h3><p class=\"muted\">카드의 체크박스를 선택하세요. 선택 순으로 배치하며 기본 2×2, 초과 선택 시 행을 자동 추가합니다. 병합 그래프는 선택된 모형 전체의 공통 Y축 범위와 눈금 간격을 사용합니다.</p></div><div class=\"actions\"><button onclick=\"selectModels(true)\">전체 선택</button><button onclick=\"selectModels(false)\">선택 해제</button></div></div><div class=\"matrix-controls\"><label>행 <select id=\"matrixrows\" onchange=\"setMatrix('rows',this.value)\"><option value=\"1\">1</option><option value=\"2\" selected>2</option><option value=\"3\">3</option><option value=\"4\">4</option><option value=\"5\">5</option><option value=\"6\">6</option><option value=\"7\">7</option><option value=\"8\">8</option><option value=\"9\">9</option><option value=\"10\">10</option><option value=\"11\">11</option><option value=\"12\">12</option><option value=\"13\">13</option><option value=\"14\">14</option><option value=\"15\">15</option><option value=\"16\">16</option><option value=\"17\">17</option><option value=\"18\">18</option><option value=\"19\">19</option><option value=\"20\">20</option></select></label><label>열 <select id=\"matrixcols\" onchange=\"setMatrix('cols',this.value)\"><option value=\"1\">1</option><option value=\"2\" selected>2</option><option value=\"3\">3</option><option value=\"4\">4</option><option value=\"5\">5</option><option value=\"6\">6</option></select></label><button id=\"matrixedit\" class=\"editgraph\" onclick=\"openEditor('matrixchart')\">병합 이미지 크기·글자 조절</button><button id=\"matrixpng\" class=\"primary\" onclick=\"saveGraph('matrixchart','png')\">병합 PNG</button><button id=\"matrixsvg\" onclick=\"saveGraph('matrixchart','svg')\">병합 SVG</button></div><p id=\"matrixinfo\" class=\"muted\"></p><div class=\"chart\" id=\"matrixchart\"></div></div><div class=\"smallgrid\" id=\"smallcharts\"></div><div class=\"line space\" style=\"margin-top:16px\"><h3>모형별 최적 프로파일</h3><button onclick=\"copyTable('modelbest')\">표 복사</button></div><div class=\"scroll\" id=\"modelbest\"></div></section>",
    "<section class=\"card\" id=\"comparison\"><div class=\"line space\"><div><h2>BIC comparison</h2><p class=\"muted\">sig 및 res_sig는 BIC 최적모형 표시이며 통계적 유의성 검정이 아님</p></div><button onclick=\"copyTable('wide')\">표 복사</button></div><div class=\"scroll\" id=\"wide\"></div></section>",
    "<section class=\"card\" id=\"ranking\"><div class=\"line space\"><div><h2>Model ranking</h2><p class=\"muted\">추정 가능한 전체 후보모형의 BIC 순위</p></div><div class=\"toolbar\"><label for=\"limit\">표시 행</label><select id=\"limit\" onchange=\"setLimit(this.value)\"><option>5</option><option selected>10</option><option>20</option><option>50</option><option>100</option><option value=\"all\">전체</option></select><button onclick=\"copyTable('rank')\">현재 표 복사</button><button onclick=\"copyTable('rank',true)\">전체 순위 복사</button></div></div><div class=\"scroll\" id=\"rank\"></div><div class=\"line space rankfooter\"><span id=\"rankcount\" class=\"muted\"></span><div class=\"actions\"><button id=\"prev\" onclick=\"changePage(-1)\">이전</button><button id=\"next\" onclick=\"changePage(1)\">다음</button></div></div><div class=\"line space\" style=\"margin-top:20px\"><h3>상위 10개 후보의 ΔBIC</h3><div class=\"actions\"><button class=\"editgraph\" onclick=\"openEditor('rankchart')\">크기·글자 조절</button><button class=\"savegraph\" onclick=\"saveGraph('rankchart','png')\">PNG</button><button class=\"savegraph\" onclick=\"saveGraph('rankchart','svg')\">SVG</button></div></div><div id=\"rankchart\" class=\"chart\"></div></section>",
    "<section class=\"card\" id=\"original\"><div class=\"line space\"><div><h2>원본 mclust BIC · $bic</h2><p class=\"muted\">아래 원본 행렬은 raw 전환과 관계없이 mclust의 부호 및 최댓값 기준을 보존한다.</p></div><button onclick=\"copyTable('rawmatrix')\">원본 행렬 복사</button></div><div class=\"scroll\" id=\"rawmatrix\"></div><div class=\"line space\" style=\"margin-top:16px\"><h3>Top 3 models based on the BIC criterion</h3><button onclick=\"copyTable('top3')\">Top 3 복사</button></div><div class=\"scroll\" id=\"top3\"></div><details style=\"margin-top:14px\"><summary>R 콘솔 원본 출력 보기</summary><button onclick=\"copy(document.getElementById('rawprint').textContent)\">콘솔 텍스트 복사</button><pre class=\"mono\" id=\"rawprint\">__RAW_PRINT__</pre></details></section>",
    "<footer><p> BIC는 적합도와 모형 복잡도를 함께 평가한다. 최종 프로파일 수는 분류 품질, 집단 크기, 이론적 타당성과 함께 판단한다.</p><p>Scrucca, L., Fop, M., Murphy, T. B., &amp; Raftery, A. E. (2016). mclust 5. <i>The R Journal, 8</i>(1), 289–317. DOI: 10.32614/RJ-2016-021.</p></footer>",
    "<div class=\"status\" id=\"status\" role=\"status\" aria-live=\"polite\" style=\"position:fixed;right:18px;bottom:12px;background:white;padding:6px 12px;border-radius:5px;box-shadow:0 2px 10px #0002\" hidden></div>",
    "</main>",
    "<dialog id=\"graphEditor\" class=\"graph-editor\" onclose=\"onEditorClosed()\">",
    " <div class=\"editor-head\"><div><h2 id=\"editorTitle\">그래프 이미지 편집</h2><p class=\"muted\">전체 화면 편집 · 이미지 크기, 실제 그리기 영역의 높이, Y축 범위, 글자, 선, 점을 각각 조절합니다.</p></div><button type=\"button\" class=\"editor-close\" onclick=\"closeEditor()\" aria-label=\"편집 닫기\">닫기 ×</button></div>",
    " <div class=\"editor-controls\">",
    "   <label>가로 (px)<input id=\"editWidth\" type=\"number\" min=\"200\" max=\"8000\" step=\"1\" onchange=\"editorDimension('w',this.value)\"></label>",
    "   <label>세로 (px)<input id=\"editHeight\" type=\"number\" min=\"150\" max=\"8000\" step=\"1\" onchange=\"editorDimension('h',this.value)\"></label>",
    "   <label class=\"lock-check\"><input id=\"editLock\" type=\"checkbox\" onchange=\"setEditorLock(this.checked)\"> 가로·세로 비율 고정</label>",
    "",
    "   <div class=\"style-control\"><label for=\"editFont\">일반 글자 <strong id=\"fontValue\">100%</strong></label><div class=\"actions\"><button type=\"button\" onclick=\"styleStep('font',-10)\" aria-label=\"일반 글자 축소\">−</button><input id=\"editFont\" type=\"range\" min=\"70\" max=\"160\" step=\"5\" value=\"100\" oninput=\"editorStyle('font',this.value)\"><button type=\"button\" onclick=\"styleStep('font',10)\" aria-label=\"일반 글자 확대\">+</button></div></div>",
    "   <div class=\"style-control\"><label for=\"editNumeric\">축·BIC 숫자 <strong id=\"numericValue\">100%</strong></label><div class=\"actions\"><button type=\"button\" onclick=\"styleStep('numeric',-10)\" aria-label=\"축·BIC 숫자 축소\">−</button><input id=\"editNumeric\" type=\"range\" min=\"50\" max=\"200\" step=\"5\" value=\"100\" oninput=\"editorStyle('numeric',this.value)\"><button type=\"button\" onclick=\"styleStep('numeric',10)\" aria-label=\"축·BIC 숫자 확대\">+</button></div></div>",
    "   <div class=\"style-control\"><label for=\"editLine\">선·막대 두께 <strong id=\"lineValue\">100%</strong></label><div class=\"actions\"><button type=\"button\" onclick=\"styleStep('line',-10)\" aria-label=\"선·막대 두께 축소\">−</button><input id=\"editLine\" type=\"range\" min=\"50\" max=\"300\" step=\"10\" value=\"100\" oninput=\"editorStyle('line',this.value)\"><button type=\"button\" onclick=\"styleStep('line',10)\" aria-label=\"선·막대 두께 확대\">+</button></div></div>",
    "   <div class=\"style-control\"><label for=\"editPoint\">점 크기 <strong id=\"pointValue\">100%</strong></label><div class=\"actions\"><button type=\"button\" id=\"pointMinus\" onclick=\"styleStep('point',-10)\" aria-label=\"점 크기 축소\">−</button><input id=\"editPoint\" type=\"range\" min=\"50\" max=\"300\" step=\"10\" value=\"100\" oninput=\"editorStyle('point',this.value)\"><button type=\"button\" id=\"pointPlus\" onclick=\"styleStep('point',10)\" aria-label=\"점 크기 확대\">+</button></div></div>",
    "   <div class=\"style-control plot-control\" id=\"plotControl\"><label for=\"editPlotScale\">그래프 세로 길이 <strong id=\"plotScaleValue\">100%</strong></label><div class=\"actions\"><button type=\"button\" onclick=\"plotStep(-10)\" aria-label=\"그래프 세로 길이 축소\">−</button><input id=\"editPlotScale\" type=\"range\" min=\"50\" max=\"300\" step=\"10\" value=\"100\" oninput=\"editorPlotScale(this.value)\"><button type=\"button\" onclick=\"plotStep(10)\" aria-label=\"그래프 세로 길이 확대\">+</button></div></div>",
    "   <div class=\"axis-controls\" id=\"axisControls\">",
    "    <label>Y축 최솟값<input id=\"axisMin\" type=\"number\" step=\"any\" onkeydown=\"if(event.key==='Enter')editorApplyAxis()\"></label>",
    "    <label>Y축 최댓값<input id=\"axisMax\" type=\"number\" step=\"any\" onkeydown=\"if(event.key==='Enter')editorApplyAxis()\"></label>",
    "    <label>Y축 눈금 간격<input id=\"axisStep\" type=\"number\" min=\"0\" step=\"any\" onkeydown=\"if(event.key==='Enter')editorApplyAxis()\"></label>",
    "    <button type=\"button\" class=\"primary\" onclick=\"editorApplyAxis()\">Y축 적용</button><button type=\"button\" onclick=\"editorAutoAxis()\">자동 범위</button>",
    "    <p id=\"axisMode\" class=\"axis-note\" role=\"status\"></p>",
    "   </div>",
    "   <div class=\"edit-tools\"><button onclick=\"resetEditor()\">초기화</button><button onclick=\"editorZoomFit()\">화면에 맞춤</button><button onclick=\"editorZoomWidth()\">가로에 맞춤</button><button onclick=\"previewStep(.8)\" aria-label=\"미리보기 축소\">미리보기 −</button><button onclick=\"previewStep(1.25)\" aria-label=\"미리보기 확대\">미리보기 +</button></div>",
    " </div>",
    " <div id=\"editorStage\" class=\"editor-stage\"><div id=\"editorFrame\" class=\"editor-frame\"><div id=\"editorImage\"></div>",
    "  <span class=\"handle north\" title=\"위쪽 크기 조절\" onpointerdown=\"startResize(event,'n')\" onpointermove=\"moveResize(event)\" onpointerup=\"endResize(event)\" onpointercancel=\"endResize(event)\" onlostpointercapture=\"endResize(event)\"></span>",
    "  <span class=\"handle south\" title=\"아래쪽 크기 조절\" onpointerdown=\"startResize(event,'s')\" onpointermove=\"moveResize(event)\" onpointerup=\"endResize(event)\" onpointercancel=\"endResize(event)\" onlostpointercapture=\"endResize(event)\"></span>",
    "  <span class=\"handle west\" title=\"왼쪽 크기 조절\" onpointerdown=\"startResize(event,'w')\" onpointermove=\"moveResize(event)\" onpointerup=\"endResize(event)\" onpointercancel=\"endResize(event)\" onlostpointercapture=\"endResize(event)\"></span>",
    "  <span class=\"handle east\" title=\"오른쪽 크기 조절\" onpointerdown=\"startResize(event,'e')\" onpointermove=\"moveResize(event)\" onpointerup=\"endResize(event)\" onpointercancel=\"endResize(event)\" onlostpointercapture=\"endResize(event)\"></span>",
    "  <span class=\"handle southeast\" title=\"가로·세로 동시에 조절\" onpointerdown=\"startResize(event,'se')\" onpointermove=\"moveResize(event)\" onpointerup=\"endResize(event)\" onpointercancel=\"endResize(event)\" onlostpointercapture=\"endResize(event)\"></span>",
    " </div></div>",
    " <div class=\"editor-footer\"><div><strong id=\"editorSize\"></strong><p id=\"editorStatus\" class=\"muted\" role=\"status\"></p><p class=\"muted\">크기와 그래프 스타일은 저장 파일에 적용됩니다. 미리보기 확대·축소는 저장 크기를 변경하지 않습니다. 그래프 세로 길이는 이미지 비율 고정과 독립적으로 적용됩니다. 막대 그래프에서는 점 및 Y축 조절이 적용되지 않습니다.</p></div><div class=\"actions\"><button onclick=\"editorDownload('svg')\">SVG 저장</button><button class=\"primary\" onclick=\"editorDownload('png')\">PNG 저장</button><button onclick=\"closeEditor()\">적용 후 닫기</button></div></div>",
    "</dialog>",
    "",
    "<script type=\"application/json\" id=\"payload\">__PAYLOAD__</script>",
    "<script>",
    "\"use strict\";",
    "const D=JSON.parse(document.getElementById(\"payload\").textContent);",
    "let raw=D.raw,limit=String(D.limit||10),page=0;",
    "const $=id=>document.getElementById(id);",
    "const colors=[\"#2563eb\",\"#d97706\",\"#7357ba\",\"#64748b\",\"#0891b2\",\"#bc5575\",\"#00875e\",\"#826000\",\"#a855f7\",\"#174b66\",\"#ef4444\",\"#459b45\",\"#4d658b\",\"#a37634\"];",
    "const color=m=>colors[D.models.indexOf(m)%colors.length];",
    "const esc=s=>String(s).replace(/[&<>\"']/g,c=>({\"&\":\"&amp;\",\"<\":\"&lt;\",\">\":\"&gt;\",'\"':\"&quot;\",\"'\":\"&#39;\"}[c]));",
    "const fmt=(v,d=D.digits)=>v===null||v===undefined||!Number.isFinite(v)?\"NA\":(Object.is(v,-0)?0:v).toFixed(d);",
    "const show=v=>fmt(raw?v:-v);",
    "const valid=v=>typeof v===\"number\"&&Number.isFinite(v);",
    "const rows=D.G.flatMap((g,i)=>D.models.flatMap((m,j)=>valid(D.b[i][j])?[{g,m,b:D.b[i][j]}]:[])).sort((a,b)=>b.b-a.b||a.g-b.g||(a.m<b.m?-1:a.m>b.m?1:0));",
    "const max=rows[0].b;",
    "rows.forEach((r,i)=>{r.delta=max-r.b;r.rank=i&&r.b===rows[i-1].b?rows[i-1].rank:i+1;});",
    "const best=rows.filter(r=>r.rank===1), rr=rows.filter(r=>r.g===D.research), research=rr.length?rr.filter(r=>r.b===rr[0].b):[];",
    "const groupBest=g=>{const r=rows.filter(r=>r.g===g);return r.length?r.filter(x=>x.b===r[0].b):[];};",
    "const modelBest=m=>{const r=rows.filter(r=>r.m===m);return r.length?r.filter(x=>x.b===r[0].b):[];};",
    "const isBest=(g,m)=>best.some(r=>r.g===g&&r.m===m),isResearch=(g,m)=>research.some(r=>r.g===g&&r.m===m);",
    "const rowClass=g=>[best.some(r=>r.g===g)?\"global\":\"\",research.some(r=>r.g===g)?\"research\":\"\"].join(\" \");",
    "let tables={};",
    "function setTable(id,headers,data,styles=[],cellStyles=[]){tables[id]={headers,data,styles,cellStyles};renderTable(id);}",
    "function renderTable(id,display){const t=tables[id];const indices=display||t.data.map((_,i)=>i);$(id).innerHTML='<table><thead><tr>'+t.headers.map(h=>'<th>'+esc(h)+'</th>').join('')+'</tr></thead><tbody>'+indices.map(i=>'<tr class=\"'+(t.styles[i]||'')+'\">'+t.data[i].map((v,j)=>'<td class=\"'+((t.cellStyles[i]||[])[j]||'')+'\">'+esc(v)+'</td>').join('')+'</tr>').join('')+'</tbody></table>';}",
    "function matchingCells(g){return [\"\",...D.models.map(m=>[isBest(g,m)?\"best\":\"\",isResearch(g,m)?\"chosen\":\"\"].join(\" \"))];}",
    "function makeTables(){",
    " const summary=[...best.map(r=>[\"Global_best\",r]),...research.map(r=>[\"Research_best\",r])];",
    " setTable(\"summary\",[\"Selection\",\"n_profiles\",\"Model\",\"BIC\",\"delta_BIC\",\"rank\"],summary.map(([s,r])=>[s,r.g,r.m,show(r.b),fmt(r.delta),r.rank]),summary.map(([s])=>s===\"Global_best\"?\"global\":\"research\"));",
    " const wide=D.G.map((g,i)=>{const a=groupBest(g),b=best.filter(r=>r.g===g),z=research.filter(r=>r.g===g);return [g,...D.b[i].map(v=>valid(v)?show(v):D.na2zero?fmt(0):\"NA\"),a.length?show(a[0].b):\"NA\",a.map(r=>r.m).join(\", \")||\".\",a.length?fmt(a[0].delta):\"NA\",b.length?show(b[0].b):\"NA\",b.map(r=>r.m).join(\", \")||\".\",z.length?show(z[0].b):\"NA\",z.map(r=>r.m).join(\", \")||\".\",...(D.chk?D.models.map(m=>modelBest(m).some(r=>r.g===g)?\"*\":\".\"):[])];});",
    " setTable(\"wide\",[\"n_profiles\",...D.models,\"row_best\",\"row_model\",\"delta_BIC\",\"final\",\"sig\",\"res_final\",\"res_sig\",...(D.chk?D.models.map(m=>m+\"_chk\"):[])],wide,D.G.map(rowClass),D.G.map(matchingCells));",
    " setTable(\"rank\",[\"n_profiles\",\"Model\",\"BIC\",\"delta_BIC\",\"rank\"],rows.map(r=>[r.g,r.m,show(r.b),fmt(r.delta),r.rank]),rows.map(r=>[isBest(r.g,r.m)?\"global\":\"\",isResearch(r.g,r.m)?\"research\":\"\"].join(\" \")));",
    " setTable(\"modelbest\",[\"Model\",\"Optimal profiles\",\"BIC\",\"delta_BIC (global)\",\"rank\"],D.models.flatMap(m=>{const a=modelBest(m);return a.length?a.map(r=>[m,r.g,show(r.b),fmt(r.delta),r.rank]):[[m,\"NA\",\"NA\",\"NA\",\"NA\"]];}));",
    " setTable(\"rawmatrix\",[\"n_profiles\",...D.models],D.G.map((g,i)=>[g,...D.b[i].map(v=>fmt(v))]),D.G.map(rowClass),D.G.map(matchingCells));",
    " setTable(\"top3\",[\"Rank\",\"Model\",\"n_profiles\",\"Raw BIC\"],rows.slice(0,3).map(r=>[r.rank,r.m,r.g,fmt(r.b)]),rows.slice(0,3).map(r=>[isBest(r.g,r.m)?\"global\":\"\",isResearch(r.g,r.m)?\"research\":\"\"].join(\" \")));",
    "}",
    "function summary(){",
    " $(\"rawfalse\").setAttribute(\"aria-pressed\",String(!raw));$(\"rawtrue\").setAttribute(\"aria-pressed\",String(raw));",
    " $(\"meta\").textContent=\"표본 N = \"+D.n+\" · \"+D.p+\"개 지표 · \"+D.G.length+\"개 프로파일 수 × \"+D.models.length+\"개 공분산 구조\";",
    " $(\"note\").textContent=raw?\"mclust BIC (최댓값 기준) · ΔBIC = 최댓값 − 해당 BIC\":\"일반적 BIC = −mclust BIC (최솟값 기준) · ΔBIC = 해당 BIC − 최솟값\";",
    " const card=(label,title,val,sub,c=\"\")=>'<div class=\"metric '+c+'\"><div class=\"muted\">'+esc(label)+'</div><div class=\"big\">'+esc(title)+'</div><div class=\"value\">'+esc(val)+'</div><div class=\"muted\">'+esc(sub)+'</div></div>';",
    " const label=a=>a.map(r=>r.m+\" · \"+r.g).join(\" / \");",
    " $(\"metrics\").innerHTML=card(\"전체 최적 모형\",label(best),show(max),\"BIC · rank 1\",\"global\")+card(\"연구자 지정 최적 모형\",label(research)||\"추정 불가\",research.length?show(research[0].b):\"NA\",D.research+\"개 프로파일 · \"+(research.length?\"rank \"+research[0].rank:\"후보 없음\"),\"research\")+card(\"연구모형 ΔBIC\",research.length?fmt(research[0].delta):\"NA\",\"\",\"전체 최적모형 대비\")+card(\"추정 가능한 후보\",rows.length+\" / \"+D.G.length*D.models.length,\"\",String(D.G.length*D.models.length-rows.length)+\"개 BIC 산출 불가\");",
    " $(\"interpret\").textContent=\"전체 BIC 최적모형: \"+label(best)+\". \"+(research.length?(\"연구자가 지정한 \"+D.research+\"개 프로파일에서는 \"+research.map(r=>r.m).join(\", \")+\" 모형이 최적이며, 전체 최적모형과의 ΔBIC는 \"+fmt(research[0].delta)+\"이다.\"):\"연구자 지정 프로파일 수에서 추정 가능한 모형이 없다.\")+\" \"+(D.na2zero?\"비교표의 0은 결측 BIC 표시일 수 있으며 선정과 그래프에서는 제외된다. \":\"\")+\"BIC 방식 전환은 웹 표시만 바꾸며 R 객체, 모형 순위 및 ΔBIC를 변경하지 않는다.\";",
    " $(\"researchcaption\").textContent=D.research+\"개 프로파일에서 각 모형의 BIC와 해당 프로파일 내 최적 대비 ΔBIC\";",
    "}",
    "function setRaw(v){raw=v;render();}",
    "function setLimit(v){limit=v;page=0;renderRanking();}",
    "function changePage(d){page+=d;renderRanking();}",
    "function renderRanking(){const n=limit===\"all\"?rows.length:Number(limit);const pages=Math.max(1,Math.ceil(rows.length/n));page=Math.min(Math.max(0,page),pages-1);const a=page*n,z=Math.min(a+n,rows.length);renderTable(\"rank\",Array.from({length:z-a},(_,i)=>a+i));$(\"rankcount\").textContent=(a+1)+\"–\"+z+\" / \"+rows.length+\"개 모형 · \"+(page+1)+\"/\"+pages+\" 페이지\";$(\"prev\").disabled=page===0;$(\"next\").disabled=page>=pages-1;$(\"limit\").value=limit;}",
    "function svg(w,h,contents,label){return '<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 '+w+' '+h+'\" width=\"'+w+'\" height=\"'+h+'\" role=\"img\" aria-label=\"'+esc(label)+'\"><rect width=\"100%\" height=\"100%\" fill=\"#fff\"/><g font-family=\"Arial, Malgun Gothic, sans-serif\" font-size=\"12\" fill=\"#41536a\">'+contents+'</g></svg>';}",
    "function scaleText(markup,f,n=f){",
    " return markup.replace(/<text\\b[^>]*>/g,tag=>{",
    "  const factor=tag.includes('data-kind=\"numeric\"')?n:f,match=tag.match(/font-size=\"([\\d.]+)\"/),base=match?Number(match[1]):12;",
    "  const size='font-size=\"'+(base*factor).toFixed(2)+'\"';",
    "  return match?tag.replace(match[0],size):tag.replace(/>$/,' '+size+'>');",
    " });",
    "}",
    "function txt(x,y,s,extra=\"\"){return '<text x=\"'+x+'\" y=\"'+y+'\" '+extra+'>'+esc(s)+'</text>';}",
    "function numTxt(x,y,s,extra=\"\"){return txt(x,y,s,'data-kind=\"numeric\" '+extra);}",
    "// Axis specifications are stored in conventional BIC coordinates, independent of raw mode.",
    "function validAxis(a){",
    " if(!a||![a.lo,a.hi,a.step].every(valid)||a.hi<=a.lo||a.step<=0||a.lo+a.step<=a.lo||a.hi-a.step>=a.hi)return false;",
    " const n=(a.hi-a.lo)/a.step;",
    " return Number.isFinite(n)&&n>=1-1e-8&&n<=20+1e-8&&Math.abs(n-Math.round(n))<1e-8;",
    "}",
    "function manualDomain(a){",
    " if(!validAxis(a))return null;",
    " const ticks=Array.from({length:Math.round((a.hi-a.lo)/a.step)+1},(_,i)=>i===Math.round((a.hi-a.lo)/a.step)?a.hi:a.lo+i*a.step);",
    " const result=raw?ticks.map(x=>-x).reverse():ticks;",
    " return {lo:result[0],hi:result[result.length-1],ticks:result,step:a.step,manual:true};",
    "}",
    "function autoLineDomain(values,legend=false){",
    " const vs=values.map(b=>raw?b:-b);",
    " let lo=Math.min(...vs),hi=Math.max(...vs);",
    " const span=hi-lo||Math.max(1,Math.abs(lo)*.02);",
    " lo-=span*(legend&&!raw?.24:.10);hi+=span*(legend&&raw?.24:.10);",
    " const step=(hi-lo)/4;",
    " return {lo,hi,step,ticks:Array.from({length:5},(_,t)=>lo+(hi-lo)*t/4)};",
    "}",
    "function lineChart(id,series,opts={}){",
    " const f=opts.font||1,n=opts.numeric||1,th=opts.line||1,pt=opts.point||1,k=Math.max(1,f,n),w=opts.w||920;",
    " // In a merged figure all panels share not only a domain but the exact plotting rectangle,",
    " // even if their individual typography or point sizes differ.",
    " const layout=opts.layoutStyle||{font:f,numeric:n,point:pt},lk=Math.max(1,layout.font,layout.numeric);",
    " const L=(opts.mini?62:78)*Math.max(.85,layout.numeric),R=(opts.mini?20:26)*Math.max(.85,layout.numeric,layout.point*.65),T=(opts.mini?22:30)*Math.max(1,layout.font,layout.point*.65);",
    " // Put all numeric legend labels inside the SVG so downloaded images retain them.",
    " const legendCols=k>1.25?2:3,legendWidth=(w-L-R)/legendCols;",
    " const legendItems=opts.legend?series.map(ser=>{",
    "  const a=modelBest(ser.m), profiles=a.map(r=>String(r.g));",
    "  const lines=[];let part=\"\";",
    "  for(const g of profiles){if(part && (part+\", \"+g).length>Math.max(12,Math.floor(30/k))){lines.push(part);part=g;}else part+=(part?\", \":\"\")+g;}",
    "  if(part)lines.push(part);",
    "  return {ser,profiles:lines.length?lines:[\"NA\"],bic:a.length?show(a[0].b):\"NA\"};",
    " }):[];",
    " const legendBlocks=[];",
    " for(let i=0;i<legendItems.length;i+=legendCols){const items=legendItems.slice(i,i+legendCols);legendBlocks.push({items,height:(39+13*(Math.max(...items.map(a=>a.profiles.length))-1))*k});}",
    " const choiceRows=opts.legend?[...best.map(r=>({label:\"Global best\",r,c:\"#00875e\"})),...(research.length?research.map(r=>({label:\"Research best\",r,c:\"#245fca\"})):[{label:\"Research best\",r:null,c:\"#245fca\"}])]:[];",
    " const legendHeight=opts.legend?26*k+legendBlocks.reduce((a,b)=>a+b.height,0)+choiceRows.length*22*k+12*k:0;",
    " const data=series.flatMap(s=>s.points.filter(p=>valid(p.b)));",
    " if(!data.length)return \"\";",
    " const value=b=>raw?b:-b,domain=opts.yDomain||autoLineDomain(data.map(p=>p.b),opts.legend),{lo,hi,ticks}=domain;",
    " const visible=p=>value(p.b)>=lo&&value(p.b)<=hi;",
    " const outside=data.filter(p=>!visible(p)).length;",
    " // The plot rectangle grows independently of font, axis labels, legend and canvas.",
    " const B=(opts.mini?43:53)*lk+legendHeight;",
    " const baseH=(opts.h||340)+Math.max(0,lk-1)*65+legendHeight;",
    " const plotH=Math.max((baseH-T-B)*(opts.plotScale||1),(ticks.length-1)*14*layout.numeric,24);",
    " const h=T+B+plotH;",
    " const gx=g=>D.G.length===1?(L+w-R)/2:L+(g-D.G[0])/(D.G[D.G.length-1]-D.G[0])*(w-L-R);",
    " const gy=b=>h-B-(value(b)-lo)/(hi-lo)*(h-T-B);",
    " let s=\"\";for(const a of ticks){const y=h-B-(a-lo)/(hi-lo)*(h-B-T);s+='<line data-axis=\"y\" x1=\"'+L+'\" x2=\"'+(w-R)+'\" y1=\"'+y+'\" y2=\"'+y+'\" stroke=\"#e0e7ef\"/>'+numTxt(L-8,y+4*n,Number(a.toPrecision(opts.yDomain?12:5)).toString(),'data-axis=\"y\" text-anchor=\"end\"');}",
    " s+='<line x1=\"'+L+'\" y1=\"'+(h-B)+'\" x2=\"'+(w-R)+'\" y2=\"'+(h-B)+'\" stroke=\"#9eacbc\"/>';",
    " D.G.forEach(g=>{s+=numTxt(gx(g),h-B+19*Math.max(1,n),g,'text-anchor=\"middle\"');});",
    " if(D.G.includes(D.research)){const x=gx(D.research);s+='<line x1=\"'+x+'\" x2=\"'+x+'\" y1=\"'+T+'\" y2=\"'+(h-B)+'\" stroke=\"#245fca\" stroke-dasharray=\"5 5\" opacity=\".55\"/>';}",
    " for(const ser of series){",
    " let run=[];const flush=()=>{if(run.length>1)s+='<polyline points=\"'+run.join(\" \")+'\" fill=\"none\" stroke=\"'+ser.c+'\" stroke-width=\"'+(opts.mini?2:2.5)*th+'\" data-kind=\"trend-line\" stroke-linejoin=\"round\"/>';run=[];};",
    " // Clip out-of-range line segments to the plot; do not draw artificial points at the boundary.",
    " let prev=null;",
    " for(const p of ser.points){",
    "  if(!valid(p.b)){flush();prev=null;continue;}",
    "  if(prev){",
    "   const av=value(prev.b),bv=value(p.b),d=bv-av;",
    "   let t0=0,t1=1;",
    "   if(d===0){if(av<lo||av>hi){flush();prev=p;continue;}}",
    "   else{const e=(lo-av)/d,z=(hi-av)/d;t0=Math.max(0,Math.min(e,z));t1=Math.min(1,Math.max(e,z));}",
    "   if(t0>t1){flush();prev=p;continue;}",
    "   const at=t=>{const v=Math.min(hi,Math.max(lo,av+t*d)),x=gx(prev.g)+t*(gx(p.g)-gx(prev.g));return x+\",\"+(h-B-(v-lo)/(hi-lo)*(h-T-B));};",
    "   const start=t0===0?gx(prev.g)+\",\"+gy(prev.b):at(t0),end=t1===1?gx(p.g)+\",\"+gy(p.b):at(t1);",
    "   if(run.length&&run[run.length-1]!==start)flush();",
    "   if(!run.length)run.push(start);",
    "   if(end!==start)run.push(end);",
    "   if(t1<1)flush();",
    "  }",
    "  prev=p;",
    " }flush();",
    " ser.points.filter(p=>valid(p.b)&&visible(p)).forEach(p=>{const x=gx(p.g),y=gy(p.b),glob=isBest(p.g,p.m),res=isResearch(p.g,p.m),own=opts.mini&&modelBest(p.m).some(q=>q.g===p.g);",
    " const c=glob?\"#00875e\":res?\"#245fca\":ser.c;",
    " s+='<circle cx=\"'+x+'\" cy=\"'+y+'\" r=\"'+(glob||res||own?5.5:3.6)*pt+'\" data-kind=\"data-point\" fill=\"'+c+'\" stroke=\"'+(glob&&res?\"#245fca\":\"white\")+'\" stroke-width=\"'+(glob&&res?3:1.5)*Math.min(1.5,pt)+'\"><title>'+esc(p.m+\" · \"+p.g+\" profiles · BIC \"+show(p.b)+\" · ΔBIC \"+fmt(max-p.b))+'</title></circle>';",
    " if(opts.annotate&&(glob||res||own)){const anchor=x>w-R-12?\"end\":x<L+12?\"start\":\"middle\";s+=numTxt(x,y-Math.max(9*n,6*pt+3),(opts.row?p.m+\" \":\"\")+show(p.b),'text-anchor=\"'+anchor+'\" font-size=\"11\" font-weight=\"bold\" fill=\"'+c+'\" stroke=\"white\" stroke-width=\"'+Math.min(3.5,Math.max(1.5,2.5*n))+'\" stroke-linejoin=\"round\" paint-order=\"stroke\"');}",
    " });",
    " }",
    " // Label the overall and research optima directly, after all points are drawn.",
    " if(opts.legend){",
    "  const same=best[0]&&research[0]&&best[0].g===research[0].g&&best[0].m===research[0].m;",
    "  const chosen=same?[{r:best[0],label:\"Global + Research best\",c:\"#00875e\"}]:[{r:best[0],label:\"Global best\",c:\"#00875e\"},{r:research[0],label:\"Research best\",c:\"#245fca\"}];",
    "  const occupied=[];",
    "  chosen.filter(d=>d.r&&visible(d.r)).forEach(d=>{",
    "   const r=d.r,x=gx(r.g),y=gy(r.b),caption=d.label+\" · \"+r.m+\" (N=\"+r.g+\")\",val=\"BIC \"+show(r.b);",
    "   const bw=Math.max(caption.length*6.7*f,val.length*7*n)+18,bh=15*f+15*n+10;",
    "   const clamp=(v,a,b)=>Math.max(a,Math.min(v,b));",
    "   const overlap=(a,b)=>a.x<b.x+b.w+4&&a.x+a.w+4>b.x&&a.y<b.y+b.h+4&&a.y+a.h+4>b.y;",
    "   const gap=Math.max(12,5.5*pt+6);",
    "   const above=[[x+gap,y-bh-gap],[x-bw-gap,y-bh-gap],[x-bw/2,y-bh-gap-20]],below=[[x+gap,y+gap],[x-bw-gap,y+gap],[x-bw/2,y+gap+20]];",
    "   const candidates=(raw?[...above,...below]:[...below,...above]).map(([a,b])=>({x:clamp(a,L+2,w-R-bw-2),y:clamp(b,T+2,h-B-bh-2),w:bw,h:bh}));",
    "   const box=candidates.find(a=>!occupied.some(b=>overlap(a,b)))||candidates[0];occupied.push(box);",
    "   const ax=clamp(x,box.x,box.x+bw),ay=clamp(y,box.y,box.y+bh);",
    "   s+='<line x1=\"'+x+'\" y1=\"'+y+'\" x2=\"'+ax+'\" y2=\"'+ay+'\" stroke=\"'+d.c+'\" stroke-width=\"1.2\"/><circle cx=\"'+x+'\" cy=\"'+y+'\" r=\"'+5.5*pt+'\" data-kind=\"data-point\" fill=\"'+d.c+'\" stroke=\"white\" stroke-width=\"'+1.5*Math.min(1.5,pt)+'\"/><rect x=\"'+box.x+'\" y=\"'+box.y+'\" width=\"'+bw+'\" height=\"'+bh+'\" rx=\"5\" fill=\"white\" fill-opacity=\".97\" stroke=\"'+d.c+'\" stroke-opacity=\".65\"/>'+txt(box.x+8,box.y+15*Math.max(.85,f),caption,'font-size=\"11\" font-weight=\"600\" fill=\"'+d.c+'\"')+numTxt(box.x+8,box.y+15*f+15*n,val,'font-size=\"12\" font-weight=\"700\" fill=\"'+d.c+'\"');",
    "  });",
    " }",
    " s+=txt((L+w-R)/2,h-7*k-legendHeight,\"Number of profiles\",'text-anchor=\"middle\" font-size=\"12\"');",
    " s+=txt(12,14*Math.max(1,f),(opts.mini?series[0].m+\" · \":opts.row?\"Best per profile · \":\"\")+(raw?\"BIC (raw)\":\"BIC\"),'font-size=\"12\" font-weight=\"bold\"');",
    " if(outside)s+=txt(w-R,14*Math.max(1,f),outside+\" points outside Y range\",'text-anchor=\"end\" font-size=\"10\" fill=\"#b45b11\"');",
    " if(opts.legend){",
    "  let y=h-legendHeight+12*k;",
    "  s+=txt(L,y,\"Optimal BIC by covariance model\",'font-size=\"12\" font-weight=\"700\"');y+=18*k;",
    "  for(const block of legendBlocks){",
    "   block.items.forEach((a,i)=>{",
    "    const x=L+i*legendWidth;",
    "    s+='<line x1=\"'+x+'\" x2=\"'+(x+20)+'\" y1=\"'+y+'\" y2=\"'+y+'\" stroke=\"'+a.ser.c+'\" stroke-width=\"'+3*th+'\"/>'+txt(x+27,y+4*f,a.ser.m+\" · N = \"+a.profiles[0],'font-size=\"11\" font-weight=\"600\"');",
    "    a.profiles.slice(1).forEach((p,j)=>{s+=txt(x+27,y+(17+13*j)*k,p,'font-size=\"11\"');});",
    "    s+=numTxt(x+27,y+(18+13*(a.profiles.length-1))*k,\"BIC \"+a.bic,'font-size=\"12\" font-weight=\"700\" fill=\"'+a.ser.c+'\"');",
    "   });y+=block.height;",
    "  }",
    "  s+='<line x1=\"'+L+'\" x2=\"'+(w-R)+'\" y1=\"'+(y-7)+'\" y2=\"'+(y-7)+'\" stroke=\"#dbe4ec\"/>';",
    "  for(const {label,r,c} of choiceRows){",
    "   const text=r?label+\" · \"+r.m+\" (N=\"+r.g+\") · BIC \"+show(r.b)+\" · ΔBIC \"+fmt(max-r.b):label+\" · N=\"+D.research+\" · Not estimable\";",
    "   s+='<circle cx=\"'+(L+5)+'\" cy=\"'+(y+3)+'\" r=\"5\" fill=\"'+c+'\"/>'+numTxt(L+17,y+7*k,text,'font-size=\"12\" font-weight=\"700\" fill=\"'+c+'\"');y+=22*k;",
    "  }",
    " }",
    " return scaleText(svg(w,h,s,opts.label||\"BIC by number of profiles\"),f,n);",
    "}",
    "function barChart(id,data,baseline,kind,w=600,style={}){",
    " if(!data.length)return \"\";",
    " const f=style.font||1,n=style.numeric||1,th=style.line||1,k=Math.max(1,f,n);",
    " const barH=20*th,step=Math.max(33*k,barH+12*k),h=48*k+data.length*step,L=102*Math.max(.85,f),R=(kind===\"research\"?194:110)*Math.max(.85,n);",
    " w=Math.max(w,L+R+125);",
    " const barW=w-L-R,maxD=Math.max(1,...data.map(r=>baseline-r.b));let s=\"\";",
    " data.forEach((r,i)=>{const y=16*k+i*step,gap=baseline-r.b,bw=gap/maxD*barW,c=isBest(r.g,r.m)?\"#00875e\":isResearch(r.g,r.m)?\"#245fca\":\"#8093a8\";",
    " s+=txt(L-10,y+barH/2+4*f,kind===\"research\"?r.m:r.m+\" · \"+r.g,'text-anchor=\"end\" font-weight=\"600\"');",
    " s+='<rect x=\"'+L+'\" y=\"'+y+'\" width=\"'+Math.max(1,bw)+'\" height=\"'+barH+'\" data-kind=\"data-bar\" rx=\"3\" fill=\"'+c+'\"><title>'+esc(\"BIC \"+show(r.b)+\"; delta \"+fmt(gap))+'</title></rect>';",
    " s+=numTxt(L+bw+7,y+barH/2+4*n,kind===\"research\"?show(r.b)+\"  ·  Δ \"+fmt(gap):fmt(gap),'font-size=\"11\"');",
    " });s+=txt(L,h-5*k,kind===\"research\"?\"ΔBIC within research profile\":\"ΔBIC from global optimum\",'font-size=\"11\"');return scaleText(svg(w,h,s,kind===\"research\"?\"Research model comparison\":\"Ranked model delta BIC\"),f,n);",
    "}",
    "function charts(){",
    " const series=D.models.map((m,j)=>({m,c:color(m),points:D.G.map((g,i)=>({g,m,b:D.b[i][j]}))}));",
    " registerGraph(\"allchart\",graphTitles.allchart,f=>lineChart(\"allchart\",series,{label:\"All covariance models and optimal BIC values\",w:1050,h:370,legend:true,...f}));",
    " registerGraph(\"rowchart\",graphTitles.rowchart,f=>lineChart(\"rowchart\",[{c:\"#64748b\",points:D.G.map(g=>groupBest(g)[0]||{g,m:\".\",b:null})}],{w:610,h:285,annotate:true,row:true,label:\"Best BIC per profile\",...f}));",
    " registerGraph(\"researchchart\",graphTitles.researchchart,f=>barChart(\"researchchart\",rr,rr.length?rr[0].b:max,\"research\",600,f));",
    " $(\"smallcharts\").innerHTML=series.map((s,i)=>{",
    "  const ok=s.points.some(p=>valid(p.b)),m=esc(s.m),checked=matrix.selected.includes(s.m);",
    "  return '<div class=\"mini\"><div class=\"line space\"><div><h3><i class=\"swatch\" style=\"background:'+s.c+'\"></i>'+m+'</h3><div class=\"muted\">최적: '+esc(modelBest(s.m).map(r=>r.g).join(\", \")||\"NA\")+' profiles · BIC '+esc(modelBest(s.m).length?show(modelBest(s.m)[0].b):\"NA\")+'</div></div><span class=\"order-badge\" id=\"order'+i+'\" '+(checked?\"\":\"hidden\")+'>'+(checked?matrix.selected.indexOf(s.m)+1:\"\")+'</span></div><label class=\"select-model\"><input id=\"selmini'+i+'\" type=\"checkbox\" onchange=\"toggleModel(D.models['+i+'],this.checked)\" '+(checked?\"checked \":\"\")+(ok?\"\":\"disabled \")+'/>병합 목록에 선택</label><div class=\"actions\"><button class=\"editgraph\" onclick=\"openEditor(\\'mini'+i+'\\')\" '+(ok?\"\":\"disabled\")+'>크기·글자 조절</button><button class=\"savegraph\" onclick=\"saveGraph(\\'mini'+i+'\\',\\'png\\')\" '+(ok?\"\":\"disabled\")+'>PNG</button><button class=\"savegraph\" onclick=\"saveGraph(\\'mini'+i+'\\',\\'svg\\')\" '+(ok?\"\":\"disabled\")+'>SVG</button></div><div id=\"mini'+i+'\" class=\"chart\"></div></div>';",
    " }).join(\"\");",
    " series.forEach((s,i)=>registerGraph(\"mini\"+i,s.m+\" · BIC\",f=>lineChart(\"mini\"+i,[s],{mini:true,w:390,h:210,label:s.m+\" BIC\",annotate:true,...f})));",
    " registerGraph(\"rankchart\",graphTitles.rankchart,f=>barChart(\"rankchart\",rows.slice(0,10),max,\"rank\",1000,f));",
    " graphRecipes.matrixchart=matrixSource;",
    " updateSelectionBadges();refreshMatrix();",
    "}",
    "function render(){summary();makeTables();renderRanking();charts();}",
    "function status(s){const t=$(\"status\"),e=$(\"editorStatus\");t.hidden=false;t.textContent=s;if($(\"graphEditor\").open&&e)e.textContent=s;clearTimeout(status.timer);status.timer=setTimeout(()=>{t.hidden=true;if(e)e.textContent=\"\";},4000);}",
    "async function copy(s){try{if(navigator.clipboard){await navigator.clipboard.writeText(s);status(\"복사되었습니다.\");return;}}catch(e){}const a=document.createElement(\"textarea\");a.value=s;a.style.position=\"fixed\";a.style.left=\"0\";a.style.top=\"0\";document.body.appendChild(a);a.select();let ok=false;try{ok=document.execCommand(\"copy\");}catch(e){}a.remove();if(ok)status(\"복사되었습니다.\");else window.prompt(\"텍스트를 직접 복사하세요.\",s);}",
    "const tsv=t=>[t.headers,...t.data].map(r=>r.join(\"\\t\")).join(\"\\n\");",
    "function copyTable(id,all=false){if(id===\"rank\"&&!all){const n=limit===\"all\"?rows.length:Number(limit);copy(tsv({...tables[id],data:tables[id].data.slice(page*n,page*n+n)}));}else copy(tsv(tables[id]));}",
    "const sections=[[\"summary\",\"모형 선정 요약\"],[\"wide\",\"BIC comparison\"],[\"modelbest\",\"공분산 모형별 최적 프로파일\"],[\"rank\",\"Model ranking (전체)\"],[\"rawmatrix\",\"원본 mclust BIC\"],[\"top3\",\"Top 3 (raw BIC)\"]];",
    "function copyReport(){copy(document.title+\"\\n\"+$(\"meta\").textContent+\"\\n\"+$(\"note\").textContent+\"\\n\"+$(\"interpret\").textContent+\"\\n\\n\"+sections.map(([id,title])=>title+\"\\n\"+tsv(tables[id])).join(\"\\n\\n\")+\"\\n\\nR 콘솔 원본\\n\"+$(\"rawprint\").textContent);}",
    "function download(s,name,type){const u=URL.createObjectURL(new Blob([s],{type}));const a=document.createElement(\"a\");a.href=u;a.download=name;document.body.appendChild(a);a.click();a.remove();setTimeout(()=>URL.revokeObjectURL(u),10000);status(name+\" 다운로드\");}",
    "// Export images as HTML elements inside Markdown. The payload is entirely local.",
    "function svgDataURI(markup){",
    " const bytes=encodeURIComponent(markup).replace(/%([0-9A-F]{2})/g,(_,h)=>String.fromCharCode(parseInt(h,16)));",
    " const chars=\"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/\";",
    " let base64=\"\";",
    " for(let i=0;i<bytes.length;i+=3){",
    "  const a=bytes.charCodeAt(i),b=i+1<bytes.length?bytes.charCodeAt(i+1):0,c=i+2<bytes.length?bytes.charCodeAt(i+2):0;",
    "  base64+=chars[a>>2]+chars[((a&3)<<4)|(b>>4)]+(i+1<bytes.length?chars[((b&15)<<2)|(c>>6)]:\"=\")+(i+2<bytes.length?chars[c&63]:\"=\");",
    " }",
    " return \"data:image/svg+xml;base64,\"+base64;",
    "}",
    "function captureMD(){",
    " const md=t=>{const clean=x=>String(x).replace(/\\|/g,\"\\\\|\").replace(/[\\r\\n]/g,\" \");const line=r=>\"| \"+r.map(clean).join(\" | \")+\" |\";return [line(t.headers),line(t.headers.map(()=>\"---\")),...t.data.map(line)].join(\"\\n\");};",
    " const groups=[[\"공분산 모형별 BIC 변화\",[\"allchart\"]],[\"프로파일 수별 최적 BIC\",[\"rowchart\"]],[\"연구자 지정 모형 비교\",[\"researchchart\"]],[\"선택한 공분산 그래프 병합\",[\"matrixchart\"]],[\"공분산 구조별 BIC 그래프\",D.models.map((_,i)=>\"mini\"+i)],[\"상위 후보의 ΔBIC\",[\"rankchart\"]]];",
    " const figures=groups.map(([title,ids])=>({title,figures:ids.flatMap(id=>{",
    "  const graphic=exportMarkup(id),st=getSettings(id);",
    "  return graphic&&st?[{id,title:graphTitles[id]||id,graphic,w:st.w,h:st.h}]:[];",
    " })})).filter(g=>g.figures.length);",
    " return {",
    "  head:\"# \"+document.title+\"\\n\\n\"+$(\"meta\").textContent+\"\\n\\n\"+$(\"note\").textContent+\"\\n\\n\"+$(\"interpret\").textContent+\"\\n\\n\"+sections.map(([id,title])=>\"## \"+title+\"\\n\\n\"+md(tables[id])).join(\"\\n\\n\"),",
    "  figures,",
    "  tail:\"\\n\\n## R 콘솔 원본\\n\\n```text\\n\"+$(\"rawprint\").textContent+\"\\n```\\n\"",
    " };",
    "}",
    "function mdGraph(g,uri){",
    " return '<figure style=\"margin:16px 0;\"><img src=\"'+uri+'\" alt=\"'+esc(g.title)+'\" width=\"'+g.w+'\" height=\"'+g.h+'\" style=\"max-width:100%;height:auto;\"><figcaption>'+esc(g.title)+'</figcaption></figure>';",
    "}",
    "function renderMD(snapshot,uris={}){",
    " const graphs=snapshot.figures.map(group=>\"## \"+group.title+\"\\n\\n\"+group.figures.map(g=>mdGraph(g,uris[g.id]||svgDataURI(g.graphic))).join(\"\\n\\n\")).join(\"\\n\\n\");",
    " return snapshot.head+\"\\n\\n\"+graphs+snapshot.tail;",
    "}",
    "function saveMD(){download(renderMD(captureMD()),\"lpa_modelfit_svg.md\",\"text/markdown;charset=utf-8\");}",
    "function pngDataURI(g){",
    " return new Promise((resolve,reject)=>{",
    "  if(g.w*g.h>32000000){reject(Error(\"PNG exceeds size limit\"));return;}",
    "  const url=URL.createObjectURL(new Blob([g.graphic],{type:\"image/svg+xml;charset=utf-8\"})),img=new Image();",
    "  let released=false;",
    "  const done=(error,value)=>{if(released)return;released=true;URL.revokeObjectURL(url);if(error)reject(error);else resolve(value);};",
    "  img.onload=()=>{try{",
    "   const canvas=document.createElement(\"canvas\");canvas.width=g.w;canvas.height=g.h;",
    "   const ctx=canvas.getContext(\"2d\");if(!ctx)throw Error(\"canvas unavailable\");",
    "   ctx.fillStyle=\"white\";ctx.fillRect(0,0,g.w,g.h);ctx.drawImage(img,0,0,g.w,g.h);",
    "   const uri=canvas.toDataURL(\"image/png\");if(!uri.startsWith(\"data:image/png;base64,\"))throw Error(\"PNG failed\");",
    "   done(null,uri);",
    "  }catch(e){done(e);}};",
    "  img.onerror=()=>done(Error(\"Image load failed\"));img.src=url;",
    " });",
    "}",
    "let mdBusy=false;",
    "async function saveMDPNG(){",
    " if(mdBusy)return;",
    " mdBusy=true;$(\"mdPNGButton\").disabled=true;",
    " try{",
    "  // Snapshot all current charts/tables first, even if settings change during PNG conversion.",
    "  const snapshot=captureMD(),uris={};let fallback=0;",
    "  const figures=snapshot.figures.flatMap(g=>g.figures);",
    "  for(let i=0;i<figures.length;i++){",
    "   const g=figures[i];status(\"Markdown 그림 생성 중 \"+(i+1)+\" / \"+figures.length);",
    "   try{uris[g.id]=await pngDataURI(g);}catch(e){uris[g.id]=svgDataURI(g.graphic);fallback++;}",
    "  }",
    "  download(renderMD(snapshot,uris),\"lpa_modelfit.md\",\"text/markdown;charset=utf-8\");",
    "  if(fallback)status(\"MD 저장 · \"+fallback+\"개 그림은 PNG 변환 대신 SVG로 포함했습니다.\");",
    " }finally{mdBusy=false;$(\"mdPNGButton\").disabled=false;}",
    "}",
    "function saveHTML(){const root=document.documentElement.cloneNode(true);root.querySelector(\"#payload\").textContent=JSON.stringify({...D,raw,limit,graphSettings,matrix}).replace(/</g,\"\\\\u003c\");root.querySelector(\"#status\").hidden=true;root.querySelector(\"#status\").textContent=\"\";download(\"<!doctype html>\\n\"+root.outerHTML,\"lpa_modelfit.html\",\"text/html;charset=utf-8\");}",
    "function saveGraph(id,type){",
    " const st=getSettings(id),serial=exportMarkup(id);if(!st||!serial){status(\"저장할 그래프 없음\");return;}",
    " const {w:exportW,h:exportH}=st;",
    " const graphName=/^mini[0-9]+$/.test(id)?D.models[Number(id.slice(4))]:id===\"matrixchart\"?\"merged_\"+matrixLayout().rows+\"x\"+matrixLayout().cols:id;",
    " const name=\"lpa_\"+graphName+\"_\"+(raw?\"raw\":\"bic\")+\"_\"+exportW+\"x\"+exportH;",
    " if(type===\"svg\"){download(serial,name+\".svg\",\"image/svg+xml;charset=utf-8\");return;}",
    " if(exportW*exportH>32000000){status(\"PNG는 최대 32메가픽셀까지 지원합니다. 크기를 줄이거나 SVG로 저장하세요.\");return;}",
    " const u=URL.createObjectURL(new Blob([serial],{type:\"image/svg+xml;charset=utf-8\"})),img=new Image();",
    " img.onload=()=>{try{",
    "   const c=document.createElement(\"canvas\");c.width=exportW;c.height=exportH;",
    "   const ctx=c.getContext(\"2d\");if(!ctx)throw Error(\"canvas unavailable\");",
    "   ctx.fillStyle=\"white\";ctx.fillRect(0,0,c.width,c.height);ctx.drawImage(img,0,0,c.width,c.height);",
    "   c.toBlob(blob=>{if(blob)download(blob,name+\".png\",\"image/png\");else status(\"PNG 생성 실패. 크기를 줄이거나 SVG를 이용하세요.\");},\"image/png\");",
    " }catch(e){status(\"PNG 생성 실패. SVG 저장을 이용하세요.\");}finally{URL.revokeObjectURL(u);}};",
    " img.onerror=()=>{URL.revokeObjectURL(u);status(\"PNG 생성 실패. SVG 저장을 이용하세요.\");};img.src=u;",
    "}",
    "// Graph editing and export state. Stored in downloaded HTML, not in the R result.",
    "const graphRecipes={};",
    "const graphTitles={allchart:\"공분산 모형별 BIC 변화\",rowchart:\"프로파일 수별 최적 BIC\",researchchart:\"연구자 지정 모형 비교\",rankchart:\"상위 후보의 ΔBIC\",matrixchart:\"선택한 공분산 그래프 병합\"};",
    "const graphSettings=Object.create(null);",
    "const incomingSettings=D.graphSettings&&typeof D.graphSettings===\"object\"?D.graphSettings:{};",
    "const clampNum=(v,lo,hi,fallback)=>Number.isFinite(Number(v))?Math.max(lo,Math.min(hi,Math.round(Number(v)))):fallback;",
    "const matrix={cols:clampNum(D.matrix?.cols,1,6,2),rows:clampNum(D.matrix?.rows,1,20,2),selected:Array.isArray(D.matrix?.selected)?[...new Set(D.matrix.selected)].filter(m=>D.models.includes(m)):[]};",
    "let activeGraph=null,previewZoom=0.5,dragState=null,editorOffset={x:0,y:0};",
    "function validGraph(id){return typeof graphRecipes[id]===\"function\";}",
    "function svgSize(markup){const m=String(markup).match(/viewBox=\"0 0 ([\\d.]+) ([\\d.]+)\"/);return m?{w:Number(m[1]),h:Number(m[2])}:null;}",
    "const styleKeys=[\"font\",\"numeric\",\"line\",\"point\"];",
    "const styleLimits={font:[70,160],numeric:[50,200],line:[50,300],point:[50,300]};",
    "function lineGraph(id){return id===\"allchart\"||id===\"rowchart\"||id===\"matrixchart\"||/^mini[0-9]+$/.test(id);}",
    "function graphValues(id){",
    " if(id===\"allchart\")return rows.map(r=>r.b);",
    " if(id===\"rowchart\")return D.G.flatMap(g=>groupBest(g).slice(0,1).map(r=>r.b));",
    " if(id===\"matrixchart\"){const chosen=matrixLayout().chosen;return rows.filter(r=>chosen.includes(r.m)).map(r=>r.b);}",
    " if(/^mini[0-9]+$/.test(id))return rows.filter(r=>r.m===D.models[Number(id.slice(4))]).map(r=>r.b);",
    " return [];",
    "}",
    "function graphDomain(id,st){",
    " const custom=manualDomain(st?.yAxis);",
    " if(custom)return custom;",
    " if(id===\"matrixchart\")return matrixDomain(matrixLayout().chosen);",
    " const values=graphValues(id);",
    " return values.length?autoLineDomain(values,id===\"allchart\"):null;",
    "}",
    "function graphBase(id,style=100){",
    " if(!validGraph(id))return \"\";",
    " const v=typeof style===\"number\"?{font:style}:style;",
    " const factors=Object.fromEntries(styleKeys.map(k=>[k,(Number.isFinite(Number(v?.[k]))?Number(v[k]):100)/100]));",
    " if(lineGraph(id)){",
    "  factors.plotScale=clampNum(v?.plotScale,50,300,100)/100;",
    "  factors.yDomain=manualDomain(v?.yAxis);",
    " }",
    " return graphRecipes[id](factors);",
    "}",
    "function getSettings(id){",
    " if(graphSettings[id])return graphSettings[id];",
    " const size=svgSize(graphBase(id,100));if(!size)return null;",
    " const saved=incomingSettings[id]||{};",
    " return graphSettings[id]={w:clampNum(saved.w,200,8000,Math.min(8000,Math.round(size.w*2))),h:clampNum(saved.h,150,8000,Math.min(8000,Math.round(size.h*2))),font:clampNum(saved.font,70,160,100),numeric:clampNum(saved.numeric,50,200,100),line:clampNum(saved.line,50,300,100),point:clampNum(saved.point,50,300,100),plotScale:clampNum(saved.plotScale,50,300,100),yAxis:validAxis(saved.yAxis)?{lo:saved.yAxis.lo,hi:saved.yAxis.hi,step:saved.yAxis.step}:null,lock:typeof saved.lock===\"boolean\"?saved.lock:false,manual:saved.manual===true};",
    "}",
    "function registerGraph(id,title,recipe){graphRecipes[id]=recipe;graphTitles[id]=title;refreshGraph(id);}",
    "function graphBox(markup,w,h,x=0,y=0){",
    " // Nested vector: exact export canvas dimensions, preserving aspect ratio and avoiding distortion.",
    " if(!svgSize(markup))return \"\";",
    " return markup.replace(/^<svg\\b([^>]*)>/,(_,a)=>{",
    "   a=a.replace(/\\s(?:width|height|x|y|preserveAspectRatio)=\"[^\"]*\"/g,\"\");",
    "   return '<svg'+a+' x=\"'+x+'\" y=\"'+y+'\" width=\"'+w+'\" height=\"'+h+'\" preserveAspectRatio=\"xMidYMid meet\">';",
    " });",
    "}",
    "function sizedSvg(markup,w,h,label){",
    " return '<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"'+w+'\" height=\"'+h+'\" viewBox=\"0 0 '+w+' '+h+'\" role=\"img\" aria-label=\"'+esc(label)+'\"><rect width=\"100%\" height=\"100%\" fill=\"white\"/>'+graphBox(markup,w,h)+'</svg>';",
    "}",
    "function exportMarkup(id){",
    " const st=getSettings(id);if(!st)return \"\";",
    " const source=graphBase(id,st);",
    " return svgSize(source)?sizedSvg(source,st.w,st.h,graphTitles[id]||id):\"\";",
    "}",
    "function refreshGraph(id){",
    " const node=$(id);if(!node)return;",
    " const markup=exportMarkup(id);",
    " node.innerHTML=markup||'<p class=\"muted\">추정 가능한 BIC 없음</p>';",
    "}",
    "function matrixLayout(cellHeight=230){",
    " const chosen=matrix.selected.filter(m=>validGraph(\"mini\"+D.models.indexOf(m))&&svgSize(graphBase(\"mini\"+D.models.indexOf(m),100)));",
    " const cols=matrix.cols,rows=Math.max(matrix.rows,Math.ceil(chosen.length/cols));",
    " const gap=14,pad=14,cellW=410,cellH=cellHeight;",
    " return {chosen,cols,rows,gap,pad,cellW,cellH,w:cols*cellW+(cols-1)*gap+2*pad,h:rows*cellH+(rows-1)*gap+2*pad};",
    "}",
    "// Derive one padded, rounded Y-axis from all successful fits of the selected models.",
    "// Work in conventional BIC coordinates and reflect the axis for raw=TRUE, so",
    "// changing the display convention never changes candidates, rankings or intervals.",
    "function matrixDomain(chosen){",
    " const values=rows.filter(r=>chosen.includes(r.m)).map(r=>-r.b);",
    " if(!values.length)return null;",
    " const minV=Math.min(...values),maxV=Math.max(...values);",
    " const span=maxV-minV||Math.max(1,Math.abs(minV)*.02);",
    " const paddedLo=minV-span*.05,paddedHi=maxV+span*.05;",
    " const target=(paddedHi-paddedLo)/4;",
    " const unit=10**Math.floor(Math.log10(target));",
    " const step=([1,2,2.5,5,10].find(v=>v*unit>=target)||10)*unit;",
    " const first=Math.floor(paddedLo/step),last=Math.ceil(paddedHi/step);",
    " const clean=v=>Object.is(v,-0)?0:v;",
    " const normal=Array.from({length:last-first+1},(_,i)=>clean((first+i)*step));",
    " const ticks=raw?normal.map(v=>clean(-v)).reverse():normal;",
    " return {lo:ticks[0],hi:ticks[ticks.length-1],ticks,step};",
    "}",
    "function matrixSource(factors){",
    " const a=matrixLayout();if(!a.chosen.length)return \"\";",
    " const yDomain=factors.yDomain||matrixDomain(a.chosen);",
    " const panels=a.chosen.map(m=>{",
    "  const id=\"mini\"+D.models.indexOf(m),st=getSettings(id);",
    "  const style=Object.fromEntries(styleKeys.map(k=>[k,Math.max(35,Math.min(k===\"font\"||k===\"numeric\"?220:400,(st?.[k]||100)*(factors[k]||1)))/100]));",
    "  return {id,style};",
    " });",
    " // Same viewBox, margins and plot height guarantee the same pixels per BIC unit.",
    " const layoutStyle=Object.fromEntries(styleKeys.map(k=>[k,Math.max(...panels.map(p=>p.style[k]))]));",
    " const details=panels.map(({id,style})=>graphRecipes[id]({...style,yDomain,layoutStyle,plotScale:factors.plotScale||1}));",
    " // Preserve horizontal scale and equal plot rectangles; expand the entire row when plot height grows.",
    " // The default 230px cell height is retained for the standard 390x210 mini plot.",
    " const size=svgSize(details[0]);",
    " const cellH=Math.max(120,Math.ceil(size.h*(a.cellW-8)/size.w)+13);",
    " const b=matrixLayout(cellH);",
    " let markup=\"\";",
    " details.forEach((detail,i)=>{",
    "   const x=b.pad+(i%b.cols)*(b.cellW+b.gap),y=b.pad+Math.floor(i/b.cols)*(b.cellH+b.gap);",
    "   markup+='<rect x=\"'+x+'\" y=\"'+y+'\" width=\"'+b.cellW+'\" height=\"'+b.cellH+'\" rx=\"4\" fill=\"white\" stroke=\"#dbe3eb\"/>'+graphBox(detail,b.cellW-8,b.cellH-8,x+4,y+4);",
    " });",
    " return svg(b.w,b.h,markup,\"Selected BIC graphs · \"+b.rows+\" × \"+b.cols+\" · shared Y-axis\");",
    "}",
    "function refreshMatrix(){",
    " const a=matrixLayout();",
    " $(\"matrixcols\").value=String(matrix.cols);$(\"matrixrows\").value=String(matrix.rows);",
    " $(\"matrixinfo\").textContent=a.chosen.length+\"개 선택 · \"+a.rows+\"행 × \"+a.cols+\"열\"+(a.rows>matrix.rows?\" (초과 선택 자동 행 추가)\":\"\")+(a.chosen.length?\" · \"+a.chosen.join(\" → \"):\"\");",
    " if(a.chosen.length){",
    "  const domain=graphDomain(\"matrixchart\",getSettings(\"matrixchart\")),axisNumber=v=>Number(v.toPrecision(12)).toString();",
    "  $(\"matrixinfo\").textContent+=\" · 공통 Y축: \"+axisNumber(domain.lo)+\" ~ \"+axisNumber(domain.hi)+\" (간격 \"+axisNumber(domain.step)+\")\";",
    " }",
    " $(\"matrixedit\").disabled=!a.chosen.length;$(\"matrixpng\").disabled=!a.chosen.length;$(\"matrixsvg\").disabled=!a.chosen.length;",
    " if(!a.chosen.length){$(\"matrixchart\").innerHTML='<p class=\"empty-merge\">아래 모형 카드에서 그래프를 선택하면 병합 미리보기가 표시됩니다.</p>';return;}",
    " if(graphSettings.matrixchart&&!graphSettings.matrixchart.manual){",
    "   const st=graphSettings.matrixchart,size=svgSize(graphBase(\"matrixchart\",st));if(size){st.w=Math.min(8000,Math.round(size.w*2));st.h=Math.min(8000,Math.round(size.h*2));}",
    " }",
    " refreshGraph(\"matrixchart\");",
    "}",
    "function toggleModel(m,checked){",
    " if(!D.models.includes(m))return;",
    " if(checked&&!matrix.selected.includes(m))matrix.selected.push(m);",
    " if(!checked)matrix.selected=matrix.selected.filter(x=>x!==m);",
    " updateSelectionBadges();refreshMatrix();",
    "}",
    "function selectModels(all){",
    " matrix.selected=all?D.models.filter((m,i)=>validGraph(\"mini\"+i)&&svgSize(graphBase(\"mini\"+i,100))):[];",
    " updateSelectionBadges();refreshMatrix();",
    "}",
    "function updateSelectionBadges(){",
    " D.models.forEach((m,i)=>{",
    "  const c=$(\"selmini\"+i),b=$(\"order\"+i),index=matrix.selected.indexOf(m);",
    "  if(c)c.checked=index>=0;if(b){b.textContent=index>=0?String(index+1):\"\";b.hidden=index<0;}",
    " });",
    "}",
    "function setMatrix(key,val){",
    " if(key===\"cols\")matrix.cols=clampNum(val,1,6,2);",
    " if(key===\"rows\")matrix.rows=clampNum(val,1,20,2);",
    " refreshMatrix();",
    "}",
    "function editorZoomFit(){",
    " const st=getSettings(activeGraph);if(!st)return;",
    " const stage=$(\"editorStage\");",
    " const stageH=stage.clientHeight||Math.max(180,window.innerHeight-260);",
    " previewZoom=Math.max(.01,Math.min(4,Math.max(1,stage.clientWidth-48)/st.w,Math.max(1,stageH-48)/st.h));",
    " stage.scrollTop=0;stage.scrollLeft=0;",
    " editorOffset={x:0,y:0};paintEditor(true);",
    "}",
    "function editorZoomWidth(){",
    " const st=getSettings(activeGraph);if(!st)return;const stage=$(\"editorStage\");",
    " previewZoom=Math.max(.01,Math.min(4,Math.max(1,stage.clientWidth-48)/st.w));stage.scrollLeft=0;stage.scrollTop=0;editorOffset={x:0,y:0};paintEditor(false);",
    "}",
    "function previewStep(factor){",
    " if(!activeGraph)return;previewZoom=Math.max(.01,Math.min(4,previewZoom*factor));editorOffset={x:0,y:0};paintEditor(false);",
    "}",
    "function paintEditor(updateInputs=true){",
    " const st=getSettings(activeGraph);if(!st)return;",
    " const frame=$(\"editorFrame\");",
    " frame.style.width=Math.max(1,st.w*previewZoom)+\"px\";frame.style.height=Math.max(1,st.h*previewZoom)+\"px\";",
    " frame.style.left=editorOffset.x+\"px\";frame.style.top=editorOffset.y+\"px\";",
    " $(\"editorImage\").innerHTML=exportMarkup(activeGraph);",
    " if(updateInputs){",
    "  $(\"editWidth\").value=st.w;$(\"editHeight\").value=st.h;$(\"editLock\").checked=st.lock;",
    "  for(const k of styleKeys)$(\"edit\"+k[0].toUpperCase()+k.slice(1)).value=st[k];",
    " }",
    " for(const k of styleKeys)$(k+\"Value\").textContent=st[k]+\"%\";",
    " const isBar=activeGraph===\"researchchart\"||activeGraph===\"rankchart\";",
    " for(const id of [\"editPoint\",\"pointMinus\",\"pointPlus\"])$(id).disabled=isBar;",
    " $(\"plotControl\").hidden=isBar;$(\"axisControls\").hidden=isBar;",
    " if(!isBar){",
    "  $(\"editPlotScale\").value=st.plotScale;$(\"plotScaleValue\").textContent=st.plotScale+\"%\";",
    "  const domain=graphDomain(activeGraph,st);",
    "  if(domain){",
    "   if(updateInputs){$(\"axisMin\").value=Number(domain.lo.toPrecision(15));$(\"axisMax\").value=Number(domain.hi.toPrecision(15));$(\"axisStep\").value=Number(domain.step.toPrecision(15));}",
    "   const n=graphValues(activeGraph).filter(b=>{const v=raw?b:-b;return v<domain.lo||v>domain.hi;}).length;",
    "   $(\"axisMode\").textContent=(st.yAxis?\"수동 Y축\":\"자동 Y축\")+(activeGraph===\"matrixchart\"?\" · 모든 선택 패널 공통\":\"\")+(n?\" · 범위 밖 \"+n+\"개 점은 그래프에서 숨겨짐 (표·순위 유지)\":\"\")+\" · 최솟값~최댓값을 1~20개 동일 간격으로 설정할 수 있습니다.\";",
    "  }",
    " }",
    " $(\"editorSize\").textContent=st.w+\" × \"+st.h+\" px · 미리보기 \"+Math.round(previewZoom*100)+\"%\";",
    "}",
    "function openEditor(id){",
    " const st=getSettings(id);if(!st){status(\"편집할 그래프가 없습니다.\");return;}",
    " activeGraph=id;dragState=null;editorOffset={x:0,y:0};",
    " $(\"editorTitle\").textContent=graphTitles[id]||id;$(\"editorStatus\").textContent=\"\";",
    " const dialog=$(\"graphEditor\");if(!dialog.open)dialog.showModal();",
    " editorZoomFit();",
    "}",
    "function closeEditor(){",
    " if(activeGraph){refreshGraph(activeGraph);if(activeGraph===\"matrixchart\"||activeGraph.startsWith(\"mini\"))refreshMatrix();}",
    " activeGraph=null;dragState=null;if($(\"graphEditor\").open)$(\"graphEditor\").close();",
    "}",
    "function setEditorLock(checked){const st=getSettings(activeGraph);if(st)st.lock=checked;}",
    "function applyDimensions(st,w,h,axis,lock=st.lock){",
    " const oldW=st.w,oldH=st.h;",
    " w=clampNum(w,200,8000,oldW);h=clampNum(h,150,8000,oldH);",
    " if(lock){const ratio=oldW/oldH;let scale=axis===\"h\"?h/oldH:w/oldW;",
    "    if(axis===\"both\")scale=Math.abs(w-oldW)/oldW>=Math.abs(h-oldH)/oldH?w/oldW:h/oldH;",
    "    scale=Math.max(Math.max(200/oldW,150/oldH),Math.min(scale,Math.min(8000/oldW,8000/oldH)));",
    "    w=Math.round(oldW*scale);h=Math.round(w/ratio);h=clampNum(h,150,8000,oldH);",
    " }",
    " st.w=w;st.h=h;st.manual=true;",
    "}",
    "function editorDimension(axis,val){",
    " const st=getSettings(activeGraph);if(!st)return;",
    " if(String(val).trim()===\"\"){paintEditor();return;}",
    " applyDimensions(st,axis===\"w\"?val:st.w,axis===\"h\"?val:st.h,axis);",
    " editorOffset={x:0,y:0};paintEditor();",
    "}",
    "function editorStyle(key,val){",
    " const st=getSettings(activeGraph);if(!st||!styleKeys.includes(key))return;",
    " if(key===\"point\"&&(activeGraph===\"researchchart\"||activeGraph===\"rankchart\"))return;",
    " const [lo,hi]=styleLimits[key];st[key]=clampNum(val,lo,hi,100);paintEditor();",
    "}",
    "function styleStep(key,d){const st=getSettings(activeGraph);if(st&&styleKeys.includes(key))editorStyle(key,st[key]+d);}",
    "function resizeNaturalHeight(st,before,after){",
    " if(!before||!after||before.h===after.h)return;",
    " // Grow the real canvas along with the plot while preserving its current horizontal scale.",
    " const scale=Math.min(st.w/before.w,st.h/before.h);",
    " st.h=clampNum(st.h+(after.h-before.h)*scale,150,8000,st.h);",
    "}",
    "function editorPlotScale(val){",
    " const st=getSettings(activeGraph);if(!st||!lineGraph(activeGraph))return;",
    " const before=svgSize(graphBase(activeGraph,st));",
    " st.plotScale=clampNum(val,50,300,100);",
    " const after=svgSize(graphBase(activeGraph,st));",
    " resizeNaturalHeight(st,before,after);",
    " editorOffset={x:0,y:0};paintEditor();",
    "}",
    "function plotStep(d){const st=getSettings(activeGraph);if(st)editorPlotScale(st.plotScale+d);}",
    "function editorApplyAxis(lo=$(\"axisMin\").value,hi=$(\"axisMax\").value,step=$(\"axisStep\").value){",
    " const st=getSettings(activeGraph);if(!st||!lineGraph(activeGraph))return false;",
    " if([lo,hi,step].some(v=>String(v).trim()===\"\")){$(\"axisMode\").textContent=\"Y축 최솟값, 최댓값 및 간격을 입력하세요.\";return false;}",
    " lo=Number(lo);hi=Number(hi);step=Number(step);",
    " const spec=raw?{lo:-hi,hi:-lo,step}:{lo,hi,step};",
    " if(!validAxis(spec)){$(\"axisMode\").textContent=\"최댓값은 최솟값보다 커야 하며, 양의 간격으로 범위를 1~20개 동일 구간으로 나누어야 합니다.\";return false;}",
    " const before=svgSize(graphBase(activeGraph,st));st.yAxis=spec;",
    " resizeNaturalHeight(st,before,svgSize(graphBase(activeGraph,st)));paintEditor();return true;",
    "}",
    "function editorAutoAxis(){",
    " const st=getSettings(activeGraph);if(!st||!lineGraph(activeGraph))return;",
    " const before=svgSize(graphBase(activeGraph,st));st.yAxis=null;",
    " resizeNaturalHeight(st,before,svgSize(graphBase(activeGraph,st)));paintEditor();",
    "}",
    "function editorFont(val){editorStyle(\"font\",val);}",
    "function fontStep(d){styleStep(\"font\",d);}",
    "function resetEditor(){",
    " const id=activeGraph,st=getSettings(id),size=svgSize(graphBase(id,100));if(!st||!size)return;",
    " st.w=Math.min(8000,Math.round(size.w*2));st.h=Math.min(8000,Math.round(size.h*2));for(const k of styleKeys)st[k]=100;st.plotScale=100;st.yAxis=null;st.manual=false;st.lock=false;editorZoomFit();",
    "}",
    "function startResize(event,edge){",
    " if(!activeGraph||event.button!==0)return;",
    " event.preventDefault();const st=getSettings(activeGraph),handle=event.currentTarget;",
    " dragState={edge,x:event.clientX,y:event.clientY,w:st.w,h:st.h,offset:{...editorOffset},id:event.pointerId,handle};",
    " if(handle.setPointerCapture)handle.setPointerCapture(event.pointerId);",
    "}",
    "function moveResize(event){",
    " if(!dragState||event.pointerId!==dragState.id)return;",
    " event.preventDefault();const d=dragState,st=getSettings(activeGraph),dx=(event.clientX-d.x)/previewZoom,dy=(event.clientY-d.y)/previewZoom;",
    " const horiz=/[ew]/.test(d.edge),vert=/[ns]/.test(d.edge);",
    " const w=d.w+(horiz?(d.edge.includes(\"w\")?-dx:dx):0),h=d.h+(vert?(d.edge.includes(\"n\")?-dy:dy):0);",
    " // Always use the starting dimensions (prevents cumulative rounding drift).",
    " st.w=d.w;st.h=d.h;applyDimensions(st,w,h,horiz&&vert?\"both\":horiz?\"w\":\"h\");",
    " editorOffset={x:d.offset.x+(d.edge.includes(\"w\")?(d.w-st.w)*previewZoom:0),y:d.offset.y+(d.edge.includes(\"n\")?(d.h-st.h)*previewZoom:0)};",
    " paintEditor();",
    "}",
    "function endResize(event){",
    " if(!dragState||event.pointerId!==dragState.id)return;",
    " const d=dragState;dragState=null;if(d.handle.hasPointerCapture?.(event.pointerId))d.handle.releasePointerCapture(event.pointerId);",
    " // Keep the adjusted canvas in the scrollable area after an edge is released.",
    " editorOffset={x:0,y:0};paintEditor();",
    "}",
    "function editorDownload(type){if(activeGraph)saveGraph(activeGraph,type);}",
    "function onEditorClosed(){if(activeGraph){const id=activeGraph;activeGraph=null;dragState=null;refreshGraph(id);if(id===\"matrixchart\"||id.startsWith(\"mini\"))refreshMatrix();}}",
    "",
    "render();",
    "</script></body></html>"
  ), collapse = "\n")
  html <- sub("__PAYLOAD__", payload, template, fixed = TRUE)
  html <- sub("__RAW_PRINT__", raw_print, html, fixed = TRUE)
  # Generate a temporary HTML file; use HTML Save to preserve it permanently.
  path <- tempfile("lpa_modelfit_", fileext = ".html")
  writeLines(enc2utf8(html), path, useBytes = TRUE)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}


# lpa_explore_modelfit <- function(df, n_profiles_range = 1:9, #profile n
#                                modelNames =c("EEV","EEI","EEE","EII")) {
#   library(tidyverse, warn.conflicts = FALSE)
#   library(mclust)
#   library(hrbrthemes) #Additional Themes and Theme Components for 'ggplot2'
#
#   x <- mclustBIC(df, G = n_profiles_range, modelNames = modelNames)
#   y <- x %>%
#     as.data.frame.matrix() %>%
#     rownames_to_column("n_profiles") %>%
#     rename(`[EEV:ellipsoidal, equal volume and equal shape]`=EEV,
#            `[EEI:diagonal, equal volume and shape]` = EEI,
#            # `diagonal, varying volume and shape` = VVI,
#            `[EEE:ellipsoidal, equal volume, shape, and orientation]` = EEE,
#            # `ellipsoidal, varying volume, shape, and orientation` = VVV
#            `[EII:spherical, equal volume]` = EII
#     )
#
#   y
# }
