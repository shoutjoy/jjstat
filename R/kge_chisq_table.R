#' Chi-square independence test with an optional HTML report
#'
#' Performs a Pearson chi-square test, computes cell diagnostics and effect
#' sizes, and optionally opens a standalone, offline HTML report.
#' @param dataset Data frame of observations, or a frequency matrix/table.
#' @param v1,v2 Row and column variable names for raw data.
#' @param title Report title.
#' @param type Output component; defaults to the full result (res2).
#' @param digits Number of decimal places in displayed tables.
#' @param yadd Extra horizontal space for plot labels.
#' @param Ncol Number of facet columns.
#' @param trans Transpose the contingency table before analysis.
#' @param simple Use a single significance star for significant cells.
#' @param ko Use Korean plot and report labels.
#' @param simulate.p.value Use Monte Carlo simulation for the overall test.
#' @param correct Apply Yates correction for a 2 by 2 table.
#' @param size_bartext,strip_size,axis_size,text_size Plot text sizes.
#' @param xlab,ylab Optional plot axis labels.
#' @param cramer Effect size shown in summary: adjust or raw.
#' @param raw TRUE for individual records; FALSE for frequency tables.
#' @param p.adjust.method Cellwise p-value adjustment method.
#' @param B Number of Monte Carlo replicates.
#' @param alpha Significance threshold.
#' @param web Open a standalone HTML report in the default browser.
#' @param web_file Optional HTML output path; NULL uses a temporary file.
#' @return A list or selected component. With web=TRUE, the returned object
#'   has a web_file attribute; the report contains the complete analysis.
#' @references Bergsma, W. (2013). A bias-correction for Cramer's V and
#'   Tschuprow's T. Journal of the Korean Statistical Society, 42, 323-328.
#' @importFrom rlang .data
#' @export
#' @examples
#' kge_chisq_table(mtcars, "am", "cyl")
#' kge_chisq_table(mtcars, "am", "cyl", type = "chisq_test")
#' kge_chisq_table(matrix(c(12, 8, 5, 20), 2), raw = FALSE)
#' \dontrun{
#' kge_chisq_table(mtcars, "am", "cyl", web = TRUE)
#' kge_chisq_table(mtcars, "am", "cyl", simulate.p.value = TRUE,
#'                 web = TRUE, web_file = "chisq_report.html")
#' }
kge_chisq_table <- function(dataset, v1 = "a1", v2 = "성조",
  title = "Table", type = "res2", digits = 3, yadd = 0.4,
  Ncol = NULL, trans = FALSE, simple = FALSE, ko = TRUE,
  simulate.p.value = FALSE, correct = FALSE, size_bartext = 5,
  strip_size = 16, axis_size = 16, text_size = 13,
  xlab = NULL, ylab = NULL, cramer = "adjust", raw = TRUE,
  p.adjust.method = "holm", B = 10000, alpha = 0.05,
  web = FALSE, web_file = NULL) {
  # 1. 원자료와 빈도표를 동일한 행렬 구조로 변환한다.
  stopifnot(is.logical(web), length(web) == 1L, !is.na(web),
    length(digits) == 1L, is.finite(digits), digits >= 0, digits <= 15,
    digits == floor(digits), alpha > 0, alpha < 1)
  cramer <- match.arg(cramer, c("adjust", "raw"))
  p.adjust.method <- match.arg(p.adjust.method, stats::p.adjust.methods)
  missing_n <- NA_integer_
  if (raw) {
    if (!is.data.frame(dataset) || !all(c(v1,v2) %in% names(dataset)) || v1 == v2)
      stop("Specify two distinct variables in a data frame.")
    keep <- stats::complete.cases(dataset[, c(v1,v2), drop=FALSE])
    missing_n <- sum(!keep)
    obs <- table(dataset[[v1]][keep], dataset[[v2]][keep],
                 dnn = c(v1,v2))
  } else {
    if (length(dim(dataset)) != 2L) stop("A two-dimensional frequency table is required.")
    obs <- as.matrix(dataset)
  }
  if (!is.numeric(obs) || any(!is.finite(obs)) || any(obs < 0) || any(obs != floor(obs)))
    stop("Frequencies must be finite nonnegative integers.")
  obs <- matrix(as.numeric(obs), nrow(obs), ncol(obs), dimnames=dimnames(obs))
  if (is.null(rownames(obs))) rownames(obs) <- seq_len(nrow(obs))
  if (is.null(colnames(obs))) colnames(obs) <- seq_len(ncol(obs))
  obs <- obs[rowSums(obs)>0, colSums(obs)>0, drop=FALSE]
  if (min(dim(obs)) < 2) stop("At least two nonempty rows and columns are required.")
  if (trans) obs <- t(obs)
  # 2. 전체 독립성 검정과 기대빈도 진단을 수행한다.
  fit <- stats::chisq.test(obs, correct=correct,
                          simulate.p.value=simulate.p.value, B=B)
  e <- fit$expected; n <- sum(obs); r <- nrow(obs); k <- ncol(obs)
  ratio <- obs/e
  pearson <- sum((obs-e)^2/e)
  V <- sqrt(pearson/(n*min(r-1,k-1)))
  den <- min(r-1-(r-1)^2/(n-1), k-1-(k-1)^2/(n-1))
  Va <- if (den>0) sqrt(max(0,pearson/n-(r-1)*(k-1)/(n-1))/den) else NA_real_
  assumption <- data.frame(N=n, Missing=missing_n, Min_expected=min(e),
    Cells_below_5=sum(e<5), Percent_below_5=100*mean(e<5),
    Cells_below_1=sum(e<1), Approximation_OK=all(e>=1)&&mean(e<5)<=.2)
  # 3. 조정 표준화 잔차의 양측 검정 및 다중비교 보정을 수행한다.
  p <- 2*stats::pnorm(-abs(fit$stdres))
  pa <- matrix(stats::p.adjust(as.vector(p), method=p.adjust.method),r,k,dimnames=dimnames(obs))
  stars <- if (simple) ifelse(pa<alpha,"*","") else
    ifelse(pa<.001,"***",ifelse(pa<.01,"**",ifelse(pa<.05,"*","")))
  cells <- data.frame(Row=rep(rownames(obs),k), Column=rep(colnames(obs),each=r),
    Observed=c(obs), Expected=c(e), Ratio=c(ratio), Residual=c(fit$residuals),
    Std_residual=c(fit$stdres), p_raw=c(p), p_adjusted=c(pa), Significant=c(pa<alpha), Sig=c(stars))
  row_pct <- 100*prop.table(obs,1); col_pct <- 100*prop.table(obs,2)
  total_pct <- 100*prop.table(obs)
  margin <- addmargins(as.table(obs))
  sig <- matrix(paste0(formatC(c(ratio),digits=digits,format="f"),c(stars)),r,k,dimnames=dimnames(obs))
  test <- data.frame(Method=fit$method, Chi_square=unname(fit$statistic),
    df=unname(fit$parameter), p=fit$p.value, N=n)
  effect <- data.frame(Cramer_V=V, Bias_corrected_V=Va)
  report <- sprintf("%s: chi-square = %.*f, df = %s, p %s, N = %s; Cramer's V = %.*f (%s).",
    fit$method,digits,unname(fit$statistic),ifelse(is.na(fit$parameter),"NA",fit$parameter),
    if (fit$p.value<.001) "< .001" else paste0("= ",formatC(fit$p.value, digits=max(3,digits),format="f")),
    n,digits,if(cramer=="adjust") Va else V,cramer)
  # 4. 기존 helper의 pivot_longer 경로를 사용하지 않고 그래프를 생성한다.
  g <- ggplot2::ggplot(cells, ggplot2::aes(x=.data$Ratio,y=.data$Column,fill=.data$Ratio>=1))+
    ggplot2::geom_col(width=.65)+ggplot2::geom_vline(xintercept=1,linetype=2)+
    ggplot2::geom_text(ggplot2::aes(label=.data$Sig),hjust=-.2,size=size_bartext)+
    ggplot2::facet_wrap(~Row,ncol=Ncol)+
    ggplot2::scale_fill_manual(values=c("TRUE"="#2563a6","FALSE"="#c45c48"),guide="none")+
    ggplot2::scale_x_continuous(expand=ggplot2::expansion(mult=c(0,.05),add=c(0,yadd)))+
    ggplot2::labs(x=if(is.null(xlab)) if(ko) "관측/기대빈도 비율" else "Observed / Expected" else xlab,
      y=if(is.null(ylab)) NULL else ylab)+ggplot2::theme_minimal(base_size=text_size)+
    ggplot2::theme(strip.text=ggplot2::element_text(size=strip_size),axis.text=ggplot2::element_text(size=axis_size))
  # 5. 보고서와 반환 객체에서 동일한 분석 결과를 사용한다.
  as_df <- function(x) data.frame(Category=rownames(x),as.data.frame.matrix(x),check.names=FALSE)
  md <- function(x) paste(knitr::kable(x,format="pipe",digits=digits,row.names=FALSE),collapse="\n")
  margin_df <- as_df(as.matrix(margin)); sig_df <- as_df(sig)
  res <- list(data_graph=cells, contigency_table_margin=margin,
    contigency_table=margin, observed=obs,expected=e,row_percent=row_pct,
    col_percent=col_pct,total_percent=total_pct,CRAMER_V=V,CRAMER_V.adusted=Va,
    CRAMER_V.adjusted=Va,effect_size=effect,assumption=assumption,chi_table=ratio,
    chi_table_sig_each_variable=sig,residual=fit$residuals,std_residual=fit$stdres,
    p_raw=p,p_adjusted=pa,cell_test=cells,g=g,contigency_table_md=md(margin_df),
    chi_table_md=md(sig_df),chisq_test_overall=fit,chisq_df=test,chisq_report_overall=report)
  outputs <- c(res,list(ct=obs,df=as.data.frame(as.table(obs)),margin=margin,
    chisq_test=fit,chisq_report=report,chisq_report_overal=report,res2=res,
    res1=list(chisq_test=fit,margin=md(margin_df),chi_table=ratio,chi_table_md=md(sig_df)),
    res3=list(crosstable=margin,chisq_test=fit,chisq_report=report,chi_table=ratio,chi_table_md=md(sig_df))))
  if (!type %in% names(outputs)) stop("Unknown type: ",type)
  out <- outputs[[type]]
  # 6. 선택된 반환 타입과 관계없이 웹에는 전체 분석을 출력한다.
  if (web) {
    labels <- if(ko) c("전체 독립성 검정","효과크기","기대빈도 가정 점검","교차빈도표",
      "기대빈도","행 백분율 (%)","열 백분율 (%)","전체 백분율 (%)","관측/기대 비율과 유의성","셀별 잔차 및 사후검정") else
      c("Overall test","Effect size","Assumption diagnostics","Observed frequencies","Expected frequencies",
        "Row percentages","Column percentages","Total percentages","Observed / expected ratios","Cellwise diagnostics")
    tables <- stats::setNames(list(test,effect,assumption,margin_df,as_df(e),as_df(row_pct),
      as_df(col_pct),as_df(total_pct),sig_df,cells),labels)
    note <- if(ko) paste0("셀별 p값은 조정 표준화 잔차의 정규근사이며 ",p.adjust.method,
      " 보정을 적용하였다. 기대빈도 기준을 충족하지 못하면 전체 검정에 Monte Carlo 또는 Fisher 검정을 고려한다. Monte Carlo 검정도 셀별 근사 p값을 정확검정으로 바꾸지 않는다.") else
      paste0("Cellwise p-values use asymptotic adjusted residuals with ",p.adjust.method," correction. Sparse cells require caution; Monte Carlo or Fisher testing may be considered for the overall test.")
    path <- .kge_chisq_web(tables,g,title,report,note,digits,ko,web_file)
    attr(out,"web_file") <- path
    message("HTML report: ",path)
    tryCatch(utils::browseURL(path),error=function(e) warning("Open the HTML file manually: ",conditionMessage(e)))
  }
  out
}

# 내부 함수: 외부 서버와 CDN 없이 동작하는 단일 HTML 보고서를 생성한다.
.kge_chisq_web <- function(tables,g,title,report,note,digits,ko,web_file) {
  esc <- function(x) as.character(htmltools::htmlEscape(as.character(x)))
  fmt <- function(x) {
    if(is.numeric(x)) { y <- formatC(x,format="f",digits=digits); y[is.na(x)] <- "NA"; y }
    else { y <- as.character(x); y[is.na(y)] <- "NA"; y }
  }
  display <- lapply(tables,function(d) {
    d[] <- lapply(names(d),function(nm) {
      x <- d[[nm]]
      if(is.numeric(x) && nm %in% c("p","p_raw","p_adjusted"))
        ifelse(is.na(x),"NA",ifelse(x<.001,"< .001",formatC(x,format="f",digits=max(3,digits))))
      else fmt(x)
    }); d
  })
  md <- paste(c(paste0("# ",title),report,note,unlist(lapply(seq_along(display),function(i)
    c(paste0("## ",names(display)[i]),paste(knitr::kable(display[[i]],format="pipe",row.names=FALSE),collapse="\n"))))),collapse="\n\n")
  sections <- vapply(seq_along(display),function(i) {
    d <- display[[i]]
    head <- paste0("<th>",esc(names(d)),"</th>",collapse="")
    rows <- vapply(seq_len(nrow(d)),function(j) paste0("<tr>",paste0("<td>",esc(unlist(d[j,,drop=FALSE],use.names=FALSE)),"</td>",collapse=""),"</tr>"),character(1))
    paste0('<section><div class="section-head"><h2>',esc(names(display)[i]),'</h2><button onclick="copyTable(this)">',if(ko) "표 복사" else "Copy table",'</button></div><div class="table-wrap"><table><thead><tr>',head,'</tr></thead><tbody>',paste(rows,collapse=""),'</tbody></table></div></section>')
  },character(1))
  # 그래프를 PNG로 저장한 후 base64로 내장하여 HTML 단독 공유를 지원한다.
  png <- tempfile(fileext=".png"); on.exit(unlink(png),add=TRUE)
  ggplot2::ggsave(png,g,width=10,height=5,dpi=150,bg="white")
  uri <- base64enc::dataURI(file=png,mime="image/png")
  css <- 'body{margin:0;background:#f2f5f9;color:#17263b;font:15px/1.65 system-ui,sans-serif}main{max-width:1180px;margin:auto;padding:28px}header{background:#142c49;color:white;padding:32px;border-radius:16px;margin-bottom:20px}h1{margin:0 0 8px;font-size:30px}h2{font-size:18px;margin:0}p{overflow-wrap:anywhere}.toolbar,.section-head{display:flex;gap:10px;flex-wrap:wrap;align-items:center}.section-head{justify-content:space-between;margin-bottom:12px}button{cursor:pointer;border:1px solid #b9c9dc;border-radius:7px;background:white;color:#193c63;padding:8px 13px;font:inherit;font-weight:600}button:hover{background:#e5eef8}section{background:white;border:1px solid #dce3eb;border-radius:12px;padding:20px;margin:16px 0}.table-wrap{overflow-x:auto}table{width:100%;border-collapse:collapse;font-variant-numeric:tabular-nums;white-space:nowrap}th,td{padding:10px 14px;text-align:right;border-bottom:1px solid #e2e8f0}th{background:#eaf0f7;color:#193c63}td:first-child,th:first-child{text-align:left}tbody tr:nth-child(even){background:#f8fafc}img{max-width:100%;height:auto}#status{position:fixed;bottom:15px;right:15px;background:#142c49;color:white;padding:8px 16px;border-radius:8px}#status:empty{display:none}@media(max-width:600px){main{padding:12px}header,section{padding:16px}}@media print{body{background:white}button,#status{display:none}main{max-width:none;padding:0}section{break-inside:avoid}header{background:white;color:black}}'
  js <- 'function notify(s){let e=document.getElementById("status");e.textContent=s;setTimeout(()=>e.textContent="",2400)}function fallback(t){let a=document.createElement("textarea");a.value=t;a.style.position="fixed";a.style.opacity="0";document.body.append(a);a.select();let ok=false;try{ok=document.execCommand("copy")}finally{a.remove()}if(!ok)throw Error("copy")}async function copyText(t){try{if(navigator.clipboard&&window.isSecureContext){try{await navigator.clipboard.writeText(t)}catch(e){fallback(t)}}else fallback(t);notify("Copied / 복사 완료")}catch(e){window.prompt("Copy manually / 직접 복사",t)}}function copyTable(b){let rows=b.closest("section").querySelectorAll("tr");copyText(Array.from(rows,r=>Array.from(r.cells,c=>c.textContent.replace(/[\\t\\r\\n]+/g," ")).join("\\t")).join("\\n"))}function saveFile(s,n,t){let u=URL.createObjectURL(new Blob([s],{type:t}));let a=document.createElement("a");a.href=u;a.download=n;document.body.append(a);a.click();a.remove();setTimeout(()=>URL.revokeObjectURL(u),1000)}function getMD(){return document.getElementById("md").value}function saveHTML(){let d=document.documentElement.cloneNode(true);d.querySelector("#status").textContent="";saveFile("<!doctype html>\\n"+d.outerHTML,"chisq_report.html","text/html;charset=utf-8")}'
  html <- paste0('<!doctype html><html lang="',if(ko) 'ko' else 'en','"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>',esc(title),'</title><style>',css,'</style></head><body><main><header><small>JJSTAT / STATISTICAL REPORT</small><h1>',esc(title),'</h1><p>',esc(report),'</p><div class="toolbar"><button onclick="saveFile(getMD(),\'chisq_report.md\',\'text/markdown;charset=utf-8\')">MD 다운로드</button><button onclick="saveHTML()">HTML 다운로드</button><button onclick="copyText(getMD())">전체 복사</button><button onclick="window.print()">인쇄 / PDF</button></div></header><section><h2>',if(ko) '분석 시 유의사항' else 'Interpretation notes','</h2><p>',esc(note),'</p></section>',paste(sections,collapse=""),'<section><h2>',if(ko) '관측/기대빈도 그래프' else 'Observed / expected plot','</h2><img alt="Observed / expected plot" src="',uri,'"></section></main><textarea hidden id="md">',esc(md),'</textarea><div id="status" role="status" aria-live="polite"></div><script>',js,'</script></body></html>')
  if(is.null(web_file)) web_file <- tempfile("jjstat_chisq_",fileext=".html")
  writeLines(enc2utf8(html),web_file,useBytes=TRUE)
  normalizePath(web_file,winslash="/",mustWork=TRUE)
}
