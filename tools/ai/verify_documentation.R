# Run from the package root. Add --installed to verify the active R library too.
Sys.setlocale('LC_CTYPE', 'Korean_Korea.utf8')
providers <- c('ollama', 'lmstudio', 'aistudio', 'lemonade', 'exaone')
public <- c('ai_continue', 'ai_history', 'ai_last_response', 'ai_load_model',
  'ai_models', 'ai_settings', 'ai_stop', 'ai_test_connection', 'ai_viewer',
  'ai_window', 'ai_md', paste0(c('ollama','lmstudio','aistudio','lemonade'),'_md'), as.vector(outer(providers, c('', '_setting', '_window'), paste0)))
ns_lines <- readLines('NAMESPACE')
stopifnot(all(paste0('export(', public, ')') %in% ns_lines))
stopifnot(!any(grepl('^export\\(\\.ai_', ns_lines)))
env <- new.env(parent=globalenv())
files <- list.files('R', pattern='^ai_.*[.]R$', full.names=TRUE)
internal <- character()
for(file in files) {
  source(file, local=env, encoding='UTF-8')
  lines <- readLines(file, encoding='UTF-8')
  exprs <- parse(file, keep.source=TRUE, encoding='UTF-8')
  refs <- attr(exprs, 'srcref')
  for(i in seq_along(exprs)) {
    expr <- exprs[[i]]
    if(!is.call(expr) || !identical(expr[[1]], as.name('<-')) ||
       !is.call(expr[[3]]) || !identical(expr[[3]][[1]], as.name('function'))) next
    name <- as.character(expr[[2]])
    end <- as.integer(refs[[i]])[1L]-1L
    start <- end
    while(start>1L && startsWith(lines[start-1L], "#'")) start <- start-1L
    block <- lines[start:end]
    stopifnot(startsWith(block[1L], "#'"), any(startsWith(block, "#' @return ")) || "#' @rdname ai_md" %in% block)
    if(startsWith(name, '.ai_')) {
      internal <- c(internal, name)
      stopifnot("#' @noRd" %in% block, "#' @keywords internal" %in% block)
      args <- names(expr[[3]][[2]])
      for(arg in args) stopifnot(any(startsWith(block,paste0("#' @param ",arg,' '))))
    } else stopifnot(name %in% public, "#' @export" %in% block)
  }
}
for(name in c('ai', public)) {
  path <- file.path('man',paste0(if(endsWith(name,'_md')) 'ai_md' else name,'.Rd'))
  rd <- tools::parse_Rd(path, encoding='UTF-8')
  problems <- tools::checkRd(rd, def_enc=TRUE)
  if(length(problems)) {print(name); print(problems); stop('Invalid AI help topic')}
  tags <- vapply(rd, function(x) attr(x,'Rd_tag'), character(1))
  stopifnot(all(c('\\name','\\alias','\\title','\\description') %in% tags))
  if(name=='ai') next
  stopifnot(is.function(env[[name]]), all(c('\\usage','\\value') %in% tags))
  if(!length(formals(env[[name]]))) next
  items <- Filter(function(x) identical(attr(x,'Rd_tag'),'\\item'), rd[[which(tags=='\\arguments')]])
  documented <- vapply(items, function(x) paste(unlist(x[[1L]]),collapse=''), character(1))
  if(endsWith(name,'_md') && name!='ai_md') stopifnot(all(names(formals(env[[name]])) %in% documented)) else stopifnot(setequal(names(formals(env[[name]])),documented))
}
if('--installed' %in% commandArgs(TRUE)) {
  ns <- asNamespace('jjstat')
  stopifnot(all(public %in% getNamespaceExports(ns)))
  stopifnot(!any(internal %in% getNamespaceExports(ns)))
  for(name in public) {
    stopifnot(is.function(getExportedValue('jjstat',name)))
    stopifnot(length(utils::help(name,package='jjstat'))==1L)
  }
  stopifnot(length(utils::help('ai',package='jjstat'))==1L)
  cat('PASS: installed exports and help in ',find.package('jjstat'),'\n',sep='')
}
cat('PASS: ',length(public),' public AI functions; ',length(internal),
    ' documented internal functions; valid AI help topics with complete arguments\n',sep='')
