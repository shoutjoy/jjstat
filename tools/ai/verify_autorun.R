Sys.setlocale('LC_CTYPE','Korean_Korea.utf8')
for(file in list.files('R',pattern='^ai_.*[.]R$',full.names=TRUE)) source(file,encoding='UTF-8')
.ai_math_assets<-normalizePath('inst/assets/katex',winslash='/')
check <- function() {
  fixture<-tempfile();log<-tempfile();writeLines('AUTO_RESPONSE',fixture)
  server<-processx::process$new('node',c(normalizePath('tools/ai/verify_web_mock.cjs'),fixture,log),stdout='|',stderr='|',windows_hide_window=TRUE)
  on.exit({if(server$is_alive())server$kill();unlink(c(fixture,log))},add=TRUE)
  port<-character();for(i in 1:100){server$poll_io(100);port<-server$read_output_lines();if(length(port))break}
  stopifnot(length(port)==1)
  base<-paste0('http://127.0.0.1:',port,'/v1')
  lmstudio_setting(base_url=base,model='mock',open=FALSE)
  windows<-list();on.exit(for(w in windows)w$close(),add=TRUE)
  open<-function(...) {w<-lmstudio_window(...,launch=FALSE,history_dir=tempfile('history_'));windows[[length(windows)+1L]]<<-w;w}
  wait<-function(w) {deadline<-Sys.time()+20;repeat {s<-.ai_json_read(file.path(w$path,'state.json'));if(!is.null(s$job_id)&&!isTRUE(s$running))return(s);if(Sys.time()>deadline)stop('timeout');Sys.sleep(.05)}}
  count<-function()if(file.exists(log))length(.ai_json_read(log))else 0L
  # Same positional argument matching as head(iris) %>% lmstudio_window('...').
  w<-open(head(iris),'Explain iris variables and analyses')
  s<-wait(w);stopifnot(identical(trimws(s$markdown),'AUTO_RESPONSE'),s$status!='error',count()==1L)
  body<-.ai_json_read(log)[[1]];stopifnot(grepl('Sepal.Length',body$messages[[2]]$content,fixed=TRUE),grepl('Explain iris',body$messages[[2]]$content,fixed=TRUE))
  for(i in 1:3)jsonlite::fromJSON(paste0(sub('index.html$','',w$url),'api/state'))
  Sys.sleep(.2);stopifnot(count()==1L)
  wait(open(prompt='Prompt only'));stopifnot(count()==2L)
  wait(open(head(iris)));stopifnot(count()==3L)
  blank<-open();manual<-open(head(iris),prompt='Manual',auto_run=FALSE)
  restored<-open(head(iris),prompt='Restored',initial_response='SAVED_RESPONSE')
  empty<-open(prompt='  ')
  Sys.sleep(.3)
  for(w in list(blank,manual,restored,empty))stopifnot(!.ai_json_read(file.path(w$path,'state.json'))$running)
  stopifnot(count()==3L,.ai_json_read(file.path(restored$path,'state.json'))$markdown=='SAVED_RESPONSE')
  # Stop our mock server to deterministically exercise curl connection failure.
  server$kill();server$wait()
  failed<-wait(open(head(iris),prompt='Connection failure'))
  stopifnot(failed$finish_reason=='error',grepl('lmstudio_setting',failed$status,fixed=TRUE),grepl(sub('/v1$','',base),failed$status,fixed=TRUE))
  message<-tryCatch(ai_models('lmstudio',base_url=base),error=conditionMessage)
  stopifnot(grepl('lmstudio_setting',message,fixed=TRUE))
  cat('PASS: automatic first request once, positional prompt and data, prompt only, data only, blank/manual/restored/empty no request, configured address, generation and model-list connection guidance\n')
}
check()

