a<-grep('^--file=',commandArgs(),value=TRUE);setwd(normalizePath(file.path(dirname(sub('^--file=','',a[1])),'..')))
source('app.R',encoding='UTF-8')
# Optional compact view is retained for reference, outside the default app.
source('R/presentation.R',encoding='UTF-8')
stopifnot(nrow(talk_plan)==9,sum(talk_plan$seconds)==600)
h<-htmltools::renderTags(ui)$html
stopifnot(length(gregexpr('data-talk-step=',h,fixed=TRUE)[[1]])==9)
stopifnot(grepl('id="talk-mode-toggle"',h,fixed=TRUE),grepl('id="story_nav"',h,fixed=TRUE),file.exists('DATA1_PRESENTATION_10MIN.md'))
stopifnot(!anyDuplicated(regmatches(h,gregexpr('id="talk_[a-z]+"',h))[[1]]))
shiny::testServer(presentation_server,{
 for(id in c('calendar','early','rq1','rq2','rq3','map','auc')){
  z<-output[[paste0('talk_',id)]];stopifnot(!is.null(z),!is.null(z$src));cat('Rendered',id,'\n')
 }
 # Presentation plots have fixed research conditions, independent of detail filters.
 a<-output$talk_rq2
 session$setInputs(rq2_timing=7,pop_artist='__none__',market_countries='vn')
 stopifnot(identical(a,output$talk_rq2));cat('Presentation independent of detail filters\n')
})
cat('Nine scenes / 600 seconds / seven source-based plots / preserved detail UI: PASS\n')
