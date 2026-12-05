# Bounded lazy cache; frozen CP tables have no implicit global filters.
core_catalog <- as.data.frame(readRDS("data/core/data_catalog.rds"))
.core_cache <- new.env(parent=emptyenv())
.core_order <- character()
read_core <- function(key) {
  stopifnot(length(key)==1L,key %in% core_catalog$key)
  if(exists(key,.core_cache,inherits=FALSE))return(get(key,.core_cache))
  f<-core_catalog$file[match(key,core_catalog$key)]
  p<-file.path("data",f);if(!file.exists(p))p<-file.path("data/core",f)
  x<-as.data.frame(readRDS(p));assign(key,x,.core_cache)
  .core_order <<- c(.core_order,key)
  if(length(.core_order)>8L){rm(list=.core_order[1],envir=.core_cache);.core_order<<-.core_order[-1]}
  x
}
date_subset <- function(x,dates,countries=NULL) {
  if(length(dates)!=2 || anyNA(as.Date(dates)) || as.Date(dates[1])>as.Date(dates[2]))return(x[FALSE,,drop=FALSE])
  keep<-as.Date(x$date)>=as.Date(dates[1]) & as.Date(x$date)<=as.Date(dates[2])
  if(!is.null(countries))keep<-keep & as.character(x$country)%in%countries
  x[!is.na(keep)&keep,,drop=FALSE]
}
scope_countries <- function(scope) {
  x<-read_core("cp1__market_coverage");x<-x[as.character(x$country)!="global",]
  if(identical(scope,"stable55"))x<-x[x$observed_days==730,]
  if(identical(scope,"complete200"))x<-x[x$full_top200_days==730,]
  sort(as.character(x$country))
}
valid_countries <- function(countries,scope="all59") intersect(as.character(countries),scope_countries(scope))
filter_popularity <- function(timing=1,artist="all",label="all") {
  s<-songs
  if(!is.null(artist)&&artist!="all")s<-s[as.character(s$artist_id)==artist,,drop=FALSE]
  if(!is.null(label)&&label!="all")s<-s[as.character(s$label)==label,,drop=FALSE]
  e<-read_core("cp2__early_future_relations")
  e<-e[e$observation_days==as.integer(timing) & e$song_id%in%s$song_id,,drop=FALSE]
  e<-merge(e,s[,c("song_id","artist_prior_tracks","artist_prior_markets","label_prior_tracks","artist_id","label")],by="song_id")
  e$pop_rank<-e$mean_percentile;e$pop_streams<-log10(e$mean_daily_streams)
  e
}
prediction_splits <- as.data.frame(readRDS("data/prediction_split_summary.rds"))
prediction_designs <- as.data.frame(readRDS("data/prediction_designs.rds"))
scenario_labels <- c(primary="기본 · 59시장",stable55="항상 관측 55시장",raw_rank="원래 순위 척도",include_left="시작 경계 포함",complete200="매일 Top200 32시장",valid_release_subset="유효 발매일",exclude_title_aliases="제목·아티스트 중복 후보 제외",expanded_past="과거 성과 확장")
scope_labels<-c(all59="전체 59시장",stable55="730일 관측 55시장",complete200="매일 Top200 32시장")
table_dark <- function(x,page=8,search=FALSE) {
  DT::datatable(x,rownames=FALSE,options=list(pageLength=page,scrollX=TRUE,dom=if(search)"ftip" else "tip",
     language=list(search="검색",info="전체 _TOTAL_개 중 _START_–_END_",infoEmpty="결과 없음",zeroRecords="해당 결과가 없습니다.",paginate=list(previous="이전",`next`="다음"))))
}
finite_cor <- function(x,y) {
  ok<-is.finite(x)&is.finite(y)
  if(sum(ok)<3 || length(unique(x[ok]))<2 || length(unique(y[ok]))<2)return(NA_real_)
  cor(x[ok],y[ok],method="spearman")
}
small_start_summary <- function() {
  x<-single;n<-table(x$first_country);x<-x[x$first_country%in%names(n[n>=20]),]
  x$q<-ave(x$first_log_streams,x$first_country,FUN=function(v)findInterval(v,quantile(v,c(.25,.5,.75),names=FALSE),left.open=TRUE)+1L)
  rate_table(x,c("q","stay"))
}
early_spread_summary <- function() {
  a<-rate_table(songs,"stay");a$population<-"전체 적격 곡"
  b<-rate_table(songs[songs$early_new==0,],"stay");b$population<-"2–7일 확산 없는 곡"
  rbind(a,b)
}

prediction_design_labels<-c(day1_native="첫날 정보 → 2–90일 성과",day7_native="첫 7일 정보 → 8–90일 성과",day1_common="첫날 정보 → 공통 8–90일 성과",day7_common="첫 7일 정보 → 공통 8–90일 성과")

# Consecutive unobserved calendar runs; these are observation gaps, not zero charts.
quality_missing_runs<-function(x){
 empty<-data.frame(country=character(),start=as.Date(character()),end=as.Date(character()),days=integer())
 if(!nrow(x))return(empty)
 runs<-lapply(split(x,as.character(x$country)),function(z){
  z<-z[order(as.Date(z$date)),];d<-as.Date(z$date);missing<-!z$chart_observed
  g<-cumsum(c(TRUE,diff(as.numeric(d))!=1 | diff(as.integer(missing))!=0))
  out<-lapply(split(seq_len(nrow(z)),g),function(i){if(!missing[i[1]])return(NULL);data.frame(country=as.character(z$country[i[1]]),start=min(d[i]),end=max(d[i]),days=length(i))})
  do.call(rbind,out)
 })
 out<-do.call(rbind,runs);if(is.null(out))empty else out
}
