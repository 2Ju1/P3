server <- function(input,output,session) {
  # Preserve the original Data1 map, paired-song, type and exploratory outputs.
  legacy_server(input,output,session)
  for(key in names(story_pages))local({k<-key;observeEvent(input[[paste0("nav_",k)]],{
    bslib::nav_select("story_nav",selected=k,session=session)
  },ignoreInit=TRUE)})
  for(rq in c("rq1","rq2","rq3"))local({r<-rq;observeEvent(input[[paste0("open_",r)]],{
    bslib::nav_select("story_nav",selected="statistics",session=session)
    bslib::nav_select("stats_sub",selected=r,session=session)
  },ignoreInit=TRUE)})
  for(pair in list(c("eda","quality"),c("analysis","statistics"),c("prediction","prediction")))local({z<-pair;observeEvent(input[[paste0("nav_to_",z[1])]],{bslib::nav_select("story_nav",selected=z[2],session=session)},ignoreInit=TRUE)})
  meta_tag<-function(...)div(class="viz-meta",lapply(c(...),function(x)span(class="meta-chip",x)))
  meta<-function(id,fn)output[[paste0(id,"_meta")]]<-renderUI(fn())
  finding_output<-function(id,fn)output[[paste0(id,"_finding")]]<-renderUI(insight(fn()))
  require_rows<-function(x,minimum=1L)validate(need(nrow(x)>=minimum,"이 조건에 해당하는 관측이 부족합니다. 필터를 넓혀 주세요."))
  units_for_output<-function()if(identical(input$pop_output,"future_additional_markets"))"추가 국가 수" else "이후 고유 등장일"
  day_window<-function(t)if(as.integer(t)==7L)"초기 1–7일 → 미래 8–90일" else "첫날 → 미래 2–90일"

  observeEvent(input$quality_default,{updateSelectizeInput(session,"quality_countries",selected=c("us","gb","jp","vn"))},ignoreInit=TRUE)
  observeEvent(input$quality_clear,{updateSelectizeInput(session,"quality_countries",selected=character())},ignoreInit=TRUE)
  quality_data<-reactive({
    cc<-intersect(as.character(input$quality_countries),setdiff(names(KO),"global"))
    validate(need(length(cc)<=8,"최대 8개 국가를 선택해 주세요."))
    x<-read_core("cp1__market_calendar")
    if(!length(cc))return(x[FALSE,,drop=FALSE])
    date_subset(x,req(input$quality_dates),cc)
  })
  output$quality_calendar<-renderPlot({
    validate(need(length(input$quality_countries)>0,"비교할 국가를 하나 이상 선택해 주세요. 국가 이름을 검색하거나 기본 4개를 복원할 수 있습니다."))
    x<-quality_data();require_rows(x);cc<-intersect(as.character(input$quality_countries),unique(as.character(x$country)))
    x<-x[order(x$country,as.Date(x$date)),];x$label<-factor(ko(x$country),levels=ko(cc))
    x$observed_rows<-ifelse(x$chart_observed,x$rows,NA_real_)
    gaps<-quality_missing_runs(x);gaps$label<-factor(ko(gaps$country),levels=ko(cc));gaps$middle<-gaps$start+(as.numeric(gaps$end-gaps$start)/2)
    labels<-gaps[gaps$days>=14,,drop=FALSE]
    ggplot(x,aes(as.Date(date),observed_rows))+
      geom_rect(data=gaps,aes(xmin=start-.5,xmax=end+.5,ymin=-Inf,ymax=Inf),inherit.aes=FALSE,fill="#E2E8F0")+
      geom_hline(yintercept=200,linetype="dashed",colour="#94A3B8",linewidth=.4)+
      geom_line(colour="#2563EB",linewidth=.7,na.rm=TRUE)+geom_point(colour="#2563EB",size=.5,na.rm=TRUE)+
      geom_text(data=labels,aes(x=middle,y=100,label="미관측"),inherit.aes=FALSE,colour="#475569",size=3.8,family=FONT)+
      facet_wrap(~label,ncol=1,drop=TRUE)+scale_y_continuous(limits=c(0,210),breaks=c(0,100,200))+
      scale_x_date(date_breaks=if(as.numeric(diff(range(as.Date(x$date))))<=60)"2 weeks" else if(as.numeric(diff(range(as.Date(x$date))))<=180)"1 month" else "6 months",date_labels=if(as.numeric(diff(range(as.Date(x$date))))<=180)"%m.%d" else "%Y.%m",expand=expansion(mult=.005))+
      labs(x=NULL,y="일별 차트 기록 수",subtitle="파란선·점: 관측한 차트 크기   |   회색: 미관측   |   점선: 200개 기준")+
      theme_app()+theme(strip.text=element_text(hjust=0,size=12,face="bold"),panel.spacing=grid::unit(.8,"lines"),plot.subtitle=element_text(size=10))
  },height=function(){max(300,150+110*length(input$quality_countries))},res=110)
  meta("quality_calendar",function(){x<-quality_data();meta_tag(paste("표시 시장",length(unique(x$country))),paste("시장×달력일",fmt(nrow(x))),paste("관측 시장일",fmt(sum(x$chart_observed))),paste(input$quality_dates,collapse=" ~ "))})
  finding_output("quality_calendar",function(){x<-quality_data();if(!length(input$quality_countries))return("비교할 국가를 선택해 주세요.");if(!nrow(x))return("선택한 조건에 달력 기록이 없습니다.");o<-x[x$chart_observed,,drop=FALSE];if(!nrow(o))return("선택 기간은 해당 시장의 관측 시작 전입니다. 곡의 실제 미등장으로 처리하지 않습니다.");sprintf("선택 구간의 관측 시장일은 %s/%s입니다. 관측된 일별 기록 수는 %s~%s개로, 모든 시장·날짜가 동일한 Top200이라고 가정할 수 없습니다.",fmt(nrow(o)),fmt(nrow(x)),fmt(min(o$rows)),fmt(max(o$rows)))})
  output$quality_flags<-renderPlot({x<-read_core("cp1__date_quality");labels<-c(flag_release_after_chart="발매일이 차트 날짜 이후",flag_entry_after_chart="진입일이 차트 날짜 이후",flag_peak_after_chart="최고 순위 날짜가 미래",flag_release_after_entry="발매일이 기록된 진입일 이후")
    x$issue_name<-unname(labels[as.character(x$issue)]);x$issue_name[is.na(x$issue_name)]<-as.character(x$issue[is.na(x$issue_name)])
    ggplot(x,aes(flagged_rows/denominator,reorder(issue_name,flagged_rows)))+geom_col(fill=BLUE,width=.55)+geom_text(aes(label=paste0(pct(flagged_rows/denominator)," · ",fmt(flagged_rows),"행")),hjust=-.08,size=3.4)+scale_x_continuous(labels=pct,expand=expansion(c(0,.35)))+labs(x="전체 행 대비 품질 표식 비율",y=NULL)+theme_app()})
  meta("quality_flags",function()meta_tag("전체 7,170,112행","원본 날짜 필드 · 행 단위","국가+global 포함 · 필터 없음"))
  finding_output("quality_flags",function(){x<-read_core("cp1__date_quality");z<-x[as.character(x$issue)=="flag_release_after_chart",];sprintf("발매일이 차트 날짜보다 뒤인 기록은 %s행(%s)입니다. 메타데이터 개정·재발매·URI 연결 등 원인을 확정하지 않고 표시해 보존합니다.",fmt(z$flagged_rows),pct(z$flagged_rows/z$denominator))})

  market_cc<-reactive(valid_countries(input$market_countries,req(input$market_scope)))
  market_rank_data<-reactive({x<-read_core("cp2__market_rank_streams");x[as.character(x$country)%in%market_cc(),,drop=FALSE]})
  market_daily_data<-reactive(date_subset(read_core("cp2__market_daily"),req(input$market_dates),market_cc()))
  output$market_rank<-renderPlot({x<-market_rank_data();require_rows(x);metric<-req(input$market_popularity);validate(need(metric%in%c("mean_streams","mean_log_z","mean_share"),"지원하지 않는 인기 지표"));x$market<-ko(x$country)
    p<-ggplot(x,aes(rank,.data[[metric]],colour=market,linetype=market))+geom_line(linewidth=.9)+labs(x="차트 순위 · 1위가 좋음",y=c(mean_streams="평균 스트리밍 · 로그 축",mean_log_z="차트 내부 표준화 log 스트리밍",mean_share="차트 스트리밍 점유율")[[metric]],colour=NULL,linetype=NULL)+theme_app()
    if(metric=="mean_streams")p<-p+scale_y_log10();if(metric=="mean_share")p<-p+scale_y_continuous(labels=pct);p})
  meta("market_rank",function(){x<-market_rank_data();meta_tag(paste("유효 시장",length(unique(x$country))),paste("원기록",fmt(sum(x$n))),"시장×순위 집계","2017–2018 고정 · 날짜 필터 미적용")})
  finding_output("market_rank",function(){x<-market_rank_data();if(!nrow(x))return("선택 시장과 시장 범위의 교집합이 없습니다.");top<-x[x$rank==1,];sprintf("선택 시장의 1위 평균 기록 스트리밍은 %s~%s입니다. 표준화·점유율은 이 절대 규모와 다른 척도입니다.",fmt(round(min(top$mean_streams))),fmt(round(max(top$mean_streams))))})
  stream_bins<-reactive({x<-read_core("cp2__rank_stream_bins");x[as.character(x$country)%in%market_cc(),,drop=FALSE]})
  output$market_streams<-renderPlot({x<-stream_bins();require_rows(x);z<-aggregate(n~log10_stream_bin,x,sum);ggplot(z,aes(log10_stream_bin,n))+geom_col(fill=GREEN,width=.085)+scale_y_continuous(labels=function(z)fmt(z))+labs(x="log10 스트리밍 구간",y="기록 수")+theme_app()})
  meta("market_streams",function(){x<-stream_bins();meta_tag(paste("기록 수",fmt(sum(x$n))),paste("유효 시장",length(unique(x$country))),"구간 빈도 집계 · 국가 차트","2017–2018 고정")})
  finding_output("market_streams",function(){x<-stream_bins();if(!nrow(x))return("표시할 스트리밍 기록이 없습니다.");sprintf("선택 시장의 %s개 기록을 로그 구간으로 표시했습니다. 왼쪽과 오른쪽은 같은 크기의 원래 스트리밍 차이를 뜻하지 않습니다. 관측 최솟값만으로 공식 수집 문턱을 확정하지 않습니다.",fmt(sum(x$n)))})
  output$market_time<-renderPlot({x<-market_daily_data();require_rows(x);metric<-req(input$market_time_metric);validate(need(metric%in%c("streams","tracks","turnover"),"지원하지 않는 시계열 지표"));x$market<-ko(x$country)
    p<-ggplot(x,aes(as.Date(date),.data[[metric]],colour=market,linetype=market))+geom_line(linewidth=.6,na.rm=TRUE)+labs(x=NULL,y=c(streams="차트 스트리밍 합계",tracks="고유 관측 곡 수",turnover="차트 교체율")[[metric]],colour=NULL,linetype=NULL)+theme_app()
    if(metric=="turnover")p<-p+scale_y_continuous(labels=pct);p})
  meta("market_time",function(){x<-market_daily_data();meta_tag(paste("시장일",fmt(nrow(x))),paste("기록 수",fmt(sum(x$n))),paste(input$market_dates,collapse=" ~ "),"국가·범위·날짜 필터 적용")})
  finding_output("market_time",function(){x<-market_daily_data();if(!nrow(x))return("선택한 시장·날짜에 실제 관측이 없습니다.");ok<-is.finite(x$turnover);sprintf("선택 구간 %s시장일 중 교체율이 유효한 날은 %s개입니다. 유효 날의 평균 교체율은 %s이며 시장별 첫 관측일의 NA는 0으로 바꾸지 않았습니다.",fmt(nrow(x)),fmt(sum(ok)),if(any(ok))pct(mean(x$turnover[ok])) else "계산 불가")})
  weekday_data<-reactive({x<-market_daily_data();x<-x[is.finite(x$turnover),,drop=FALSE];if(!nrow(x))return(data.frame());x$weekday<-as.POSIXlt(as.Date(x$date))$wday
    z<-aggregate(turnover~weekday,x,mean);z$n<-as.integer(table(factor(x$weekday,levels=z$weekday)));z})
  output$market_weekday<-renderPlot({z<-weekday_data();require_rows(z);z$day<-factor(c("일","월","화","수","목","금","토")[z$weekday+1],c("월","화","수","목","금","토","일"));ggplot(z,aes(day,turnover,group=1))+geom_line(colour=BLUE)+geom_point(shape=21,size=3,fill=GREEN,colour=INK)+geom_text(aes(label=paste0(pct(turnover),"\nn=",n)),vjust=-.8,size=3)+scale_y_continuous(labels=pct,expand=expansion(c(.05,.3)))+labs(x="요일",y="유효 시장일 평균 교체율")+theme_app()})
  meta("market_weekday",function(){x<-market_daily_data();meta_tag(paste("분모: 유효 시장일",sum(is.finite(x$turnover))),paste(input$market_dates,collapse=" ~ "),"국가·범위·날짜 필터 적용")})
  finding_output("market_weekday",function(){z<-weekday_data();if(!nrow(z))return("유효 교체율이 없어 요일별 평균을 계산하지 않습니다.");hi<-z[which.max(z$turnover),];sprintf("선택 구간에서 평균 교체율이 가장 높은 요일은 %s요일(%s)입니다. 반복된 시장일의 기술통계이며 요일의 인과효과나 보편적인 발매 전략을 입증하지 않습니다.",c("일","월","화","수","목","금","토")[hi$weekday+1],pct(hi$turnover))})
  similarity_data<-reactive({x<-read_core("cp2__market_similarity_common");x[as.character(x$market_a)%in%market_cc() & as.character(x$market_b)%in%market_cc(),,drop=FALSE]})
  output$market_similarity<-renderPlot({x<-similarity_data();require_rows(x);x$a<-ko(x$market_a);x$b<-ko(x$market_b);ggplot(x,aes(a,b,fill=jaccard))+geom_tile(colour="#303940")+geom_text(aes(label=sprintf("%.2f",jaccard)),size=3.3,colour=INK)+scale_fill_gradient(low="#223549",high="#338E58",limits=c(0,1),name="Jaccard")+labs(x=NULL,y=NULL)+theme_app()+theme(axis.text.x=element_text(angle=35,hjust=1))})
  meta("market_similarity",function(){x<-similarity_data();meta_tag(paste("시장 쌍",nrow(x)),"2018.04.20–12.31 고정","합집합 URI가 분모 · 날짜 필터 미적용")})
  finding_output("market_similarity",function(){x<-similarity_data();x<-x[as.character(x$market_a)<as.character(x$market_b),];if(!nrow(x))return("두 개 이상의 유효 시장을 선택하면 대각선 밖의 유사도를 비교할 수 있습니다.");hi<-x[which.max(x$jaccard),];sprintf("선택 시장 중 %s–%s의 곡 집합 겹침이 가장 큽니다(Jaccard %.3f, 공유 %s곡). 국가 간 확산의 방향을 뜻하지는 않습니다.",ko(hi$market_a),ko(hi$market_b),hi$jaccard,fmt(hi$shared))})

  observe({artists<-unique(songs[,c("artist_id","artist_names")]);artists<-artists[!is.na(artists$artist_id)&nzchar(artists$artist_id),];updateSelectizeInput(session,"pop_artist",choices=c("전체"="all",setNames(as.character(artists$artist_id),as.character(artists$artist_names))),selected="all",server=TRUE)
    labs<-sort(unique(as.character(songs$label)));labs<-labs[!is.na(labs)&nzchar(labs)];updateSelectizeInput(session,"pop_label",choices=c("전체"="all",setNames(labs,labs)),selected="all",server=TRUE)})
  popularity_data<-reactive(filter_popularity(as.integer(req(input$pop_timing)),input$pop_artist,input$pop_label))
  pop_valid<-reactive({x<-popularity_data();xx<-if(identical(input$pop_metric,"streams"))"pop_streams" else "pop_rank";yy<-req(input$pop_output);validate(need(yy%in%c("future_active_days","future_additional_markets"),"지원하지 않는 미래 결과"));x[is.finite(x[[xx]])&is.finite(x[[yy]]),,drop=FALSE]})
  output$pop_relationship<-renderPlot({x<-pop_valid();require_rows(x,2);xx<-if(identical(input$pop_metric,"streams"))"pop_streams" else "pop_rank";yy<-req(input$pop_output)
    ggplot(x,aes(.data[[xx]],.data[[yy]]))+geom_bin_2d(bins=28)+scale_fill_gradient(low="#253F58",high=GREEN,trans="log10",name="곡 수")+labs(x=if(xx=="pop_rank")"초기 평균 정규화 순위 · 0이 좋음" else "초기 국가 차트 일평균 스트리밍 · log10",y=units_for_output())+theme_app()})
  meta("pop_relationship",function(){x<-pop_valid();meta_tag(paste("유효 곡",fmt(nrow(x))),paste("대표 아티스트",length(unique(x$artist_id))),day_window(input$pop_timing),"시점·아티스트·레이블 조건 적용")})
  finding_output("pop_relationship",function(){x<-pop_valid();xx<-if(identical(input$pop_metric,"streams"))"pop_streams" else "pop_rank";r<-finite_cor(x[[xx]],x[[req(input$pop_output)]]);if(!is.finite(r))return("표본이 적거나 값이 일정해 상관을 계산할 수 없습니다. 필터를 넓혀 주세요.");sprintf("현재 %s곡의 Spearman 상관은 %.3f입니다. 선택한 하위집단의 미보정 관련성이며 전체 코호트의 RQ 추정치가 아닙니다.%s",fmt(nrow(x)),r,if(nrow(x)<30)" 표본이 작아 특히 신중하게 읽어야 합니다." else "")})
  history_data<-reactive({x<-pop_valid();x<-x[is.finite(x$artist_prior_tracks),];if(!nrow(x))return(data.frame());x$group<-cut(x$artist_prior_tracks,c(-1,0,2,9,49,Inf),labels=c("0곡","1–2곡","3–9곡","10–49곡","50곡 이상"));yy<-req(input$pop_output);z<-aggregate(x[[yy]],list(group=x$group),mean);names(z)[2]<-"mean";z$n<-as.integer(table(factor(x$group,levels=z$group)));z})
  output$pop_history<-renderPlot({z<-history_data();require_rows(z);ggplot(z,aes(group,mean))+geom_col(fill=BLUE,width=.55)+geom_text(aes(label=sprintf("%.2f\nn=%s",mean,fmt(n))),vjust=-.3,size=3)+scale_y_continuous(expand=expansion(c(0,.25)))+labs(x="대상 곡 이전 아티스트 관측 곡 수",y=paste("평균",units_for_output()))+theme_app()})
  meta("pop_history",function(){x<-pop_valid();meta_tag(paste("사전 이력 유효 곡",fmt(sum(is.finite(x$artist_prior_tracks)))),day_window(input$pop_timing),"곡별 이전 기록만 사용")})
  finding_output("pop_history",function(){z<-history_data();if(!nrow(z))return("선택 조건에 사전 이력이 유효한 곡이 없습니다.");sprintf("현재 조건의 %s곡을 %d개 과거 이력 구간으로 나눴습니다. 구간별 곡 수가 달라 그래프에 분모를 함께 표시했습니다. 이력과 인기·시장 구성은 함께 달라질 수 있습니다.",fmt(sum(z$n)),nrow(z))})
  small_summary<-reactive(small_start_summary())
  meta("small_start",function(){x<-small_summary();meta_tag(paste("전체",fmt(sum(x$n)),"곡"),"첫날 단일 출발 · 국가별 20곡 이상","국가 내 소비량 사분위 · 미보정 비교")})
  finding_output("small_start",function(){x<-small_summary();lo<-x[x$q==1 & x$stay=="4–7일",];hi<-x[x$q==4 & x$stay=="4–7일",];if(!nrow(lo)||!nrow(hi))return("비교할 소비량 구간의 곡이 충분하지 않습니다.");sprintf("첫 주 4–7일 활동한 곡에서 소비량 하위 구간의 추가 진입 비율은 %s(%s곡), 상위 구간은 %s(%s곡)입니다. 국가·과거 이력이 모두 같다는 보정 비교는 아닙니다.",pct(lo$rate),fmt(lo$n),pct(hi$rate),fmt(hi$n))})
  meta("early_spread",function()meta_tag("전체 34,008곡",paste("2–7일 추가 진입 없는 곡",fmt(sum(songs$early_new==0))),"첫 주 고유 활동일 · 미래 8–90일"))
  finding_output("early_spread",function(){x<-early_spread_summary();a<-x[x$population=="전체 적격 곡"&x$stay=="4–7일",];b<-x[x$population=="2–7일 확산 없는 곡"&x$stay=="4–7일",];sprintf("첫 주 4–7일 활동 집단의 이후 추가 진입 비율은 전체에서 %s, 첫 주 기확산이 없는 집단에서 %s입니다. 서로 다른 곡 집단의 기술통계라 감소를 인과적 설명 비율로 읽지 않습니다.",pct(a$rate),pct(b$rate))})
  trajectory_data<-reactive({x<-read_core("cp2__trajectory_daily");x<-x[as.character(x$case_type)==req(input$trajectory_case),];if(!nrow(x))return(x);merge(data.frame(calendar_day=seq_len(min(90,max(x$calendar_day)))),x,by="calendar_day",all.x=TRUE)})
  output$pop_trajectory<-renderPlot({x<-trajectory_data();require_rows(x);ggplot(x,aes(calendar_day,mean_percentile))+geom_line(colour=GREEN,linewidth=1)+geom_point(colour=BLUE,size=1.2,na.rm=TRUE)+scale_y_reverse(limits=c(1,0))+labs(x="최초 진입 후 달력 일차",y="일별 평균 정규화 순위 · 위가 좋음")+theme_app()})
  meta("pop_trajectory",function(){x<-trajectory_data();ids<-unique(na.omit(x$song_id));name<-as.character(songs$track_name[match(ids,songs$song_id)]);meta_tag(paste("실제 사례",if(length(name)&&!is.na(name))name else paste(ids,collapse=",")),paste("관측일",sum(is.finite(x$mean_percentile))),"사례 선택만 적용 · 위 필터와 독립")})
  finding_output("pop_trajectory",function(){x<-trajectory_data();sprintf("선택 사례에서 순위가 관측된 날짜는 %s일입니다. 미등장일을 0위나 직전 순위로 채우지 않았습니다. 극단 사례 네 곡이 전체 곡의 경로를 대표하지 않습니다.",fmt(sum(is.finite(x$mean_percentile))))})

  output$longevity_threshold<-renderPlot({x<-read_core("cp2__duration_threshold_candidates");kind<-req(input$duration_definition);z<-data.frame();if(kind%in%c("both","cumulative"))z<-rbind(z,data.frame(h=x$horizon,v=x$cumulative_at_least_h,type="고유 누적 등장일"));if(kind%in%c("both","continuous"))z<-rbind(z,data.frame(h=x$horizon,v=x$any_one_market_spell_at_least_h,type="한 시장 최대 연속 등장일"));require_rows(z)
    ggplot(z,aes(h,v,colour=type,shape=type,linetype=type))+geom_line()+geom_point(size=3)+scale_colour_manual(values=c(GREEN,BLUE))+scale_x_continuous(breaks=x$horizon)+scale_y_continuous(labels=pct)+labs(x="등장일 기준 h",y="h일 이상인 곡 비율",colour=NULL,shape=NULL,linetype=NULL)+theme_app()})
  meta("longevity_threshold",function()meta_tag("같은 34,008곡이 분모","첫 90일 고정","필터: 표시할 지속성 정의만 변경"))
  finding_output("longevity_threshold",function(){x<-read_core("cp2__duration_threshold_candidates");z<-x[x$horizon==7,];sprintf("같은 코호트에서 7일 이상 고유 등장한 곡은 %s, 한 시장에서 7일 이상 연속 등장한 곡은 %s입니다. 누적과 연속은 같은 성과가 아닙니다.",pct(z$cumulative_at_least_h),pct(z$any_one_market_spell_at_least_h))})
  expansion_data<-reactive({x<-read_core("cp2__spread_same_cohort_sensitivity");validate(need(req(input$expansion_scope)%in%c("mean_all59","mean_stable55","mean_origin_observable"),"지원하지 않는 시장 조건"));x})
  output$expansion_curve<-renderPlot({x<-expansion_data();ggplot(x,aes(horizon,.data[[input$expansion_scope]]))+geom_line(colour=GREEN,linewidth=1)+geom_point(shape=21,fill=BLUE,colour=INK,size=3)+geom_text(aes(label=sprintf("%.2f",.data[[input$expansion_scope]])),vjust=-1,size=3)+scale_x_continuous(breaks=c(1,7,14,30,90))+scale_y_continuous(expand=expansion(c(.1,.2)))+labs(x="최초 진입 후 관측 창 · 일",y="곡당 평균 누적 진입 국가 수")+theme_app()})
  meta("expansion_curve",function(){x<-expansion_data();meta_tag(paste("모든 점에 동일",fmt(unique(x$identical_cohort_tracks)),"곡"),"같은 최초 날짜 · 90일","필터: 결과 시장 범위만 변경")})
  finding_output("expansion_curve",function(){x<-expansion_data();v<-x[[input$expansion_scope]];sprintf("선택한 시장 조건에서 첫날 평균 %.2f개국, 7일 %.2f개국, 90일 %.2f개국입니다. 초기 상태를 제외한 이후 확산을 별도 예측 대상으로 정의할 이유입니다.",v[match(1,x$horizon)],v[match(7,x$horizon)],v[match(90,x$horizon)])})

  reconstruction_data<-reactive({x<-read_core("cp3__project2_reconstruction");x<-x[as.character(x$population)=="all34008",];x$duration_group<-factor(x$duration_group,c("1-7","8-30","31-60","61-90"));x[order(x$duration_group),]})
  output$reconstruction<-renderPlot({x<-reconstruction_data();z<-rbind(data.frame(group=x$duration_group,v=x$mean_markets,stat="평균"),data.frame(group=x$duration_group,v=x$median_markets,stat="중앙값"));ggplot(z,aes(group,v,fill=stat))+geom_col(position=position_dodge(.75),width=.65)+geom_text(aes(label=sprintf("%.2f",v)),position=position_dodge(.75),vjust=-.5,size=3.5)+scale_fill_manual(values=c("평균"=GREEN,"중앙값"=BLUE),name=NULL)+scale_y_continuous(expand=expansion(c(0,.15)))+labs(x="첫 90일 중 고유 등장일 그룹",y="진입 국가 수")+theme_app()})
  meta("reconstruction",function(){x<-reconstruction_data();meta_tag(paste("전체",fmt(sum(x$tracks)),"곡"),paste("그룹별 n",paste(fmt(x$tracks),collapse=" / ")),"2017–2018 새 자료의 재구성 · 필터 없음")})
  finding_output("reconstruction",function(){x<-reconstruction_data();sprintf("평균 국가 수는 %.3f→%.3f개로 증가하지만 모든 그룹의 중앙값은 1개국입니다. 소수의 넓은 확산이 평균에 기여하므로 모든 장기 활동곡이 널리 퍼진다고 말할 수 없습니다.",x$mean_markets[1],x$mean_markets[4])})
  for(id in c("rq1_effect","rq1_curve"))local({k<-id;meta(k,function()meta_tag("33,938곡 · 동일 조정 표본","59시장 · 같은 90일",if(k=="rq1_curve")paste("조회 모형",input$rq1_stage) else "A→A0→B→C→D · 재적합 없음"));finding_output(k,function(){z<-if(k=="rq1_curve")rq1[rq1$stage==req(input$rq1_stage),] else rq1main;sprintf("현재 %s 모형에서 활동 7→30일의 기대 국가 수 차이는 %+.3f개(95%% 구간 %.3f~%.3f)입니다. 같은 90일의 관련성이며 인과효과가 아닙니다.",as.character(z$stage),z$effect,z$ci_low,z$ci_high)})})
  for(id in c("rq2_curve","rq2_effect"))local({k<-id;meta(k,function()meta_tag("33,938곡",day_window(req(input$rq2_timing)),"저장된 전체 집단 모형 · 국가 필터 없음"));finding_output(k,function(){z<-effect_rows(effects,"RQ2",as.integer(req(input$rq2_timing)));z<-z[z$stage=="D",];sprintf("현재 시점의 D 모형에서 상대 순위 0.8→0.2는 미래 고유 등장일 %+.3f일(95%% 구간 %.3f~%.3f)과 관련됩니다.",z$effect,z$ci_low,z$ci_high)})})
  for(id in c("rq3_curve","rq3_probability"))local({k<-id;meta(k,function()meta_tag("33,938곡",day_window(req(input$rq3_timing)),if(k=="rq3_curve")"2단계 결합 기대 추가 국가 수" else "추가 진입 여부 확률 (%)"));finding_output(k,function(){part<-if(k=="rq3_probability")"any" else "mean";z<-effect_rows(effects,"RQ3",as.integer(req(input$rq3_timing)),part_id=part);z<-z[z$stage=="D",];sprintf("기본 D 모형의 순위 0.8→0.2 차이는 %+.3f%s입니다. 사전 성과를 넓게 정의하면 이 관계가 불확실해지므로 아래 민감도를 함께 읽어야 합니다.",if(part=="any")100*z$effect else z$effect,if(part=="any")"%p" else "개국")})})
  meta("rq3_extended",function()meta_tag("첫날 설계 고정 · 33,938곡","기본 D / 과거 성과 확장 D","아래 기본 모형 시점 선택과 독립적인 민감도"))
  finding_output("rq3_extended",function()sprintf("과거 성과 확장 후 %+.3f개국, 95%% 구간 %.3f~%.3f로 0을 포함합니다. 초기 인기가 확산을 막는다는 일반적 결론은 채택하지 않습니다.",rq3main$effect,rq3main$ci_low,rq3main$ci_high))
  observeEvent(input$sensitivity_rq,{rq<-req(input$sensitivity_rq);x<-effects[effects$rq==rq & effects$stage=="D" & effects$part=="mean" & effects$timing==1,];ss<-unique(as.character(x$scenario));updateSelectInput(session,"sensitivity_conditions",choices=setNames(ss,scenario_labels[ss]),selected=intersect(c("primary","expanded_past"),ss))})
  sensitivity_data<-reactive({rq<-req(input$sensitivity_rq);contrast<-if(rq=="RQ1")"duration_7_to_30_days" else "rank_0.8_to_0.2";x<-effects[effects$rq==rq & effects$timing==1 & effects$stage=="D" & effects$part=="mean" & effects$contrast==contrast & as.character(effects$scenario)%in%input$sensitivity_conditions,];x$condition<-unname(scenario_labels[as.character(x$scenario)]);x})
  output$sensitivity<-renderPlot({x<-sensitivity_data();require_rows(x);x$condition<-factor(x$condition,rev(x$condition));ggplot(x,aes(effect,condition))+geom_vline(xintercept=0,linetype=2,colour="#647986")+geom_segment(aes(x=ci_low,xend=ci_high,yend=condition),colour=PALE,linewidth=1.3)+geom_point(colour=GREEN,size=3.5)+geom_text(aes(label=sprintf("%+.3f",effect)),vjust=-1,size=3.3)+labs(x=if(input$sensitivity_rq=="RQ2")"후속 등장일 차이" else "국가 수 차이",y=NULL)+theme_app()})
  meta("sensitivity",function(){x<-sensitivity_data();meta_tag(paste("실제 적합 시나리오",nrow(x)),paste("곡 수",paste(unique(fmt(x$n)),collapse=" / ")),"첫날 D 모형 · 재적합 없음")})
  finding_output("sensitivity",function(){x<-sensitivity_data();if(!nrow(x))return("실제로 적합한 조건을 하나 이상 선택해 주세요.");sprintf("선택한 %d개 조건 중 95%% 구간이 0을 포함하는 조건은 %d개입니다. 시장·곡 집단과 과거 이력 정의가 달라질 수 있으므로 차이를 곧바로 동일한 인과효과의 변화로 해석하지 않습니다.",nrow(x),sum(x$ci_low<=0 & x$ci_high>=0))})
  output$sensitivity_table<-renderDT({x<-sensitivity_data();table_dark(data.frame(조건=x$condition,시장범위=x$scope,곡수=x$n,차이=round(x$effect,3),하한=round(x$ci_low,3),상한=round(x$ci_high,3)))})

  output$prediction_design_info<-renderUI({id<-req(input$prediction_design);z<-prediction_designs[prediction_designs$design_id==id,,drop=FALSE];validate(need(nrow(z)==1,"지원하는 예측 설계를 선택하세요."));t<-z$landmark_day;future<-if(z$target_start_day==1)"2–90일" else "8–90일";
    tagList(meta_tag(paste("입력",if(t==1)"첫날" else "첫 7일"),paste("정답",future),paste("미래 일수 상한",z$future_window_days)),
      insight(paste0("이 선택은 설계 정의만 조회합니다. 아래 A–D 검증 결과는 같은 8–90일 신규 진입 여부를 대상으로 한 별도 기준모형이며 설계 선택으로 재계산되지 않습니다.")),
      if(t==1 && z$target_start_day==7)insight("첫날만 사용하는 설계에서는 7일째까지 진입한 국가 수(M7)·첫 주 활동일·59−M7은 미래 정보입니다. 입력·offset·가중치·예측 상한에 사용하지 않습니다. 알려진 국가 상한은 59−M1입니다.","caution"))})
  output$prediction_splits<-renderDT({x<-prediction_splits[prediction_splits$role%in%c("train","validation","test","purge_train_validation","purge_validation_test"),];labels<-c(train="학습",validation="검증",test="최종 평가 · 미사용",purge_train_validation="학습–검증 사이 제외",purge_validation_test="검증–최종 평가 사이 제외");table_dark(data.frame(구분=unname(labels[x$role]),곡수=x$n,최초진입시작=x$first_min,최초진입종료=x$first_max,성과관측종료=x$outcome_max),8)})
  output$prediction_validation<-renderPlot({validate(need(!is.null(auc_res),"저장된 검증 결과가 없습니다."));x<-auc_res$tab;x$label<-factor(x$label,rev(x$label));ggplot(x,aes(validation_auc,label))+geom_point(shape=21,fill=GREEN,colour=INK,size=4)+geom_text(aes(label=sprintf("%.3f",validation_auc)),vjust=-1,size=3.5)+scale_x_continuous(limits=c(.5,1))+labs(x="시간상 이후 Validation AUC · 구간은 추정하지 않음",y=NULL)+theme_app()})
  meta("prediction_validation",function()meta_tag("학습 12,865곡 / 검증 4,519곡","고정 정답: 8–90일 신규 진입 여부","테스트 4,952곡 미사용 · 설계 조회 필터와 독립"))
  finding_output("prediction_validation",function(){if(is.null(auc_res))return("실제 학습·검증 결과를 찾지 못했습니다. 성능을 생성하지 않습니다.");x<-auc_res$tab;sprintf("별도 검증 AUC는 첫날 정보 A %.3f → 첫 주 활동일 추가 B %.3f입니다. 2–7일 확산을 이미 아는 C %.3f → 활동일 추가 D %.3f입니다. 최종 모델의 테스트 성능이나 인과효과를 뜻하지 않습니다.",x$validation_auc[1],x$validation_auc[2],x$validation_auc[3],x$validation_auc[4])})
  output$prediction_metrics<-renderDT({req(auc_res);table_dark(data.frame(기준모형=auc_res$tab$label,별도시간순검증AUC=round(auc_res$tab$validation_auc,4),검증곡수=auc_res$n_validation,테스트사용="아니오"))})
  output$advanced_table_meta<-renderUI({key<-req(input$advanced_table);validate(need(key%in%core_catalog$key,"지원하지 않는 표"));x<-read_core(key);meta_tag(paste("행 수",fmt(nrow(x))),paste("열 수",ncol(x)),"정적 전체 집계 · 다른 화면 필터 미적용")})
  output$advanced_table_view<-renderDT({x<-read_core(req(input$advanced_table));if("fractional_streams"%in%names(x))x<-x[order(-x$fractional_streams),];if("chart_streams"%in%names(x))x<-x[order(-x$chart_streams),];table_dark(x,8,TRUE)})
  output$advanced_table_csv<-downloadHandler(filename=function()paste0(req(input$advanced_table),".csv"),content=function(file)write.csv(read_core(req(input$advanced_table)),file,row.names=FALSE,fileEncoding="UTF-8"))
  output$source_catalog<-renderDT({x<-core_catalog;area<-c(cp1="데이터 품질",cp2="패턴 탐색",cp3="통계 분석",cp4="예측 설계");table_dark(data.frame(분석영역=unname(area[substr(x$key,1,3)]),집계자료=gsub("^cp[1-4]__","",x$key),행수=x$rows,지원차원=ifelse(x$filters=="","전체 집계 · 필터 없음",gsub("date","날짜",gsub("country","시장",x$filters)))),8,TRUE)})
}
