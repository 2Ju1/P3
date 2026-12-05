GREEN<-"#168544";BLUE<-"#3569A8";INK<-"#172B3A";GOLD<-"#946500";PALE<-"#9BC8AD"
theme_app<-function() theme_minimal(base_size=13,base_family=FONT)+
  theme(plot.background=element_rect(fill="#FFFFFF",colour=NA),panel.background=element_rect(fill="#FFFFFF",colour=NA),
    panel.grid.major=element_line(colour="#E3E9EF",linewidth=.35),panel.grid.minor=element_blank(),
    text=element_text(colour=INK),axis.text=element_text(colour="#64748B"),axis.title=element_text(size=11,colour="#475569"),
    legend.position="bottom",legend.text=element_text(colour="#475569",size=10),legend.title=element_text(size=10),
    legend.background=element_rect(fill="#FFFFFF",colour=NA),legend.key=element_rect(fill="#FFFFFF",colour=NA),
    plot.title=element_text(face="bold",size=14),plot.subtitle=element_text(colour="#64748B",size=10),
    strip.background=element_rect(fill="#EEF3F7",colour=NA),strip.text=element_text(colour=INK,face="bold"),
    plot.margin=margin(15,16,12,8))
theme_set(theme_app())
update_geom_defaults("text",list(family=FONT,colour=INK))
MAPCOL<-setNames(c(GOLD,"#99E9BD",GREEN,"#548DB2","#B3A5E5","#E2E8F0","#F8FAFC"),PERIODS)
theme_map<-function() theme_void(base_family=FONT,base_size=11)+theme(
  plot.background=element_rect(fill="#FFFFFF",colour=NA),panel.background=element_rect(fill="#FFFFFF",colour=NA),
  text=element_text(colour=INK),legend.position="bottom",legend.text=element_text(colour="#475569",size=9),
  legend.key=element_rect(fill="#FFFFFF",colour=NA),plot.title=element_text(face="bold",colour=INK),plot.subtitle=element_text(colour="#64748B"))
legacy_section<-function(value) {
  find<-function(x){
    if(inherits(x,"shiny.tag") && identical(x$name,"div") &&
       grepl("tab-pane",if(is.null(x$attribs[["class"]])) "" else x$attribs[["class"]],fixed=TRUE) &&
       identical(x$attribs[["data-value"]],value))return(x$children)
    if(inherits(x,"shiny.tag"))x<-x$children
    if(is.list(x))for(ch in x){z<-find(ch);if(!is.null(z))return(z)}
    NULL
  }
  z<-find(legacy_ui);if(is.null(z))stop("Missing preserved section: ",value);tagList(z)
}
legacy_panel<-function(output_id) {
  contains<-function(x){
    if(inherits(x,"shiny.tag")&&identical(x$attribs[["id"]],output_id))return(TRUE)
    if(inherits(x,"shiny.tag"))x<-x$children
    is.list(x)&&any(vapply(x,contains,logical(1)))
  }
  find<-function(x){
    if(inherits(x,"shiny.tag")&&identical(x$name,"div")&&
       grepl("content-panel",if(is.null(x$attribs[["class"]]))"" else x$attribs[["class"]],fixed=TRUE)&&contains(x))return(x)
    if(inherits(x,"shiny.tag"))x<-x$children
    if(is.list(x))for(ch in x){z<-find(ch);if(!is.null(z))return(z)}
    NULL
  }
  z<-find(legacy_ui);if(is.null(z))stop("Missing preserved panel: ",output_id);z
}
methodology<-function(...,title="분석 방법 · 데이터와 해석") tags$details(class="methodology",tags$summary(title),div(...))
next_step<-function(text) div(class="next-step",icon("arrow-right"),span(text))
page_intro<-function(n,title,question,summary) div(class="page-intro",div(class="chapter",sprintf("CHAPTER %02d / DATA 1",n)),h1(title),p(class="page-question",question),p(class="page-summary",summary))
kpi_row<-function(...)div(class="kpi-grid",...)
kpi<-function(label,value,note)div(class="kpi-card",span(class="kpi-label",label),strong(value),span(class="kpi-note",note))
chapter_card<-function(title,...){x<-tags$section(class="research-card",h3(title),...);if(title%in%c("18개 원본 변수의 의미","처리 원칙"))supporting_evidence(x,title=paste("세부 내용 ·",title)) else x}
insight<-function(text,kind="finding")div(class=paste("insight",kind),span(class="insight-label",if(kind=="caution")"해석의 범위" else "관측된 결과"),p(text))
filter_box<-function(...)div(class="filter-box",...)
unit_diagram<-function() div(class="explain-diagram",div(class="diagram-head",strong("원자료 한 행과 세 분석 단위"),span(class="diagram-badge","집계 분기")),
  div(class="unit-root","곡 URI × 시장 × 날짜 = 한 차트 기록"),
  div(class="unit-branches",div(class="diagram-node","곡 × 날짜\n시장 중복을 접어 하루씩 셈"),div(class="diagram-node","곡 × 시장\n진입·연속 구간·재진입 계산"),div(class="diagram-node","곡 × 첫 90일\n지속성·국가 확산을 비교")),
  p(class="diagram-caption","원자료에서 서로 다른 분석 단위로 분기합니다. global은 별도 차트로 보존하고 국가 수·국가 스트리밍에서 제외합니다."))
supporting_evidence<-function(...,title="보조 근거 더 보기")tags$details(class="supporting-evidence",tags$summary(title),div(class="supporting-body",...))
chart_role<-function(id){
 if(startsWith(id,"rq")||id%in%c("sensitivity"))return("Analysis · 조건을 고려한 통계 검증")
 if(id=="prediction_validation")return("Prediction · 별도 집단의 실제 검증")
 "EDA · 관측 패턴 탐색"
}
secondary_charts<-c("quality_flags","market_streams","market_time","market_weekday","market_similarity","pop_history","pop_trajectory","expansion_curve","rq1_curve","rq2_effect","rq3_curve","rq3_probability")
viz_card<-function(id,title,question,output,controls=NULL,method,implication) {
 card<-tags$section(class=paste("research-card viz-card",if(id%in%secondary_charts)"secondary-chart" else "primary-chart"),`data-chart-id`=id,
   div(class="chart-role",chart_role(id)),h3(title),p(class="viz-question",question),controls,output,
   uiOutput(paste0(id,"_meta")),uiOutput(paste0(id,"_finding")),p(class="implication",strong("연구 연결 · "),implication),methodology(p(method)))
 if(id%in%secondary_charts)supporting_evidence(card,title=paste("보조 근거 ·",title)) else card
}

diagram<-function(title,nodes,caption,example=FALSE) {
  div(class="explain-diagram",div(class="diagram-head",strong(title),span(class="diagram-badge",if(example)"가상 예시 · 실제 추정치 아님" else "분석 설계")),
      div(class="diagram-nodes",lapply(seq_along(nodes),function(i)tagList(if(i>1)span(class="diagram-arrow","→"),div(class="diagram-node",nodes[[i]])))),p(class="diagram-caption",caption))
}
timeline_diagram<-function() div(class="explain-diagram",div(class="diagram-head",strong("첫날과 첫 7일: 입력과 정답을 어디서 나누나?"),span(class="diagram-badge","설계 도식")),
  div(class="design-legend",span("초록 = 입력"),span("파랑 = 미래 정답"),span("회색 = 입력에서 제외")),
  div(class="design-row",strong("첫날 · 직후부터 예측"),div(class="design-bar",span(class="input-day","1"),span(class="future-day","2–90일"))),
  div(class="design-row",strong("첫 7일 · 직후부터 예측"),div(class="design-bar",span(class="input-week","1–7일"),span(class="future-day","8–90일"))),
  div(class="design-row",strong("첫날 · 같은 미래 기간"),div(class="design-bar",span(class="input-day","1"),span(class="excluded-days","2–7일 미사용"),span(class="future-day","8–90일"))),
  div(class="design-row",strong("첫 7일 · 같은 미래 기간"),div(class="design-bar",span(class="input-week","1–7일"),span(class="future-day","8–90일"))),
  p(class="diagram-caption","같은 미래 기간 설계(Common)는 예측 대상 기간을 8–90일로 통일합니다. M1은 첫날 진입 국가 수, M7은 첫 7일 진입 국가 수입니다. 첫날 모형에는 M7·첫 주 등장일·59−M7을 입력, offset, 가중치, 예측 상한으로 넣지 않습니다. 첫날에 알려진 상한은 59−M1입니다."))
purge_diagram<-function()div(class="explain-diagram",div(class="diagram-head",strong("시간순 분할과 평가 사이의 제외 기간"),span(class="diagram-badge","실제 분석 집단의 분할")),
  div(class="purge-track",span(class="train","학습\n2017.01.02–10.03"),span(class="purge","제외 기간\n10.04–12.31"),span(class="validation","검증\n2018.01.01–04.02"),span(class="purge","제외 기간\n04.03–06.30"),span(class="test","최종 평가\n07.01–10.03")),
  p(class="diagram-caption","학습곡의 90일 결과가 다음 평가의 시작 전에 끝나도록 간격을 둡니다. 제목+아티스트 URI가 같은 후보군은 가장 이른 분할에만 남깁니다. 동일 녹음으로 확정 병합한 것은 아닙니다."))
