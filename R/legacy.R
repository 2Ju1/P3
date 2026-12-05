library(shiny)
library(ggplot2)
library(DT)
options(shiny.maxRequestSize = 10 * 1024^2)
source("R/data.R", encoding="UTF-8", local=TRUE)
source("R/maps.R", encoding="UTF-8", local=TRUE)
songs <- as.data.frame(read_app("songs"))
first <- as.data.frame(read_app("first_markets"))
geography <- read_app("geography")
effects <- as.data.frame(read_app("cp3__model_effects"))
curves <- as.data.frame(read_app("cp3__adjusted_curves"))
catalog <- as.data.frame(read_app("eda_catalog"))
single <- songs[songs$n_origins==1 & !is.na(songs$first_country),]
single <- single[order(single$song_id),]
pair_candidates <- make_pairs(single)
route_all <- route_summary(songs,first)
rq1 <- effect_rows(effects,"RQ1"); rq1main <- rq1[rq1$stage=="D",]
rq2 <- effect_rows(effects,"RQ2"); rq2main <- rq2[rq2$stage=="D",]
rq3main <- effect_rows(effects,"RQ3",scenarios="expanded_past")
auc_file <- "data/auc_results.rds"
auc_res <- if(file.exists(auc_file)) readRDS(auc_file) else NULL
country_options <- setNames(sort(unique(as.character(first$country))),ko(sort(unique(as.character(first$country)))))
selected_song <- songs$song_id[which.max(songs$new8_90)]
card <- function(label,value,detail=NULL) div(class="metric",div(class="metric-label",label),div(class="metric-value",value),div(class="metric-detail",detail))
panel <- function(title,...,class="") div(class=paste("content-panel",class),h3(title),...)
lead <- function(kicker,title,text) div(class="section-lead",div(class="eyebrow",kicker),h2(title),p(text))
finding <- function(...) div(class="finding",...)
context <- function(...) div(class="context",...)
plot_table <- function(x) {
  z <- x[,c("stage","timing","scenario","part","effect","ci_low","ci_high","n"),drop=FALSE]
  scenario_names <- c(primary="기본 분석",stable55="매일 관측 55시장",raw_rank="원래 순위 척도",include_left="시작 경계 포함",complete200="매일 Top200 32시장",valid_release_subset="유효 발매일 하위집단",exclude_title_aliases="제목·아티스트 중복 후보 제외",expanded_past="과거 성과 확장")
  z$scenario <- unname(scenario_names[as.character(z$scenario)])
  z$part <- ifelse(as.character(z$part)=="any","진입 확률 차이","기대값 차이")
  for(k in c("effect","ci_low","ci_high")) z[[k]] <- sprintf("%+.3f",z[[k]])
  names(z)<-c("단계","입력 일수","분석 조건","결과 종류","차이","95% 하한","95% 상한","곡 수")
  z
}
ui <- fluidPage(
  lang="ko",title="PRISM · Data1 Spotify",
  tags$head(tags$meta(name="viewport",content="width=device-width, initial-scale=1"),tags$link(rel="stylesheet",href="style.css")),
  div(class="masthead",div(class="brand","PRISM",span("DATA 1 / SPOTIFY CHARTS")),div(class="edition","2017—2018 · 59개 국가·지역 차트")),
  div(class="hero",div(class="eyebrow","차트의 첫 장면, 그 이후의 경로"),h1("인기는 오래 남고,",br(),"음악은 어디까지 퍼질까?"),
      p("Data1 전처리와 EDA에서 출발해 지속성·초기 인기·국가 확산을 살펴봅니다."),
      div(class="hero-tags",span("Data1 원본 분석 유지"),span("RQ1 · RQ2 · RQ3"),span("국가 경로 탐색"))),
  tabsetPanel(id="main_tab",type="tabs",
    tabPanel("분석 개요",value="overview",
      lead("RESEARCH OVERVIEW","세 질문으로 읽는 음악의 확산","곡을 얼마나 오래 관측했는지, 처음 얼마나 인기 있었는지, 이후 어느 나라에 진입했는지를 구분합니다."),
      fluidRow(column(4,card("전처리한 전체 곡","42,289","URI 기준 · 버전을 임의 병합하지 않음")),
               column(4,card("EDA 비교 대상","34,008","90일 확보 · 관측 시작 경계 제외")),
               column(4,card("RQ 공통 조정 대상","33,938","모든 조정 단계에서 동일한 곡"))),
      fluidRow(
        column(4,panel("RQ1 · 지속성과 확산",h4("오래 등장한 곡은 더 넓게 퍼질까?"),div(class="result",sprintf("%+.3f개국",rq1main$effect)),
          p("90일 중 고유 등장일 7→30일의 조건부 차이"),context(sprintf("95%% 구간 %.3f~%.3f · 같은 90일 안의 관련성",rq1main$ci_low,rq1main$ci_high)),actionButton("go_rq1","RQ1 자세히 →",class="text-button"))),
        column(4,panel("RQ2 · 초기 인기와 지속성",h4("좋은 첫 순위는 오래 남는가?"),div(class="result",sprintf("%+.3f일",rq2main$effect)),
          p("첫날 정규화 순위 0.8→0.2와 이후 활동일 차이"),context(sprintf("95%% 구간 %.3f~%.3f · 이후 2–90일",rq2main$ci_low,rq2main$ci_high)),actionButton("go_rq2","RQ2 자세히 →",class="text-button"))),
        column(4,panel("RQ3 · 초기 인기와 추가 확산",h4("좋은 첫 순위는 더 멀리 가는가?"),div(class="result",sprintf("%+.3f개국",rq3main$effect)),
          p("과거 성과를 넓게 보정하면 관계가 불확실"),context(sprintf("95%% 구간 %.3f~%.3f · 0을 포함",rq3main$ci_low,rq3main$ci_high)),actionButton("go_rq3","RQ3 자세히 →",class="text-button")))),
      finding(strong("핵심 읽기"),p("초기 인기는 이후 지속성과 관련되지만, 추가 국가 확산과의 관계는 사전 성과를 어떻게 고려하느냐에 민감합니다. 세 질문의 결과를 하나의 인과 이야기로 합치지 않습니다.")),
      panel("분석 흐름",div(class="flow",span("전처리·관측 품질"),tags$b("→"),span("EDA"),tags$b("→"),span("RQ1·RQ2·RQ3"),tags$b("→"),span("지도·곡 탐색")),
        context("추정 결과는 이번 연구의 통계 분석의 저장된 결과를 사용합니다. 지도와 추가 탐색도 Data1에서 계산하며, 문아의 신곡 12,788곡 표본으로 바꾸지 않습니다."))
    ),
    tabPanel("전처리 · EDA",value="eda",
      lead("DATA & EXPLORATION","분석의 출발점은 Data1","직접 수행한 전처리·품질 점검·EDA를 보존했습니다. 원래 그림과 해석을 함께 찾아볼 수 있습니다."),
      fluidRow(column(4,card("전처리 후 기록","7,170,112행","국가 차트 7,024,112 + global 146,000")),column(4,card("원래 EDA·품질 그림",nrow(catalog),"데이터 품질 및 패턴 탐색 그림")),column(4,card("국가 확산의 범위","59개 시장","global은 국가 수·국가 스트리밍에서 제외"))),
      panel("기존 분석 그림 찾아보기",fluidRow(column(4,selectInput("eda_section","분석 영역",unique(catalog$section))),column(8,selectInput("eda_plot","그림",NULL))),
        uiOutput("eda_info"),uiOutput("eda_image"),downloadButton("eda_download","원래 PNG 다운로드",class="btn-default")),
      panel("국가별 월별 차트 흐름",selectizeInput("countries","국가·지역 (최대 5개)",country_options,selected=c("us","gb","br"),multiple=TRUE,options=list(maxItems=5)),
        plotOutput("country_month",height="380px"),context("차트에 오른 곡의 일평균 기록 스트리밍입니다. 전체 시장의 총 음악 소비량이 아니며, global 차트는 제외합니다.")),
      panel("전처리 기준",tags$ul(tags$li("완전 중복만 제거하고, 값이 충돌하는 곡·국가·날짜 기록은 표시해 보존했습니다."),
        tags$li("발매일 역전은 삭제 조건으로 쓰지 않고 품질 표식으로 남겼습니다."),tags$li("동일 날짜의 여러 국가 첫 진입을 모두 유지합니다."),
        tags$li("미완료 미래 결과는 0으로 채우지 않습니다. 레이블 결측 70곡은 기술통계에 보존하고 통계 조정 표본에서 보류했습니다.")))
    ),
    tabPanel("RQ1 · 지속성 → 확산",value="rq1",
      lead("RESEARCH QUESTION 01","오래 등장한 곡은 더 많은 국가에 진입했을까?","첫 90일의 고유 차트 등장일과 같은 기간의 진입 국가 수 사이의 조건부 관계입니다."),
      finding(strong(sprintf("고유 등장일 7→30일: 기대 진입 국가 수 %+.3f개",rq1main$effect)),p(sprintf("95%% 구간 %.3f~%.3f · 공통 33,938곡",rq1main$ci_low,rq1main$ci_high))),
      fluidRow(column(6,panel("어느 단계에서 차이가 달라졌나?",plotOutput("rq1_effect",height="380px"))),
               column(6,panel("지속 기간과 기대 국가 수",selectInput("rq1_stage","조정 단계",setNames(c("A","A0","B","C","D"),paste(names(stage_names),stage_names)),selected="D"),plotOutput("rq1_curve",height="300px")))),
      context("점·선은 추정 차이와 95% 구간입니다. A→A0는 변수 추가뿐 아니라 이미 관측된 초기 국가 수를 하한으로 반영하는 모형 구조 변경입니다. 초기 시장 하한 반영 이후 B→C→D를 비교합니다."),
      panel("조건을 바꿔도 유지되는가?",DTOutput("rq1_sensitivity")),
      finding("같은 90일 안에서 지속성과 확산을 측정했습니다. 오래 등장했기 때문에 확산되었다는 방향이나 인과효과는 알 수 없습니다."),
      downloadButton("rq1_csv","RQ1 추정 결과 CSV")
    ),
    tabPanel("RQ2 · 인기 → 지속성",value="rq2",
      lead("RESEARCH QUESTION 02","초기 인기가 좋은 곡은 이후에도 오래 등장할까?","초기 입력과 미래 활동 기간을 분리했습니다. 정규화 순위는 0에 가까울수록 좋습니다."),
      selectInput("rq2_timing","초기 정보와 미래 결과",c("첫날 정보 → 2–90일"=1,"첫 7일 정보 → 8–90일"=7),selected=1),
      uiOutput("rq2_finding"),fluidRow(column(6,panel("초기 순위와 이후 등장일",plotOutput("rq2_curve",height="380px"))),column(6,panel("같은 표본의 단계별 비교",plotOutput("rq2_effect",height="380px")))),
      context("순위 0.8→0.2의 표준화 대조입니다. 미래 고유 등장일 상한은 첫날 설계 89일, 첫 7일 설계 83일입니다. 두 결과의 크기로 예측 성능의 우열을 판단하지 않습니다."),
      panel("추정치와 구간",DTOutput("rq2_table")),downloadButton("rq2_csv","RQ2 추정 결과 CSV")
    ),
    tabPanel("RQ3 · 인기 → 추가 확산",value="rq3",
      lead("RESEARCH QUESTION 03","초기 인기가 좋으면 이후 새 국가에도 진입할까?","초기 진입 국가 수를 제외한 추가 확산입니다. 새 국가 진입 여부와 진입했을 때의 규모를 분리해 결합했습니다."),
      selectInput("rq3_timing","초기 정보와 미래 결과",c("첫날 정보 → 2–90일"=1,"첫 7일 정보 → 8–90일"=7),selected=1),
      fluidRow(column(6,panel("기대 추가 국가 수",plotOutput("rq3_curve",height="360px"))),column(6,panel("추가 국가 진입 확률",plotOutput("rq3_probability",height="360px")))),
      panel("보정 단계별 추가 확산 차이",plotOutput("rq3_effect",height="300px")),
      panel("과거 성과를 넓게 보정하면?",plotOutput("rq3_extended",height="240px"),
        finding(strong("초기 인기가 확산을 방해한다고 결론 내리지 않습니다."),p("첫날 분석에서 아티스트 과거 진출 시장 수와 레이블 과거 소비량을 추가하면 차이는 −0.087개국, 95% 구간 −0.377~0.203으로 0을 포함합니다.")),
        context("이 추가 보정 비교는 첫날 설계의 이번 연구의 통계 분석 결과입니다. 위 선택이 첫 7일이어도 이 패널은 첫날 설계로 고정됩니다.")),
      panel("추정치와 구간",DTOutput("rq3_table")),downloadButton("rq3_csv","RQ3 추정 결과 CSV")
    ),
    tabPanel("지도 · 곡 비교",value="maps",
      lead("COUNTRIES & ROUTES","어느 나라에서, 어디로 이어졌을까?","국가별 첫 진입 시점과 비슷하게 출발한 곡을 비교하며 확산의 경로를 살펴봅니다."),
      tabsetPanel(id="map_tab",
        tabPanel("곡별 확산 지도",panel("곡을 선택해 90일 경로 보기",selectizeInput("map_song","곡·아티스트 검색",choices=NULL),plotOutput("song_map",height="490px"),plotOutput("song_curve",height="260px"),
          context("첫날 여러 나라에 동시에 등장한 곡도 모두 표시합니다. 국가 첫 진입 기록이며, 아티스트의 국적이나 실제 청취 이동 경로를 뜻하지 않습니다."))),
        tabPanel("출발 국가별 경로",panel("자주 이어지는 국가 쌍",selectInput("route_origin","출발 국가",c("전체"="all",country_options)),sliderInput("route_count","표시할 상위 경로",min=5,max=20,value=10,step=5),
          plotOutput("route_world",height="440px"),h4("유럽 확대"),plotOutput("route_europe",height="320px"),DTOutput("route_table"),
          context("Data1 기본 집단 중 첫날 한 국가에만 진입한 곡을 사용합니다. 출발곡이 100곡 이상인 국가만 표시하며, 비율의 분모는 해당 국가에서 시작한 모든 적격 곡입니다. 2–90일의 국가 첫 진입 관계이며 미보정 탐색입니다."))),
        tabPanel("비슷하게 출발한 두 곡",panel("출발 조건이 가까운 곡 비교",DTOutput("pairs"),
          context("같은 대표 아티스트·같은 최초 국가·첫날 스트리밍 2배 이내·첫 주 활동일이 다른 곡입니다. 과거 곡 수와 진입 시기도 가까운 순으로 선정하며 확산 결과는 선정에 쓰지 않습니다. 한 곡은 한 쌍에만 사용합니다."),
          fluidRow(column(6,plotOutput("pair_map_a",height="350px")),column(6,plotOutput("pair_map_b",height="350px"))),plotOutput("pair_curve",height="300px"),context("곡 사례는 조건부 인과 비교나 통계적 증거가 아닙니다.")))
      )
    ),
    tabPanel("추가 탐색",value="explore",
      lead("EXPLORATORY EXTENSIONS","첫 주의 활동과 곡의 인기 경로","문아의 추가 아이디어를 Data1에 적용했습니다. RQ1·RQ2·RQ3의 기존 추정 결과와 구분해 읽습니다."),
      tabsetPanel(id="explore_tab",
        tabPanel("작은 출발 · 첫 주 확산",panel("작게 시작해도 새 국가에 진입했을까?",plotOutput("underdog",height="380px"),
          context("첫날 한 국가에서 시작한 곡 중 국가별 20곡 이상인 집단을 사용합니다. 같은 국가 내 첫날 스트리밍 사분위로 나눕니다. 첫 주 활동일은 최초 국가에 한정하지 않은 Data1 고유 등장일입니다. 동점은 같은 구간으로 유지합니다. 미보정 기술통계입니다.")),
          panel("첫 주에 이미 퍼진 곡을 제외하면?",plotOutput("quiet",height="350px"),DTOutput("quiet_table"),context("전체 34,008곡과 2–7일 추가 국가 진입이 없었던 하위집단을 비교합니다. 표본 구성이 다르며, 차이 감소를 인과적 설명 비율로 해석하지 않습니다."))),
        tabPanel("처음부터 인기 · 역주행",panel("분류 기준을 바꿔 살펴보기",fluidRow(column(4,numericInput("top_rank","인기 순위 기준",value=50,min=10,max=200,step=10)),column(4,numericInput("late_day","늦은 상승 기준 (일차)",value=30,min=7,max=180,step=1)),column(4,selectInput("song_type","곡 유형",c("처음부터 인기","갑자기 인기","역주행","그 밖의 곡"),selected="역주행"))),
          uiOutput("type_rules"),plotOutput("type_rates",height="310px"),DTOutput("type_songs"),plotOutput("type_map",height="430px"),
          context("첫날 한 국가에서 시작한 곡의 최초 국가 순위로 분류합니다. 최고 순위는 전체 관측 기간 기준이라 90일 이후일 수 있습니다. 기간이 겹치므로 확산의 원인이나 예측 입력으로 사용하지 않습니다. 50위·30일은 확정된 성공 기준이 아닌 탐색용 기본값입니다."))),
        tabPanel("AUC 교차검증",panel("첫 주 활동일은 추가 예측 정보를 주는가?",uiOutput("auc_info"),plotOutput("auc_plot",height="340px"),plotOutput("auc_roc",height="340px"),DTOutput("auc_table"),DTOutput("auc_gain"),
          context("Data1의 기존 시간순 분할에서 학습 집단만 아티스트 단위 5겹 교차검증했습니다. 각 fold의 결측 처리와 표준화는 해당 학습 부분에서만 적합합니다. 같은 8–90일 추가 진입 여부를 예측하며, B−A와 D−C가 첫 주 활동일의 추가 정보입니다. 첫날 모형 A에는 첫 7일 시장 수를 넣지 않습니다."),
          context("릿지 로지스틱 벌점 1을 고정했습니다. 구간은 각 곡을 학습에서 제외하고 구한 예측값을 고정한 아티스트 군집 부트스트랩 1,000회이며 모형 재학습 불확실성은 포함하지 않습니다. 검증 집단 AUC는 별도 열이고, 테스트 집단은 사용하지 않았습니다. 주 통계 분석과 별도로 새로 계산한 탐색적 기준모형이며 최종 모델 성능으로 제시하지 않습니다.")))
      )
    ),
    tabPanel("분석 기준",value="methods",
      lead("DEFINITIONS & PROVENANCE","표본과 시점을 함께 읽기","같은 ‘활동일’이나 ‘확산’이라도 측정 창과 국가 범위가 다르면 다른 분석입니다."),
      panel("Data1의 기준",tags$ul(tags$li("곡은 Spotify URI 기준입니다. 같은 제목의 버전을 임의 병합하지 않습니다."),
        tags$li("기술통계는 90일 관측을 확보하고 시작 경계를 제외한 34,008곡입니다. RQ 조정 결과는 같은 33,938곡입니다."),
        tags$li("고유 등장일은 어느 국가든 차트에 오른 날짜를 한 번씩 셉니다. 여러 국가에 동시에 등장해도 하루입니다."),
        tags$li("첫날 입력 → 2–90일 결과, 첫 7일 입력 → 8–90일 결과를 구분합니다. 최초로 관측된 차트 진입일을 1일차로 셉니다."),
        tags$li("과거 이력은 대상 곡 최초 진입 전까지만 집계합니다. 과거 이력 0이 실제 신인이라는 뜻은 아닙니다."),
        tags$li("RQ1·RQ2·RQ3의 추정 곡선은 전체 조정 표본 결과입니다. 국가를 선택해 국가별 모형으로 바꾸는 필터를 제공하지 않습니다."))),
      panel("통계와 해석",p("RQ1은 초기 시장 하한을 반영하고, RQ2는 미래 등장일 상한을 반영합니다. RQ3는 추가 진입 발생과 양성 규모를 분리해 기대값으로 결합합니다."),
        p("95% 구간은 통계 분석에서 사용한 첫 표기 아티스트 × 정확한 최초 시장 집합 두 방향 군집 계산을 그대로 사용합니다. 공동 참여·중첩 시장 등 모든 의존성을 해결한 것은 아닙니다."),
        p("모든 RQ 결과는 관측된 관련성입니다. 미관측 홍보·장르·과거 경력·차트 표본 선택 등의 한계가 남습니다.")),
      panel("자료와 시각화의 출처",p("전처리·탐색 분석·통계 추정: 이번 연구의 일별 차트 분석. 원자료 출처: Spotify 일별 차트 Kaggle 데이터."),
        p("단계별 국가 지도·경로 화살표·곡 쌍 비교·인기 유형 탐색: 문아의 spotify_merged 구현을 참고해 Data1 정의로 재구성했습니다."),
        tags$a(href="https://github.com/luna2725/Prism_project3_merge/tree/main/문아_수정/spotify_merged",target="_blank",rel="noopener","문아 통합본 소스 보기"),
        context("평균과 중앙값의 비교는 통계 분석의 이전 연구 방식 재검토에서 확인할 수 있습니다.")))
  ),
  div(class="footer","PRISM / DATA1",span("관측된 관련성과 탐색 · 국가 차트 진입은 국적 기준 해외 진출과 다릅니다."))
)

server <- function(input, output, session) {
  observeEvent(input$go_rq1,updateTabsetPanel(session,"main_tab",selected="rq1"))
  observeEvent(input$go_rq2,updateTabsetPanel(session,"main_tab",selected="rq2"))
  observeEvent(input$go_rq3,updateTabsetPanel(session,"main_tab",selected="rq3"))
  observeEvent(input$eda_section,{
    z<-catalog[catalog$section==input$eda_section,]
    updateSelectInput(session,"eda_plot",choices=setNames(z$id,z$title),selected=z$id[1])
  })
  selected_eda <- reactive({req(input$eda_plot);catalog[catalog$id==input$eda_plot,,drop=FALSE]})
  output$eda_info <- renderUI({z<-selected_eda();tagList(h4(z$title),p(z$question),context(paste("분석 단위:",gsub("원래 CP[1-4] 표의 집계 단위","해당 그림의 원천 집계표 기준",z$unit))),context(z$note))})
  output$eda_image <- renderUI({z<-selected_eda();tags$img(src=paste0("eda/",z$id,".png"),class="eda-image",alt=z$title)})
  output$eda_download <- downloadHandler(filename=function()paste0(input$eda_plot,".png"),content=function(file)file.copy(file.path("www/eda",paste0(input$eda_plot,".png")),file))
  output$country_month <- renderPlot({
    req(input$countries);x<-as.data.frame(read_app("cp2__country_month"));x<-x[as.character(x$country)%in%input$countries,];x$country<-ko(x$country)
    ggplot(x,aes(as.Date(paste0(month_label,"-01")),streams_per_day,colour=country))+geom_line(linewidth=1)+labs(x=NULL,y="일평균 차트 스트리밍",colour=NULL)+theme_app()
  })
  output$rq1_effect <- renderPlot(forest_plot(rq1,"기대 국가 수 차이 (7→30일)"))
  output$rq1_curve <- renderPlot({req(input$rq1_stage);z<-curves[curves$rq=="RQ1" & curves$stage==input$rq1_stage & curves$timing==1,];curve_plot(z,"첫 90일 고유 등장일","기대 진입 국가 수")})
  table_dt <- function(z) datatable(z,rownames=FALSE,options=list(pageLength=8,scrollX=TRUE,dom="tip",language=list(info="전체 _TOTAL_개 중 _START_–_END_",infoEmpty="표시할 결과 없음",zeroRecords="해당 결과가 없습니다.",paginate=list(previous="이전",`next`="다음"))))
  output$rq1_sensitivity <- renderDT({x<-effects[effects$rq=="RQ1" & effects$stage=="D" & effects$part=="mean" & effects$contrast=="duration_7_to_30_days",];table_dt(plot_table(x))})
  rq2_selected <- reactive(effect_rows(effects,"RQ2",as.integer(req(input$rq2_timing))))
  output$rq2_finding <- renderUI({x<-rq2_selected();z<-x[x$stage=="D",];finding(strong(sprintf("순위 0.8→0.2: 이후 고유 등장일 %+.3f일",z$effect)),p(sprintf("95%% 구간 %.3f~%.3f · %s곡",z$ci_low,z$ci_high,fmt(z$n))))})
  output$rq2_effect <- renderPlot(forest_plot(rq2_selected(),"미래 고유 등장일 차이"))
  output$rq2_curve <- renderPlot({t<-as.integer(req(input$rq2_timing));z<-curves[curves$rq=="RQ2" & curves$stage=="D" & curves$timing==t,];curve_plot(z,"초기 정규화 순위 (0이 좋음)","이후 고유 등장일",TRUE)})
  output$rq2_table <- renderDT(table_dt(plot_table(rq2_selected())))
  rq3_selected <- reactive(effect_rows(effects,"RQ3",as.integer(req(input$rq3_timing))))
  output$rq3_effect <- renderPlot(forest_plot(rq3_selected(),"기대 추가 국가 수 차이 (순위 0.8→0.2)"))
  output$rq3_curve <- renderPlot({t<-as.integer(req(input$rq3_timing));z<-curves[curves$rq=="RQ3" & curves$stage=="D" & curves$timing==t & curves$part=="mean",];curve_plot(z,"초기 정규화 순위 (0이 좋음)","기대 추가 국가 수",TRUE)})
  output$rq3_probability <- renderPlot({t<-as.integer(req(input$rq3_timing));z<-curves[curves$rq=="RQ3" & curves$stage=="D" & curves$timing==t & curves$part=="any",];curve_plot(z,"초기 정규화 순위 (0이 좋음)","추가 국가 진입 확률 (%)",TRUE,TRUE)})
  output$rq3_extended <- renderPlot({x<-effect_rows(effects,"RQ3",scenarios=c("primary","expanded_past"));x<-x[x$stage=="D",];x$stage<-ifelse(x$scenario=="primary","기본 과거 이력","과거 시장 범위·소비량 추가");
    ggplot(x,aes(effect,stage))+geom_vline(xintercept=0,linetype=2,colour="#AAB8AE")+geom_segment(aes(x=ci_low,xend=ci_high,yend=stage),linewidth=1.4,colour=PALE)+geom_point(size=4,colour=GREEN)+geom_text(aes(label=sprintf("%+.3f",effect)),vjust=-1.1,family=FONT)+labs(x="첫날 순위 0.8→0.2의 기대 추가 국가 수 차이",y=NULL)+theme_app()})
  output$rq3_table <- renderDT(table_dt(plot_table(rq3_selected())))
  for(id in c("rq1","rq2","rq3")) local({k<-id;output[[paste0(k,"_csv")]]<-downloadHandler(filename=function()paste0(k,"_data1_effects.csv"),content=function(file)write.csv(effects[effects$rq==toupper(k),],file,row.names=FALSE,fileEncoding="UTF-8"))})
  observe({labels<-paste(as.character(songs$track_name),"·",as.character(songs$artist_names));updateSelectizeInput(session,"map_song",choices=setNames(as.character(songs$song_id),labels),selected=as.character(selected_song),server=TRUE)})
  map_song <- reactive({req(input$map_song);songs[match(as.integer(input$map_song),songs$song_id),,drop=FALSE]})
  output$song_map <- renderPlot(diffusion_map(map_song(),first,geography))
  output$song_curve <- renderPlot(diffusion_curve(map_song()$song_id,first,songs))
  route_data <- reactive({x<-route_all;if(!is.null(input$route_origin) && input$route_origin!="all")x<-x[x$from==input$route_origin,];head(x,as.integer(req(input$route_count)))})
  output$route_world <- renderPlot({x<-route_data();validate(need(nrow(x)>0,"출발곡 100곡 이상인 국가의 경로만 표시합니다."));route_map(x,geography)})
  output$route_europe <- renderPlot({x<-route_data();validate(need(nrow(x)>0,"해당 경로가 없습니다."));route_map(x,geography,TRUE)})
  output$route_table <- renderDT({x<-route_data();table_dt(data.frame(출발국=ko(x$from),도착국=ko(x$to),진입곡=x$n,출발곡분모=x$denominator,진입비율=pct(x$total)))})
  output$pairs <- renderDT({p<-pair_candidates;datatable(data.frame(아티스트=as.character(single$artist_names[p$a]),최초국가=ko(single$first_country[p$a]),곡A=as.character(single$track_name[p$a]),곡B=as.character(single$track_name[p$b]),A활동일=single$active7[p$a],B활동일=single$active7[p$b],A추가국가=single$new8_90[p$a],B추가국가=single$new8_90[p$b]),
    rownames=FALSE,selection=list(mode="single",selected=1),options=list(pageLength=5,scrollX=TRUE,language=list(search="곡·아티스트 검색:")))})
  pair_ids <- reactive({validate(need(nrow(pair_candidates)>0,"조건에 맞는 곡 쌍이 없습니다."));i<-input$pairs_rows_selected;if(!length(i)||i>nrow(pair_candidates))i<-1;single$song_id[unlist(pair_candidates[i,c("a","b")])]})
  output$pair_map_a <- renderPlot(diffusion_map(songs[match(pair_ids()[1],songs$song_id),],first,geography))
  output$pair_map_b <- renderPlot(diffusion_map(songs[match(pair_ids()[2],songs$song_id),],first,geography))
  output$pair_curve <- renderPlot(diffusion_curve(pair_ids(),first,songs))
  small_start <- reactive({x<-single;n<-table(x$first_country);x<-x[x$first_country%in%names(n[n>=20]),];
    x$q<-ave(x$first_log_streams,x$first_country,FUN=function(v){br<-quantile(v,c(.25,.5,.75),names=FALSE);findInterval(v,br,left.open=TRUE)+1L});rate_table(x,c("q","stay"))})
  output$underdog <- renderPlot({z<-small_start();z$q<-factor(z$q,1:4,c("하위 25%","25–50%","50–75%","상위 25%"));
    ggplot(z,aes(q,rate,fill=stay))+geom_col(position=position_dodge(.75),width=.65)+geom_text(aes(label=paste0(pct(rate),"\n",fmt(n),"곡")),position=position_dodge(.75),vjust=-.2,size=3.5,family=FONT)+scale_fill_manual(values=c(PALE,GREEN),name="첫 주 활동일")+scale_y_continuous(labels=pct,expand=expansion(c(0,.2)))+labs(x="같은 국가 내 첫날 스트리밍 구간",y="8–90일 추가 국가 진입 비율")+theme_app()})
  quiet_rates <- reactive({a<-rate_table(songs,"stay");a$population<-"전체 적격 곡";b<-rate_table(songs[songs$early_new==0,],"stay");b$population<-"2–7일 확산 없는 곡";rbind(a,b)})
  output$quiet <- renderPlot({z<-quiet_rates();ggplot(z,aes(stay,rate,fill=population))+geom_col(position=position_dodge(.75),width=.65)+geom_text(aes(label=paste0(pct(rate),"\n",fmt(n),"곡")),position=position_dodge(.75),vjust=-.2,size=3.7,family=FONT)+scale_fill_manual(values=c(PALE,GREEN),name=NULL)+scale_y_continuous(labels=pct,expand=expansion(c(0,.2)))+labs(x="첫 주 고유 등장일",y="8–90일 추가 국가 진입 비율")+theme_app()})
  output$quiet_table <- renderDT({z<-quiet_rates();table_dt(data.frame(대상=z$population,첫주활동=z$stay,곡수=z$n,추가진입비율=pct(z$rate),평균추가국가=round(z$mean,3)))})
  typed <- reactive({top<-as.integer(req(input$top_rank));late<-as.integer(req(input$late_day));validate(need(is.finite(top)&&top>=10&&top<=200&&is.finite(late)&&late>=7&&late<=180,"분류 기준 범위를 확인하세요."));x<-single;x$type<-song_types(x$first_rank,x$peak_rank,x$days_to_peak,top,late);x})
  output$type_rules <- renderUI({req(input$top_rank,input$late_day);context(sprintf("처음부터 인기: 첫날 %d위 이내 / 갑자기 인기: %d위 밖 출발 후 %d일 안에 기준 순위 진입 + 순위 숫자 절반 이하 / 역주행: 같은 상승이 %d일 이후 / 그 밖의 곡: 나머지",input$top_rank,input$top_rank,input$late_day,input$late_day))})
  output$type_rates <- renderPlot({z<-rate_table(typed(),"type");ggplot(z,aes(rate,type,fill=type))+geom_col(width=.65)+geom_text(aes(label=paste0(pct(rate)," · ",fmt(n),"곡")),hjust=-.1,family=FONT)+scale_fill_manual(values=c(GREEN,"#6B9D7D",GOLD,"#BBC8BE"),guide="none")+scale_x_continuous(labels=pct,expand=expansion(c(0,.35)))+labs(x="8–90일 추가 국가 진입 비율",y=NULL)+theme_app()})
  type_rows <- reactive({x<-typed();x<-x[x$type==req(input$song_type),];x[order(-x$new8_90,x$song_id),]})
  output$type_songs <- renderDT({x<-type_rows();datatable(data.frame(곡=as.character(x$track_name),아티스트=as.character(x$artist_names),최초국가=ko(x$first_country),첫순위=x$first_rank,최고순위=x$peak_rank,최고순위일차=x$days_to_peak,추가국가=x$new8_90),rownames=FALSE,selection=list(mode="single",selected=1),options=list(pageLength=5,scrollX=TRUE))})
  output$type_map <- renderPlot({x<-type_rows();validate(need(nrow(x)>0,"해당 유형의 곡이 없습니다."));i<-input$type_songs_rows_selected;if(!length(i)||i>nrow(x))i<-1;diffusion_map(x[i,],first,geography)})
  output$auc_info <- renderUI({if(is.null(auc_res))return(context("AUC 결과를 준비하지 않았습니다. scripts/build_auc.R 실행 후 앱을 다시 시작하세요."));tagList(p(sprintf("학습 %s곡 · 아티스트를 5개 집단으로 나눈 교차검증 · 별도 검증 %s곡 · 테스트 %s곡 미사용",fmt(auc_res$n_train),fmt(auc_res$n_validation),fmt(auc_res$n_test_untouched))),finding(sprintf("첫 주 활동일 추가: B−A %+.4f / 이미 시작된 확산을 알 때 D−C %+.4f",auc_res$gain$diff[1],auc_res$gain$diff[2])))})
  output$auc_plot <- renderPlot({validate(need(!is.null(auc_res),"AUC 결과 준비 중"));z<-auc_res$tab;z$label<-factor(z$label,rev(z$label));ggplot(z,aes(auc,label))+geom_segment(aes(x=lo,xend=hi,yend=label),colour=PALE,linewidth=1.5)+geom_point(colour=GREEN,size=4)+geom_text(aes(label=sprintf("%.3f",auc)),vjust=-1.2,family=FONT)+labs(x="학습 내부 교차검증 AUC · 95% 구간",y=NULL)+theme_app()})
  output$auc_roc <- renderPlot({validate(need(!is.null(auc_res),"AUC 결과 준비 중"));ggplot(auc_res$roc,aes(fpr,tpr,colour=model))+geom_abline(linetype=3,colour="#AAB8AE")+geom_line(linewidth=.9)+coord_equal()+labs(x="위양성률",y="민감도",colour=NULL)+theme_app()})
  output$auc_table <- renderDT({req(auc_res);z<-auc_res$tab;table_dt(data.frame(모형=z$label,교차검증AUC=round(z$auc,4),하한=round(z$lo,4),상한=round(z$hi,4),별도검증AUC=round(z$validation_auc,4)))})
  output$auc_gain <- renderDT({req(auc_res);z<-auc_res$gain;table_dt(data.frame(비교=z$comparison,AUC증가분=round(z$diff,4),하한=round(z$lo,4),상한=round(z$hi,4)))})
}

legacy_ui <- ui
legacy_server <- server
