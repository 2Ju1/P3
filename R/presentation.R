# A fixed, reviewable 600-second route. Full research UI/server stay available.
talk_plan<-data.frame(id=c('question','data','eda','rq1','rq2','rq3','map','prediction','closing'),
 label=c('연구 질문','데이터 점검','초기 확산 구분','RQ1','RQ2','RQ3','확산 지도','예측 검증','결론'),
 seconds=c(45,75,60,90,85,90,65,55,35),stringsAsFactors=FALSE)
talk_theme<-function()theme_app()+theme(text=element_text(size=18),axis.text=element_text(size=14),axis.title=element_text(size=15),legend.text=element_text(size=13),plot.title=element_text(size=18),plot.subtitle=element_text(size=13),plot.margin=margin(16,24,16,16))
talk_plot<-function(id)plotOutput(paste0('talk_',id),height='430px',width='100%')
talk_scene<-function(i,title,visual,takeaway,source)tags$section(class=paste('talk-scene',if(i==1)'is-current'),`data-talk-step`=i-1,`aria-label`=paste(i,talk_plan$label[i]),
 div(class='talk-scene-heading',span(class='talk-eyebrow',sprintf('%02d / 09 · %s',i,talk_plan$label[i])),h1(title)),
 div(class='talk-visual',visual),p(class='talk-takeaway',takeaway),p(class='talk-source',source))
talk_metric<-function(value,label)div(class='talk-metric',strong(value),span(label))
talk_ui<-tagList(
 tags$head(tags$link(rel='stylesheet',href='presentation.css?v=4'),tags$script(src='presentation.js?v=2'),tags$script(HTML("document.documentElement.classList.add('presentation-active');"))),
 div(class='talk-mode-bar',div(strong('PRISM'),span('SPOTIFY / DATA 1')),tags$button(type='button',id='talk-mode-toggle','상세 분석 보기',`aria-pressed`='false')),
 div(id='talk-shell',
 div(class='talk-progress',lapply(seq_len(nrow(talk_plan)),function(i)tags$button(type='button',`data-talk-go`=i-1,class=if(i==1)'is-current',`aria-label`=paste(i,talk_plan$label[i]),span(sprintf('%02d',i)),talk_plan$label[i]))),
 talk_scene(1,'오래 남는 곡은, 더 멀리 퍼질까?',
 div(class='talk-question-flow',div(span('출발점'),'초기 인기'),span(class='talk-flow-arrow','→'),div(span('성과 1'),'차트 지속성'),div(span('성과 2'),'국가 간 확산')),
 '지속성과 확산을 구분해 세 연구 질문으로 검증합니다.',
 'Spotify 일별 차트 · 2017–2018 · 국가·지역 59개 시장'),
 talk_scene(2,'같은 조건에서 비교할 수 있는 곡만 남겼습니다.',
 tagList(div(class='talk-metrics',talk_metric('7,170,112','원자료 기록 · global 포함'),talk_metric('34,008','완전한 90일 탐색 대상'),talk_metric('33,938','통계 분석 공통 대상')),talk_plot('calendar')),
 '시장별 관측 범위를 확인하고, 모든 곡을 같은 90일 창으로 비교합니다.',
 '관측 달력 · 미국·영국·일본·베트남 · 2017–2018 / 회색은 미관측'),
 talk_scene(3,'첫 주 활동과 이미 시작된 확산은 다릅니다.',talk_plot('early'),
 '초기 확산을 구분해야 첫 주 활동의 의미를 과장하지 않습니다.',
 '전체 34,008곡 / 2–7일 추가 진입 없는 30,936곡 · 결과: 8–90일 신규 국가 진입 · 미보정 기술통계'),
 talk_scene(4,'RQ1 · 오래 등장한 곡은 더 넓게 퍼졌을까?',
 tagList(div(class='talk-mini-flow',span('첫날 이미 진입한 국가'),span('+'),span('이후 추가 진입 국가'),span('='),strong('90일 총 국가 수')),talk_plot('rq1')),
 sprintf('출발 조건을 고려해도 활동 7→30일은 %+.3f개국과 관련됩니다.',rq1main$effect),
 '같은 33,938곡 · 활동일·진입 국가 수 모두 첫 90일 · 점과 선: 추정 차이와 95% 구간 · 인과효과 아님'),
 talk_scene(5,'RQ2 · 좋은 초기 순위는 오래 남는 것과 관련될까?',talk_plot('rq2'),
 sprintf('첫날 상대 순위 0.8→0.2는 이후 등장일 %+.3f일과 관련됩니다.',rq2main$effect),
 '33,938곡 · 첫날 정보 → 2–90일 고유 등장일 · 사전 성과·시장·시간 조정 · 음영: 95% 구간'),
 talk_scene(6,'RQ3 · 좋은 초기 순위는 추가 확산으로도 이어질까?',talk_plot('rq3'),
 '과거 성과를 넓게 고려하면 관계는 불확실해집니다.',
 '같은 33,938곡 · 첫날 순위 0.8→0.2와 2–90일 추가 국가 수 · 점과 선: 차이와 95% 구간 · 0 포함 여부 확인'),
 talk_scene(7,'한 곡의 확산을 지도에서 따라가 봅니다.',talk_plot('map'),
 '같은 90일 안에서도 국가별 첫 진입 시점은 다릅니다.',
 '실제 사례 · 8–90일 추가 국가 수가 가장 많은 곡을 선택 · 전체 곡의 대표 사례나 국가 간 전파의 증거는 아님'),
 talk_scene(8,'첫 주 정보는 미래 확산을 구별하는 데 도움이 될까?',talk_plot('auc'),
 '첫 주 정보의 추가 가치는 실제 검증 집단에서 확인합니다.',
 '정답: 8–90일 신규 국가 진입 여부 · 검증 4,519곡 · 테스트 4,952곡 미사용 · 추가 국가 수·활동일 최종 모델은 미학습'),
 talk_scene(9,'차트에 오래 남는 것과, 새 시장에 퍼지는 것은 다릅니다.',
 div(class='talk-conclusions',div(span('RQ1'),'지속성과 총 확산은 관련'),div(span('RQ2'),'초기 인기는 이후 지속성과 관련'),div(span('RQ3'),'추가 확산의 관계는 보정에 민감')),
 '초기 인기·초기 확산·사전 성과를 나누어 봐야 합니다.',
 '관측 자료의 통계적 관련성 · 미관측 홍보·장르·이전 경력 등 한계 / 자세한 방법과 추가 탐색은 상세 분석에서 확인'),
 div(class='talk-controls',tags$button(type='button',id='talk-prev','← 이전'),span(id='talk-position',`aria-live`='polite','01 / 09 · 0:00–0:45'),tags$button(type='button',id='talk-next','다음 →'))))
# Append without replacing bslib page metadata or original dependencies.
ui[[length(ui)+1L]]<-talk_ui
research_server<-server
presentation_server<-function(input,output,session){
 output$talk_calendar<-renderPlot({x<-date_subset(read_core('cp1__market_calendar'),as.Date(c('2017-01-01','2018-12-31')),c('us','gb','jp','vn'));x$label<-factor(ko(x$country),rev(ko(c('us','gb','jp','vn'))));x$rows[!x$chart_observed]<-NA
  ggplot(x,aes(as.Date(date),label,fill=rows))+geom_tile()+scale_fill_gradient(low='#D9EBDD',high=GREEN,na.value='#E2E8F0',name='차트 기록 수')+labs(x=NULL,y=NULL)+talk_theme()})
 output$talk_early<-renderPlot({x<-early_spread_summary();ggplot(x,aes(stay,rate,fill=population))+geom_col(position=position_dodge(.74),width=.62)+geom_text(aes(label=sprintf('%s\n%s곡',pct(rate),fmt(n))),position=position_dodge(.74),vjust=-.3,size=5,family=FONT)+scale_fill_manual(values=c('#A6CAB4',GREEN),name=NULL)+scale_y_continuous(labels=pct,expand=expansion(c(0,.23)))+labs(x='첫 주 고유 등장일',y='8–90일 신규 국가 진입 비율')+talk_theme()})
 output$talk_rq1<-renderPlot({x<-rq1[rq1$stage%in%c('A','A0','D'),];x$step<-factor(x$stage,c('D','A0','A'),c('시장·시간까지 조정','첫날 국가 수 하한 반영','단순 관계'));ggplot(x,aes(effect,step))+geom_vline(xintercept=0,linetype=2,colour='#94A3B8')+geom_segment(aes(x=ci_low,xend=ci_high,yend=step),linewidth=2,colour=PALE)+geom_point(size=5,colour=GREEN)+geom_text(aes(label=sprintf('%+.3f',effect)),vjust=-1,size=5,family=FONT)+labs(x='활동 7→30일의 기대 진입 국가 수 차이',y=NULL)+talk_theme()})
 output$talk_rq2<-renderPlot({x<-curves[curves$rq=='RQ2' & curves$stage=='D' & curves$timing==1 & curves$part=='mean',];curve_plot(x,'첫날 상대 순위 · 왼쪽이 더 좋은 순위','2–90일 기대 고유 등장일')+talk_theme()})
 output$talk_rq3<-renderPlot({x<-effect_rows(effects,'RQ3',scenarios=c('primary','expanded_past'));x<-x[x$stage=='D',];x$condition<-factor(x$scenario,c('expanded_past','primary'),c('과거 성과를 넓게 조정','기본 조정'));ggplot(x,aes(effect,condition))+geom_vline(xintercept=0,linetype=2,colour='#94A3B8')+geom_segment(aes(x=ci_low,xend=ci_high,yend=condition),linewidth=2,colour=PALE)+geom_point(size=5,colour=GREEN)+geom_text(aes(label=sprintf('%+.3f',effect)),vjust=-1,size=5,family=FONT)+labs(x='첫날 상대 순위 0.8→0.2의 기대 추가 국가 수 차이',y=NULL)+talk_theme()})
 output$talk_map<-renderPlot({s<-songs[match(selected_song,songs$song_id),];diffusion_map(s,first,geography)+theme(legend.text=element_text(size=12),plot.title=element_text(size=20),plot.subtitle=element_text(size=14))})
 output$talk_auc<-renderPlot({validate(need(!is.null(auc_res),'저장된 검증 결과가 없습니다.'));x<-auc_res$tab;x$label<-factor(x$label,rev(x$label));ggplot(x,aes(validation_auc,label))+geom_point(shape=21,fill=GREEN,colour=INK,size=6)+geom_text(aes(label=sprintf('%.3f',validation_auc)),vjust=-1,size=5,family=FONT)+scale_x_continuous(limits=c(.5,1))+labs(x='시간상 이후 검증 집단 AUC · 0.5 무작위 / 1 완벽한 구분',y=NULL)+talk_theme()})
}
server<-function(input,output,session){research_server(input,output,session);presentation_server(input,output,session)}
