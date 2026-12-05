read_app <- function(key) readRDS(file.path("data", paste0(key, ".rds")))
fmt <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)
pct <- function(x) sprintf("%.1f%%", 100 * x)
GREEN <- "#14633F"; INK <- "#173C2D"; GOLD <- "#D59B31"; PALE <- "#BCD8C8"
KO <- c(ar="아르헨티나",at="오스트리아",au="호주",be="벨기에",bo="볼리비아",br="브라질",ca="캐나다",ch="스위스",cl="칠레",co="콜롬비아",cr="코스타리카",cz="체코",de="독일",dk="덴마크",do="도미니카공화국",ec="에콰도르",ee="에스토니아",es="스페인",fi="핀란드",fr="프랑스",gb="영국",gr="그리스",gt="과테말라",hk="홍콩",hn="온두라스",hu="헝가리",id="인도네시아",ie="아일랜드",is="아이슬란드",it="이탈리아",jp="일본",lt="리투아니아",lu="룩셈부르크",lv="라트비아",mx="멕시코",my="말레이시아",ni="니카라과",nl="네덜란드",no="노르웨이",nz="뉴질랜드",pa="파나마",pe="페루",ph="필리핀",pl="폴란드",pt="포르투갈",py="파라과이",se="스웨덴",sg="싱가포르",sk="슬로바키아",sv="엘살바도르",th="태국",tr="튀르키예",tw="대만",us="미국",uy="우루과이",vn="베트남",global="Global (별도 차트)")
KO <- c(KO, bg="불가리아", ro="루마니아", za="남아프리카공화국")
ko <- function(x) { x <- as.character(x); y <- unname(KO[x]); y[is.na(y)] <- toupper(x[is.na(y)]); y }
FONT <- if (Sys.info()[["sysname"]] == "Darwin") "Apple SD Gothic Neo" else "sans"
theme_app <- function() ggplot2::theme_minimal(base_size = 13, base_family = FONT) +
  ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), panel.grid.major = ggplot2::element_line(colour = "#EBF0EC"),
    text = ggplot2::element_text(colour = INK), legend.position = "bottom",
    plot.title = ggplot2::element_text(face = "bold", size = 15), axis.title = ggplot2::element_text(size = 11))
effect_rows <- function(e, rq_id, t = 1, part_id = "mean", scenarios = "primary") {
  contrast_id <- if (rq_id == "RQ1") "duration_7_to_30_days" else if (part_id == "any") "rank_0.8_to_0.2_any" else "rank_0.8_to_0.2"
  e[as.character(e$rq) == rq_id & e$timing == t & as.character(e$part) == part_id &
    as.character(e$scenario) %in% scenarios & as.character(e$scope) == "all59" &
    as.character(e$contrast) == contrast_id, , drop = FALSE]
}
stage_names <- c(A="단순 평균 관계", A0="초기 시장 하한 반영", B="초기 인기·확산", C="+ 아티스트·레이블 이력", D="+ 시장·시간 조건")
forest_plot <- function(z, xlab) {
  z$step <- factor(paste(z$stage, unname(stage_names[as.character(z$stage)])),
                   rev(unique(paste(z$stage, unname(stage_names[as.character(z$stage)])))))
  ggplot2::ggplot(z, ggplot2::aes(effect, step)) +
    ggplot2::geom_vline(xintercept=0, linetype=2, colour="#AAB8AE") +
    ggplot2::geom_segment(ggplot2::aes(x=ci_low,xend=ci_high,yend=step), linewidth=1.4, colour=PALE) +
    ggplot2::geom_point(size=4,colour=GREEN) +
    ggplot2::geom_text(ggplot2::aes(label=sprintf("%+.3f",effect)),vjust=-1.2,size=4,family=FONT) +
    ggplot2::labs(x=xlab,y=NULL) + theme_app()
}
curve_plot <- function(z, xlab, ylab, reverse = FALSE, probability = FALSE) {
  if (probability) { z$estimate <- 100*z$estimate; z$ci_low <- 100*z$ci_low; z$ci_high <- 100*z$ci_high }
  p <- ggplot2::ggplot(z,ggplot2::aes(value,estimate)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin=ci_low,ymax=ci_high),fill=PALE,alpha=.55) +
    ggplot2::geom_line(linewidth=1.2,colour=GREEN) + ggplot2::labs(x=xlab,y=ylab) + theme_app()
  if (reverse) p <- p + ggplot2::scale_x_reverse()
  p
}
rate_table <- function(d, groups) {
  g <- interaction(d[groups], drop=TRUE, lex.order=TRUE)
  rows <- split(seq_len(nrow(d)), g)
  do.call(rbind,lapply(rows,function(i) {
    p <- mean(d$new8_90[i] > 0); n <- length(i); z <- qnorm(.975)
    center <- (p+z^2/(2*n))/(1+z^2/n); half <- z*sqrt(p*(1-p)/n+z^2/(4*n^2))/(1+z^2/n)
    cbind(d[i[1],groups,drop=FALSE],data.frame(n=n,rate=p,lo=center-half,hi=center+half,mean=mean(d$new8_90[i])))
  }))
}
song_types <- function(first_rank, peak_rank, days_to_peak, top = 50, late = 30) {
  rose <- !is.na(first_rank) & !is.na(peak_rank) & first_rank>top & peak_rank<=top & peak_rank<=first_rank/2
  type <- rep("그 밖의 곡",length(first_rank))
  type[!is.na(first_rank) & first_rank<=top] <- "처음부터 인기"
  type[rose & !is.na(days_to_peak) & days_to_peak<=late] <- "갑자기 인기"
  type[rose & !is.na(days_to_peak) & days_to_peak>late] <- "역주행"
  factor(type,c("처음부터 인기","갑자기 인기","역주행","그 밖의 곡"))
}
make_pairs <- function(s, limit = 150) {
  groups <- split(seq_len(nrow(s)),paste(s$artist_id,s$first_country))
  pairs <- do.call(rbind,lapply(groups[lengths(groups)>1], function(i) {
    comb <- t(combn(i,2)); a <- comb[,1]; b <- comb[,2]
    ok <- s$active7[a]!=s$active7[b] & abs(s$first_log_streams[a]-s$first_log_streams[b])<=log(2)
    a <- a[ok]; b <- b[ok]
    if (!length(a)) return(NULL)
    score <- abs(s$first_log_streams[a]-s$first_log_streams[b])/log(2) +
      abs(log1p(s$artist_prior_tracks[a])-log1p(s$artist_prior_tracks[b])) +
      abs(as.numeric(as.Date(s$first_date[a])-as.Date(s$first_date[b])))/365
    data.frame(a=a,b=b,score=score)
  }))
  if (is.null(pairs)) return(data.frame(a=integer(),b=integer(),score=numeric()))
  pairs <- pairs[order(pairs$score,pairs$a,pairs$b),]; used <- logical(nrow(s)); keep <- integer()
  for (i in seq_len(nrow(pairs))) {
    ab <- unlist(pairs[i,c("a","b")]); if (!any(used[ab])) { keep<-c(keep,i); used[ab]<-TRUE }
    if (length(keep)>=limit) break
  }
  pairs[keep,,drop=FALSE]
}
