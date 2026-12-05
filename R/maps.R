# Map presentation adapted from Moona's spotify_merged app; all rows are Data1.
PERIODS <- c("첫날 (동시 진입 포함)","2–7일","8–30일","31–60일","61–90일","90일 내 미진입","분석 대상 밖")
MAPCOL <- setNames(c(GOLD,"#0A3D2A","#287F53","#6DB38A","#BFDFCB","#E1E8E2","#F3F5F2"),PERIODS)
diffusion_map <- function(song, first, geography) {
  x <- first[first$song_id==song$song_id & first$lag_day<=89, ,drop=FALSE]
  x$period <- factor(as.character(cut(x$lag_day+1,c(0,1,7,30,60,90),labels=PERIODS[1:5])),PERIODS)
  w <- geography$world
  w$period <- as.character(x$period[match(w$code,as.character(x$country))]); w$period[is.na(w$period)] <- PERIODS[6]
  scope <- if (is.null(geography$scope)) setdiff(names(KO),"global") else geography$scope
  w$period[is.na(w$code) | !w$code %in% scope] <- PERIODS[7]
  w$period <- factor(w$period,PERIODS)
  pts <- geography$centers[geography$centers$code %in% as.character(x$country),]
  pts$period <- x$period[match(pts$code,as.character(x$country))]
  ggplot2::ggplot(w,ggplot2::aes(long,lat,group=group,fill=period)) +
    ggplot2::geom_polygon(colour="#303B42",linewidth=.13,show.legend=TRUE) +
    ggplot2::geom_point(data=pts,ggplot2::aes(long,lat,fill=period),inherit.aes=FALSE,shape=21,size=2.8,colour=INK,show.legend=FALSE) +
    ggplot2::scale_fill_manual(values=MAPCOL,drop=FALSE,name=NULL) + ggplot2::guides(fill=ggplot2::guide_legend(ncol=2,byrow=TRUE)) + ggplot2::coord_quickmap(ylim=c(-56,80)) +
    ggplot2::labs(title=as.character(song$track_name),subtitle=sprintf("첫날 %d개국 · 첫 주 활동 %d일 · 8–90일 추가 %d개국",song$markets1,song$active7,song$new8_90)) +
    theme_map()
}
diffusion_curve <- function(ids, first, songs) {
  z <- do.call(rbind,lapply(ids,function(id) {
    days <- first$lag_day[first$song_id==id & first$lag_day<=89]+1L
    data.frame(day=1:90,countries=cumsum(tabulate(days,90)),song=as.character(songs$track_name[match(id,songs$song_id)]))
  }))
  ggplot2::ggplot(z,ggplot2::aes(day,countries,colour=song)) + ggplot2::geom_step(linewidth=1.15) +
    ggplot2::scale_colour_manual(values=c(GREEN,GOLD),name=NULL) + ggplot2::geom_vline(xintercept=7.5,linetype=3,colour="#9AAEA0") +
    ggplot2::scale_x_continuous(breaks=c(1,7,30,60,90)) + ggplot2::labs(x="최초 국가 차트 진입 후 일차",y="누적 진입 국가 수") + theme_app()
}
route_summary <- function(s, first, minimum = 100) {
  origins <- s[s$n_origins==1 & !is.na(s$first_country),]
  n <- table(origins$first_country)
  origins <- origins[origins$first_country %in% names(n[n>=minimum]),]
  x <- merge(first[first$lag_day>=1 & first$lag_day<=89,], origins[,c("song_id","first_country")],by="song_id")
  x$period <- ifelse(x$lag_day<=6,"2–7일","8–90일")
  z <- aggregate(song_id~first_country+country,x,length); names(z)<-c("from","to","n")
  z$total <- z$n/as.numeric(n[z$from]); z$denominator <- as.integer(n[z$from])
  z[order(-z$total,z$from,z$to),]
}
route_map <- function(z, geography, europe = FALSE) {
  ctr <- geography$centers
  z$x <- ctr$long[match(z$from,ctr$code)]; z$y <- ctr$lat[match(z$from,ctr$code)]
  z$xe <- ctr$long[match(z$to,ctr$code)]; z$ye <- ctr$lat[match(z$to,ctr$code)]
  in_eu <- function(x,y) x > -25 & x < 40 & y > 35 & y < 72
  eu <- in_eu(z$x,z$y) & in_eu(z$xe,z$ye)
  z <- z[if(europe) eu else !eu, ,drop=FALSE]
  if (!nrow(z)) return(ggplot2::ggplot()+ggplot2::annotate("text",x=0,y=0,label="해당 경로가 없습니다",family=FONT)+ggplot2::theme_void())
  w <- geography$world; w$role <- "other"; w$role[w$code%in%z$to]<-"to"; w$role[w$code%in%z$from]<-"from"
  pts <- unique(rbind(data.frame(code=z$from,x=z$x,y=z$y),data.frame(code=z$to,x=z$xe,y=z$ye)))
  ggplot2::ggplot() + ggplot2::geom_polygon(data=w,ggplot2::aes(long,lat,group=group,fill=role),colour="#303B42",linewidth=.12) +
    ggplot2::scale_fill_manual(values=c(other="#273239",from=GOLD,to="#4C9A77"),guide="none") +
    ggplot2::geom_curve(data=z,ggplot2::aes(x=x,y=y,xend=xe,yend=ye,linewidth=total),curvature=if(europe).35 else -.23,
      colour=GREEN,alpha=.9,arrow=ggplot2::arrow(length=grid::unit(2.5,"mm"),type="closed")) +
    ggplot2::scale_linewidth(range=c(.5,2.2),guide="none") +
    ggplot2::geom_point(data=pts,ggplot2::aes(x,y),colour=INK,size=1.5) +
    ggplot2::geom_label(data=pts,ggplot2::aes(x,y,label=ko(code)),family=FONT,size=3,linewidth=0,vjust=1.3,fill="#101418E6") +
    ggplot2::coord_quickmap(xlim=if(europe)c(-25,40) else c(-170,180),ylim=if(europe)c(35,72) else c(-56,80)) +
    theme_map()
}
