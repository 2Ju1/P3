# Optional extension. Never replaces the user's CP3 statistical models.
# Five-fold artist-group CV inside the existing chronological TRAIN partition.
# Validation is reported separately; test outcomes are never used for fitting.
args <- commandArgs(trailingOnly=TRUE)
root <- if(length(args)) normalizePath(args[1]) else normalizePath(".")
app <- file.path(root,"spotify_data1")
source(file.path(root,"data1/checkpoint4/scripts/read_training_design.R"))
d <- readRDS(file.path(app,"data/auc_inputs.rds"))
d$log_artist <- log1p(d$artist_prior_tracks)
d$log_artist_markets <- log1p(d$artist_prior_markets)
d$log_label <- log1p(d$label_prior_tracks)
d$log_label_streams <- log1p(d$label_prior_streams)
d$early_new <- log1p(d$markets7-d$initial_markets)
base <- c("initial_rank_norm","initial_log_streams","initial_stream_share","initial_markets",
          "initial_chart_size","log_artist","log_artist_markets","log_label","log_label_streams",
          "entry_year","entry_month","entry_weekday","label_missing")
spec <- list(A=base,B=c(base,"active7"),C=c(base,"early_new"),D=c(base,"early_new","active7"))
auc <- function(y,p) {
  n1 <- sum(y==1); n0 <- sum(y==0); if(!n1 || !n0) return(NA_real_)
  (sum(rank(p)[y==1])-n1*(n1+1)/2)/(n1*n0)
}
fit <- function(X,y) {
  b<-numeric(ncol(X)); b[1]<-qlogis(mean(y)); pen<-c(0,rep(1,ncol(X)-1))
  loss<-function(b) {eta<-drop(X%*%b); -sum(y*eta+plogis(-eta,log.p=TRUE))+sum(pen*b*b)/2}
  cur<-loss(b)
  for(it in 1:100) {
    p<-plogis(drop(X%*%b)); w<-pmax(p*(1-p),1e-9)
    step<-solve(crossprod(X*sqrt(w))+diag(pen+1e-8,ncol(X)),crossprod(X,y-p)-pen*b)
    size<-1
    repeat {next_b<-b+size*drop(step); val<-loss(next_b); if(val<=cur || size<1e-7)break; size<-size/2}
    done<-max(abs(next_b-b))<1e-7 || abs(cur-val)<1e-7
    b<-next_b;cur<-val
    if(done)return(b)
  }
  stop("Ridge logistic fit did not converge")
}
tr <- d$split_role=="train"; va <- d$split_role=="validation"
stopifnot(!any(d$early_new<0),!anyDuplicated(d$song_id),all(c("train","validation","test")%in%d$split_role))
artists<-unique(d$artist_id[tr]);set.seed(20261205)
fold_artist<-sample(rep_len(1:5,length(artists)));fold<-fold_artist[match(d$artist_id[tr],artists)]
pred<-matrix(NA_real_,sum(tr),4,dimnames=list(NULL,names(spec)))
valid<-matrix(NA_real_,sum(va),4,dimnames=list(NULL,names(spec)))
for(j in seq_along(spec)) {
  x<-d[,spec[[j]],drop=FALSE];x[]<-lapply(x,as.numeric)
  for(k in 1:5) {
    ii<-which(tr)[fold!=k];oo<-which(tr)[fold==k]
    pp<-fit_numeric_preprocessor(x[ii,,drop=FALSE]);X<-cbind(1,as.matrix(apply_numeric_preprocessor(x[ii,,drop=FALSE],pp)))
    b<-fit(X,d$y[ii]);Xt<-cbind(1,as.matrix(apply_numeric_preprocessor(x[oo,,drop=FALSE],pp)))
    pred[fold==k,j]<-plogis(drop(Xt%*%b))
  }
  pp<-fit_numeric_preprocessor(x[tr,,drop=FALSE]);b<-fit(cbind(1,as.matrix(apply_numeric_preprocessor(x[tr,,drop=FALSE],pp))),d$y[tr])
  valid[,j]<-plogis(drop(cbind(1,as.matrix(apply_numeric_preprocessor(x[va,,drop=FALSE],pp)))%*%b))
  cat("Fitted model",names(spec)[j],"\n")
}
set.seed(20261205);rows<-split(seq_len(sum(tr)),d$artist_id[tr])
boot<-t(replicate(1000,{i<-unlist(rows[sample.int(length(rows),replace=TRUE)],use.names=FALSE);apply(pred[i,,drop=FALSE],2,function(p)auc(d$y[tr][i],p))}))
ci<-function(z)quantile(z,c(.025,.975),na.rm=TRUE,names=FALSE)
tab<-data.frame(model=names(spec),label=c("A · 첫날 정보","B · A + 첫 주 활동일","C · A + 2–7일 확산","D · C + 첫 주 활동일"),
                auc=apply(pred,2,function(p)auc(d$y[tr],p)),lo=apply(boot,2,function(z)ci(z)[1]),hi=apply(boot,2,function(z)ci(z)[2]),
                validation_auc=apply(valid,2,function(p)auc(d$y[va],p)))
gain<-do.call(rbind,lapply(list(c(2,1),c(4,3)),function(i){b<-boot[,i[1]]-boot[,i[2]];data.frame(comparison=paste(names(spec)[i],collapse=" − "),diff=tab$auc[i[1]]-tab$auc[i[2]],lo=ci(b)[1],hi=ci(b)[2])}))
roc<-function(y,p){o<-order(p,decreasing=TRUE);last<-!duplicated(p[o],fromLast=TRUE);data.frame(fpr=c(0,cumsum(y[o]==0)[last]/sum(y==0)),tpr=c(0,cumsum(y[o]==1)[last]/sum(y==1)))}
roc_data<-do.call(rbind,lapply(1:4,function(j)cbind(roc(d$y[tr],pred[,j]),model=tab$label[j])))
r<-list(tab=tab,gain=gain,roc=roc_data,n_train=sum(tr),n_validation=sum(va),n_test_untouched=sum(d$split_role=="test"),
        folds=5L,bootstrap=1000L,predictors=spec,preprocessing="within each train fold",seed=20261205L,
        input_md5=unname(tools::md5sum(file.path(app,"data/auc_inputs.rds"))))
saveRDS(r,file.path(app,"data/auc_results.rds"),compress="xz");print(tab);print(gain)
