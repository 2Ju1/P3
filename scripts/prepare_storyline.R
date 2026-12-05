# Package existing Checkpoint 1-4 outputs only. No EDA or model re-fit.
args<-commandArgs(trailingOnly=TRUE)
root<-if(length(args))normalizePath(args[1]) else normalizePath(".")
app<-file.path(root,"spotify_data1");src<-file.path(root,"data1/checkpoint4/shiny_data")
dir.create(file.path(app,"data/core"),recursive=TRUE,showWarnings=FALSE)
cat0<-as.data.frame(readRDS(file.path(src,"data_catalog.rds")))
for(i in seq_len(nrow(cat0))) {
  # Reuse the already-packaged table rather than duplicating it.
  if(!file.exists(file.path(app,"data",cat0$file[i])))
    stopifnot(file.copy(file.path(src,cat0$file[i]),file.path(app,"data/core",cat0$file[i]),overwrite=FALSE) ||
              file.exists(file.path(app,"data/core",cat0$file[i])))
}
for(f in c("data_catalog.rds","plot_catalog.rds","song_metadata.rds"))
  if(!file.exists(file.path(app,"data/core",f)))stopifnot(file.copy(file.path(src,f),file.path(app,"data/core",f)))
plots<-as.data.frame(readRDS(file.path(src,"plot_catalog.rds")))
for(i in which(plots$checkpoint==3)) {
  p<-normalizePath(file.path(root,"data1/checkpoint4",plots$original_png[i]),mustWork=TRUE)
  q<-file.path(app,"www/eda",paste0(plots$id[i],".png"))
  if(!file.exists(q))stopifnot(file.copy(p,q))
}
pred<-function(k)as.data.frame(readRDS(file.path(root,"data1/checkpoint4/prediction",paste0(k,".rds"))))
sp<-pred("split_assignments")
summary<-do.call(rbind,lapply(split(sp,sp$split_role),function(z)data.frame(role=as.character(z$split_role[1]),n=nrow(z),
  first_min=min(as.Date(z$first_date)),first_max=max(as.Date(z$first_date)),outcome_max=max(as.Date(z$outcome_end_date)))))
saveRDS(summary,file.path(app,"data/prediction_split_summary.rds"))
saveRDS(pred("design_definitions"),file.path(app,"data/prediction_designs.rds"))
sources<-c("feature_dictionary.csv","shiny_variable_catalog.csv","visualization_catalog.csv","shiny_source_provenance.csv")
for(f in sources)file.copy(file.path(root,"data1/checkpoint4/tables",f),file.path(app,"data",f),overwrite=TRUE)
# Keep timestamped before/after evidence for all original CP1-4 files.
cat("Packaged",nrow(cat0),"existing tables and",nrow(plots),"original figures; no model re-fit.\n")
