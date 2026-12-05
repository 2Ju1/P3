# Rscript spotify_data1/run.R; or shiny::runApp('spotify_data1') in RStudio.
arg <- grep("^--file=",commandArgs(),value=TRUE)
if(length(arg)) setwd(dirname(normalizePath(sub("^--file=","",arg[1]))))
need <- c("shiny","ggplot2","DT","bslib")
missing <- need[!vapply(need,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) stop("설치할 패키지: install.packages(c(",paste(sprintf('"%s"',missing),collapse=", "),"))")
shiny::runApp(".",host="127.0.0.1",port=3857,launch.browser=FALSE)
