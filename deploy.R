# Run manually from the app folder after registering an rsconnect account.
# A distinct app name keeps Moona's spotify-diffusion deployment separate.
if(!requireNamespace("rsconnect",quietly=TRUE)) stop("먼저 install.packages('rsconnect')를 실행하세요.")
if(!nrow(rsconnect::accounts())) stop("먼저 rsconnect::setAccountInfo(...)로 배포 계정을 등록하세요.")
files <- c("app.R",list.files("R",recursive=TRUE,full.names=TRUE),
           list.files("data",recursive=TRUE,full.names=TRUE),
           list.files("www",recursive=TRUE,full.names=TRUE))
files <- files[!grepl("auc_inputs[.]rds$",files)]
rsconnect::deployApp(appDir=".",appFiles=files,appName="prism-data1")
