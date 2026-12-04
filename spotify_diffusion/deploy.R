# shinyapps.io 배포. 먼저 rsconnect::setAccountInfo(...)로 계정을 한 번 등록하세요.
# 작업 폴더가 app.R이 있는 폴더여야 합니다.
need <- c("rsconnect", "shiny", "ggplot2", "DT", "maps", "showtext", "sysfonts", "curl")
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) install.packages(miss)
if (!nrow(rsconnect::accounts())) stop("등록된 계정이 없습니다. README의 '배포' 1번을 먼저 하세요.")

# 앱에 필요한 파일만 올림 (원본 CSV 제외)
files <- c("app.R", "R/analysis.R", "R/explore.R",
           file.path("data/processed", c("songs.csv", "diffusion.csv", "sample_flow.csv", "auc.rds")))
stopifnot(all(file.exists(files)))
rsconnect::deployApp(appDir = ".", appFiles = files, appName = "spotify-diffusion")
