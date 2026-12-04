# 사용법: Rscript 01_prepare.R "원본CSV경로"   (프로젝트 폴더에서 실행)
suppressPackageStartupMessages({ library(DBI); library(duckdb) })
source("R/label_clean.R", encoding = "UTF-8")

args <- commandArgs(trailingOnly = TRUE)
csv <- if (length(args)) args[1] else "data/raw/charts_songs_daily.csv"
if (!file.exists(csv)) stop("원본 CSV가 없습니다: ", csv)
out <- "data/processed"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

work <- tempfile("duck_"); dir.create(work)
con <- dbConnect(duckdb(), dbdir = file.path(work, "work.duckdb"))
run <- function() {
  on.exit({ dbDisconnect(con, shutdown = TRUE); unlink(work, recursive = TRUE) })
  dbExecute(con, "SET memory_limit='4GB'")          # PC 메모리에 맞게 조정
  dbExecute(con, "SET preserve_insertion_order=false")
  dbExecute(con, sprintf("SET temp_directory=%s", dbQuoteString(con, file.path(work, "tmp"))))
  dbExecute(con, sprintf(
    "CREATE VIEW src AS SELECT * FROM read_csv(%s, header=true, all_varchar=true)",
    dbQuoteString(con, normalizePath(csv, winslash = "/"))))

  sql <- readLines("sql/prepare.sql", encoding = "UTF-8")
  sql <- sql[!grepl("^\\s*--", sql)]
  stmts <- strsplit(paste(sql, collapse = "\n"), ";\\s*(\n|$)")[[1]]
  stmts <- stmts[nzchar(trimws(stmts))]
  for (i in seq_along(stmts)) {
    message(sprintf("[%d/%d] 처리 중...", i, length(stmts)))
    dbExecute(con, stmts[i])
  }

  songs <- dbGetQuery(con, "SELECT * FROM songs ORDER BY uri")
  songs$label <- clean_label(songs$label_raw)
  ov <- "data/label_override.csv"
  if (file.exists(ov)) {
    m <- read.csv(ov, fileEncoding = "UTF-8", stringsAsFactors = FALSE)
    i <- match(songs$label_raw, m$label_raw)
    songs$label[!is.na(i)] <- m$label[i[!is.na(i)]]
  }
  dif <- dbGetQuery(con, "SELECT d.* FROM diffusion d SEMI JOIN songs s ON s.uri = d.uri ORDER BY uri, day_no")
  flow <- dbGetQuery(con, "SELECT * FROM sample_flow ORDER BY step")

  save_csv <- function(x, f) write.csv(x, file.path(out, f), row.names = FALSE, fileEncoding = "UTF-8")
  save_csv(songs, "songs.csv")
  save_csv(dif, "diffusion.csv")
  save_csv(flow, "sample_flow.csv")
  if (nrow(songs)) {
    lm <- aggregate(list(songs = songs$uri), songs[c("label_raw", "label")], length)
    save_csv(lm[order(-lm$songs), ], "label_map.csv")
  }
  print(flow)
  message("완료: ", normalizePath(out))
}
run()
