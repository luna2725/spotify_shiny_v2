# 레이블 표기 통합. 결과는 label_map.csv에서 검토하고 label_override.csv로 수정한다.

# 모회사/표기 변형이 분명한 경우만 묶는다. 위에서부터 먼저 일치하는 규칙을 적용한다.
LABEL_RULES <- c(
  "\\bYG ENTERTAINMENT\\b"          = "YG ENTERTAINMENT",
  "BIG ?HIT"                        = "BIGHIT MUSIC",
  "\\bSM ENTERTAINMENT\\b"          = "SM ENTERTAINMENT",
  "RIMAS"                           = "RIMAS ENTERTAINMENT",
  "KID ?IN ?A ?KORNER"              = "KIDINAKORNER",
  "^(WM|WARNER|PARLOPHONE|ATLANTIC|ELEKTRA)\\b" = "WARNER",
  "^SONY MUSIC|^COLUMBIA\\b|^RCA\\b|^EPIC\\b"   = "SONY",
  "^(UNIVERSAL|UMLE|UMGRI)\\b"      = "UNIVERSAL",
  "INTERSCOPE"                      = "INTERSCOPE",
  "REPUBLIC"                        = "REPUBLIC",
  "DEF JAM"                         = "DEF JAM"
)

clean_label <- function(x) {
  y <- toupper(trimws(enc2utf8(as.character(x))))
  y[is.na(y) | y == ""] <- "UNKNOWN"
  y <- sub("^(© *)?(19|20)[0-9]{2} +", "", y)                      # 'YG 2018' 앞쪽 연도
  y <- sub(",? *(UNDER EXCLUSIVE LICEN[SC]E|DISTRIBUTED|POWERED BY).*$", "", y)
  y <- sub("(ENTERTAINMENT|MUSIC|RECORDS)? *(19|20)[0-9]{2}$", "\\1", y) # 'YG2018' 뒤쪽 연도
  y <- sub("^YG *$", "YG ENTERTAINMENT", trimws(y))
  y <- gsub("\\*", "", y)
  done <- logical(length(y))
  for (p in names(LABEL_RULES)) {
    hit <- !done & grepl(p, y, perl = TRUE)
    y[hit] <- LABEL_RULES[[p]]
    done <- done | hit
  }
  # 규칙에 없는 공동 표기는 첫 번째 레이블, 법인 접미사 제거
  y[!done] <- sub(" */.*$", "", y[!done])
  y[!done] <- sub("[ ,]+(LLC|INC|LTD|S\\.?L\\.?|S\\.?A\\.?S?)\\.?$", "", y[!done])
  trimws(sub("[ .,]+$", "", y))
}
