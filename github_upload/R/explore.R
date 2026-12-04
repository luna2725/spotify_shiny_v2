# 탐색적 분석: 결과를 본 뒤 찾은 패턴. 다른 조건은 보정하지 않는다.

# 같은 최초 시장 안에서 첫날 스트리밍 4분위별, 첫 주 활동일 그룹별 신규 국가 진입 비율
# 곡이 너무 적은 시장은 4등분할 수 없어 제외
underdog <- function(d, min_market = 20, B = 2000, seed = 2018) {
  d <- d[d$first_country %in% names(which(table(d$first_country) >= min_market)), ]
  d$q <- ave(d$day1_streams, d$first_country, FUN = function(x) ceiling(4 * rank(x) / length(x)))
  d$y <- d$new_countries_8_90 > 0
  d$stay <- factor(ifelse(d$active_days <= 3, "1–3일", "4–7일"), c("1–3일", "4–7일"))
  cells <- function(x) {
    a <- aggregate(y ~ q + stay, x, function(v) c(mean(v), length(v)))
    data.frame(q = a$q, stay = a$stay, rate = a$y[, 1], n = a$y[, 2])
  }
  # 4–7일 머문 곡끼리: 하위 25% 대 상위 25% 비율의 배수 (아티스트 부트스트랩)
  ratio <- function(x) {
    set.seed(seed)
    x <- x[x$stay == "4–7일" & x$q %in% c(1, 4), ]
    y <- x$y; low <- x$q == 1
    r <- function(i) mean(y[i][low[i]]) / mean(y[i][!low[i]])
    rows <- split(seq_along(y), x$artist_id)
    boot <- replicate(B, r(unlist(rows[sample.int(length(rows), replace = TRUE)], use.names = FALSE)))
    q <- quantile(boot, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
    data.frame(low = mean(y[low]), high = mean(y[!low]), ratio = r(seq_along(y)), lo = q[1], hi = q[2])
  }
  list(cells = cells(d), all = ratio(d), quiet = ratio(d[d$new_countries_2_7 == 0, ]), n = nrow(d))
}

# 최초 시장별 8–90일 신규 국가 진입 비율
market_rates <- function(d, min_songs = 200) {
  n <- table(d$first_country)
  k <- names(n)[n >= min_songs]
  rate <- tapply(d$new_countries_8_90 > 0, d$first_country, mean)
  r <- data.frame(country = k, rate = as.numeric(rate[k]), n = as.integer(n[k]))
  r[order(r$rate), ]
}

# 최초 시장 → 다른 나라 진입 비율. 분모는 그 시장에서 시작한 모든 곡
routes <- function(d, dif, min_songs = 200, top = 10) {
  n <- table(d$first_country)
  x <- dif[dif$day_no >= 2 & dif$day_no <= 90, ]
  x$from <- d$first_country[match(x$uri, d$uri)]
  x <- x[x$from %in% names(n)[n >= min_songs] & x$country != x$from & x$country != "global", ]
  x$when <- factor(ifelse(x$day_no <= 7, "2–7일", "8–90일"), c("2–7일", "8–90일"))
  t <- as.data.frame(table(from = x$from, to = x$country, when = x$when), stringsAsFactors = FALSE)
  t$share <- t$Freq / as.integer(n[t$from])
  t$route <- paste(t$from, t$to)
  total <- sort(tapply(t$share, t$route, sum), decreasing = TRUE)
  t <- t[t$route %in% names(total)[seq_len(min(top, length(total)))], ]
  t$total <- as.numeric(total[t$route])
  t[order(-t$total, t$route, t$when), ]
}
