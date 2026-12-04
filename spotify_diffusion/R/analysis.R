# 고정효과 제거(교대 투영)
demean <- function(M, fe) {
  if (!length(fe)) fe <- list(factor(rep(1L, nrow(M))))
  for (it in 1:2000) {
    delta <- 0
    for (f in fe) {
      i <- as.integer(f)
      adj <- (rowsum(M, i) / tabulate(i))[i, , drop = FALSE]
      M <- M - adj
      delta <- max(delta, abs(adj))
    }
    if (length(fe) == 1 || delta < 1e-9) return(M)
  }
  stop("고정효과 제거가 수렴하지 않았습니다.")
}

# active_days 계수와 아티스트 군집 표준오차
fit_fe <- function(d, controls = character(), fe_names = character()) {
  fe <- lapply(d[fe_names], factor)
  M <- demean(as.matrix(d[c("new_countries_8_90", "active_days", controls)]), fe)
  X <- M[, -1, drop = FALSE]
  inv <- solve(crossprod(X))
  b <- inv %*% crossprod(X, M[, 1])
  S <- rowsum(X * as.vector(M[, 1] - X %*% b), d$artist_id)
  G <- nrow(S); N <- nrow(d)
  # 고정효과까지 자유도에 반영(보수적)
  K <- ncol(X) + 1 + sum(vapply(fe, nlevels, 1L) - 1)
  se <- sqrt((inv %*% crossprod(S) %*% inv)[1, 1] * G / (G - 1) * (N - 1) / max(N - K, 1))
  cr <- qt(0.975, G - 1)
  data.frame(est = b[1], lo = b[1] - cr * se, hi = b[1] + cr * se)
}

# 네 모형의 공통 표본: 곡이 하나뿐인 시장·레이블을 반복 제거
common_sample <- function(d) {
  d <- d[d$label != "UNKNOWN", ]
  repeat {
    keep <- d$first_country %in% d$first_country[duplicated(d$first_country)] &
      d$label %in% d$label[duplicated(d$label)]
    if (all(keep)) return(d)
    d <- d[keep, ]
  }
}

run_models <- function(d) {
  spec <- list("보정 전" = list(character(), character()),
               "+ 화제성" = list("log_streams", "first_country"),
               "+ 아티스트 대중성" = list(c("log_streams", "log_prior"), "first_country"),
               "+ 레이블" = list(c("log_streams", "log_prior"), c("first_country", "label")))
  r <- do.call(rbind, lapply(spec, function(s) fit_fe(d, s[[1]], s[[2]])))
  r$model <- factor(names(spec), rev(names(spec)))
  r
}

# 결과(Y)를 보지 않고 출발 조건이 가까운 쌍 선정. 한 곡은 한 쌍에만 사용.
find_pairs <- function(d, max_pairs = 100, only_diff = FALSE) {
  g <- split(seq_len(nrow(d)), paste(d$artist_id, d$first_country))
  res <- do.call(rbind, lapply(g[lengths(g) > 1], function(ix) {
    p <- t(combn(length(ix), 2)); i <- ix[p[, 1]]; j <- ix[p[, 2]]
    ds <- abs(d$log_streams[i] - d$log_streams[j])
    ok <- d$active_days[i] != d$active_days[j] & ds <= log(2)
    score <- ds / log(2) + abs(d$log_prior[i] - d$log_prior[j]) +
      abs(as.numeric(d$d0[i] - d$d0[j])) / 365 + (d$label[i] != d$label[j])
    data.frame(i = i, j = j, score = score)[ok, ]
  }))
  if (is.null(res) || !nrow(res)) return(data.frame(i = integer(), j = integer()))
  # 전체 후보에서 활동일이 많은 곡이 더/덜 확산한 쌍의 수
  diff <- (d$new_countries_8_90[res$i] - d$new_countries_8_90[res$j]) *
    sign(d$active_days[res$i] - d$active_days[res$j])
  counts <- c(more = sum(diff > 0), less = sum(diff < 0), same = sum(diff == 0))
  if (only_diff) res <- res[diff != 0, ]
  if (!nrow(res)) return(structure(data.frame(i = integer(), j = integer()), counts = counts))
  res <- res[order(res$score, res$i, res$j), ]
  used <- logical(nrow(d)); keep <- integer()
  for (r in seq_len(nrow(res))) {
    k <- c(res$i[r], res$j[r])
    if (!any(used[k])) { keep <- c(keep, r); used[k] <- TRUE }
    if (length(keep) >= max_pairs) break
  }
  res <- res[keep, ]
  # A = 활동일이 적은 곡
  s <- d$active_days[res$i] > d$active_days[res$j]
  structure(data.frame(i = ifelse(s, res$j, res$i), j = ifelse(s, res$i, res$j)), counts = counts)
}
# ---- 통계적 검증: 로지스틱 회귀 + 교차검증 AUC ----

# AUC = 확산한 곡이 확산하지 않은 곡보다 높은 점수를 받을 확률 (Mann-Whitney, 동점은 0.5)
auc <- function(y, p) {
  n1 <- as.numeric(sum(y == 1)); n0 <- as.numeric(sum(y == 0))
  (sum(rank(p)[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# 릿지 로지스틱 회귀(IRLS). pen = 계수별 벌점. 더미가 많아 생기는 완전분리를 막는다.
fit_logit <- function(X, y, pen) {
  b <- numeric(ncol(X))
  b[1] <- qlogis(mean(y))
  loss <- function(b) {
    eta <- as.vector(X %*% b)
    -sum(y * eta + plogis(-eta, log.p = TRUE)) + sum(pen * b^2) / 2
  }
  cur <- loss(b)
  for (it in 1:50) {
    p <- plogis(as.vector(X %*% b))
    step <- solve(crossprod(X * sqrt(p * (1 - p))) + diag(pen + 1e-8, ncol(X)),
                  crossprod(X, y - p) - pen * b)
    s <- 1
    repeat {  # 손실이 늘면 보폭을 절반으로
      new <- b + s * as.vector(step); val <- loss(new)
      if (val <= cur || s < 1e-4) break
      s <- s / 2
    }
    done <- cur - val < 1e-6
    b <- new; cur <- val
    if (done) return(b)
  }
  warning("로지스틱 회귀가 수렴하지 않았습니다.")
  b
}

AUC_BASE <- c("log_streams", "log_prior", "first_country", "label")
AUC_SPEC <- list("첫 주 활동일만" = "active_days",
                 "A. 보정 변수" = AUC_BASE,
                 "B. A + 첫 주 활동일" = c(AUC_BASE, "active_days"),
                 "C. A + 2–7일 확산" = c(AUC_BASE, "log_early"),
                 "D. C + 첫 주 활동일" = c(AUC_BASE, "log_early", "active_days"))

# 아티스트 단위 k겹 교차검증. 같은 가수의 곡이 학습과 평가에 나뉘어 들어가지 않는다.
run_auc <- function(d, k = 5, B = 1000, min_label = 10, lambda = 1, seed = 2018) {
  set.seed(seed)
  y <- as.integer(d$new_countries_8_90 > 0)
  d$log_early <- log1p(d$new_countries_2_7)
  # 곡이 적은 레이블은 묶는다 (곡 수만 보고, 결과는 보지 않음)
  n_label <- table(d$label)
  d$label <- ifelse(n_label[d$label] >= min_label, d$label, "(소규모 레이블)")
  artists <- unique(d$artist_id)
  fold <- sample(rep_len(1:k, length(artists)))[match(d$artist_id, artists)]
  pred <- sapply(AUC_SPEC, function(v) {
    X <- model.matrix(reformulate(v), d)
    pen <- ifelse(grepl("^(first_country|label)", colnames(X)), lambda, 0)
    p <- numeric(nrow(d))
    for (f in 1:k) {
      tr <- fold != f
      p[!tr] <- plogis(as.vector(X[!tr, , drop = FALSE] %*% fit_logit(X[tr, , drop = FALSE], y[tr], pen)))
    }
    p
  })
  point <- apply(pred, 2, auc, y = y)
  # 아티스트 군집 부트스트랩 (교차검증 예측값은 고정)
  rows <- split(seq_along(y), d$artist_id)
  boot <- t(replicate(B, {
    i <- unlist(rows[sample.int(length(rows), replace = TRUE)], use.names = FALSE)
    apply(pred[i, ], 2, auc, y = y[i])
  }))
  ci <- function(x) quantile(x, c(0.025, 0.975), names = FALSE)
  tab <- data.frame(model = names(AUC_SPEC), auc = unname(point), t(apply(boot, 2, ci)), row.names = NULL)
  names(tab)[3:4] <- c("lo", "hi")
  pairs <- list(c(3, 2), c(5, 4))
  gain <- do.call(rbind, lapply(pairs, function(m) {
    q <- ci(boot[, m[1]] - boot[, m[2]])
    data.frame(diff = unname(point[m[1]] - point[m[2]]), lo = q[1], hi = q[2])
  }))
  gain$compare <- c("B − A", "D − C")
  list(tab = tab, gain = gain, pred = pred, y = y, n = length(y), events = sum(y), k = k)
}

# ROC 곡선 좌표 (동점 점수는 한 점으로)
roc_points <- function(y, p) {
  o <- order(p, decreasing = TRUE)
  last <- !duplicated(p[o], fromLast = TRUE)
  data.frame(fpr = c(0, cumsum(y[o] == 0)[last] / sum(y == 0)),
             tpr = c(0, cumsum(y[o] == 1)[last] / sum(y == 1)))
}
