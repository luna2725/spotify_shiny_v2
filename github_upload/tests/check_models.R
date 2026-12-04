# 자체 점검: 고정효과 추정이 lm 더미 회귀와 같은지 확인. 프로젝트 폴더에서 Rscript tests/check_models.R
source("R/analysis.R", encoding = "UTF-8")
set.seed(1); n <- 400
d <- data.frame(active_days = sample(1:7, n, TRUE), log_streams = rnorm(n), log_prior = rnorm(n),
  first_country = sample(letters[1:5], n, TRUE), label = sample(LETTERS[1:8], n, TRUE),
  artist_id = sample(1:80, n, TRUE))
d$new_countries_8_90 <- rpois(n, 2 + d$active_days)
m <- lm(new_countries_8_90 ~ active_days + log_streams + log_prior + first_country + label, d)
stopifnot(abs(run_models(d)$est[4] - coef(m)[["active_days"]]) < 1e-6)
cat("OK\n")

# AUC: 모든 (양성, 음성) 쌍을 직접 센 값과 같아야 한다
y <- rbinom(200, 1, 0.3); p <- round(runif(200), 1)
cmp <- outer(p[y == 1], p[y == 0], "-")
stopifnot(abs(auc(y, p) - mean((cmp > 0) + 0.5 * (cmp == 0))) < 1e-12)
r <- roc_points(y, p)
stopifnot(abs(sum(diff(r$fpr) * (head(r$tpr, -1) + tail(r$tpr, -1)) / 2) - auc(y, p)) < 1e-12)
# 벌점이 0이면 glm 로지스틱 회귀와 같아야 한다
X <- model.matrix(~ active_days + log_streams, d); z <- rbinom(n, 1, plogis(d$active_days / 3 - 2))
stopifnot(max(abs(fit_logit(X, z, rep(0, 3)) - coef(glm(z ~ active_days + log_streams, binomial, d)))) < 1e-4)
cat("AUC OK\n")
