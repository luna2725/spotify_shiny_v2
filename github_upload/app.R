library(shiny)
library(ggplot2)
library(DT)
source("R/analysis.R", encoding = "UTF-8")
source("R/explore.R", encoding = "UTF-8")

read_data <- function(f) {
  p <- file.path("data/processed", f)
  if (!file.exists(p)) stop("먼저 01_prepare.R을 실행하세요. 없는 파일: ", p)
  read.csv(p, fileEncoding = "UTF-8", na.strings = "")
}
songs <- read_data("songs.csv")
dif <- read_data("diffusion.csv")
flow <- read_data("sample_flow.csv")
if (nrow(songs) < 10) stop("분석 가능한 곡이 부족합니다. 전체 원본으로 전처리했는지 확인하세요.")
songs$d0 <- as.Date(songs$d0)
songs$label[is.na(songs$label) | songs$label == ""] <- "UNKNOWN"  # 연도만 적힌 레이블
songs$log_streams <- log(songs$day1_streams)
songs$log_prior <- log1p(songs$prior_songs_90)
songs$group <- factor(ifelse(songs$active_days <= 3, "1–3일", "4–7일"), c("1–3일", "4–7일"))

by_group <- aggregate(new_countries_8_90 ~ group, songs, function(x) c(mean(x), length(x)))
by_group <- data.frame(group = by_group$group, mean = by_group[[2]][, 1], n = by_group[[2]][, 2])

same <- common_sample(songs)
models <- if (nrow(same) >= 30) run_models(same)
pairs_all <- find_pairs(songs)
pairs_diff <- find_pairs(songs, only_diff = TRUE)
counts <- attr(pairs_all, "counts")
quiet <- common_sample(songs[songs$new_countries_2_7 == 0, ])
quiet_fit <- if (nrow(quiet) >= 30) run_models(quiet)[4, ]
any_new <- tapply(songs$new_countries_8_90 > 0, songs$group, mean)
early <- tapply(songs$new_countries_8_90 > 0, factor(songs$new_countries_2_7 > 0, c(FALSE, TRUE)), mean)
# AUC 교차검증은 1~2분 걸리므로 결과를 저장해 두고, 데이터나 분석 코드의 내용이 바뀌면 다시 계산
# (파일 시각은 서버에 올리면 달라지므로 내용 해시로 비교)
auc_file <- "data/processed/auc.rds"
auc_key <- unname(tools::md5sum(c("data/processed/songs.csv", "R/analysis.R")))
auc_res <- if (nrow(same) >= 30) {
  cached <- if (file.exists(auc_file)) readRDS(auc_file)
  if (identical(cached$key, auc_key)) cached else {
    message("AUC 교차검증 계산 중 (처음 한 번, 1~2분)")
    r <- run_auc(same)
    r$key <- auc_key
    saveRDS(r, auc_file)
    r
  }
}
num <- function(x) format(x, big.mark = ",", trim = TRUE)
pct <- function(x) sprintf("%.1f%%", 100 * x)

world <- map_data("world")
iso <- maps::iso3166
world$code <- tolower(iso$a2[match(world$region, sub("[(:].*$", "", iso$mapname))])
world$code[world$region == "UK"] <- "gb"
world$code[world$region == "USA"] <- "us"
world$code[world$region == "Finland"] <- "fi"
world$code[world$subregion %in% "Hong Kong"] <- "hk"

# 홍콩·싱가포르처럼 작은 나라도 보이도록 가장 큰 다각형의 중심에 점 표시
big <- world[!is.na(world$code), ]
big <- big[ave(big$long, big$group, FUN = length) == ave(ave(big$long, big$group, FUN = length), big$code, FUN = max), ]
centers <- aggregate(cbind(long, lat) ~ code, big, function(v) mean(range(v)))

PERIODS <- c("최초 시장", "2–7일", "8–30일", "31–60일", "61–90일", "90일 내 미진입")
COLS <- setNames(c("#E3A21A", "#0A3D2A", "#1F7A4D", "#6DB38A", "#BFDFCB", "#EEF1EF"), PERIODS)
GREEN <- "#14633F"
DEEP <- "#0A3D2A"
PALE <- "#A9CDB8"
th <- theme_minimal(base_size = 15) +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "#EDF0EE"),
        legend.position = "bottom", text = element_text(colour = "#26312B"),
        axis.title = element_text(size = 12, colour = "#5F6B64"),
        plot.title = element_text(face = "bold", size = 15, colour = DEEP))

# 리눅스 서버에는 한글 글꼴이 없어 그래프 글자가 깨지므로 웹 글꼴을 사용
if (.Platform$OS.type != "windows") {
  library(curl)  # 글꼴 내려받기에 필요 (배포 시 함께 설치되도록 명시)
  sysfonts::font_add_google("Nanum Gothic", "nanum")
  showtext::showtext_auto()
  showtext::showtext_opts(dpi = 96)
  th <- th + theme(text = element_text(family = "nanum", colour = "#26312B"))
  update_geom_defaults("text", list(family = "nanum"))
  theme_update(text = element_text(family = "nanum"))
  MAP_FONT <- "nanum"
} else MAP_FONT <- ""

map_plot <- function(k) {
  s <- songs[k, ]
  x <- dif[dif$uri == s$uri, ]
  per <- as.character(cut(x$day_no, c(0, 1, 7, 30, 60, 90), PERIODS[1:5]))
  w <- world
  w$period <- per[match(w$code, x$country)]
  w$period[is.na(w$period)] <- PERIODS[6]
  w$period <- factor(w$period, PERIODS)
  pts <- centers[centers$code %in% x$country, ]
  pts$period <- factor(per[match(pts$code, x$country)], PERIODS)
  ggplot(w, aes(long, lat, group = group, fill = period)) +
    geom_polygon(colour = "white", linewidth = 0.1, show.legend = TRUE) +
    scale_fill_manual(values = COLS, drop = FALSE, name = NULL) +
    geom_point(data = pts, aes(long, lat, fill = period), inherit.aes = FALSE,
               shape = 21, size = 3.5, colour = "#17211B", show.legend = FALSE) +
    coord_quickmap(ylim = c(-56, 80)) +
    labs(title = s$track_name,
         subtitle = sprintf("첫 주 활동 %d일 · 8–90일 신규 %d개국", s$active_days, s$new_countries_8_90)) +
    theme_void(base_size = 13, base_family = MAP_FONT) +
    theme(legend.position = "bottom", plot.title = element_text(face = "bold", colour = DEEP))
}

pair_table <- function(p) {
  a <- songs[p$i, ]; b <- songs[p$j, ]
  data.frame("아티스트" = a$artist_name, "최초 시장" = toupper(a$first_country),
             "곡 A (활동 적음)" = a$track_name, "A 활동일" = a$active_days, "A 신규국" = a$new_countries_8_90,
             "곡 B (활동 많음)" = b$track_name, "B 활동일" = b$active_days, "B 신규국" = b$new_countries_8_90,
             "A 첫날 스트리밍" = a$day1_streams, "B 첫날 스트리밍" = b$day1_streams,
             "A 직전 곡 수" = a$prior_songs_90, "B 직전 곡 수" = b$prior_songs_90,
             "레이블 동일" = ifelse(a$label == b$label, "예", "아니오"), check.names = FALSE)
}

ud <- underdog(songs)
mk <- market_rates(songs)
rt <- routes(songs, dif)
KO <- c(ar = "아르헨티나", at = "오스트리아", au = "호주", be = "벨기에", bo = "볼리비아", br = "브라질", ca = "캐나다",
        ch = "스위스", cl = "칠레", co = "콜롬비아", cr = "코스타리카", cz = "체코", de = "독일", dk = "덴마크",
        do = "도미니카공화국", ec = "에콰도르", ee = "에스토니아", es = "스페인", fi = "핀란드", fr = "프랑스",
        gb = "영국", gr = "그리스", gt = "과테말라", hk = "홍콩", hn = "온두라스", hu = "헝가리", id = "인도네시아",
        ie = "아일랜드", is = "아이슬란드", it = "이탈리아", jp = "일본", lt = "리투아니아", lu = "룩셈부르크",
        lv = "라트비아", mx = "멕시코", my = "말레이시아", ni = "니카라과", nl = "네덜란드", no = "노르웨이",
        nz = "뉴질랜드", pa = "파나마", pe = "페루", ph = "필리핀", pl = "폴란드", pt = "포르투갈", py = "파라과이",
        se = "스웨덴", sg = "싱가포르", sk = "슬로바키아", sv = "엘살바도르", th = "태국", tr = "튀르키예",
        tw = "대만", us = "미국", uy = "우루과이", vn = "베트남")
ko <- function(x) ifelse(is.na(KO[x]), toupper(x), unname(KO[x]))

# 화면 문구는 데이터에서 계산
m <- by_group$mean
u <- ud$all; uq <- ud$quiet
twist <- u$lo > 1
headline <- "첫 주에 오래 머문 곡은 더 멀리 퍼질까?"
s0 <- sprintf("첫 주에 4–7일을 버틴 곡끼리 비교했습니다. 첫날 스트리밍이 시장 하위 25%%였던 곡은 %s, 상위 25%%였던 곡은 %s가 8–90일에 새 나라에 진입했습니다. %.1f배 차이입니다(95%% 구간 %.1f–%.1f배).",
              pct(u$low), pct(u$high), u$ratio, u$lo, u$hi)
i0 <- sprintf("2–7일에 이미 다른 나라로 나간 곡을 빼면 %s 대 %s, %.1f배입니다(%.1f–%.1f배).%s",
              pct(uq$low), pct(uq$high), uq$ratio, uq$lo, uq$hi,
              if (uq$lo > 1 && uq$ratio < u$ratio) " 격차는 줄지만 사라지지는 않습니다." else if (uq$lo <= 1) " 이 경우에는 차이가 뚜렷하지 않습니다." else "")
s1 <- sprintf("첫 주에 1–3일 머문 곡은 평균 %.2f개국, 4–7일 머문 곡은 %.2f개국에 새로 진입했습니다. 한 곳이라도 새로 진입한 곡은 %s와 %s입니다. 전체의 %s는 새 나라가 하나도 없었습니다.",
              m[1], m[2], pct(any_new[1]), pct(any_new[2]), pct(mean(songs$new_countries_8_90 == 0)))
if (!is.null(models)) {
  e <- models$est; f <- models[4, ]
  s2 <- paste(sprintf("하루 더 머문 곡의 신규 국가 수 차이는 보정 전 %+.3f개, 모두 보정하면 %+.3f개입니다. 100곡이면 국가 진입 약 %+.1f건입니다.", e[1], e[4], 100 * e[4]),
              if (f$lo > 0) "조건을 맞춰도 차이는 남지만 크지 않습니다." else if (f$hi < 0) "조건을 맞추면 방향이 반대가 됩니다." else "조건을 맞추면 차이가 뚜렷하지 않습니다.")
} else s2 <- "공통 표본이 부족해 추정하지 않았습니다."
s3 <- if (is.null(quiet_fit) || is.null(models)) "표본이 부족합니다." else sprintf(
  "2–7일에 이미 퍼진 곡은 이후에도 %s가 새 나라에 진입했고, 그렇지 않은 곡은 %s에 그쳤습니다. 퍼지지 않은 %s곡만 다시 보면 하루당 차이는 %+.3f개에서 %+.3f개로 달라집니다(95%% 구간 %+.3f ~ %+.3f).",
  pct(early[2]), pct(early[1]), num(nrow(quiet)), models$est[4], quiet_fit$est, quiet_fit$lo, quiet_fit$hi)
if (!is.null(auc_res)) {
  a <- auc_res$tab$auc; g <- auc_res$gain
  s4 <- sprintf("첫 주 활동일을 더하면 AUC가 %.3f에서 %.3f까지 오릅니다(증가분 %+.3f, 95%% 구간 %+.3f ~ %+.3f). 2–7일 확산까지 아는 상태라면 증가분은 %+.3f입니다. 활동일 하나만 쓰면 %.3f로, 0.5(무작위)를 조금 넘습니다.",
                a[2], a[3], g$diff[1], g$lo[1], g$hi[1], g$diff[2], a[1])
} else s4 <- "공통 표본이 부족해 검증하지 않았습니다."
top <- mk[nrow(mk), ]; bottom <- mk[1, ]
s5 <- sprintf("곡이 200개 이상인 시장 가운데 %s에서 시작한 곡은 %s, %s에서 시작한 곡은 %s가 8–90일에 새 나라에 진입했습니다.",
              ko(top$country), pct(top$rate), ko(bottom$country), pct(bottom$rate))
main_effect <- !is.null(models) && models$lo[4] > 0
points <- list(
  sprintf("첫 주에 오래 머문 곡이 %s 퍼졌습니다.%s", if (m[2] > m[1]) "더" else "덜",
          if (main_effect) " 첫날 규모, 아티스트, 레이블을 맞춰도 차이는 남습니다." else ""),
  if (!is.null(quiet_fit) && !is.null(models) && quiet_fit$est < models$est[4]) "그 차이의 상당 부분은 첫 주에 이미 시작된 확산과 겹칩니다.",
  if (!is.null(auc_res)) sprintf("효과는 작습니다. 첫 주 활동일이 예측력(AUC)에 보태는 몫은 %+.3f입니다.", auc_res$gain$diff[1]),
  sprintf("어느 나라에서 시작했는지에 따라 진입 비율은 %s에서 %s까지 벌어집니다.", pct(bottom$rate), pct(top$rate)))
points <- Filter(Negate(is.null), points)

css <- "html{scroll-behavior:smooth}
body{font-family:'Malgun Gothic','Apple SD Gothic Neo',sans-serif;background:#fff;color:#26312B;line-height:1.75;word-break:keep-all}
.container-fluid{padding:0}.wrap{max-width:1080px;margin:0 auto;padding:0 28px}
.masthead{background:#0A3D2A;color:#fff;padding:60px 0 52px}
.masthead .kicker{font-size:13px;letter-spacing:.04em;color:#A9CDB8;margin:0 0 14px}
.masthead h1{margin:0 0 16px;font-size:38px;font-weight:800;letter-spacing:-.02em}
.masthead .sub{margin:0;color:#DCEBE2;font-size:15px}
.nav-bar{position:sticky;top:0;z-index:100;background:#fff;border-bottom:1px solid #DDE6E0}
.nav-bar a{display:inline-block;padding:15px 0 12px;margin-right:28px;color:#4A574F;font-size:14px;border-bottom:3px solid transparent}
.nav-bar a:hover,.nav-bar a:focus{color:#0A3D2A;border-bottom-color:#14633F;text-decoration:none}
.sec{padding:56px 0 48px;border-bottom:1px solid #DDE6E0;scroll-margin-top:50px}.sec:last-child{border-bottom:0}
.eyebrow{color:#14633F;font-size:13px;font-weight:700;margin:0 0 6px}
.sec h2{margin:0 0 10px;font-size:26px;font-weight:800;color:#0F1F17;letter-spacing:-.015em}
.how{color:#66736B;font-size:14px;max-width:820px;margin-bottom:26px}
.fact{font-size:16px;margin-top:18px}ol.fact,ul{padding-left:20px}ol.fact li{padding:12px 0 12px 6px;border-bottom:1px solid #EDF1EE}
.takeaway{background:#EFF6F1;padding:20px 24px;margin-top:24px;font-size:17px;font-weight:600;color:#0A3D2A}
.sec h3{margin:40px 0 8px;font-size:19px;font-weight:700;color:#0F1F17}
.note{color:#7A857E;font-size:13px;margin-top:14px}
.table{border-top:2px solid #0A3D2A;margin-top:18px}.table>thead>tr>th{border-bottom:1px solid #A9CDB8;color:#0A3D2A}
.table>thead>tr>th,.table>tbody>tr>td{padding:10px 14px}.table>tbody>tr>td{border-top:1px solid #EDF1EE}
input[type=checkbox]{accent-color:#14633F}.shiny-input-container:not(.shiny-input-container-inline){width:auto}
.dataTables_wrapper .dataTables_paginate .paginate_button.current,.dataTables_wrapper .dataTables_paginate .paginate_button.current:hover{background:#14633F!important;border-color:#14633F!important;color:#fff!important}
table.dataTable{font-size:13px}table.dataTable thead th{color:#0A3D2A;border-bottom:2px solid #0A3D2A!important}
table.dataTable tbody tr{cursor:pointer}
table.dataTable tbody tr.selected>*{box-shadow:inset 0 0 0 9999px #14633F!important;color:#fff!important}
.pagination>.active>a,.pagination>.active>a:hover,.pagination>.active>a:focus,.page-item.active .page-link{background:#14633F;border-color:#14633F;color:#fff!important}
body div.dataTables_wrapper div.dataTables_paginate span a.paginate_button.current,body div.dataTables_wrapper div.dataTables_paginate span a.paginate_button.current:hover{color:#fff!important}
.pagination>li>a{color:#14633F}.form-control:focus{border-color:#14633F;box-shadow:none}"

card <- function(id, eyebrow, title, how, ...) tags$section(class = "sec", id = id, p(class = "eyebrow", eyebrow), h2(title), p(class = "how", how), ...)
takeaway <- function(x) div(class = "takeaway", x)
fact <- function(x) p(class = "fact", x)
note <- function(x) p(class = "note", x)

ui <- fluidPage(lang = "ko", title = "곡의 세계 확산",
                tags$head(tags$style(HTML(css))),
                div(class = "masthead", div(class = "wrap",
                    p(class = "kicker", "Spotify 국가 차트 · 2017–2018 발매 신곡"),
                    h1(headline),
                    p(class = "sub", sprintf("한 나라에서 출발한 %s곡이 90일 동안 어디까지 갔는지 따라가 봤습니다.", num(nrow(songs)))))),
                div(class = "nav-bar", div(class = "wrap", tags$a(href = "#sum", "요약"), tags$a(href = "#q1", "첫 주"),
                    tags$a(href = "#q2", "조건 맞추기"), tags$a(href = "#q3", "이른 확산"), tags$a(href = "#qv", "예측력"),
                    tags$a(href = "#qm", "시작 시장"), tags$a(href = "#q4", "같은 가수"), tags$a(href = "#q5", "한계"))),
                div(class = "wrap",
                    card("sum", "요약", "네 줄로 보면", "관측된 연관성이며, 원인과 결과를 증명한 것은 아닙니다.",
                         tags$ol(class = "fact", lapply(points, tags$li)),
                         note("첫 주 활동일: 처음 차트에 오른 나라에서 첫 7일 중 차트에 있었던 날 수. 새 나라: 8–90일 차에 처음 차트에 오른 나라.")),
                    card("q1", "01  첫 주", "오래 머문 곡이 더 퍼졌을까", "먼저 아무 조건도 맞추지 않고 두 그룹의 평균을 비교합니다.",
                         plotOutput("p1", height = 380), fact(s1)),
                    card("q2", "02  조건 맞추기", "원래 잘될 곡이었던 건 아닐까",
                         "위에서 아래로 조건을 하나씩 더합니다. 점은 추정치, 선은 95% 신뢰구간입니다.",
                         plotOutput("p2", height = 340), fact(s2),
                         note("화제성: 같은 최초 시장과 첫날 스트리밍. 아티스트 대중성: 직전 90일에 차트에 오른 다른 곡 수. 마지막으로 레이블.")),
                    card("qu", "잠깐, 드는 의문", "작게 시작해 멀리 갔을까?",
                         "첫날 규모를 맞추다 보니 궁금해졌습니다. 작게 시작한 곡도 첫 주를 버티면 퍼졌을까? 같은 시장의 곡을 첫날 스트리밍 순으로 네 구간으로 나눠 봤습니다.",
                         plotOutput("pu", height = 380), fact(s0), takeaway(i0),
                         note(sprintf("결과를 본 뒤 찾은 탐색적 패턴입니다. 아티스트나 레이블은 보정하지 않았습니다. 곡이 20개 미만인 시장은 제외했습니다(%s곡 사용).", num(ud$n)))),
                    card("q3", "03  이른 확산", "첫 주에 이미 퍼진 곡을 빼면",
                         "2–7일 차에 벌써 다른 나라에 오른 곡이 결과를 끌어올렸는지 확인합니다.",
                         fluidRow(column(5, plotOutput("p3a", height = 340)), column(7, plotOutput("p3b", height = 340))),
                         fact(s3),
                         note("왼쪽은 보정 전 비율(전체 곡), 오른쪽은 모두 보정한 추정치(공통 표본)입니다. 두 그래프의 곡 수는 다릅니다.")),
                    card("qv", "04  예측력", "첫 주를 알면 더 잘 맞힐 수 있을까",
                         "8–90일에 새 나라에 한 곳이라도 진입할지 로지스틱 회귀로 예측했습니다. AUC는 0.5면 무작위, 1이면 완벽한 구분입니다.",
                         fluidRow(column(6, plotOutput("roc", height = 420)), column(6, plotOutput("aucp", height = 420))),
                         tableOutput("auct"), fact(s4),
                         if (!is.null(auc_res)) note(sprintf(
                           "%s곡 중 새 나라에 진입한 곡은 %s곡(%s). 아티스트 단위 %d겹 교차검증, 아티스트 부트스트랩 95%% 구간. 보정 변수는 첫날 스트리밍, 최초 시장, 직전 90일 곡 수, 레이블(10곡 미만은 묶음)이며 시장·레이블에는 릿지 벌점을 줬습니다. 부트스트랩은 재학습을 하지 않아 구간이 다소 좁을 수 있습니다.",
                           num(auc_res$n), num(auc_res$events), pct(auc_res$events / auc_res$n), auc_res$k))),
                    card("qm", "05  시작 시장", "어디서 시작하느냐", "출발한 나라에 따라 이후 확산이 얼마나 다른지 봅니다.",
                         plotOutput("pm", height = 520), fact(s5),
                         h3("자주 이어지는 길"),
                         plotOutput("pr", height = 400),
                         fact("이어지는 비율이 높은 조합에는 지리나 언어가 가까운 나라가 자주 보입니다. 이 관련성은 따로 검정하지 않았습니다."),
                         note("비율의 분모는 그 시장에서 시작한 모든 곡입니다. 경로 그래프는 2–90일 전체를 2–7일과 8–90일로 나눠 표시합니다. 다른 조건은 보정하지 않은 탐색적 결과입니다.")),
                    card("q4", "06  같은 가수", "같은 가수, 비슷한 출발, 다른 결과",
                         "같은 아티스트·같은 최초 시장이며 첫날 스트리밍이 2배 이내인 두 곡입니다. 표의 행을 누르면 지도와 곡선이 바뀝니다.",
                         fact(sprintf("후보 쌍 가운데 활동일이 많은 곡이 더 퍼진 경우 %s, 적은 곡이 더 퍼진 경우 %s, 같은 경우 %s.",
                                      num(counts[["more"]]), num(counts[["less"]]), num(counts[["same"]]))),
                         checkboxInput("only_diff", "두 곡의 확산 결과가 다른 쌍만 보기 (결과를 보고 거른 사례)", TRUE),
                         DTOutput("pairs"),
                         fluidRow(column(6, plotOutput("mapA", height = 340)), column(6, plotOutput("mapB", height = 340))),
                         plotOutput("curve", height = 340),
                         note("대부분의 쌍은 결과가 같습니다. 여기 사례는 경로를 보여줄 뿐 증거가 아니며, 한 곡이 여러 쌍에 들어가므로 위 개수는 검정에 쓰지 않습니다.")),
                    card("q5", "부록", "분석 대상과 한계", "어떤 곡이 남았고, 무엇은 말할 수 없는지 정리합니다.", tableOutput("flow"),
                         tags$ul(tags$li("첫날 두 나라 이상에 동시 진입한 곡은 뺐습니다. 모든 신곡에 대한 결론이 아닙니다."),
                                 tags$li("차트 순위 밖의 재생은 보이지 않습니다."),
                                 tags$li("홍보비, 플레이리스트, SNS 바이럴은 반영하지 못했습니다."),
                                 tags$li("첫 주에 많은 나라에 진입한 곡은 이후 새로 들어갈 나라가 적습니다.")))))

server <- function(input, output, session) {
  output$pu <- renderPlot({
    z <- ud$cells
    z$q <- factor(z$q, 1:4, c("하위 25%", "25–50%", "50–75%", "상위 25%"))
    pos <- position_dodge(width = 0.72)
    ggplot(z, aes(q, rate, fill = stay)) +
      geom_col(position = pos, width = 0.66) +
      geom_text(aes(label = sprintf("%s\n%s곡", pct(rate), format(n, big.mark = ",", trim = TRUE))),
                position = pos, vjust = -0.25, size = 4.2, lineheight = 1) +
      scale_fill_manual(values = c("1–3일" = PALE, "4–7일" = GREEN), name = "첫 주 활동일") +
      scale_y_continuous(labels = function(v) paste0(100 * v, "%"), expand = expansion(c(0, 0.25))) +
      labs(title = "8–90일에 새 나라에 진입한 곡의 비율", x = "같은 시장 안에서 첫날 스트리밍 구간", y = NULL) + th
  })
  output$pm <- renderPlot({
    z <- mk
    z$name <- factor(ko(z$country), ko(z$country))
    ggplot(z, aes(rate, name)) +
      geom_col(width = 0.7, fill = GREEN) +
      geom_text(aes(label = sprintf("%s (%s곡)", pct(rate), format(n, big.mark = ",", trim = TRUE))), hjust = -0.08, size = 3.8) +
      scale_x_continuous(labels = function(v) paste0(round(100 * v), "%"), expand = expansion(c(0, 0.2))) +
      labs(title = "최초 시장별 8–90일 새 나라 진입 비율", x = NULL, y = NULL) + th
  })
  output$pr <- renderPlot({
    z <- rt
    z$name <- paste(ko(z$from), "→", ko(z$to))
    z$name <- factor(z$name, rev(unique(z$name)))
    lab <- unique(z[c("name", "total")])
    ggplot(z, aes(share, name)) +
      geom_col(aes(fill = when), width = 0.7, position = position_stack(reverse = TRUE)) +
      geom_text(data = lab, aes(total, name, label = pct(total)), hjust = -0.15, size = 3.8) +
      scale_fill_manual(values = c("2–7일" = PALE, "8–90일" = GREEN), name = "진입 시점") +
      scale_x_continuous(labels = function(v) paste0(round(100 * v), "%"), expand = expansion(c(0, 0.12))) +
      labs(title = "2–90일에 이어진 비율 상위 10개 경로", x = NULL, y = NULL) + th
  })
  output$p1 <- renderPlot({
    ggplot(by_group, aes(group, mean, fill = group)) +
      geom_col(width = 0.55) +
      geom_text(aes(label = sprintf("평균 %.2f개국 · %s곡", mean, format(n, big.mark = ",", trim = TRUE))),
                vjust = -0.6, fontface = "bold", size = 5) +
      scale_fill_manual(values = c("1–3일" = PALE, "4–7일" = GREEN), guide = "none") +
      scale_y_continuous(expand = expansion(c(0, 0.15))) +
      labs(x = "첫 7일 중 최초 시장 차트에 오른 날 수", y = "8–90일 신규 진입 국가 수 (평균)") + th
  })
  output$p2 <- renderPlot({
    validate(need(!is.null(models), "공통 표본이 30곡 미만이라 추정하지 않습니다."))
    ggplot(models, aes(est, model)) +
      geom_vline(xintercept = 0, linetype = 2, colour = "grey55") +
      geom_segment(aes(x = lo, xend = hi, yend = model), linewidth = 1.2, colour = PALE) +
      geom_point(size = 5, colour = GREEN) +
      geom_text(aes(label = sprintf("%+.3f", est)), vjust = -1.2, fontface = "bold") +
      labs(x = "첫 주 활동 하루당 신규 진입 국가 수 차이", y = NULL,
           subtitle = sprintf("동일 표본 %d곡 · 아티스트 %d명", nrow(same), length(unique(same$artist_id)))) + th
  })
  output$p3a <- renderPlot({
    lv <- c("퍼지지 않음", "이미 퍼짐")
    z <- data.frame(spread = factor(lv, lv), rate = as.numeric(early[c("FALSE", "TRUE")]),
                    n = c(sum(songs$new_countries_2_7 == 0), sum(songs$new_countries_2_7 > 0)))
    ggplot(z, aes(spread, rate, fill = spread)) +
      geom_col(width = 0.55) +
      geom_text(aes(label = sprintf("%s
(%s곡)", pct(rate), format(n, big.mark = ",", trim = TRUE))),
                vjust = -0.3, fontface = "bold", size = 4.5, lineheight = 1) +
      scale_fill_manual(values = setNames(c(PALE, GREEN), lv), guide = "none") +
      scale_y_continuous(labels = function(v) paste0(round(100 * v), "%"), expand = expansion(c(0, 0.25))) +
      labs(title = "8–90일에 새 국가에 진입한 곡", x = "2–7일에 다른 나라로", y = NULL) + th
  })
  output$p3b <- renderPlot({
    validate(need(!is.null(models) && !is.null(quiet_fit), "표본이 부족해 비교하지 않습니다."))
    lv <- c(sprintf("전체 공통 표본
(%s곡)", num(nrow(same))), sprintf("2–7일에 퍼지지 않은 곡
(%s곡)", num(nrow(quiet))))
    z <- rbind(models[4, c("est", "lo", "hi")], quiet_fit[, c("est", "lo", "hi")])
    z$sample <- factor(lv, rev(lv))
    ggplot(z, aes(est, sample)) +
      geom_vline(xintercept = 0, linetype = 2, colour = "grey55") +
      geom_segment(aes(x = lo, xend = hi, yend = sample), linewidth = 1.2, colour = PALE) +
      geom_point(size = 5, colour = GREEN) +
      geom_text(aes(label = sprintf("%+.3f", est)), vjust = -1.2, fontface = "bold") +
      labs(title = "활동일 하루당 신규 국가 수 차이", x = NULL, y = NULL) + th
  })
  output$roc <- renderPlot({
    validate(need(!is.null(auc_res), "공통 표본이 30곡 미만이라 검증하지 않습니다."))
    k <- c(2, 3)
    lab <- sprintf("%s (AUC %.3f)", auc_res$tab$model[k], auc_res$tab$auc[k])
    z <- do.call(rbind, lapply(1:2, function(n)
      cbind(roc_points(auc_res$y, auc_res$pred[, k[n]]), model = lab[n])))
    ggplot(z, aes(fpr, tpr, colour = model, linetype = model)) +
      geom_abline(linetype = 3, colour = "grey55") +
      geom_line(linewidth = 1.1) +
      scale_colour_manual(values = setNames(c("#8FA89A", GREEN), lab), name = NULL) +
      scale_linetype_manual(values = setNames(c("longdash", "solid"), lab), name = NULL) +
      coord_equal() +
      guides(colour = guide_legend(ncol = 1), linetype = guide_legend(ncol = 1)) +
      labs(title = "ROC 곡선", x = "위양성률", y = "재현율(민감도)") + th
  })
  output$aucp <- renderPlot({
    req(auc_res)
    z <- auc_res$tab
    z$model <- factor(z$model, rev(z$model))
    ggplot(z, aes(auc, model)) +
      geom_segment(aes(x = lo, xend = hi, yend = model), linewidth = 1.2, colour = PALE) +
      geom_point(size = 4, colour = GREEN) +
      geom_text(aes(label = sprintf("%.3f", auc)), vjust = -1.1, fontface = "bold") +
      labs(title = "모형별 AUC (95% 구간)", x = "교차검증 AUC", y = NULL) + th
  })
  output$auct <- renderTable({
    req(auc_res)
    g <- auc_res$gain
    data.frame("비교 (첫 주 활동일 추가)" = g$compare, "AUC 증가분" = sprintf("%+.4f", g$diff),
               "95% 구간" = sprintf("%+.4f ~ %+.4f", g$lo, g$hi),
               "구간이 0을 제외" = ifelse(g$lo > 0 | g$hi < 0, "예", "아니오"), check.names = FALSE)
  })
  pairs <- reactive(if (isTRUE(input$only_diff)) pairs_diff else pairs_all)
  sel <- reactiveVal(1L)
  observeEvent(input$only_diff, sel(1L), ignoreInit = TRUE)
  observeEvent(input$pairs_rows_selected, sel(input$pairs_rows_selected))
  output$pairs <- renderDT({
    validate(need(nrow(pairs()) > 0, "조건에 맞는 곡 쌍이 없습니다."))
    # DT는 기본으로 HTML을 이스케이프한다
    datatable(pair_table(pairs()), rownames = FALSE, selection = list(mode = "single", selected = 1),
              options = list(pageLength = 6, scrollX = TRUE, dom = "ftip",
                             language = list(search = "검색", info = "전체 _TOTAL_쌍 중 _START_–_END_", infoFiltered = "", zeroRecords = "일치하는 쌍이 없습니다.",
                                             paginate = list(previous = "이전", `next` = "다음"))))
  })
  pick <- reactive({ p <- pairs(); req(nrow(p) >= sel()); c(p$i[sel()], p$j[sel()]) })
  output$mapA <- renderPlot(map_plot(pick()[1]))
  output$mapB <- renderPlot(map_plot(pick()[2]))
  output$curve <- renderPlot({
    z <- do.call(rbind, lapply(1:2, function(n) {
      s <- songs[pick()[n], ]
      data.frame(day = 1:90, countries = cumsum(tabulate(dif$day_no[dif$uri == s$uri], 90)),
                 song = paste0(c("A: ", "B: ")[n], s$track_name))
    }))
    ggplot(z, aes(day, countries, colour = song, linetype = song)) +
      geom_vline(xintercept = c(7.5, 30.5, 60.5), linetype = 3, colour = "grey60") +
      geom_step(linewidth = 1.3) +
      scale_colour_manual(values = setNames(c("#E3A21A", GREEN), unique(z$song)), name = NULL) +
      scale_linetype_discrete(name = NULL) +
      scale_x_continuous(breaks = c(1, 7, 30, 60, 90)) +
      scale_y_continuous(breaks = function(l) unique(round(pretty(l)))) +
      labs(title = "누적 진입 국가 수", x = "최초 진입 후 일차", y = "국가 수") + th
  })
  output$flow <- renderTable(data.frame(
    "단계" = c(flow$stage, "점그래프 공통 표본 (시장·레이블당 2곡 이상)"),
    "곡 수" = as.integer(c(flow$n, nrow(same))), check.names = FALSE))
}
shinyApp(ui, server)