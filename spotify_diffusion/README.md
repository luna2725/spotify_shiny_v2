# 곡의 국가 차트 확산 분석 (R Shiny, 2017–2018 발매곡)

## 폴더 구성
    app.R               Shiny 대시보드
    R/analysis.R        추정, 검증(AUC), 곡 쌍 선정
    R/explore.R         탐색적 분석 (작은 출발, 시작 시장, 경로)
    01_prepare.R        전처리 실행
    R/label_clean.R     레이블 표기 통합 규칙
    sql/prepare.sql     지표 계산 (DuckDB)
    tests/              추정 자체 점검
    data/raw/           원본 CSV (11GB)
    data/processed/     결과 파일

## 실행
1. R에서 한 번만: `install.packages(c("DBI","duckdb","shiny","ggplot2","maps","DT"))`
2. 원본 CSV를 `data/raw/`에 둡니다.
3. 프로젝트 폴더에서: `Rscript 01_prepare.R "data/raw/원본파일명.csv"`
   RStudio에서는 파일명을 `charts_songs_daily.csv`로 바꾸고 작업 폴더를 설정한 뒤 `source("01_prepare.R", encoding="UTF-8")`.

여유 디스크 30GB 이상을 권장합니다(임시 파일은 자동 삭제). 메모리 한도는 `01_prepare.R`의 `memory_limit`에서 조정합니다.

필요한 열: date, country, uri, artist_names, artist_uris, track_name, label, streams, release_date

4. 앱 실행: RStudio에서 `app.R`을 열고 Run App

데이터: https://www.kaggle.com/datasets/gonzalopezgil/spotify-charts-daily-updated/data

## 배포 (shinyapps.io)
1. https://www.shinyapps.io 가입 후 Account → Tokens에서 `rsconnect::setAccountInfo(...)` 명령을 복사해 R 콘솔에서 실행
2. 프로젝트 폴더에서 `source("deploy.R", encoding="UTF-8")`

원본 CSV는 올리지 않습니다. 리눅스 서버에서는 그래프용 한글 글꼴(Nanum Gothic)을 Google Fonts에서 내려받습니다.

## 결과
| 파일 | 내용 |
|---|---|
| songs.csv | 곡당 1행: 활동일, 첫날 스트리밍, 직전 90일 곡 수, 레이블, 신규 진입 국가 수 |
| diffusion.csv | 곡-국가별 최초 진입일 (1~90일 차) |
| sample_flow.csv | 단계별 표본 수 |
| label_map.csv | 원문 레이블 → 통합 레이블 (검토용) |

## 정의
- 최초 시장: `global`을 제외한 국가 차트에 가장 먼저 등장한 국가. 같은 날 여러 국가이면 제외.
- 1일 차: 최초 국가 차트 진입일.
- 대상: release_date가 2017-2018년이고, 최초 진입이 발매 1일 전~30일 후인 곡. 2019-04-30 이후 행은 읽은 뒤 버림. 데이터가 2017-01-01부터라 2017-04-01 이전 진입곡은 직전 90일이 없어 제외.
- active_days: 1~7일 차 중 최초 시장 차트에 오른 날 수.
- 첫 주에 최초 시장의 차트 자료가 하루라도 없으면 제외.
- new_countries_8_90: 8~90일 차에 처음 진입한 국가 수.
- prior_songs_90: 진입 전 90일에 차트(global 포함)에 있던 같은 대표 아티스트의 다른 곡 수.
- 대표 아티스트: artist_uris의 첫 번째.
- 곡: uri 기준. 같은 노래의 다른 버전은 별개의 곡입니다.
- global_day_no: 글로벌 차트 첫 등장 일차(부가 분석용).

## 레이블 수정
`label_map.csv`를 확인하고, 고칠 항목만 `data/label_override.csv`(열: label_raw,label, UTF-8)로 저장한 뒤 다시 실행합니다.
'Universal Music Latino / Rimas' 같은 공동 표기는 규칙 순서에 따라 한쪽으로 배정되므로 확인이 필요합니다.

## 보안
외부 접속과 코드 실행(eval)이 없고, 입력 경로는 SQL 인용 처리합니다. 원본 CSV는 읽기만 합니다.

## 모형
8-90일 신규 국가 수를 active_days에 회귀(OLS). 보정: log(첫날 스트리밍)+최초 시장 고정효과 → log(1+직전 90일 곡 수) → 레이블 고정효과. 네 모형은 같은 표본, 표준오차는 아티스트 군집.

## 통계적 검증 (AUC)
결과는 8-90일 신규 국가 진입 여부(0/1). 로지스틱 회귀를 아티스트 단위 5겹 교차검증하고, 첫 주 활동일을 더하기 전후의 AUC를 비교합니다(구간은 아티스트 부트스트랩 1000회). 10곡 미만 레이블은 묶고 시장·레이블 계수에 릿지 벌점(1)을 줍니다. 결과는 `data/processed/auc.rds`에 저장되며, 처음 실행하거나 데이터·`R/analysis.R`이 바뀌면 1~2분간 다시 계산합니다.

## 탐색적 분석
결과를 본 뒤 찾은 패턴이며 보정하지 않았습니다.
- 작은 출발: 곡이 20개 이상인 최초 시장 안에서 첫날 스트리밍 4분위로 나눔. 배수의 구간은 아티스트 부트스트랩.
- 시작 시장·경로: 곡이 200개 이상인 최초 시장. 경로 비율의 분모는 그 시장에서 시작한 모든 곡.

## 곡 쌍
같은 아티스트·최초 시장, 활동일이 다름, 첫날 스트리밍 2배 이내. 스트리밍·직전 곡 수·진입 시기·레이블 차이가 작은 순. 확산 결과는 선정에 쓰지 않음.
