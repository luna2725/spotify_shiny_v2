-- 문장 구분자: 줄 끝의 세미콜론. 입력 테이블/뷰: src
CREATE TABLE raw AS
SELECT CAST("date" AS DATE) AS d, lower(trim(country)) AS country, uri,
       artist_names, artist_uris, track_name, label,
       TRY_CAST(release_date AS DATE) AS release_date,
       TRY_CAST(streams AS BIGINT) AS streams
FROM src
-- 2017-2018 발매곡의 90일 관측에는 2019-04-30까지면 충분
WHERE TRY_CAST("date" AS DATE) <= DATE '2019-04-30' AND uri IS NOT NULL AND "date" IS NOT NULL AND country IS NOT NULL;

-- 곡-국가-날짜 중복 제거 및 국가별 최초 진입일
CREATE TABLE ucd AS
SELECT uri, country, d, max(streams) AS streams, min(label) AS label,
       min(artist_names) AS artist_names, min(artist_uris) AS artist_uris, min(track_name) AS track_name,
       min(release_date) AS release_date
FROM raw GROUP BY uri, country, d;
DROP TABLE raw;

CREATE TABLE entry AS
SELECT uri, country, min(d) AS first_date FROM ucd WHERE country <> 'global' GROUP BY uri, country;

CREATE TABLE song0 AS
SELECT uri, min(first_date) AS d0 FROM entry GROUP BY uri;

CREATE TABLE first_mkt AS
SELECT s.uri, s.d0, count(*) AS n_first, min(e.country) AS first_country
FROM song0 s JOIN entry e ON e.uri = s.uri AND e.first_date = s.d0
GROUP BY s.uri, s.d0;

CREATE TABLE span AS SELECT min(d) AS dmin, max(d) AS dmax FROM ucd;
CREATE TABLE cal AS SELECT DISTINCT country, d FROM ucd;

-- 대표 아티스트 = artist_uris 첫 번째 항목
CREATE TABLE song_artist AS
SELECT uri, split_part(min(artist_uris), '|', 1) AS artist_id,
       split_part(min(artist_names), '|', 1) AS artist_name, min(d) AS first_seen
FROM ucd GROUP BY uri;

CREATE TABLE base AS
SELECT f.uri, f.d0, f.n_first, f.first_country, u.streams AS day1_streams, u.label AS label_raw,
       u.track_name, a.artist_id, a.artist_name, u.release_date,
       coalesce(u.release_date BETWEEN DATE '2017-01-01' AND DATE '2018-12-31'
                AND date_diff('day', u.release_date, f.d0) BETWEEN -1 AND 30, false) AS is_target,
       (f.d0 >= s.dmin + 90) AS has_pre, (f.d0 + 89 <= s.dmax) AS has_post
FROM first_mkt f
CROSS JOIN span s
JOIN ucd u ON u.uri = f.uri AND u.country = f.first_country AND u.d = f.d0
JOIN song_artist a ON a.uri = f.uri;

CREATE TABLE eligible AS
SELECT * FROM base WHERE n_first = 1 AND has_pre AND has_post AND is_target;

-- 첫 주 활동일 수, 최초 시장 차트가 실제 존재한 날 수
CREATE TABLE wk_active AS
SELECT e.uri, count(*) AS active_days
FROM eligible e JOIN ucd u ON u.uri = e.uri AND u.country = e.first_country
 AND u.d BETWEEN e.d0 AND e.d0 + 6
GROUP BY e.uri;

CREATE TABLE wk_cal AS
SELECT e.uri, count(*) AS chart_days
FROM eligible e JOIN cal c ON c.country = e.first_country AND c.d BETWEEN e.d0 AND e.d0 + 6
GROUP BY e.uri;

CREATE TABLE diffusion AS
SELECT e.uri, n.country, n.first_date, date_diff('day', e.d0, n.first_date) + 1 AS day_no
FROM eligible e JOIN entry n ON n.uri = e.uri
WHERE n.first_date <= e.d0 + 89;

CREATE TABLE outcome AS
SELECT uri,
       count(*) FILTER (WHERE day_no BETWEEN 8 AND 90) AS new_countries_8_90,
       count(*) FILTER (WHERE day_no BETWEEN 2 AND 7)  AS new_countries_2_7
FROM diffusion GROUP BY uri;

-- 진입 전 90일에 차트에 있었던 같은 대표 아티스트의 다른 곡 수
CREATE TABLE artist_day AS
SELECT DISTINCT a.artist_id, u.uri, u.d FROM ucd u JOIN song_artist a ON a.uri = u.uri;

CREATE TABLE pop AS
SELECT e.uri, count(DISTINCT x.uri) AS prior_songs_90
FROM eligible e JOIN artist_day x ON x.artist_id = e.artist_id AND x.uri <> e.uri
 AND x.d >= e.d0 - 90 AND x.d < e.d0
GROUP BY e.uri;

-- 글로벌 차트 첫 등장 (부가 분석용)
CREATE TABLE global_first AS SELECT uri, min(d) AS global_date FROM ucd WHERE country = 'global' GROUP BY uri;

CREATE TABLE songs AS
SELECT e.uri, e.release_date, e.track_name, e.artist_id, e.artist_name, e.label_raw, e.first_country, e.d0,
       e.day1_streams, w.active_days, c.chart_days,
       coalesce(p.prior_songs_90, 0) AS prior_songs_90,
       o.new_countries_2_7, o.new_countries_8_90,
       g.global_date, date_diff('day', e.d0, g.global_date) + 1 AS global_day_no
FROM eligible e
JOIN wk_active w ON w.uri = e.uri
JOIN wk_cal c ON c.uri = e.uri
JOIN outcome o ON o.uri = e.uri
LEFT JOIN pop p ON p.uri = e.uri
LEFT JOIN global_first g ON g.uri = e.uri
WHERE c.chart_days = 7 AND e.day1_streams > 0;

CREATE TABLE sample_flow AS
SELECT 1 AS step, '국가 차트에 등장한 전체 곡' AS stage, count(*) AS n FROM base
UNION ALL SELECT 2, '최초 시장이 한 곳인 곡', count(*) FROM base WHERE n_first = 1
UNION ALL SELECT 3, '진입 전 90일과 진입 후 90일이 관측되는 곡', count(*) FROM base WHERE n_first = 1 AND has_pre AND has_post
UNION ALL SELECT 4, '2017-2018 발매 신곡 (발매 후 30일 이내 진입)', count(*) FROM eligible
UNION ALL SELECT 5, '첫 주 차트 7일이 모두 존재하고 스트리밍이 있는 곡', count(*) FROM songs;
