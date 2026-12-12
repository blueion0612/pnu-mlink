# PNU M:LINK · 집중 모드 (Claude 4c1461)
# 학생이 고른 일정 하나를 화면 위쪽에 작게 고정하고, 현재 시각 대비 진행을 막대로 보여 준다.
# 모든 구간 시각은 R(이 파일)이 확정해 넘기고, 화면(www/focus.js)은 '지금 - 예정 시각'만 센다.
# 표시는 언제나 '시간표 기준'이며 GPS·실시간 위치가 아니다(요구사항 14절).
# 필요한 패키지: htmltools, jsonlite

FOCUS_TZ <- "Asia/Seoul"
FOCUS_KINDS <- c("train", "bus", "shuttle", "transfer", "walk")

# 구간 하나. kind 는 train / bus / shuttle / transfer / walk
focus_segment <- function(kind, label, from, to, start, end, note = "") {
  stopifnot(length(kind) == 1L, kind %in% FOCUS_KINDS)
  start <- as.POSIXct(start, tz = FOCUS_TZ)
  end <- as.POSIXct(end, tz = FOCUS_TZ)
  if (!is.finite(start) || !is.finite(end)) stop("구간 시각이 비어 있습니다: ", label, call. = FALSE)
  if (end < start) stop("구간의 끝이 시작보다 이릅니다: ", label, call. = FALSE)
  list(kind = kind, label = as.character(label), from = as.character(from), to = as.character(to),
       start = start, end = end, note = as.character(note))
}

to_ms <- function(t) round(as.numeric(as.POSIXct(t, tz = FOCUS_TZ)) * 1000)

# 화면에 넘길 일정. 구간은 시간순이어야 하고 겹치면 안 된다.
focus_payload <- function(segments, id, title = NULL, note = "시간표 기준") {
  stopifnot(is.list(segments), length(segments) >= 1L, length(id) == 1L, nzchar(id))
  starts <- vapply(segments, function(s) as.numeric(s$start), numeric(1))
  ends <- vapply(segments, function(s) as.numeric(s$end), numeric(1))
  if (any(diff(starts) < 0) || any(starts[-1] < ends[-length(ends)])) {
    stop("구간이 시간순이 아니거나 서로 겹칩니다.", call. = FALSE)
  }
  moving <- vapply(segments, function(s) s$kind != "transfer", logical(1))
  if (!any(moving)) stop("이동 구간(열차·버스·셔틀·도보)이 하나 이상 필요합니다.", call. = FALSE)
  first <- segments[[1]]
  last <- segments[[length(segments)]]
  hm <- function(t) format(t, "%H:%M", tz = FOCUS_TZ)
  if (is.null(title)) title <- paste(hm(first$start), first$from, "→", hm(last$end), last$to)
  list(v = 1L, id = id, title = title, note = note,
       start = to_ms(first$start), end = to_ms(last$end),
       segments = lapply(segments, function(s) list(
         kind = s$kind, label = s$label, from = s$from, to = s$to,
         start = to_ms(s$start), end = to_ms(s$end), note = s$note)))
}

# 역 이름 표기: TAGO 응답의 '구포' → '구포역'
station_label <- function(x) {
  x <- trimws(as.character(x))
  if (!length(x) || is.na(x) || !nzchar(x)) return(NA_character_)
  if (grepl("역$", x)) x else paste0(x, "역")
}

# 현재 앱(core.R)의 legs(p, x) 결과를 구간으로 바꾼다. a = legs(p, x).
# 기차역은 그 일정의 열차 행에서 읽는다('전체' 조회에서 카드마다 역이 다를 수 있음). station 은 열차 행에
# 역 이름이 없을 때만 쓴다.
focus_segments_from_legs <- function(a, station = NA_character_) {
  b <- a$b
  t <- a$t
  pick <- function(col) if (!is.null(t[[col]])) station_label(t[[col]][1]) else NA_character_
  if (isTRUE(a$inc)) {
    from <- pick("dep_station_name")
    if (is.na(from)) from <- station_label(station)
    list(
      focus_segment("train", a$train, from, "밀양역", t$dep, t$arr),
      focus_segment("transfer", "밀양역 환승", "밀양역", "밀양역", t$arr, b$dep),
      focus_segment("bus", paste("학교행", a$label), "밀양역", "밀양캠퍼스", b$dep, a$ref))
  } else {
    to <- pick("arr_station_name")
    if (is.na(to)) to <- station_label(station)
    list(
      focus_segment("bus", paste("밀양역행", a$label), "밀양캠퍼스", "밀양역", b$dep, a$ref,
                    note = "밀양역발 기준"),
      focus_segment("transfer", "밀양역 환승", "밀양역", "밀양역", a$ref, t$dep),
      focus_segment("train", a$train, "밀양역", to, t$dep, t$arr))
  }
}

# 앱의 일정 카드(셔틀 직행 또는 기차+시내버스)를 집중 모드 일정으로 바꾼다.
# 앱 쪽 함수 legs(), direct_trip() 을 쓴다(core.R·shuttle.R 와 같은 환경에서 source).
focus_payload_for_card <- function(p, x) {
  a <- legs(p, x)
  if (is.null(a)) return(NULL)
  key <- function(v) if (is.null(v) || !length(v) || is.na(v[1])) "" else as.character(v[1])
  id <- paste(format(p$day), key(x$option_id), key(x$bus_id), key(x$train_id), sep = "/")
  segs <- if (isTRUE(direct_trip(x))) {
    list(focus_segment("shuttle", a$label, a$stops[1], a$stops[2], x$departure, x$arrival))
  } else {
    focus_segments_from_legs(a, if (is.null(p$station)) NA_character_ else p$station)
  }
  focus_payload(segs, id = id)
}

# 일정 카드에 붙이는 버튼. 누르면 www/focus.js 가 집중 모드로 바꾼다(서버 왕복 없음).
focus_button <- function(payload, label = "집중 모드로 보기") {
  htmltools::tags$button(
    type = "button", class = "focus-start",
    `data-focus` = as.character(jsonlite::toJSON(payload, auto_unbox = TRUE, digits = NA)),
    htmltools::HTML('<svg aria-hidden="true" viewBox="0 0 24 24" width="18" height="18" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><circle cx="12" cy="12" r="8"/><circle cx="12" cy="12" r="3"/></svg>'),
    label)
}

# 화면 맨 위에 한 번 넣는 자리. hide 에 적은 요소는 집중 모드에서 숨긴다(소식 칸은 남김).
focus_root <- function(hide = c(".formpanel", "#results", ".guide", ".compare", "#schedule", ".headline"),
                       asset_dir = NULL) {
  dep <- if (!is.null(asset_dir)) {
    htmltools::htmlDependency("mlink-focus", "0.1.0", src = c(file = normalizePath(asset_dir)),
                              script = "focus.js", stylesheet = "focus.css")
  }
  htmltools::tagList(dep, htmltools::tags$div(
    id = "mlink-focus", class = "mlink-focus", hidden = NA, `data-hide` = paste(hide, collapse = ","),
    `aria-label` = "집중 모드"))
}
