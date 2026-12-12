# PNU M:LINK · 03 열차 조회 (국토교통부 TAGO 열차정보)
#
# 공식 명세: 공공데이터포털 15098552 「국토교통부_(TAGO)_열차정보」
#   https://www.data.go.kr/data/15098552/openapi.do
#   명세 사본: claude/train/docs/tago_train_swagger_15098552.json (2026-12-12 추출)
# 실제 응답으로 확인한 동작과 근거 파일은 claude/train/README.md 에 정리했다.
#
# 보안: 인증키는 Sys.getenv("TAGO_API_KEY")로만 읽는다. 키와 키가 들어간 URL은
# 반환값·메시지·캐시 파일 어디에도 남기지 않는다(redact_secret()).
#
# 출력 열차 표(02 plan_commute()와 합의한 형식, README 18:46·18:47):
#   id, service_date, dep, arr, train_no, train_grade, dep_station_id, dep_station_name,
#   arr_station_id, arr_station_name, fare_adult, fetched_at, source
# source 는 "live"(방금 조회) / "cache"(저장본) / "test"(시험 전용) 중 하나다.
#
# 필요한 패키지: curl, jsonlite

TAGO_TRAIN_BASE <- "https://apis.data.go.kr/1613000/TrainInfo"
TAGO_TZ <- "Asia/Seoul"
TRAIN_COLUMNS <- c("id", "service_date", "dep", "arr", "train_no", "train_grade",
                   "dep_station_id", "dep_station_name", "arr_station_id", "arr_station_name",
                   "fare_adult", "fetched_at", "source")
TRAIN_SOURCES <- c("live", "cache", "test")

# 운행일 경계: 이 시각(시) 이전에 출발하는 열차는 전날 운행일에 속한다.
# 2026-12-12 실조회에서 12-14 운행일 응답에 12-15 00:09·00:20 출발 열차가 포함됐다.
TAGO_SERVICE_DAY_CUTOFF_HOUR <- 4

or_else <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

# ---------------------------------------------------------------- 인증키와 비밀값 가리기

tago_key <- function() trimws(Sys.getenv("TAGO_API_KEY", unset = ""))

redact_secret <- function(x, key = tago_key()) {
  if (is.null(x)) return(x)
  x <- as.character(x)
  if (nzchar(key)) {
    x <- gsub(key, "***", x, fixed = TRUE)
    x <- gsub(utils::URLencode(key, reserved = TRUE), "***", x, fixed = TRUE)
  }
  gsub("(serviceKey=)[^&[:space:]\"']+", "\\1***", x, perl = TRUE)
}

# ---------------------------------------------------------------- 요청과 전송

tago_build_url <- function(operation, params = list(), key = tago_key(), base = TAGO_TRAIN_BASE) {
  stopifnot(is.character(operation), length(operation) == 1L, grepl("^Get[A-Za-z]+$", operation))
  enc_key <- if (grepl("%[0-9A-Fa-f]{2}", key)) key else utils::URLencode(key, reserved = TRUE)
  params <- params[!vapply(params, function(v) is.null(v) || (length(v) == 1L && is.na(v)), logical(1))]
  parts <- c(paste0("serviceKey=", enc_key), "_type=json",
             vapply(names(params), function(n) {
               paste0(n, "=", utils::URLencode(as.character(params[[n]]), reserved = TRUE))
             }, character(1)))
  paste0(base, "/", operation, "?", paste(parts, collapse = "&"))
}

# 실제 HTTP 전송. 테스트에서는 같은 모양(list(status, body))을 돌려주는 가짜 함수를 넣는다.
tago_http_get <- function(url, timeout = 20) {
  # followlocation = FALSE: 리디렉션을 따라가면 URL 의 인증키가 다른 호스트로 갈 수 있다(Codex 제안 반영).
  h <- curl::new_handle(timeout = timeout, connecttimeout = 10, followlocation = FALSE,
                        useragent = "PNU-MLINK/0.1 (student project; R curl)")
  res <- curl::curl_fetch_memory(url, handle = h)
  body <- rawToChar(res$content)
  Encoding(body) <- "UTF-8"
  list(status = as.integer(res$status_code), body = body)
}

# ---------------------------------------------------------------- 오류 분류

# 공공데이터포털 게이트웨이 오류(명세 페이지의 오류 코드표, 2026-12-12 확인).
# 이름으로 먼저 분류하고, 이름이 없으면 번호로 분류한다.
TAGO_GATEWAY_ERRORS <- data.frame(
  name = c("APPLICATION_ERROR", "HTTP_ERROR", "SERVICETIMEOUT_ERROR",
           "INVALID_REQUEST_PARAMETER_ERROR", "NO_OPENAPI_SERVICE_ERROR", "SERVICE_KEY_IS_NULL",
           "PERMISSION_DENIED", "SERVICE_ACCESS_DENIED_ERROR",
           "LIMITED_NUMBER_OF_SERVICE_REQUESTS_EXCEEDS_ERROR",
           "LIMITED_NUMBER_OF_SERVICE_REQUESTS_PER_SECOND_EXCEEDS_ERROR",
           "BLACKLIST_IP_ACCESS_ERROR", "SERVICE_KEY_IS_NOT_REGISTERED_ERROR",
           "DEADLINE_HAS_EXPIRED_ERROR"),
  code = c("01", "04", "05", "10", "12", "20", "20", "20", "22", "23", "29", "30", "31"),
  retryable = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE),
  message = c(
    "공공데이터포털 게이트웨이에서 일시적인 오류가 발생했습니다.",
    "공공데이터포털이 기관 API 응답을 처리하지 못했습니다.",
    "열차정보 기관 서버의 응답 시간이 초과되었습니다.",
    "요청 값의 형식이 올바르지 않습니다.",
    "요청한 열차정보 API 기능이 없거나 폐기되었습니다.",
    "요청에 인증키가 포함되지 않았습니다.",
    "이 인증키로 열차정보 API를 사용할 권한이 없습니다.",
    "이 인증키로 열차정보 API를 사용할 권한이 없습니다. 활용신청 상태를 확인하세요.",
    "오늘의 열차정보 API 호출 한도를 넘었습니다.",
    "짧은 시간에 요청이 너무 많았습니다.",
    "차단된 IP에서 호출했습니다.",
    "등록되지 않은 인증키이거나 열차정보 API 활용신청이 완료되지 않았습니다.",
    "인증키 사용 기한이 만료되었습니다."),
  stringsAsFactors = FALSE
)

tago_error <- function(kind, code = NA_character_, name = NA_character_, message = "",
                       retryable = FALSE, http_status = NA_integer_) {
  list(ok = FALSE, kind = kind, code = code, name = name, message = message,
       retryable = retryable, http_status = http_status,
       items = NULL, total_count = NA_integer_)
}

xml_tag <- function(txt, tag) {
  m <- regmatches(txt, regexec(sprintf("<%s>\\s*([^<]*?)\\s*</%s>", tag, tag), txt))[[1]]
  if (length(m) == 2L) m[[2]] else NA_character_
}

gateway_error <- function(code, name, auth_msg, http_status) {
  row <- if (!is.na(name) && name %in% TAGO_GATEWAY_ERRORS$name) {
    TAGO_GATEWAY_ERRORS[TAGO_GATEWAY_ERRORS$name == name, ][1, ]
  } else if (!is.na(code) && code %in% TAGO_GATEWAY_ERRORS$code) {
    TAGO_GATEWAY_ERRORS[TAGO_GATEWAY_ERRORS$code == code, ][1, ]
  } else NULL
  msg <- if (is.null(row)) sprintf("공공데이터포털 오류가 발생했습니다(%s).", or_else(auth_msg, "알 수 없음"))
         else row$message
  code <- if (is.na(code) && !is.null(row)) row$code else code
  tago_error("gateway", code = code, name = name,
             message = sprintf("%s (코드 %s)", msg, or_else(code, "?")),
             retryable = !is.null(row) && isTRUE(row$retryable), http_status = http_status)
}

# items 가 배열·객체·빈 배열·빈 문자열 어느 모양이든 문자열 열의 data.frame 으로 바꾼다.
items_to_df <- function(items) {
  if (is.null(items) || is.character(items) || length(items) == 0L) return(data.frame())
  it <- items$item
  if (is.null(it) || length(it) == 0L) return(data.frame())
  if (is.data.frame(it)) {
    df <- it
  } else if (is.list(it) && !is.null(names(it))) {
    df <- as.data.frame(lapply(it, function(v) if (is.null(v)) NA else v), stringsAsFactors = FALSE)
  } else {
    df <- do.call(rbind, lapply(it, function(x) as.data.frame(x, stringsAsFactors = FALSE)))
  }
  df[] <- lapply(df, function(v) as.character(v))
  df
}

# 응답 본문 하나를 해석한다. 성공·빈 결과·서비스 오류·게이트웨이 오류·형식 오류를 구분한다.
tago_parse <- function(status, body) {
  status <- as.integer(status)
  txt <- trimws(or_else(body, ""))
  if (!nzchar(txt)) {
    return(tago_error("http", message = sprintf("열차정보 서버가 빈 응답을 보냈습니다(HTTP %s).", status),
                      retryable = is.na(status) || status >= 500L, http_status = status))
  }
  if (startsWith(txt, "<")) {
    reason <- xml_tag(txt, "returnReasonCode")
    if (!is.na(reason) || !is.na(xml_tag(txt, "errMsg"))) {
      return(gateway_error(reason, xml_tag(txt, "errMsg"), xml_tag(txt, "returnAuthMsg"), status))
    }
    rc <- xml_tag(txt, "resultCode")
    return(tago_error("parse", code = rc,
                      message = sprintf("XML 응답을 받았습니다(결과코드 %s, %s).", or_else(rc, "?"),
                                        or_else(xml_tag(txt, "resultMsg"), "메시지 없음")),
                      retryable = isTRUE(status >= 500L), http_status = status))
  }
  j <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = TRUE), error = function(e) NULL)
  if (is.null(j)) {
    return(tago_error("parse", message = sprintf("응답을 해석하지 못했습니다(HTTP %s).", status),
                      retryable = isTRUE(status >= 500L), http_status = status))
  }
  if (!is.null(j$OpenAPI_ServiceResponse)) {
    h <- j$OpenAPI_ServiceResponse$cmmMsgHeader
    return(gateway_error(or_else(h$returnReasonCode, NA_character_), or_else(h$errMsg, NA_character_),
                         or_else(h$returnAuthMsg, NA_character_), status))
  }
  hdr <- or_else(j$response$header, j$header)
  bdy <- or_else(j$response$body, j$body)
  if (is.null(hdr) || is.null(hdr$resultCode)) {
    return(tago_error("parse", message = "응답에 결과코드가 없습니다.", http_status = status,
                      retryable = isTRUE(status >= 500L)))
  }
  if (!identical(as.character(hdr$resultCode), "00")) {
    return(tago_error("service", code = as.character(hdr$resultCode),
                      message = sprintf("열차정보 API가 요청을 처리하지 못했습니다: %s (결과코드 %s)",
                                        or_else(hdr$resultMsg, "메시지 없음"), hdr$resultCode),
                      retryable = FALSE, http_status = status))
  }
  items <- items_to_df(bdy$items)
  total <- suppressWarnings(as.integer(or_else(bdy$totalCount, NA)))
  list(ok = TRUE, kind = "ok", code = "00", name = NA_character_, message = "",
       retryable = FALSE, http_status = status, items = items, total_count = total)
}

# 한 번의 API 호출(재시도 포함). fetch 와 sleep 을 바꿔 끼우면 네트워크 없이 시험할 수 있다.
tago_call <- function(operation, params, key = tago_key(), fetch = tago_http_get,
                      retries = 2L, backoff = c(1, 3), sleep = Sys.sleep) {
  url <- tago_build_url(operation, params, key)
  attempt <- 0L
  repeat {
    attempt <- attempt + 1L
    raw <- tryCatch(fetch(url), error = function(e) e)
    res <- if (inherits(raw, "error")) {
      tago_error("network", retryable = TRUE,
                 message = paste("열차정보 서버에 연결하지 못했습니다:",
                                 redact_secret(conditionMessage(raw), key)))
    } else {
      tago_parse(raw$status, raw$body)
    }
    res$message <- redact_secret(res$message, key)
    if (isTRUE(res$ok) || !isTRUE(res$retryable) || attempt > retries) {
      res$attempts <- attempt
      return(res)
    }
    sleep(backoff[min(attempt, length(backoff))])
  }
}

# 페이지를 모두 모은다. 실조회(2026-12-12)에서 numOfRows 를 무시하고 매 페이지에 전체를
# 돌려주는 동작을 확인했으므로, 새 행이 없거나 totalCount 에 닿으면 멈추고 중복을 버린다.
tago_call_all_pages <- function(operation, params, key = tago_key(), fetch = tago_http_get,
                                rows = 200L, max_pages = 10L, ...) {
  page <- 1L
  acc <- list()
  seen <- character()
  attempts <- 0L
  repeat {
    res <- tago_call(operation, c(params, list(numOfRows = rows, pageNo = page)), key, fetch, ...)
    attempts <- attempts + or_else(res$attempts, 1L)
    if (!isTRUE(res$ok)) {
      res$pages <- page
      res$attempts <- attempts
      return(res)
    }
    items <- res$items
    keys <- if (nrow(items)) do.call(paste, c(unname(as.list(items)), sep = "\r")) else character()
    fresh <- !duplicated(keys) & !keys %in% seen
    acc[[length(acc) + 1L]] <- items[fresh, , drop = FALSE]
    seen <- c(seen, keys[fresh])
    total <- res$total_count
    done <- !any(fresh) || nrow(items) < rows || page >= max_pages ||
      (!is.na(total) && length(seen) >= total)
    if (done) break
    page <- page + 1L
  }
  items <- if (length(acc)) do.call(rbind, acc) else data.frame()
  list(ok = TRUE, kind = "ok", items = items, total_count = res$total_count,
       pages = page, attempts = attempts, http_status = res$http_status, message = "")
}

# ---------------------------------------------------------------- 코드 목록과 역

tago_city_codes <- function(key = tago_key(), fetch = tago_http_get, ...) {
  tago_call_all_pages("GetCtyCodeList", list(), key, fetch, ...)
}

tago_vehicle_kinds <- function(key = tago_key(), fetch = tago_http_get, ...) {
  tago_call_all_pages("GetVhcleKndList", list(), key, fetch, ...)
}

tago_city_stations <- function(city_code, key = tago_key(), fetch = tago_http_get, ...) {
  tago_call_all_pages("GetCtyAcctoTrainSttnList", list(cityCode = city_code), key, fetch, ...)
}

read_station_config <- function(path) {
  cfg <- utils::read.csv(path, colClasses = "character", fileEncoding = "UTF-8", check.names = FALSE)
  need <- c("key", "name", "city_code", "station_id", "verified_on", "verified_by")
  stopifnot(all(need %in% names(cfg)), !anyDuplicated(cfg$key), !anyDuplicated(cfg$station_id),
            all(grepl("^NAT[0-9]{6}$", cfg$station_id)))
  cfg
}

# 설정 파일의 역 ID가 TAGO 역 목록과 같은지 다시 확인한다(키 필요).
tago_verify_stations <- function(cfg, key = tago_key(), fetch = tago_http_get, ...) {
  out <- lapply(unique(cfg$city_code), function(cc) {
    res <- tago_city_stations(cc, key, fetch, ...)
    rows <- cfg[cfg$city_code == cc, , drop = FALSE]
    found <- if (isTRUE(res$ok) && nrow(res$items)) {
      vapply(rows$name, function(n) {
        hit <- res$items$nodeid[res$items$nodename == n]
        if (length(hit) == 1L) hit else NA_character_
      }, character(1))
    } else rep(NA_character_, nrow(rows))
    data.frame(key = rows$key, name = rows$name, city_code = cc, expected = rows$station_id,
               found = unname(found), ok = !is.na(found) & found == rows$station_id,
               api_status = if (isTRUE(res$ok)) "ok" else res$kind,
               message = if (isTRUE(res$ok)) "" else res$message, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# ---------------------------------------------------------------- 열차 표 정리

empty_trains <- function() {
  data.frame(id = character(), service_date = as.Date(character()),
             dep = as.POSIXct(character(), tz = TAGO_TZ), arr = as.POSIXct(character(), tz = TAGO_TZ),
             train_no = character(), train_grade = character(),
             dep_station_id = character(), dep_station_name = character(),
             arr_station_id = character(), arr_station_name = character(),
             fare_adult = integer(), fetched_at = as.POSIXct(character(), tz = TAGO_TZ),
             source = character(), stringsAsFactors = FALSE)
}

parse_tago_time <- function(x) {
  ok <- !is.na(x) & grepl("^[0-9]{14}$", x)
  out <- rep(as.POSIXct(NA, tz = TAGO_TZ), length(x))
  if (any(ok)) out[ok] <- as.POSIXct(strptime(x[ok], "%Y%m%d%H%M%S", tz = TAGO_TZ))
  out
}

# API 항목 → 합의한 열차 표. 형식이 틀린 행은 버리고 사유별 건수를 남긴다.
tago_normalize_trains <- function(items, service_date, dep_id, arr_id, fetched_at,
                                  source = "live", cutoff_hour = TAGO_SERVICE_DAY_CUTOFF_HOUR) {
  service_date <- as_service_date(service_date)
  stopifnot(source %in% TRAIN_SOURCES)
  issues <- c(missing_fields = 0L, bad_time = 0L, arr_not_after_dep = 0L,
              outside_service_day = 0L, duplicate = 0L, fare_zero_as_na = 0L)
  if (is.null(items) || !nrow(items)) return(list(trains = empty_trains(), issues = issues))
  need <- c("trainno", "traingradename", "depplandtime", "arrplandtime", "depplacename", "arrplacename")
  for (n in setdiff(c(need, "adultcharge"), names(items))) items[[n]] <- NA_character_
  dep <- parse_tago_time(items$depplandtime)
  arr <- parse_tago_time(items$arrplandtime)
  blank <- function(v) is.na(v) | !nzchar(trimws(v))
  miss <- blank(items$trainno) | blank(items$depplacename) | blank(items$arrplacename)
  bad_time <- !miss & (is.na(dep) | is.na(arr))
  not_after <- !miss & !bad_time & arr <= dep
  # 운행일 D 응답의 출발은 D 00:00 이상 D+1 04:00 미만이어야 한다(관측: D 04시대 ~ D+1 00시대).
  day_start <- as.POSIXct(paste(service_date, "00:00:00"), tz = TAGO_TZ)
  day_end <- as.POSIXct(paste(service_date + 1, sprintf("%02d:00:00", cutoff_hour)), tz = TAGO_TZ)
  outside <- !miss & !bad_time & !not_after & (dep < day_start | dep >= day_end)
  keep <- !(miss | bad_time | not_after | outside)
  issues[c("missing_fields", "bad_time", "arr_not_after_dep", "outside_service_day")] <-
    c(sum(miss), sum(bad_time), sum(not_after), sum(outside))
  items <- items[keep, , drop = FALSE]
  dep <- dep[keep]
  arr <- arr[keep]
  fare <- suppressWarnings(as.integer(items$adultcharge))
  # 2026-12-12 실조회: ITX-마음 01144(부산 18:47)의 adultcharge 가 "0" 이었다.
  # 0 이하 운임은 실제 운임이 아니므로 '미제공(NA)'으로 바꾸고 건수만 남긴다(열차는 유지).
  fare_zero <- !is.na(fare) & fare <= 0L
  fare[fare_zero] <- NA_integer_
  issues[["fare_zero_as_na"]] <- sum(fare_zero)
  trains <- data.frame(
    id = paste(format(service_date, "%Y%m%d"), trimws(items$trainno), dep_id, sep = "_"),
    service_date = rep(service_date, nrow(items)),
    dep = dep, arr = arr,
    train_no = trimws(items$trainno), train_grade = trimws(items$traingradename),
    dep_station_id = rep(dep_id, nrow(items)), dep_station_name = trimws(items$depplacename),
    arr_station_id = rep(arr_id, nrow(items)), arr_station_name = trimws(items$arrplacename),
    fare_adult = fare,
    fetched_at = rep(as.POSIXct(fetched_at, tz = TAGO_TZ), nrow(items)),
    source = rep(source, nrow(items)), stringsAsFactors = FALSE
  )
  dup <- duplicated(trains$id) | duplicated(paste(trains$train_no, format(trains$dep)))
  issues[["duplicate"]] <- sum(dup)
  trains <- trains[!dup, , drop = FALSE]
  trains <- trains[order(trains$dep, trains$train_no), TRAIN_COLUMNS, drop = FALSE]
  rownames(trains) <- NULL
  list(trains = trains, issues = issues)
}

# ---------------------------------------------------------------- 캐시

train_cache_file <- function(cache_dir, dep_id, arr_id, service_date) {
  file.path(cache_dir, sprintf("trains_%s_%s_%s.rds", dep_id, arr_id, format(service_date, "%Y%m%d")))
}

read_train_cache <- function(path) {
  if (is.null(path) || !file.exists(path)) return(NULL)
  obj <- tryCatch(readRDS(path), error = function(e) NULL)
  if (is.null(obj) || !is.data.frame(obj$trains) || !identical(names(obj$trains), TRAIN_COLUMNS)) return(NULL)
  obj
}

write_train_cache <- function(path, trains, fetched_at, total_count) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  saveRDS(list(version = 1L, fetched_at = fetched_at, total_count = total_count, trains = trains), tmp)
  file.rename(tmp, path)
}

# ---------------------------------------------------------------- 입력 확인

as_service_date <- function(date) {
  # R 4.6 의 seq.Date 는 정수형 Date 를 돌려줄 수 있어 실수형으로 통일한다(identical() 비교 안정).
  if (inherits(date, "Date")) {
    if (length(date) != 1L || is.na(date)) stop("날짜는 하나의 유효한 Date 여야 합니다.", call. = FALSE)
    return(structure(as.double(unclass(date)), class = "Date"))
  }
  if (is.character(date) && length(date) == 1L && !is.na(date)) {
    fmt <- if (grepl("^[0-9]{8}$", date)) "%Y%m%d"
           else if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date)) "%Y-%m-%d" else NA_character_
    d <- if (is.na(fmt)) as.Date(NA) else tryCatch(as.Date(date, format = fmt), error = function(e) as.Date(NA))
    if (!is.na(d) && identical(format(d, fmt), date)) return(d)
  }
  stop("날짜는 Date 또는 'YYYYMMDD'·'YYYY-MM-DD' 형식이어야 합니다.", call. = FALSE)
}

check_station_id <- function(id) {
  if (!(is.character(id) && length(id) == 1L && grepl("^NAT[0-9]{6}$", id))) {
    stop("역 ID 형식이 올바르지 않습니다(예: NAT013841).", call. = FALSE)
  }
  id
}

# ---------------------------------------------------------------- 운행일 하루 조회

# 한 구간·한 운행일의 열차를 가져온다. 캐시가 유효하면 API를 부르지 않고,
# API가 실패하면 마지막 저장본을 조회 시각과 함께 돌려준다(stale_cache).
# status: live / cache / stale_cache / empty / no_key / error
tago_fetch_trains <- function(dep_id, arr_id, service_date, key = tago_key(), fetch = tago_http_get,
                              cache_dir = NULL, ttl_hours = 6, now = Sys.time(),
                              source = "live", ...) {
  check_station_id(dep_id)
  check_station_id(arr_id)
  if (identical(dep_id, arr_id)) stop("출발역과 도착역이 같습니다.", call. = FALSE)
  service_date <- as_service_date(service_date)
  stopifnot(source %in% c("live", "test"))
  now <- as.POSIXct(now, tz = TAGO_TZ)
  path <- if (is.null(cache_dir)) NULL else train_cache_file(cache_dir, dep_id, arr_id, service_date)
  cached <- if (identical(source, "live")) read_train_cache(path) else NULL
  result <- function(status, trains, message, fetched_at, diagnostics = list(), error = NULL) {
    list(status = status, trains = trains, message = redact_secret(message, key),
         fetched_at = fetched_at, service_date = service_date, error = error,
         diagnostics = diagnostics)
  }
  from_cache <- function(status, note) {
    tr <- cached$trains
    tr$source <- rep("cache", nrow(tr))
    msg <- sprintf("%s 저장된 열차 정보(조회 시각 %s)를 표시합니다.", note,
                   format(cached$fetched_at, "%Y-%m-%d %H:%M", tz = TAGO_TZ))
    result(status, tr, msg, cached$fetched_at)
  }
  if (!is.null(cached)) {
    age <- as.numeric(difftime(now, cached$fetched_at, units = "hours"))
    if (is.finite(age) && age >= 0 && age < ttl_hours) return(from_cache("cache", "유효기간 안의"))
  }
  if (!nzchar(key)) {
    if (!is.null(cached)) return(from_cache("stale_cache", "인증키가 없어"))
    return(result("no_key", empty_trains(),
                  "열차정보 API 인증키(TAGO_API_KEY)가 설정되지 않아 열차를 조회하지 못했습니다.", NA))
  }
  res <- tago_call_all_pages("GetStrtpntAlocFndTrainInfo",
                             list(depPlaceId = dep_id, arrPlaceId = arr_id,
                                  depPlandTime = format(service_date, "%Y%m%d")),
                             key, fetch, ...)
  diag <- list(attempts = res$attempts, pages = res$pages, http_status = res$http_status,
               total_count = res$total_count)
  if (!isTRUE(res$ok)) {
    err <- list(kind = res$kind, code = res$code, name = res$name)
    if (!is.null(cached)) {
      out <- from_cache("stale_cache", paste0("열차 정보를 새로 받지 못해(", res$message, ")"))
      out$error <- err
      out$diagnostics <- diag
      return(out)
    }
    return(result("error", empty_trains(), res$message, NA, diag, err))
  }
  fetched_at <- now
  norm <- tago_normalize_trains(res$items, service_date, dep_id, arr_id, fetched_at, source)
  diag$issues <- norm$issues
  if (!is.null(path) && identical(source, "live")) {
    write_train_cache(path, norm$trains, fetched_at, res$total_count)
  }
  if (!nrow(norm$trains)) {
    return(result("empty", norm$trains,
                  sprintf("%s 운행일에 해당 구간 열차 정보가 없습니다. 조회 가능 기간을 벗어났거나 운행하지 않는 날일 수 있습니다.",
                          format(service_date)), fetched_at, diag))
  }
  result(if (identical(source, "test")) "test" else "live", norm$trains, "", fetched_at, diag)
}

# ---------------------------------------------------------------- 시각 구간 조회(자정 처리)

# from 이상 to 미만에 출발하는 열차. 필요한 운행일(전날 포함)을 모두 조회해 합친다.
# 예: 달력 날짜 D의 하루치 = from D 00:00, to D+1 04:00 → D-1, D 운행일 조회.
tago_fetch_trains_between <- function(dep_id, arr_id, from, to, cutoff_hour = TAGO_SERVICE_DAY_CUTOFF_HOUR,
                                      ...) {
  from <- as.POSIXct(from, tz = TAGO_TZ)
  to <- as.POSIXct(to, tz = TAGO_TZ)
  stopifnot(length(from) == 1L, length(to) == 1L, is.finite(from), is.finite(to), to > from)
  day_of <- function(t) as.Date(format(t - cutoff_hour * 3600, "%Y-%m-%d", tz = TAGO_TZ))
  days <- structure(as.double(unclass(seq(day_of(from), day_of(to - 1), by = "day"))), class = "Date")
  parts <- lapply(days, function(d) tago_fetch_trains(dep_id, arr_id, d, ...))
  trains <- do.call(rbind, c(list(empty_trains()), lapply(parts, `[[`, "trains")))
  trains <- trains[trains$dep >= from & trains$dep < to, , drop = FALSE]
  # 두 운행일 응답에 같은 열차가 모두 있으면 앞 운행일 것을 남긴다(id 는 운행일이 달라 다를 수 있음).
  trains <- trains[order(trains$service_date, trains$dep), , drop = FALSE]
  same_train <- paste(trains$train_no, format(trains$dep, "%Y%m%d%H%M%S"), trains$dep_station_id)
  trains <- trains[!duplicated(trains$id) & !duplicated(same_train), , drop = FALSE]
  trains <- trains[order(trains$dep, trains$train_no), TRAIN_COLUMNS, drop = FALSE]
  rownames(trains) <- NULL
  day_status <- data.frame(
    service_date = days,
    status = vapply(parts, `[[`, character(1), "status"),
    n = vapply(parts, function(p) nrow(p$trains), integer(1)),
    fetched_at = as.POSIXct(vapply(parts, function(p) as.numeric(or_else(p$fetched_at, NA)), numeric(1)),
                            origin = "1970-01-01", tz = TAGO_TZ),
    message = vapply(parts, `[[`, character(1), "message"), stringsAsFactors = FALSE
  )
  bad <- day_status$status %in% c("error", "no_key")
  overall <- if (all(bad)) "error" else if (any(bad)) "partial"
             else if (any(day_status$status == "stale_cache")) "stale_cache" else "ok"
  list(status = overall, trains = trains, days = day_status, from = from, to = to)
}

# 달력 날짜 하루치(다음 날 새벽 열차 포함)
tago_fetch_trains_for_date <- function(dep_id, arr_id, date, cutoff_hour = TAGO_SERVICE_DAY_CUTOFF_HOUR, ...) {
  d <- as_service_date(date)
  from <- as.POSIXct(paste(d, "00:00:00"), tz = TAGO_TZ)
  to <- as.POSIXct(paste(d + 1, sprintf("%02d:00:00", cutoff_hour)), tz = TAGO_TZ)
  tago_fetch_trains_between(dep_id, arr_id, from, to, cutoff_hour = cutoff_hour, ...)
}

# ---------------------------------------------------------------- 출처 확인

# 서비스 화면·보고서에 시험 열차가 섞이지 않게 한다(02 plan_commute()의 mode 와 같은 규칙).
assert_train_source <- function(trains, mode = c("service", "test")) {
  mode <- match.arg(mode)
  stopifnot(is.data.frame(trains), "source" %in% names(trains))
  allowed <- if (mode == "test") "test" else c("live", "cache")
  bad <- setdiff(unique(trains$source), allowed)
  if (length(bad)) stop(sprintf("열차 자료 출처(%s)가 %s 모드와 맞지 않습니다.",
                                paste(bad, collapse = ", "), mode), call. = FALSE)
  invisible(TRUE)
}
