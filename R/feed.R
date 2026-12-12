# PNU M:LINK · 캠퍼스 소식 (Claude 4c1461)
# 부산대 공식 자료 세 곳을 키 없이 가져와 짧게 보여 준다. 제목·날짜·링크만 쓰고 본문은 가져오지 않는다.
#   학사일정  https://www.pusan.ac.kr/kor/CMS/Haksailjung/view.do?mCode=MN076
#   공지사항  https://www.pusan.ac.kr/kor/CMS/Board/Board.do?mCode=MN095
#   공식 유튜브 RSS  https://www.youtube.com/feeds/videos.xml?channel_id=UC2C8QLSMp3QMFS96xQc7WRA
# 서버에서 3시간 캐시한다(학교 서버 부담 최소화). 실패하면 마지막 저장본, 그것도 없으면 그 칸을 숨긴다.
# 필요한 패키지: curl, htmltools

FEED_TZ <- "Asia/Seoul"
FEED_SOURCES <- list(
  academic = list(url = "https://www.pusan.ac.kr/kor/CMS/Haksailjung/view.do?mCode=MN076",
                  label = "부산대 학사일정"),
  notice = list(url = "https://www.pusan.ac.kr/kor/CMS/Board/Board.do?mCode=MN095",
                label = "부산대 공지사항"),
  youtube = list(url = "https://www.youtube.com/feeds/videos.xml?channel_id=UC2C8QLSMp3QMFS96xQc7WRA",
                 label = "부산대 공식 유튜브")
)
FEED_LINK_HOSTS <- c("www.pusan.ac.kr", "pusan.ac.kr", "www.youtube.com", "youtube.com")
FEED_IMAGE_HOSTS <- c("i.ytimg.com", "i1.ytimg.com", "i2.ytimg.com", "i3.ytimg.com", "i4.ytimg.com")

feed_http_get <- function(url, timeout = 6) {
  h <- curl::new_handle(timeout = timeout, connecttimeout = 4, followlocation = TRUE, maxredirs = 3L,
                        useragent = "PNU-MLINK/0.2 (student commute planner; cached 3h)")
  res <- curl::curl_fetch_memory(url, handle = h)
  body <- rawToChar(res$content)
  Encoding(body) <- "UTF-8"
  list(status = as.integer(res$status_code), body = body)
}

# ------------------------------------------------------------------ 문자열 정리

html_unescape <- function(x) {
  x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&#39;|&#x27;|&apos;", "'", x)
  num <- gregexpr("&#([0-9]+);", x)
  regmatches(x, num) <- lapply(regmatches(x, num), function(m) {
    vapply(m, function(e) intToUtf8(as.integer(sub("&#([0-9]+);", "\\1", e))), character(1))
  })
  gsub("&amp;", "&", x, fixed = TRUE)
}
squish <- function(x) trimws(gsub("[[:space:]]+", " ", x))
plain_text <- function(x) squish(html_unescape(gsub("<[^>]+>", " ", x)))

safe_url <- function(url, hosts = FEED_LINK_HOSTS) {
  ok <- grepl("^https://", url) & !is.na(url)
  host <- sub("^https://([^/:?#]+).*$", "\\1", url)
  ok & tolower(host) %in% hosts
}

# ------------------------------------------------------------------ 해석

# 학사일정: <th class="term">2026.12.22 - 2026.12.22</th><td class="text">제목</td>
parse_academic <- function(html, today, n = 3) {
  pat <- '<th class="term"[^>]*>\\s*([0-9]{4}\\.[0-9]{2}\\.[0-9]{2})\\s*-\\s*([0-9]{4}\\.[0-9]{2}\\.[0-9]{2})\\s*</th>\\s*<td class="text">(.*?)</td>'
  m <- regmatches(html, gregexpr(pat, html, perl = TRUE))[[1]]
  empty <- data.frame(start = as.Date(character()), end = as.Date(character()), title = character(),
                      dday = integer(), status = character(), stringsAsFactors = FALSE)
  if (!length(m)) return(empty)
  parts <- regmatches(m, regexec(pat, m, perl = TRUE))
  df <- data.frame(
    start = as.Date(vapply(parts, `[`, "", 2), "%Y.%m.%d"),
    end = as.Date(vapply(parts, `[`, "", 3), "%Y.%m.%d"),
    title = plain_text(vapply(parts, `[`, "", 4)),
    stringsAsFactors = FALSE)
  df <- df[!is.na(df$start) & !is.na(df$end) & nzchar(df$title) & df$end >= today, , drop = FALSE]
  df <- df[!duplicated(paste(df$start, df$title)), , drop = FALSE]
  df <- df[order(df$start, df$end), , drop = FALSE]
  df$dday <- as.integer(df$start - today)
  df$status <- ifelse(df$start <= today, "진행 중", ifelse(df$dday == 0L, "오늘", paste0("D-", df$dday)))
  rownames(df) <- NULL
  head(df, n)
}

# 공지사항 목록: 행마다 td.subject 의 링크와 strong 제목, td.date 날짜
parse_notices <- function(html, n = 3, base = "https://www.pusan.ac.kr/kor/CMS/Board/Board.do") {
  rows <- regmatches(html, gregexpr("(?s)<tr[^>]*>.*?</tr>", html, perl = TRUE))[[1]]
  rows <- rows[grepl('class="subject"', rows, fixed = TRUE)]
  empty <- data.frame(title = character(), date = as.Date(character()), link = character(),
                      pinned = logical(), stringsAsFactors = FALSE)
  if (!length(rows)) return(empty)
  pick <- function(r, pat) {
    m <- regmatches(r, regexec(pat, r, perl = TRUE))[[1]]
    if (length(m) >= 2) m[[2]] else NA_character_
  }
  href <- vapply(rows, pick, "", pat = "(?s)<td class=\"subject\">.*?<a href=['\"]([^'\"]+)['\"]")
  title <- vapply(rows, pick, "", pat = "(?s)<td class=\"subject\">.*?<a [^>]*>(.*?)</a>")
  date <- vapply(rows, pick, "", pat = "<td class=\"date\">\\s*([0-9]{4}-[0-9]{2}-[0-9]{2})\\s*</td>")
  link <- ifelse(startsWith(html_unescape(href), "?"), paste0(base, html_unescape(href)), html_unescape(href))
  df <- data.frame(title = plain_text(title), date = as.Date(date), link = unname(link),
                   pinned = grepl("isnotice", substr(rows, 1, regexpr(">", rows, fixed = TRUE)), fixed = TRUE),
                   stringsAsFactors = FALSE)
  df <- df[nzchar(df$title) & !is.na(df$date) & safe_url(df$link), , drop = FALSE]
  df <- df[!duplicated(df$link), , drop = FALSE]
  df <- df[order(df$date, decreasing = TRUE), , drop = FALSE]
  rownames(df) <- NULL
  head(df, n)
}

# 유튜브 채널 Atom 피드: entry 마다 제목·링크·게시 시각·썸네일
parse_youtube <- function(xml, n = 3) {
  entries <- regmatches(xml, gregexpr("(?s)<entry>.*?</entry>", xml, perl = TRUE))[[1]]
  empty <- data.frame(title = character(), published = as.POSIXct(character(), tz = FEED_TZ),
                      link = character(), thumb = character(), stringsAsFactors = FALSE)
  if (!length(entries)) return(empty)
  pick <- function(e, pat) {
    m <- regmatches(e, regexec(pat, e, perl = TRUE))[[1]]
    if (length(m) >= 2) m[[2]] else NA_character_
  }
  pub <- vapply(entries, pick, "", pat = "<published>([^<]+)</published>")
  df <- data.frame(
    title = plain_text(vapply(entries, pick, "", pat = "<title>(.*?)</title>")),
    published = as.POSIXct(sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", pub), format = "%Y-%m-%dT%H:%M:%S%z", tz = FEED_TZ),
    link = html_unescape(vapply(entries, pick, "", pat = "<link rel=\"alternate\" href=\"([^\"]+)\"")),
    thumb = html_unescape(vapply(entries, pick, "", pat = "<media:thumbnail url=\"([^\"]+)\"")),
    stringsAsFactors = FALSE)
  df$thumb[!safe_url(df$thumb, FEED_IMAGE_HOSTS)] <- NA_character_
  df <- df[nzchar(df$title) & safe_url(df$link), , drop = FALSE]
  rownames(df) <- NULL
  head(df, n)
}

# ------------------------------------------------------------------ 가져오기와 캐시

feed_fetch <- function(kind, fetch = feed_http_get, cache_dir = file.path(tempdir(), "mlink-feed"),
                       ttl_hours = 3, now = Sys.time(), n = 3) {
  stopifnot(kind %in% names(FEED_SOURCES))
  now <- as.POSIXct(now, tz = FEED_TZ)
  today <- as.Date(format(now, "%Y-%m-%d", tz = FEED_TZ))
  path <- file.path(cache_dir, paste0("feed_", kind, ".rds"))
  cached <- if (file.exists(path)) tryCatch(readRDS(path), error = function(e) NULL) else NULL
  fresh <- !is.null(cached) && as.numeric(difftime(now, cached$fetched_at, units = "hours")) < ttl_hours
  parse <- switch(kind,
    academic = function(b) parse_academic(b, today, n),
    notice = function(b) parse_notices(b, n),
    youtube = function(b) parse_youtube(b, n))
  if (fresh) {
    items <- if (kind == "academic") parse_academic_cached(cached$items, today, n) else cached$items
    return(list(kind = kind, status = "cache", items = items, fetched_at = cached$fetched_at))
  }
  res <- tryCatch(fetch(FEED_SOURCES[[kind]]$url), error = function(e) list(status = NA_integer_, body = ""))
  items <- if (isTRUE(res$status == 200L)) tryCatch(parse(res$body), error = function(e) NULL) else NULL
  if (!is.null(items) && nrow(items)) {
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    keep <- if (kind == "academic") parse_academic(res$body, today, 30) else items
    saveRDS(list(fetched_at = now, items = keep), path)
    return(list(kind = kind, status = "live", items = items, fetched_at = now))
  }
  if (!is.null(cached)) {
    items <- if (kind == "academic") parse_academic_cached(cached$items, today, n) else cached$items
    return(list(kind = kind, status = "stale", items = items, fetched_at = cached$fetched_at))
  }
  list(kind = kind, status = "error", items = NULL, fetched_at = NA)
}

# 학사일정 저장본은 넉넉히(30개) 보관하고, 꺼낼 때 오늘 기준으로 다시 거른다(D-day 갱신).
parse_academic_cached <- function(items, today, n) {
  if (is.null(items) || !nrow(items)) return(items)
  items <- items[items$end >= today, , drop = FALSE]
  items$dday <- as.integer(items$start - today)
  items$status <- ifelse(items$start <= today, "진행 중", ifelse(items$dday == 0L, "오늘", paste0("D-", items$dday)))
  head(items, n)
}

feed_fetch_all <- function(...) {
  lapply(stats::setNames(names(FEED_SOURCES), names(FEED_SOURCES)), function(k) feed_fetch(k, ...))
}

# ------------------------------------------------------------------ 화면

feed_ui <- function(feed) {
  tags <- htmltools::tags
  stamp <- function(f) {
    if (is.null(f$fetched_at) || all(is.na(f$fetched_at))) return(NULL)
    tags$span(class = "feed-stamp", paste0(if (identical(f$status, "stale")) "지난 저장본 · " else "",
                                          format(f$fetched_at, "%m-%d %H:%M", tz = FEED_TZ), " 확인"))
  }
  head_row <- function(f, title) {
    tags$div(class = "feed-head", tags$h3(title),
             tags$a(href = FEED_SOURCES[[f$kind]]$url, target = "_blank", rel = "noopener", "전체 보기 ↗"))
  }
  blocks <- list()
  a <- feed$academic
  if (!is.null(a$items) && nrow(a$items)) {
    blocks$academic <- tags$div(class = "feed-block", head_row(a, "다가오는 학사일정"),
      tags$ul(class = "feed-list", lapply(seq_len(nrow(a$items)), function(i) {
        r <- a$items[i, ]
        tags$li(tags$span(class = paste("dday", if (r$status == "진행 중") "ongoing" else ""), r$status),
                tags$span(class = "feed-title", r$title),
                tags$span(class = "feed-date", if (r$start == r$end) format(r$start, "%m.%d")
                          else paste(format(r$start, "%m.%d"), "–", format(r$end, "%m.%d"))))
      })), stamp(a))
  }
  nt <- feed$notice
  if (!is.null(nt$items) && nrow(nt$items)) {
    blocks$notice <- tags$div(class = "feed-block", head_row(nt, "부산대 공지사항"),
      tags$ul(class = "feed-list", lapply(seq_len(nrow(nt$items)), function(i) {
        r <- nt$items[i, ]
        tags$li(tags$a(class = "feed-title", href = r$link, target = "_blank", rel = "noopener", r$title),
                tags$span(class = "feed-date", format(r$date, "%m.%d")))
      })), stamp(nt))
  }
  yt <- feed$youtube
  if (!is.null(yt$items) && nrow(yt$items)) {
    blocks$youtube <- tags$div(class = "feed-block", head_row(yt, "부산대 공식 유튜브"),
      tags$div(class = "feed-videos", lapply(seq_len(nrow(yt$items)), function(i) {
        r <- yt$items[i, ]
        tags$a(class = "feed-video", href = r$link, target = "_blank", rel = "noopener",
               if (!is.na(r$thumb)) tags$img(src = r$thumb, alt = "", loading = "lazy"),
               tags$span(class = "feed-title", r$title),
               tags$span(class = "feed-date", format(r$published, "%m.%d", tz = FEED_TZ)))
      })), stamp(yt))
  }
  if (!length(blocks)) return(NULL)
  tags$section(class = "campus-feed", `aria-label` = "캠퍼스 소식",
               tags$h2("캠퍼스 소식"), blocks,
               tags$p(class = "feed-note", "부산대 공식 누리집과 공식 유튜브의 제목만 표시합니다. 영상은 자동 재생하지 않습니다."))
}
