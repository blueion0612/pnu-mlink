# 시간과 열차는 R이 확정한다. Gemini는 사실을 보존한 문장 후보에서 맥락에 맞는 표현을 고른다.
gemini_http <- function(endpoint, payload = NULL) {
  token <- trimws(Sys.getenv("GEMINI_API_KEY"))
  if (!nzchar(token)) return(list(status = "KEY_MISSING"))
  if (!grepl("^models(\\?pageSize=100|/gemini-[A-Za-z0-9.-]+:generateContent)$", endpoint))
    return(list(status = "MODEL_ERROR"))
  tryCatch({
    h <- curl::new_handle(timeout = 22L, connecttimeout = 6L, followlocation = FALSE)
    curl::handle_setheaders(h, "x-goog-api-key" = token, "Content-Type" = "application/json")
    if (!is.null(payload)) {
      body <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null")
      curl::handle_setopt(h, postfields = charToRaw(enc2utf8(body)))
    }
    response <- curl::curl_fetch_memory(paste0("https://generativelanguage.googleapis.com/v1beta/", endpoint), h)
    body <- tryCatch(jsonlite::fromJSON(rawToChar(response$content), simplifyVector = FALSE),
                     error = function(e) NULL)
    if (response$status_code != 200L) {
      reasons <- unlist(lapply(body$error$details, function(x) x$reason))
      code <- if ("API_KEY_INVALID" %in% reasons) "API_KEY_INVALID" else paste0("HTTP_", response$status_code)
      return(list(status = code))
    }
    list(status = "OK", body = body)
  }, error = function(e) list(status = "NETWORK_ERROR"))
}

primary_choices <- function(f) {
  stopifnot(f$mode == "service", f$direction %in% c("등교","하교"),
            f$station %in% c("부산역","구포역"), is.finite(f$spare), f$spare >= 0)
  if (f$direction=="하교") return(list(
    bus=c(sprintf("캠퍼스에서 %s 버스를 타세요.",f$bus),sprintf("학교에서 %s에 출발하는 버스를 이용하세요.",f$bus)),
    basis=c(sprintf("환승 계산은 밀양역발 %s 기준입니다.",f$station_arr),
            sprintf("밀양역발 기준 시각은 %s입니다.",f$station_arr)),
    change=c(sprintf("추가 여유는 %g분입니다.",f$spare),sprintf("설정한 시간 외에 %g분이 남습니다.",f$spare)),
    rail=c(sprintf("%s %s %s 열차를 타면 %s에 %s에 도착할 예정입니다.",f$dep,f$grade,f$no,f$arr,f$station),
           sprintf("밀양역에서 %s에 %s %s 열차를 타세요. %s 도착 예정은 %s입니다.",f$dep,f$grade,f$no,f$station,f$arr))))
  list(
    train = c(sprintf("%s에서 %s에 출발하는 %s %s 열차를 타세요.", f$station, f$dep, f$grade, f$no),
              sprintf("%s 출발 열차는 %s %s이며 출발 시각은 %s입니다.", f$station, f$grade, f$no, f$dep)),
    change = c(sprintf("밀양역에 %s에 도착해 %s에 학교행 버스로 갈아탑니다.", f$station_arr, f$bus),
               sprintf("밀양역 도착은 %s, 학교행 버스 출발은 %s입니다.", f$station_arr, f$bus)),
    margin = if (f$spare == 0) c("설정한 환승시간을 빼면 추가 여유가 없습니다.", "추가 여유가 없어 도착 후 바로 정류장으로 이동하세요.") else
      c(sprintf("설정한 환승시간 외에 %g분이 더 남습니다.", f$spare), sprintf("환승에 추가로 쓸 수 있는 시간은 %g분입니다.", f$spare)),
    arrival = c(sprintf("캠퍼스 정류장 도착 예정 시각은 %s입니다.", f$arr),
                sprintf("%s에 캠퍼스 정류장에 도착할 예정입니다.", f$arr))
  )
}

integrated_choices <- function(f) {
  stopifnot(f$mode=="service",f$direction %in% c("등교","하교"))
  x <- f$first
  describe <- function(z) {
    if(z$kind=="shuttle") sprintf("학교 셔틀버스는 %s에서 %s에 출발해 %s에 %s 도착 예정입니다.",z$from,z$dep,z$to,z$arr)
    else sprintf("%s에서 %s에 출발해 %s에 %s 도착 예정입니다. 이용 열차는 %s입니다.",z$from,z$dep,z$to,z$arr,z$train)
  }
  reason <- sprintf("%s %s 기준으로",f$target,f$basis)
  first <- describe(x)
  opt <- list(route=c(paste(reason,first),paste0("희망 ",f$basis," 시각은 ",f$target,"입니다. ",first)))
  timing <- if(f$basis=="도착")
    c("마감 안에 도착하는 일정 중 가장 늦게 출발합니다.","희망 도착 시각을 지키면서 가장 늦게 떠날 수 있습니다.") else
    c("희망 시각부터 출발할 수 있는 일정 중 가장 먼저 도착합니다.","출발 조건에 맞는 일정 중 도착이 가장 빠릅니다.")
  opt$ranking <- if(f$reason=="확인된 총액 최저")
    c(paste0("확인된 총액 중 가장 낮은 금액은 ",x$fare,"입니다."),paste0("총액은 ",x$fare,"으로 확인된 일정 중 가장 저렴합니다.")) else
    if(f$reason=="총액 확인") paste0("총액이 확인된 일정은 이 편으로, ",x$fare,"입니다.") else
    if(f$priority=="저렴한 교통편 우선") paste("총액이 확인된 일정이 없습니다.",timing) else
    if(f$reason=="셔틀버스 우선") c("희망 시각에 맞는 셔틀버스를 우선했습니다.","시간 조건을 충족하는 학교 셔틀을 먼저 추천합니다.") else timing
  if(x$kind=="shuttle") {
    opt$detail <- c(sprintf("환승 없이 약 %s분 걸리며 편도 %s입니다.",x$duration,x$fare),
                    sprintf("약 %s분 걸리는 직행편으로 요금은 %s입니다.",x$duration,x$fare))
  } else {
    ref <- if(f$direction=="등교") paste0("밀양역 ",x$station_ref," 도착 후 ",x$bus," 버스") else
      paste0("밀양역발 ",x$station_ref," 기준으로 ",x$train_dep," 열차")
    opt$detail <- c(sprintf("%s로 환승합니다. 환승 간격은 %g분이고 추가 여유는 %g분입니다.",ref,x$interval,x$spare),
                    sprintf("%s를 이용합니다. 환승 간격 %g분 중 설정 외 여유는 %g분입니다.",ref,x$interval,x$spare))
  }
  if(!is.null(f$following)) {
    second <- describe(f$following)
    opt$alternative <- c(paste("다음 순위도 확인하세요.",second),paste("다음 통학 일정입니다.",second))
  }
  same <- !is.null(f$following) && identical(x$kind,f$following$kind)
  if(same && x$kind=="shuttle") {
    opt$tradeoff <- c("두 일정 모두 학교 셔틀로 갈아탈 필요가 없습니다.",
                      "추천한 두 편 모두 캠퍼스 사이를 직행합니다.")
  } else if(same && f$shuttle) {
    opt$tradeoff <- c("셔틀도 운행하지만 상위 두 일정은 모두 밀양역에서 환승합니다.",
                      "직행 셔틀보다 두 환승편이 선택한 기준에 더 잘 맞습니다.")
  } else if(f$shuttle && f$rail) {
    opt$tradeoff <- c(sprintf("셔틀은 환승이 없고 기차는 %s을 이용할 수 있습니다. 각 승하차 장소까지의 이동을 따로 고려하세요.",f$station),
      sprintf("셔틀은 부산캠퍼스를 오가는 직행입니다. %s을 이용하는 경로는 밀양역에서 갈아탑니다.",f$station))
  } else if(f$rail) opt$tradeoff <- c("이 조건에는 셔틀이 없어 밀양역 환승이 필요합니다.","조건에 맞는 셔틀이 없습니다. 밀양역 환승 시간을 확인하세요.")
  if(f$shuttle) opt$seat <- c("셔틀 잔여석은 예약 사이트에서 확인하세요.","셔틀을 타기 전 예약 사이트에서 좌석을 확인하세요.")
  if(isTRUE(f$last_rail)) opt$last <- c("이 조건에 맞는 더 늦은 열차는 없습니다.","조회한 열차 중 조건에 맞는 마지막 편입니다.")
  if(!is.null(f$other)) opt$compare <- c(paste("다른 역의 환승 일정입니다.",describe(f$other)),paste("다른 역을 이용할 수도 있습니다.",describe(f$other)))
  opt
}

guide_choices <- function(f) {
  if(!is.null(f$first))return(integrated_choices(f))
  opt <- primary_choices(f)
  if (!is.null(f$interval)) opt$interval <- c(
    sprintf("환승 간격 %g분에 이동 %g분과 여유 %g분을 반영했습니다.",f$interval,f$walk,f$buffer),
    sprintf("환승 간격은 %g분이며 이동 %g분과 여유 %g분이 포함됩니다.",f$interval,f$walk,f$buffer))
  if (!is.null(f$target)) opt$target <- c(
    sprintf("희망 도착 시각 %s에 맞는 일정입니다.",f$target),
    sprintf("목표 시각 %s까지 도착하는 일정입니다.",f$target))
  z <- f$following
  if (!is.null(z)) opt$following <- c(
    sprintf("다음 통학 일정은 %s 출발, %s 도착 예정입니다.",z$dep,z$arr),
    sprintf("다른 일정은 %s에 출발해 %s에 도착할 예정입니다.",z$dep,z$arr))
  if (isTRUE(f$last)) opt$last <- c("이 조건으로 연결되는 더 늦은 열차가 없습니다.",
      "조회한 열차 중 이 조건에 맞는 마지막 편입니다.")
  z <- f$compare
  if (!is.null(z)) opt$compare <- c(
    sprintf("%s 이용 시 %s 출발, %s 도착 예정입니다.",z$station,z$dep,z$arr),
    sprintf("%s 기준으로는 %s에 출발해 %s에 도착할 예정입니다.",z$station,z$dep,z$arr))
  opt
}

make_guide <- function(facts, http = gemini_http, model = NULL) {
  options <- guide_choices(facts)
  fallback <- function(reason) list(source = "R", status = reason,
    text = paste(vapply(options, function(x) x[1], ""), collapse = " "))
  tryCatch({
    if(is.null(model)) {
    listing <- http("models?pageSize=100")
    if (listing$status != "OK") return(fallback(listing$status))
    available <- unlist(lapply(listing$body$models, function(x) {
      if ("generateContent" %in% x$supportedGenerationMethods) sub("^models/", "", x$name)
    }))
    # 모델 목록에서 지원하는 정식 Flash 또는 Flash Lite만 사용한다.
    valid <- grep("^gemini-[0-9]+([.][0-9]+)?-flash(-lite)?$", available, value = TRUE)
    if (!length(valid)) return(fallback("MODEL_UNAVAILABLE"))
    versions <- as.numeric(sub("^gemini-(.+)-flash.*$", "\\1", valid))
    model <- valid[order(!endsWith(valid, "-lite"), -versions)][1]
    }
    input <- list(facts = facts, sentences = options)
    prompt <- paste("학생의 통학 일정을 간결한 한국어로 안내하세요. 아래 R 계산 결과만 사용하세요.",
      paste(paste(names(options),collapse=", "), "순서로 각 문장 쌍에서 맥락에 적합한 문장을 하나씩 골라 그대로 이어 쓰세요."),
      sprintf("시간을 계산하거나 정보를 추가하지 마세요. 제목과 서식 없이 %d개 문장만 출력하세요.",length(options)),
      jsonlite::toJSON(input, auto_unbox = TRUE), sep = "\n")
    payload <- list(contents = list(list(parts = list(list(text = prompt)))),
                    generationConfig = list(maxOutputTokens = 768L))
    ans <- http(paste0("models/",model,":generateContent"), payload)
    if (ans$status != "OK") return(fallback(ans$status))
    parts <- ans$body$candidates[[1]]$content$parts
    reply <- paste(vapply(parts, function(x) if (is.null(x$text) || isTRUE(x$thought)) "" else x$text, ""), collapse = "")
    reply <- trimws(gsub("[[:space:]]+", " ", reply))
    accepted <- Reduce(function(a,b) as.vector(outer(a, b, paste)), options)
    if (!reply %in% accepted) return(fallback("CONTENT_MISMATCH"))
    list(source = "Gemini", model = model, status = "OK", text = reply)
  }, error = function(e) fallback("INVALID_RESPONSE"))
}
