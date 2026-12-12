# 이미 선택한 하루의 표를 환승 계산 입력으로 만든다. 실제 적용일은 별도 달력에서 정한다.
prepare_buses <- function(audit, service_day, schedule_type, direction) {
  stopifnot(inherits(service_day, "Date"), length(service_day) == 1L, !is.na(service_day),
            length(schedule_type) == 1L, schedule_type %in% c("학기 중 평일", "토·일·공휴일", "방학"),
            length(direction) == 1L, direction %in% c("등교", "하교"))
  required <- c("trip_id", "direction", "departure_time", "arrival_time", "station_departure_time",
                "source_photo", "cell_ref", "schedule_type", "transcription_match", "verified")
  stopifnot(is.data.frame(audit), all(required %in% names(audit)),
            is.logical(audit$transcription_match), is.logical(audit$verified))
  b <- audit[which(audit$schedule_type == schedule_type & audit$direction == direction), , drop = FALSE]
  build_time <- function(hm) {
    times <- rep(as.POSIXct(NA, tz = "Asia/Seoul"), length(hm))
    valid <- !is.na(hm) & grepl("^([01][0-9]|2[0-3]):[0-5][0-9]$", hm)
    if (any(valid)) {
      times[valid] <- as.POSIXct(paste(service_day, hm[valid]), tz = "Asia/Seoul",
                                 format = "%Y-%m-%d %H:%M")
    }
    times
  }
  b$id <- if (nrow(b)) paste(service_day, b$trip_id, sep = "/") else character()
  b$dep <- build_time(b$departure_time)
  b$arr <- build_time(b$arrival_time)
  b$station_dep <- build_time(b$station_departure_time)
  # 같은 줄에 인쇄됐다는 이유만으로 정차를 확정하지 않는다.
  if (!"same_vehicle" %in% names(b)) b$same_vehicle <- rep(NA, nrow(b))
  stopifnot(is.logical(b$same_vehicle))
  b$time_basis <- if (!nrow(b)) character() else ifelse(is.finite(b$arr), "시간표", "미확인")
  backed <- function(col) !is.na(col) & nzchar(trimws(col))
  b$verified <- b$verified %in% TRUE & b$transcription_match %in% TRUE &
    backed(b$source_photo) & backed(b$cell_ref) & backed(b$trip_id) & is.finite(b$dep)
  b[order(b$dep, b$id, na.last = TRUE), , drop = FALSE]
}
