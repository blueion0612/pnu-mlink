# 각 표는 선택한 방향과 구간으로 미리 거른 운행편이다.
# id는 날짜까지 포함해 운행편마다 고유해야 한다. 출발·도착은 POSIXct다.
# bus$verified는 운행편 및 밀양역 경유 확인 여부다. 소요시간의 근거는 별개다.
plan_transfers <- function(bus, train, direction, basis, target, walk = 5, buffer = 5) {
  stopifnot(length(direction) == 1L, direction %in% c("등교", "하교"),
            length(basis) == 1L, basis %in% c("출발", "도착"),
            inherits(target, "POSIXct"), length(target) == 1L, is.finite(target))
  for (mins in list(walk, buffer)) {
    stopifnot(is.numeric(mins), length(mins) == 1L, is.finite(mins), mins >= 0)
  }
  for (tab in list(bus, train)) {
    stopifnot(is.data.frame(tab), is.character(tab$id), !anyNA(tab$id),
              all(nzchar(trimws(tab$id))), !anyDuplicated(tab$id),
              inherits(tab$dep, "POSIXct"), inherits(tab$arr, "POSIXct"))
  }
  stopifnot(is.logical(bus$verified), is.character(bus$time_basis))
  stopifnot(all(is.na(bus$time_basis) | bus$time_basis %in% c("시간표", "추정", "미확인")))
  to_school <- direction == "등교"
  valid <- function(tab) is.finite(tab$dep) & is.finite(tab$arr) & tab$arr > tab$dep
  # '밀양역발'은 도착 시각에 덮어쓰지 않는다. 정차가 확인된 하교편에만 허용한다.
  ref <- bus$arr
  origin <- bus$time_basis
  if (!to_school && "station_dep" %in% names(bus)) {
    stopifnot(inherits(bus$station_dep, "POSIXct"))
    confirmed <- rep(FALSE, nrow(bus))
    if ("same_vehicle" %in% names(bus)) {
      stopifnot(is.logical(bus$same_vehicle))
      confirmed <- bus$same_vehicle %in% TRUE
    }
    # W29처럼 추정 도착이 역 출발보다 늦을 때는 시각을 끼워 맞추지 않는다.
    conflict <- is.finite(ref) & is.finite(bus$station_dep) & ref > bus$station_dep
    ref[conflict] <- NA
    use <- confirmed & is.finite(bus$station_dep) &
      !(conflict & origin %in% "시간표") &
      (!is.finite(ref) | !origin %in% "시간표")
    ref[use] <- bus$station_dep[use]
    origin[use] <- "밀양역발 기준"
  }
  good_bus <- bus$verified %in% TRUE & is.finite(bus$dep) & is.finite(ref) &
    ref > bus$dep & origin %in% c("시간표", "추정", "밀양역발 기준")
  pair <- expand.grid(b = which(good_bus), t = which(valid(train)))
  b <- pair$b
  t <- pair$t
  start <- if (to_school) train$dep[t] else bus$dep[b]
  end <- if (to_school) ref[b] else train$arr[t]
  at_station <- if (to_school) train$arr[t] else ref[b]
  onward <- if (to_school) bus$dep[b] else train$dep[t]
  earliest <- at_station + (walk + buffer) * 60
  minutes <- function(x, y) as.numeric(difftime(x, y, units = "mins"))
  plans <- data.frame(
    bus_id = bus$id[b], train_id = train$id[t], departure = start, arrival = end,
    train_dep = train$dep[t], bus_basis = origin[b], transfer_ref = at_station,
    earliest = earliest, wait_min = minutes(onward, at_station),
    spare_min = minutes(onward, earliest), duration_min = minutes(end, start)
  )
  by_departure <- basis == "출발"
  within <- if (by_departure) start >= target else end <= target
  plans <- plans[within & onward >= earliest, , drop = FALSE]
  primary <- if (by_departure) as.numeric(plans$arrival) else -as.numeric(plans$departure)
  rank <- with(plans, order(primary, duration_min, wait_min, train_dep, train_id, bus_id))
  ranked <- plans[rank, , drop = FALSE]
  selected <- head(ranked, 1L)
  # 같은 열차로 갈아타는 다른 버스는 두 번째 카드가 될 수 없다.
  other <- ranked[!duplicated(ranked$train_id), , drop = FALSE]
  following <- head(other, 0L)
  note <- "다른 일정 없음"
  if (nrow(other) > 1L) {
    later <- other[other$train_dep > selected$train_dep, , drop = FALSE]
    if (nrow(later)) {
      following <- later[which.min(later$train_dep), , drop = FALSE]
      note <- "다음 열차"
    } else if (!by_departure) {
      # 같은 버스로 여러 열차를 탈 수 있다. 이른 출발을 찾을 때는 모든 조합을 본다.
      earlier <- ranked[ranked$train_dep < selected$train_dep &
                          ranked$departure < selected$departure, , drop = FALSE]
      following <- head(earlier, 1L)
      if (nrow(following)) note <- "더 일찍 출발하는 일정"
    }
  }
  list(recommended = selected, following = following, note = note, candidates = ranked)
}

# 03에서 받은 표와 연결하는 진입점. 검색 구간과 실행 모드를 모두 확인한다.
plan_commute <- function(bus, train, station, direction, basis, target, walk = 5, buffer = 5,
                         mode = "service") {
  stopifnot(length(mode) == 1L, mode %in% c("service", "test"),
            length(station) == 1L, station %in% c("전체", "부산역", "구포역"),
            length(direction) == 1L, direction %in% c("등교", "하교"),
            all(c("source", "dep_station_name", "arr_station_name") %in% names(train)),
            "direction" %in% names(bus))
  accepted <- if (mode == "test") "test" else c("live", "cache")
  if (any(!train$source %in% accepted)) stop("열차 자료의 출처와 실행 모드가 다릅니다.")
  clean <- function(x) sub("역$", "", trimws(x))
  endpoints <- if (station == "전체") c("부산","구포") else clean(station)
  from <- if (direction == "등교") endpoints else "밀양"
  to <- if (direction == "등교") "밀양" else endpoints
  keep <- clean(train$dep_station_name) %in% from & clean(train$arr_station_name) %in% to
  result <- plan_transfers(bus[which(bus$direction == direction), , drop = FALSE],
                           train[which(keep), , drop = FALSE], direction, basis, target, walk, buffer)
  result$mode <- mode
  result
}
