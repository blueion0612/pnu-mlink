# 서비스에는 요일별 대표 시각만 배포한다. 차량별 원문은 evidence에서 따로 대조한다.
commute <- jsonlite::read_json("config/commute.json")
shuttle_priority <- "셔틀버스 우선"
fare_priority <- "저렴한 교통편 우선"
priorities <- c("빠른 도착 우선",shuttle_priority,fare_priority)
won <- function(v) ifelse(is.finite(v),paste0(trimws(format(v,big.mark=",",scientific=FALSE)),"원"),"총액 미확인")
shuttles <- read_table("data/shuttle_schedule.csv")
stopifnot(all(shuttles$direction %in% c("등교","하교")),all(shuttles$days %in% c("월~목","금")),
  all(shuttles$departure_time %in% slots),!anyDuplicated(shuttles),commute$minutes>0,commute$fare>0)

shuttle_day <- function(day,direction) {
  day <- as.Date(day)
  cal <- pick_type(day)
  dow <- as.integer(format(day,"%u"))
  recess <- any(as.Date(terms$start)<=day & as.Date(terms$end)>=day)
  weekday <- if(dow==5) "금" else "월~목"
  off <- if(dow>5 || as.character(day) %in% holidays$date) "주말·공휴일에는 셔틀이 운행하지 않습니다." else
    if(cal$conflict) "운행 달력을 확인할 수 없어 셔틀을 제외했습니다." else
    if(cal$type!=types[1] || recess || as.integer(format(day,"%m")) %in% unlist(cfg$vacation_months)) "방학에는 셔틀이 운행하지 않습니다." else ""
  valid <- !nzchar(off)
  s <- shuttles[valid & shuttles$direction==direction & shuttles$days==weekday,,drop=FALSE]
  s <- s[order(s$departure_time),,drop=FALSE]
  s$dep <- if(nrow(s)) at_day(day,s$departure_time) else as.POSIXct(character(),tz=tz)
  s$arr <- s$dep+commute$minutes*60
  s$id <- if(nrow(s))paste("S",day,direction,s$departure_time,sep="/") else character()
  attr(s,"notice") <- if(!valid) off else if(day<as.Date(commute$notice_start)||day>as.Date(commute$notice_end))
    "학기 중 기본표입니다. 해당 학기 운행 여부를 예약 사이트에서 확인하세요." else ""
  s
}
shuttle_stops <- function(direction) {
  x <- c(commute$busan,commute$miryang)
  if(direction=="하교") rev(x) else x
}
direct_trip <- function(x) nrow(x)>0 && identical(x$kind,"shuttle")
# R의 환승 계산에서 남은 모든 조합에 직행 후보를 더한다. 한 열차에는 가장 좋은 버스만 표시한다.
integrate_trips <- function(p,priority,now=NULL,city_fare=commute$city_card) {
  stopifnot(length(priority)==1L, priority %in% priorities)
  r <- p$candidates
  n <- nrow(r)
  tf <- p$rail$trains$fare_adult
  prices <- if(is.null(tf)) rep(NA_real_,n) else as.numeric(tf[match(r$train_id,p$rail$trains$id)])
  if(is.null(city_fare) || !is.finite(city_fare) || city_fare<=0) city_fare <- NA_real_
  r$kind <- rep("rail",n)
  r$transfers <- rep(1L,n)
  r$total_fare <- ifelse(is.finite(prices) & prices>0,prices+city_fare,NA_real_)
  r$option_id <- r$train_id
  p$city_fare <- city_fare
  s <- shuttle_day(p$day,p$direction)
  p$shuttle <- s
  p$shuttle_notice <- attr(s,"notice")
  ok <- if(p$basis=="출발") s$dep>=p$target else s$arr<=p$target
  if(!is.null(now)) ok <- ok & s$dep>=now
  s <- s[ok,,drop=FALSE]
  if(nrow(s)) {
    # 역 도착, 환승 간격 등 직행에 해당하지 않는 값은 결측으로 둔다.
    d <- r[rep(NA_integer_,nrow(s)),,drop=FALSE]
    d$kind <- "shuttle"; d$transfers <- 0L; d$option_id <- d$bus_id <- s$id
    d$departure <- s$dep; d$arrival <- s$arr
    d$duration_min <- commute$minutes; d$total_fare <- commute$fare
    r <- rbind(r,d)
  }
  clock <- if(p$basis=="출발") as.numeric(r$arrival) else -as.numeric(r$departure)
  # 시간과 환승 조건을 통과한 후보에만 선호도를 적용한다. 같은 열차의 버스 조합은 한 편으로 센다.
  known <- length(unique(r$option_id[is.finite(r$total_fare)]))
  by_fare <- priority==fare_priority && known>0L
  preference <- if(priority==shuttle_priority) as.integer(r$kind!="shuttle") else
    if(by_fare) ifelse(is.finite(r$total_fare),r$total_fare,Inf) else rep(0,nrow(r))
  idx <- order(preference,clock,r$duration_min,ifelse(is.na(r$wait_min),0,r$wait_min),
               r$option_id,r$bus_id,method="radix")
  p$candidates <- r[idx,,drop=FALSE]
  choices <- p$candidates[!duplicated(p$candidates$option_id),,drop=FALSE]
  p$choices <- choices
  p$recommended <- head(choices,1L)
  p$following <- choices[seq_len(nrow(choices))==2L,,drop=FALSE]
  p$priority <- priority
  p$by_fare <- by_fare
  p$has_missing <- anyNA(choices$total_fare)
  p$hint <- if(by_fare && known>1L) "확인된 총액 최저" else if(by_fare) "총액 확인" else
    if(priority==shuttle_priority && direct_trip(p$recommended)) shuttle_priority else
    if(p$basis=="도착") "가장 늦게 출발" else "가장 빠른 도착"
  p$note <- if(!nrow(p$following)) "다른 일정 없음" else
    if(by_fare && is.na(p$following$total_fare)) "총액 미확인" else
    if(p$following$departure<p$recommended$departure) "더 일찍 출발하는 일정" else "다음 순위"
  p
}
best_rail <- function(p) head(p$choices[p$choices$kind=="rail",,drop=FALSE],1L)
comparison_notice <- function(station="전체") paste0("셔틀은 ",commute$busan,", 기차는 ",if(station=="전체")"부산역 또는 구포역" else station,
  "을 이용합니다.")
