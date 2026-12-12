# 모든 화면과 보고서가 공유하는 데이터·달력 처리
Sys.setenv(TZ = "Asia/Seoul")
tz <- "Asia/Seoul"
for (mod in c("train_api","bus_input","transfer_optimizer","gemini_guide","focus"))
  source(file.path("R", paste0(mod,".R")), local=TRUE, encoding="UTF-8")
read_table <- function(file) read.csv(file, fileEncoding="UTF-8-BOM", na.strings="", stringsAsFactors=FALSE)
cfg <- jsonlite::read_json("config/settings.json")
station_config <- read_station_config("config/stations.csv")
cfg$station_ids <- setNames(station_config$station_id,paste0(station_config$name,"역"))
holidays <- read_table("data/holiday_calendar.csv")
terms <- read_table("data/academic_calendar.csv")
periods <- read_table("config/bus_periods.csv")
types <- c("학기 중 평일","토·일·공휴일","방학")
stations <- c("부산역","구포역")
station_choices <- c("전체",stations)
hm <- function(x) format(x,"%H:%M",tz=tz)
local_date <- function(x=Sys.time()) as.Date(x,tz=tz)
today <- function() local_date()
at_day <- function(day, hm) as.POSIXct(paste(day,hm),format="%Y-%m-%d %H:%M",tz=tz)
rounded_now <- function(t=Sys.time()) as.POSIXct(ceiling(as.numeric(t)/600)*600,origin="1970-01-01",tz=tz)
slots <- sprintf("%02d:%02d",rep(0:23,each=6),rep(seq(0,50,10),24))
when <- function(t, day) paste0(ifelse(local_date(t)>day,"익일 ",ifelse(local_date(t)<day,"전날 ","")),hm(t))
date_stamp <- function(x) format(x,"%Y-%m-%d %H:%M",tz=tz)
mins <- function(a,b) as.numeric(difftime(a,b,units="mins"))
value_or <- function(x,alt="미표기") ifelse(is.na(x)|!nzchar(x),alt,x)
pick_type <- function(day,manual="자동",rules=periods) {
  day <- as.Date(day)
  stopifnot(length(day)==1,!is.na(day), manual %in% c("자동", types))
  holiday <- holidays$name[holidays$date==as.character(day)]
  weekend <- as.integer(format(day,"%u"))>5L || length(holiday)>0
  term <- terms$reason[as.Date(terms$start)<=day & as.Date(terms$end)>=day]
  idx <- if(nrow(rules)) which(as.Date(rules$start)<=day & as.Date(rules$end)>=day) else integer()
  selected <- if(weekend) types[2] else types[1]
  note <- if (length(holiday)) holiday[1] else if(weekend) "주말" else "평일"
  if (!weekend && as.integer(format(day,"%m")) %in% unlist(cfg$vacation_months)) {
    selected <- types[3]
    note <- paste0(as.integer(format(day,"%m")), "월 평일")
  } else if(!weekend && length(term)) {
    note <- "학사 휴가 중 · 버스는 월별 운영 기준"
  }
  outside <- day>as.Date(cfg$calendar_ends) || day<as.Date("2026-01-01")
  if (!weekend && length(idx)==1L && rules$schedule_type[idx] %in% types) {
    selected <- rules$schedule_type[idx]; note <- paste("운행 기간 설정",rules$source[idx])
  } else if (!weekend && length(idx)) note <- "운행 기간 충돌 · 직접 선택하세요."
  if(outside && !weekend) note <- "공휴일 자료 범위 밖 · 버스 시간표를 직접 선택하세요."
  if (manual!="자동") {selected <- manual;note <- "직접 선택"}
  list(type=selected,note=note,conflict=manual=="자동" && !weekend &&
      (outside || length(idx)>1 || (length(idx)==1L && !rules$schedule_type[idx] %in% types)))
}
read_bus <- function(path="data/bus_schedule.csv") {
  x <- read_table(path)
  stopifnot(nrow(x)>0, !anyDuplicated(x$trip_id), !anyNA(x$trip_id),
            all(x$schedule_type %in% types), all(x$direction %in% c("등교","하교")),
            all(c("source_photo","cell_ref","verified","transcription_match","route_label",
                  "origin_destination_label","onward_label","road_type","serial","status",
                  "departure_time","arrival_time","station_departure_time") %in% names(x)))
  good_time <- function(z) !is.na(z) & grepl("^([01][0-9]|2[0-3]):[0-5][0-9]$",z)
  x <- x[!grepl("역환승",x$onward_label), , drop=FALSE]
  stopifnot(nrow(x)>0, !anyDuplicated(x[,c("schedule_type","direction","departure_time","origin_destination_label")]))
  x$arrival_time[x$direction=="하교"] <- NA_character_
  direct <- x$direction=="하교" & good_time(x$departure_time) &
    x$origin_destination_label %in% unlist(cfg$direct_routes) &
    good_time(x$station_departure_time) & x$station_departure_time>x$departure_time &
    !(x$onward_label %in% "역환승")
  x$same_vehicle <- direct
  ok <- ifelse(x$direction=="등교",good_time(x$arrival_time) & x$arrival_time>x$departure_time,direct)
  present <- function(z) !is.na(z) & nzchar(trimws(z))
  x$verified <- ok & present(x$source_photo) & present(x$cell_ref) & x$transcription_match %in% TRUE & good_time(x$departure_time)
  x$status[x$direction=="등교" & x$verified] <- "게시 시각"
  x$status[!x$verified] <- "미확인 · 추천 제외"
  x$status[direct & x$verified] <- "밀양역발 기준"
  # 시간표 파일 교체 시 과거 소요시간이 남지 않도록 원문 시각으로 재계산한다.
  end <- ifelse(x$direction=="등교",x$arrival_time,x$station_departure_time)
  minute <- function(t) {
    t[!good_time(t)] <- NA_character_
    as.numeric(substr(t,1,2))*60+as.numeric(substr(t,4,5))
  }
  x$travel_minutes <- ifelse(x$verified,minute(end)-minute(x$departure_time),NA_real_)
  x$station_gap_minutes <- ifelse(direct,x$travel_minutes,NA_real_)
  x$time_basis <- x$status
  x
}
bus_data <- read_bus()
bus_day <- function(day,dir,manual="자동",data=bus_data) {
  cal <- pick_type(day,manual)
  b <- prepare_buses(data,day,cal$type,dir)
  if (cal$conflict) b$verified[] <- FALSE
  b
}
bus_name <- function(b) {
  primary <- value_or(b$origin_destination_label)
  primary[primary=="아리랑24"] <- "아리랑24번"
  ifelse(is.na(b$route_label)|b$route_label==primary,primary,paste0(primary," · ",b$route_label))
}
cache_dir <- file.path(tempdir(),"mlink-train")
get_trains <- function(day,direction,station,mode="service",force=FALSE) {
  stopifnot(station %in% stations,direction %in% c("등교","하교"),mode %in% c("service","test"))
  pair <- c(station,"밀양역")
  if (direction=="하교") pair <- rev(pair)
  ids <- unname(unlist(cfg$station_ids[pair],use.names=FALSE))
  if(mode=="test") {
    times <- seq(at_day(day,"05:00"),at_day(day,"23:50"),by="30 mins")
    tr <- data.frame(id=paste("DEMO",ids[1],seq_along(times),sep="-"),service_date=day,dep=times,arr=times+35*60,
      train_no=paste0("T",seq_along(times)),train_grade="시험열차",dep_station_id=ids[1],dep_station_name=pair[1],
      arr_station_id=ids[2],arr_station_name=pair[2],fare_adult=NA_integer_,fetched_at=as.POSIXct(NA),source="test")
    return(list(trains=tr,status="test",stamp="시험용 가상 열차 · 운행 정보 아님"))
  }
  unavailable <- function(msg) list(trains=empty_trains(),status="error",stamp=msg)
  tryCatch({
    res <- tago_fetch_trains_for_date(ids[1],ids[2],day,cache_dir=cache_dir,
             ttl_hours=if(force) 0 else cfg$cache_hours,retries=1L,fetch=function(url)tago_http_get(url,timeout=8))
    tr <- res$trains
    assert_train_source(tr)
    if(res$status=="error") return(unavailable(if(nzchar(tago_key())) "열차 조회 실패 · 다시 시도하세요." else "TAGO 키 없음 · 열차를 조회할 수 없습니다."))
    msg <- if(res$status=="partial") "일부 운행일 조회 실패" else if(res$status=="stale_cache") "오래된 저장본" else
      if(any(tr$source=="live")) "TAGO 조회" else "TAGO 저장본"
    if(!nrow(tr)) msg <- "해당 날짜 열차 없음 · 조회 가능 기간을 확인하세요."
    else msg <- paste(msg,date_stamp(min(tr$fetched_at)),"KST")
    list(trains=tr,status=res$status,stamp=msg)
  },error=function(e) unavailable("열차 자료 검증 실패 · 다시 시도하세요."))
}
# 역별 조회 결과를 먼저 합쳐야 셔틀 후보와 요금 비교 기준이 한 번만 적용된다.
station_trains <- function(day,direction,station,mode="service",fetch=get_trains) {
  stopifnot(length(station)==1L,station %in% station_choices)
  if(station!="전체") return(fetch(day,direction,station,mode))
  parts <- lapply(stations,function(st) {
    one <- fetch(day,direction,st,mode)
    # 하교 시 같은 열차 번호도 목적지에 따라 시각과 요금이 다르다.
    if(nrow(one$trains)) one$trains$id <- paste(st,one$trains$id,sep="/")
    one
  })
  tt <- do.call(rbind,lapply(parts,`[[`,"trains"))
  tt <- tt[order(tt$dep,tt$arr,tt$id),,drop=FALSE]
  statuses <- vapply(parts,`[[`,"","status")
  messages <- vapply(parts,`[[`,"","stamp")
  status <- if(all(statuses=="test")) "test" else if(all(statuses=="ok")) "ok" else
    if(nrow(tt)) "partial" else "error"
  stamp <- if(length(unique(messages))==1L) paste("부산역·구포역",messages[1]) else
    paste(paste(stations,messages),collapse="  /  ")
  list(trains=tt,status=status,stamp=stamp)
}
source("R/shuttle.R",local=TRUE,encoding="UTF-8")
search_plan <- function(buses,rail,day,direction,station,basis,time,walk,buffer,mode="service",now=NULL,
                        priority=priorities[1],city_fare=commute$city_card) {
  stopifnot(time %in% slots)
  target <- at_day(day,time)
  tr <- rail$trains
  if(direction=="등교" || basis=="도착") tr <- tr[local_date(tr$dep)==day,,drop=FALSE]
  if(!is.null(now)) {
    if(direction=="등교") tr <- tr[tr$dep>=now,,drop=FALSE] else buses <- buses[buses$dep>=now,,drop=FALSE]
  }
  p <- plan_commute(buses,tr,station,direction,basis,target,walk,buffer,mode)
  p$day <- day; p$direction <- direction; p$station <- station; p$basis <- basis
  p$target <- target; p$walk <- walk; p$buffer <- buffer; p$bus <- buses; p$rail <- rail
  integrate_trips(p,priority,now,city_fare)
}
legs <- function(p,x=p$recommended) {
  if(!nrow(x)) return(NULL)
  if(direct_trip(x)) return(list(x=x,inc=p$direction=="등교",label="학교 셔틀버스",
      stops=shuttle_stops(p$direction),left=mins(p$target,x$arrival),fare=won(x$total_fare)))
  b <- p$bus[match(x$bus_id,p$bus$id),]
  t <- p$rail$trains[match(x$train_id,p$rail$trains$id),]
  inc <- p$direction=="등교"
  endpoint <- if(inc)t$dep_station_name else t$arr_station_name
  list(x=x,b=b,t=t,inc=inc,station=paste0(sub("역$","",trimws(endpoint)),"역"),ref=if(inc)b$arr else x$transfer_ref,
       label=bus_name(b),fare=if(!is.finite(t$fare_adult) || t$fare_adult<=0) "운임 미제공" else paste0(format(t$fare_adult,big.mark=",",scientific=FALSE),"원"),
       left=mins(p$target,x$arrival),train=paste(t$train_grade,t$train_no))
}
facts_for <- function(p,x=p$recommended,other=NULL) {
  if(!nrow(x))return(NULL)
  describe <- function(plan,z) {
    a <- legs(plan,z)
    if(is.null(a)) return(NULL)
    stops <- if(direct_trip(z)) a$stops else if(a$inc) c(a$station,"밀양캠퍼스 정류장") else c("밀양캠퍼스 정류장",a$station)
    base <- list(kind=z$kind,dep=when(z$departure,plan$day),arr=when(z$arrival,plan$day),
      from=stops[1],to=stops[2],fare=won(z$total_fare),changes=z$transfers,duration=z$duration_min)
    if(direct_trip(z))return(base)
    c(base,list(train=a$train,train_dep=when(a$t$dep,plan$day),bus=hm(a$b$dep),
      station_ref=hm(z$transfer_ref),interval=z$wait_min,spare=z$spare_min))
  }
  list(mode=p$mode,direction=p$direction,station=p$station,priority=p$priority,
       target=hm(p$target),basis=p$basis,reason=p$hint,
       first=describe(p,x),following=describe(p,p$following),
       rail=any(p$choices$kind=="rail"),shuttle=any(p$choices$kind=="shuttle"),
       last_rail=x$kind=="rail" && !any(p$choices$train_dep>x$train_dep,na.rm=TRUE),
       other=if(!is.null(other) && identical(other$mode,p$mode))describe(other,best_rail(other)))
}
