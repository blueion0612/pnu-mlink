mark <- '<svg viewBox="0 0 40 40" width="38" height="38" aria-hidden="true"><rect width="40" height="40" rx="13" fill="#1558e8"/><path d="M9 28V12l11 12 11-12v16" stroke="white" stroke-width="4" fill="none" stroke-linejoin="round"/><circle cx="9" cy="28" r="3.6" fill="#77f7da"/><circle cx="31" cy="28" r="3.6" fill="#77f7da"/></svg>'
ico <- function(name){
  paths <- c(train='<rect x="5" y="3" width="14" height="15" rx="4"/><path d="M5 11h14M8 21l3-3m5 3-3-3M9 14h.5m5 0h.5M12 4v7"/>',
      bus='<rect x="4" y="4" width="16" height="15" rx="3"/><path d="M4 12h16M8 15h.5m7 0h.5M7 19v2m10-2v2M2 9v3m20-3v3M5 7h14"/>',
      spark='<path d="M10 4q0 8 8 8-8 0-8 9 0-9-8-9 8 0 8-8zM19 2v6M16 5h6"/>',
      clock='<circle cx="12" cy="12" r="9"/><path d="M12 7v5l4 2"/>',
      copy='<rect x="8" y="9" width="12" height="12" rx="2"/><path d="M5 16H3V3h12v3"/>')
  HTML(paste0('<svg aria-hidden="true" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linejoin="round" stroke-linecap="round">',paths[[name]],'</svg>'))
}
segment <- function(id,label,choices,selected=unname(choices[1])) radioButtons(id,label,choices,selected,inline=TRUE)
# 집중 모드 버튼(Claude 4c1461). 만들 수 없는 일정이면 버튼만 빼고 카드는 그대로 둔다.
focus_for <- function(p,x) if(p$mode=="service") tryCatch(focus_button(focus_payload_for_card(p,x)),error=function(e) NULL)
reservation <- function() tags$a(href=commute$booking,target="_blank",rel="noopener noreferrer","셔틀버스 예약 바로가기 ↗")
shuttle_info <- function(s,dir){
  tagList(div(class="up",strong(paste(shuttle_stops(dir),collapse=" → ")),reservation()),
    span(class="soft",attr(s,"notice"),if(nrow(s)) " 편도 약 70분 · 환승 0회 · 잔여석은 예약 사이트에서 확인하세요."))
}
shuttle_table <- function(s){
  if(!nrow(s))return(NULL)
  grid_table(data.frame(출발=hm(s$dep),도착예정=hm(s$arr),편도=won(commute$fare),환승="0회"))
}
countdown <- function(dep,clock){
  left <- ceiling(mins(dep,clock))
  if(left<0)return("출발 시각 경과")
  if(left==0)return("지금 출발")
  paste0("출발까지 ",if(left>=1440)paste0(left%/%1440,"일 "),
    if(left%%1440>=60)paste0((left%%1440)%/%60,"시간 "),left%%60,"분")
}
shuttle_card <- function(p,x,first,clock){
  a <- legs(p,x)
  ends <- if(a$inc)c("부산캠퍼스","밀양캠퍼스") else c("밀양캠퍼스","부산캠퍼스")
  tm <- function(t)when(t,p$day)
  div(class=paste("panel trip shuttle",if(first)"primary" else "secondary"),
    div(class="ticketTitle",h2(if(first)"추천 통학 일정" else "다음 통학 일정"),
        span(class="hint",if(first)p$hint else p$note)),
    div(class="summary",div(strong(tm(x$departure)),span(ends[1])),
      span(class="connector",paste0("약 ",x$duration_min,"분"),tags$i()),
      div(strong(tm(x$arrival)),span(paste(ends[2],"도착 예정"))),
      if(p$basis=="도착")span(class="ahead",if(a$left==0)"희망 시각 도착" else paste0("희망 도착까지 ",a$left,"분"))),
    div(class="direct-detail",
      div(class="leg teal",span(class="disc",ico("bus")),
          div(strong("학교 셔틀버스"),span(class="sub","직행 · 환승 0회")),
          div(class="legtime",strong(paste("편도",a$fare)),span(class="sub",countdown(x$departure,clock)))),
      div(class="stops",div(span("승차"),strong(a$stops[1])),div(span("하차"),strong(a$stops[2])))),
    div(class="fine",if(p$basis=="출발") paste0("희망 시각부터 ",mins(x$departure,p$target),"분 대기 · "),
        "잔여석은 예약 사이트에서 확인하세요."),
    div(class="actions",reservation()),
    focus_for(p,x))
}
card <- function(p,x,first,clock=Sys.time()){
  if(direct_trip(x))return(shuttle_card(p,x,first,clock))
  a <- legs(p,x); b <- a$b; t <- a$t
  tm <- function(z) when(z,p$day)
  dep <- if(a$inc) a$station else "밀양캠퍼스"
  end <- if(a$inc) "밀양캠퍼스" else a$station
  train <- div(class="leg blue",span(class="disc",ico("train")),
    div(strong(a$train),span(class="sub",paste(if(a$inc) a$station else "밀양역","→",if(a$inc) "밀양역" else a$station," · ",a$fare))),
    div(class="legtime",strong(paste(tm(t$dep),"–",tm(t$arr))),span(class="sub",paste0(mins(t$arr,t$dep),"분"))))
  # 카드에는 운행 정보만 크게 둔다. 버스 줄에는 도로 구분만 남기고, 하교의 '밀양역발 기준'은 환승 줄과 아래 안내에 한 번씩만 쓴다.
  road <- value_or(b$road_type,"")
  bus <- div(class="leg teal",span(class="disc",ico("bus")),
    div(strong(paste(if(a$inc) "학교행" else "밀양역행",a$label)),
        if(nzchar(road)) span(class="sub",road)),
    div(class="legtime",strong(paste(tm(b$dep),"–",tm(a$ref))),
      span(class="sub",paste0(mins(a$ref,b$dep),"분"))))
  # 환승 시간과 탑승 가능 시각은 보조 설명이다. 밀양역 시각만 굵게 두고 나머지는 작은 회색 글씨로 쓴다.
  transfer <- div(class="junction",span(class="dot"),
      div(strong(paste0("밀양역 ",if(a$inc)"도착 " else "출발 기준 ",tm(x$transfer_ref))),
        span(class="wait",paste0("환승 ",x$wait_min,"분")),
        span(class="transfer-note",paste0("이동 ",p$walk,"분 + 여유 ",p$buffer,"분 · ",tm(x$earliest),"부터 탑승 가능"))),
      span(class=if(x$spare_min>=5)"spare" else "spare tight",paste0("추가 ",x$spare_min,"분")))
  copy <- paste(local_date(t$dep),a$train,if(a$inc) a$station else "밀양역",tm(t$dep),"→",if(a$inc) "밀양역" else a$station,tm(t$arr))
  div(class=paste("panel trip",if(first)"primary" else "secondary"),
    div(class="ticketTitle",h2(if(first)"추천 통학 일정" else "다음 통학 일정"),
      span(class="hint",if(first)p$hint else p$note)),
    div(class="summary",div(strong(tm(x$departure)),span(dep)),span(class="connector",paste0("총 ",x$duration_min,"분"),tags$i()),div(strong(tm(x$arrival)),span(end)),
      if(p$basis=="도착") span(class="ahead",paste0("희망 도착까지 ",a$left,"분"))),
    div(class="route",if(a$inc)train else bus,transfer,if(a$inc)bus else train),
    div(class="fareline",strong(if(is.finite(x$total_fare))paste("합계",won(x$total_fare)) else "총액 미확인"),
      span(class="soft",paste0("환승 1회 · 시내버스 성인 카드 ",if(is.finite(p$city_fare))won(p$city_fare) else "미확인"))),
    if(!a$inc) div(class="fine","버스 시각은 밀양역발 기준 · 실제 역 도착 시각 미제공"),
    if(p$mode=="service")div(class="actions",
      tags$button(type="button",class="copy",`data-copy`=copy,ico("copy"),"열차 정보 복사"),
      tags$a(href="https://www.korail.com/",target="_blank",rel="noopener","코레일 예매 바로가기 ↗")),
    focus_for(p,x))
}
grid_table <- function(dat) {
  if(!nrow(dat))return(tags$p("표시할 운행편이 없습니다."))
  div(class="scroller",tags$table(tags$thead(tags$tr(lapply(names(dat),tags$th))),
    tags$tbody(lapply(seq_len(nrow(dat)),function(i)tags$tr(lapply(dat,function(col)tags$td(if(is.na(col[i])) "—" else as.character(col[i]))))))))
}
bus_table <- function(b,dir){
  if(!nrow(b))return("표시할 버스 없음")
  inc <- dir=="등교"
  d <- data.frame(연번=b$serial,출발=hm(b$dep),시각=if(inc) hm(b$arr) else hm(b$station_dep),
    표기=bus_name(b),도로=value_or(b$road_type,""),소요=ifelse(b$verified,paste0(b$travel_minutes,"분"),"—"),check.names=FALSE)
  names(d)[3:4] <- if(inc)c("부산대 도착","종점") else c("밀양역발","기점 · 연계")
  # '게시 시각' 같은 자료 구분(status)은 화면에 싣지 않는다. 데이터와 계산에는 그대로 남는다.
  # 검증되지 않은 편이 생기면 그 편만 표시해 추천에서 빠진 이유를 알 수 있게 한다.
  if(any(!b$verified)) d$확인 <- ifelse(b$verified,"","미확인 · 추천 제외")
  grid_table(d)
}
train_table <- function(t,day){
  if(!nrow(t))return("조회된 열차가 없습니다.")
  t <- t[local_date(t$dep)==day,,drop=FALSE]
  if(!nrow(t)) return("선택 날짜에 출발하는 열차가 없습니다.")
  station_name <- function(st)paste0(sub("역$","",trimws(st)),"역")
  grid_table(data.frame(열차=paste(t$train_grade,t$train_no),출발역=station_name(t$dep_station_name),
    출발=when(t$dep,day),도착역=station_name(t$arr_station_name),도착=when(t$arr,day),
    소요=paste0(mins(t$arr,t$dep),"분"),운임=ifelse(is.na(t$fare_adult),"—",paste0(format(t$fare_adult,big.mark=","),"원"))))
}
