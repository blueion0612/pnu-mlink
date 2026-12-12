if (.Platform$OS.type == "windows" && !isTRUE(l10n_info()[["UTF-8"]])) {
  Sys.setenv(LC_ALL = "Korean_Korea.utf8")
  invisible(Sys.setlocale("LC_ALL", "Korean_Korea.utf8"))
}
library(shiny)
source("R/core.R",local=TRUE,encoding="UTF-8")
source("R/view.R",local=TRUE,encoding="UTF-8")
ui <- function(request) {
  start <- rounded_now()
  tagList(
    tags$head(tags$title("PNU M:LINK · 부산과 밀양을 잇다."),tags$meta(name="viewport",content="width=device-width, initial-scale=1"),
              tags$link(rel="stylesheet",href="style.css"),tags$script(src="app.js",defer=NA),
              tags$link(rel="stylesheet",href="focus.css"),tags$script(src="focus.js",defer=NA)),
    div(class="top", div(class="wrap mast",div(class="logo",HTML(mark),"PNU M:LINK"),
      div(class="tagline","부산과 밀양을 잇다."),div(id="clock",date_stamp(Sys.time())))),
    tags$main(class="wrap",
      # 집중 모드(Claude 4c1461): 일정 하나만 위에 고정하고 아래 영역은 숨긴다. 소식(campus)과 꼬리말은 남긴다.
      focus_root(hide=c(".headline",".layout","#schedule")),
      div(class="headline",
      div(tags$h1("밀양캠퍼스 통학 플래너"),uiOutput("daytag",inline=TRUE)),
      tags$img(src="landscape.svg",alt="",class="panorama")),
      div(class="layout",
        div(class="panel formpanel",div(class="rowtitle",h2("통학 조건"),actionButton("reset","초기화")),
          segment("dir","이동 방향",c("등교","하교")),
          segment("station","기차 이용 역",station_choices),
          tags$label("이용 날짜",`for`="day"),tags$input(type="date",id="day",class="day",value=format(local_date(start))),
          segment("basis","검색 기준",setNames(c("출발","도착"),c("출발시간 기준","도착시간 기준"))),
          div(class="pair",selectInput("time","희망 시각",slots,hm(start),selectize=FALSE),
              selectInput("manual","시내버스 시간표",c("자동",types),selectize=FALSE)),
          selectInput("priority","추천 기준",priorities,selectize=FALSE),
          tags$details(class="adjust",tags$summary(textOutput("setting",inline=TRUE)),
            div(class="transfer-help",
              div(strong("플랫폼 이동"),"밀양역에서 기차와 버스 사이를 걷는 시간"),
              div(strong("추가 여유"),"환승을 놓치지 않도록 더 잡는 시간")),
            div(class="pair",numericInput("walk","플랫폼 이동 (분)",5,0,120,1),
              numericInput("buffer","추가 여유 (분)",5,0,120,1)),
            actionButton("resetwait","기본 5분씩 복원")),
          actionButton("go","통학 일정 조회",class="mainbtn",icon=NULL)),
        div(class="right",
          uiOutput("notice"),
          div(id="results",`aria-live`="polite",uiOutput("itineraries")))),
      div(id="schedule",class="panel schedule",div(class="rowtitle",h2("전체 시간표"),textOutput("timetable_note",inline=TRUE)),
          segment("table","교통편 선택",setNames(c("버스","기차","셔틀"),c("시내버스","기차","셔틀버스"))),uiOutput("upcoming"),uiOutput("timetable")),
      uiOutput("campus"),
      tags$footer(
        div(class="service-limits",
          div("빠른 도착은 표시된 지점 기준이며 각 지점까지의 이동 시간과 비용은 제외합니다."),
          div("하교 버스는 밀양역발 기준이며 실제 역 도착 시각은 제공되지 않습니다."),
          div("집중 모드는 시간표를 기준으로 하며 실제 위치를 표시하지 않습니다."),
          div("열차 지연과 좌석은 코레일에서, 셔틀 잔여석은 예약 사이트에서 확인하세요.")),
        uiOutput("origin"),"부산대학교 밀양캠퍼스 학생 프로젝트 · 대학 공식 서비스가 아닙니다.")))
}
server <- function(input,output,session) {
  mode <- if(Sys.getenv("MLINK_MODE")=="test") "test" else "service"
  initial <- rounded_now()
  day <- reactive({
    v <- input$ride_day
    if(is.null(v)) return(local_date(initial))
    validate(need(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$",v),"이용 날짜를 선택하세요."))
    value <- as.Date(v,format="%Y-%m-%d")
    validate(need(!is.na(value),"날짜를 확인하세요."))
    value
  })
  refresh <- reactiveVal(0)
  observeEvent(input$go,{refresh(refresh()+1);session$sendCustomMessage("focusResult",TRUE)})
  observeEvent(input$resetwait,{updateNumericInput(session,"walk",value=5);updateNumericInput(session,"buffer",value=5)})
  observeEvent(input$reset,{
    t <- rounded_now()
    session$sendCustomMessage("setDay",format(local_date(t)))
    updateRadioButtons(session,"dir",selected="등교")
    updateRadioButtons(session,"station",selected="전체")
    updateRadioButtons(session,"basis",selected="출발")
    updateSelectInput(session,"time",selected=hm(t))
    updateSelectInput(session,"manual",selected="자동")
    updateSelectInput(session,"priority",selected=priorities[1])
    updateNumericInput(session,"walk",value=5);updateNumericInput(session,"buffer",value=5)
  })
  now <- reactive({invalidateLater(30000,session);Sys.time()})
  cal <- reactive(pick_type(day(),req(input$manual)))
  shuttle <- reactive(shuttle_day(day(),req(input$dir)))
  output$daytag <- renderUI({
    label <- if(cal()$conflict) "시내버스 시간표 확인 필요" else paste(cal()$type,"시간표 적용")
    status <- if(nrow(shuttle())) {
      if(nzchar(attr(shuttle(),"notice"))) "셔틀 기본표" else "셔틀 운행일"
    } else if(cal()$conflict) "셔틀 확인 필요" else "셔틀 미운행"
    span(label,span(class="status-sep",`aria-hidden`="true","·"),status)
  })
  output$setting <- renderText({
    w <- c(input$walk,input$buffer)
    if(length(w)!=2L || any(!is.finite(w)))return("밀양역 환승시간 설정")
    paste0("밀양역 환승 ",sum(w),"분  ·  이동 ",w[1],"분 + 여유 ",w[2],"분")
  })
  buses <- reactive(bus_day(day(),req(input$dir),req(input$manual)))
  rail <- reactive({
    refresh()
    invalidateLater(1800000,session)
    station_trains(day(),req(input$dir),req(input$station),mode)
  })
  settings <- reactive({
    w <- c(input$walk,input$buffer)
    validate(need(length(w)==2L && all(is.finite(w) & w==floor(w) & w>=0 & w<=120),"환승시간은 0~120분 사이 정수로 입력하세요."))
    req(input$priority)
  })
  plan <- reactive({
    settings()
    # 오늘은 이미 출발한 첫 교통편을 후보에서 제외한다.
    at <- if(day()==today() && mode=="service") now() else NULL
    search_plan(buses(),rail(),day(),input$dir,input$station,input$basis,req(input$time),
                input$walk,input$buffer,mode,at,input$priority)
  })
  output$notice <- renderUI({
    p <- plan()
    msg <- c(if(mode=="test") "시험 모드 · 가상 열차를 사용합니다. 실제 탑승에 이용하지 마세요.",
             if(day()<today()) "지난 날짜의 시간표입니다.",
             if(mode=="service" && rail()$status!="ok") rail()$stamp,
             if(p$priority==priorities[2] && !p$by_fare) "총액을 비교할 수 있는 일정이 두 개 미만이어서 시간순으로 추천합니다." else
             if(p$by_fare && p$has_missing) "총액 미확인 일정은 요금 비교에서 제외하고 확인된 일정 뒤에 둡니다.")
    tagList(if(length(msg))div(class="alert",paste(msg,collapse=" ")),
      div(class="compare-note",strong("승하차 장소가 달라요.")," ",comparison_notice(),
          if(nzchar(p$shuttle_notice))div(class="service-note",p$shuttle_notice) else
          if(!any(p$choices$kind=="shuttle")) div(class="service-note","희망 시각에 맞는 셔틀이 없습니다.")))
  })
  output$itineraries <- renderUI({
    p <- plan()
    if(cal()$conflict) return(div(class="panel empty",ico("clock"),h2("버스 시간표를 직접 선택하세요"),cal()$note))
    if(!nrow(p$recommended)) return(div(class="panel empty",ico("clock"),h2("조건에 맞는 통학 일정이 없습니다"),
       if(!nrow(rail()$trains)) rail()$stamp else "막차와 환승 여유를 확인하거나 날짜와 희망 시각을 바꿔 보세요.",
       tags$a(href="#schedule","전체 시간표 보기 ↓")))
    clock <- if(any(head(p$choices$kind,2L)=="shuttle")) now() else NULL
    tagList(card(p,p$recommended,TRUE,clock),
      if(nrow(p$following)) card(p,p$following,FALSE,clock) else div(class="panel nonext","다음 통학 일정이 없습니다."))
  })
  output$timetable_note <- renderText(paste(day(),input$dir,switch(input$table,버스=cal()$type,셔틀="학교 셔틀버스",기차=if(input$station=="전체")"부산역·구포역" else input$station)))
  output$upcoming <- renderUI({
    b <- buses()
    if(input$table=="기차") return(span(class="soft",rail()$stamp))
    if(input$table=="셔틀")return(shuttle_info(shuttle(),input$dir))
    if(!nrow(b)) return("게시된 운행편 없음")
    if(cal()$conflict) return(cal()$note)
    b <- b[which(b$verified),,drop=FALSE]
    if(!nrow(b)) return("검증된 운행편이 없습니다.")
    valid <- b$dep>=now()
    left <- if(day()<today())"지난 운행일" else if(day()>today()) paste("선택 날짜",nrow(b),"편") else if(!any(valid))"막차 출발 시각이 지났습니다." else {
      n <- which(valid)[1]; paste("다음 버스",hm(b$dep[n]),"·",bus_name(b[n,]),"·",ceiling(mins(b$dep[n],now())),"분 후")
    }
    div(class="up",strong(left),span(paste("첫차",hm(b$dep[1]),"· 막차",hm(tail(b$dep,1)),"· 시간표 기준 출발 예정 시각")))
  })
  output$timetable <- renderUI({
    if(input$table=="버스") {
      if(!cal()$conflict) bus_table(buses(),input$dir)
    } else if(input$table=="셔틀")shuttle_table(shuttle()) else train_table(rail()$trains,day())
  })
  # 캠퍼스 소식(Claude 4c1461): 첫 화면을 보낸 뒤 가져온다. 학교 서버가 느려도 일정 계산이 늦어지지 않는다.
  feed_ready <- reactiveVal(FALSE)
  session$onFlushed(function() feed_ready(TRUE), once=TRUE)
  output$campus <- renderUI({
    req(feed_ready())
    feed_ui(feed_fetch_all(cache_dir=file.path(tempdir(),"mlink-feed")))
  })
  output$origin <- renderUI(div(tags$a(href=cfg$bus_url,target="_blank","밀양시 버스 시간표")," 확인 ",cfg$checked,
          " · ",tags$a(href=commute$notice,target="_blank","부산대 셔틀 공지")," · ",
          tags$a(href=commute$city_fare_source,target="_blank","시내버스 성인 카드 기준"),
          " · ",rail()$stamp," · ",tags$a(href="https://www.data.go.kr/data/15098552/openapi.do",target="_blank","TAGO 열차정보")))
}
shinyApp(ui,server)
