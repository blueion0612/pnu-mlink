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
          segment("station","기차 이용 역",stations),
          tags$label("이용 날짜",`for`="day"),tags$input(type="date",id="day",class="day",value=format(local_date(start))),
          segment("basis","검색 기준",setNames(c("출발","도착"),c("출발시간 기준","도착시간 기준"))),
          div(class="pair",selectInput("time","희망 시각",slots,hm(start),selectize=FALSE),
              selectInput("manual","시내버스 시간표",c("자동",types),selectize=FALSE)),
          selectInput("priority","추천 기준",priorities,selectize=FALSE),
          tags$details(class="adjust",tags$summary(textOutput("setting",inline=TRUE)),
            div(class="pair",numericInput("walk","플랫폼 이동 (분)",5,0,120,1),
              numericInput("buffer","추가 여유 (분)",5,0,120,1)),
            actionButton("resetwait","기본 5분씩 복원")),
          actionButton("go","통학 일정 조회",class="mainbtn",icon=NULL),
          div(class="mode",segment("mode","자료 선택",setNames(c("service","test"),c("실제 조회","시험 모드")),
             if(Sys.getenv("MLINK_MODE")=="test") "test" else "service"))),
        div(class="right",
          uiOutput("notice"),
          div(id="results",`aria-live`="polite",uiOutput("itineraries")),
          div(class="panel guide",div(class="rowtitle",h2(ico("spark"),"AI 통학 가이드"),
             actionButton("generate","Gemini 안내 생성")),uiOutput("guidetext")),
          div(class="panel compare",div(class="rowtitle",h2("부산역과 구포역"),actionButton("both","두 역 비교")),uiOutput("comparison")))),
      div(id="schedule",class="panel schedule",div(class="rowtitle",h2("전체 시간표"),textOutput("timetable_note",inline=TRUE)),
          segment("table","교통편 선택",setNames(c("버스","기차","셔틀"),c("시내버스","기차","셔틀버스"))),uiOutput("upcoming"),uiOutput("timetable")),
      uiOutput("campus"),
      tags$footer(uiOutput("origin"),"부산대학교 밀양캠퍼스 학생 프로젝트 · 대학 공식 서비스가 아닙니다.")))
}
server <- function(input,output,session) {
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
    updateRadioButtons(session,"station",selected="부산역")
    updateRadioButtons(session,"basis",selected="출발")
    updateSelectInput(session,"time",selected=hm(t))
    updateSelectInput(session,"manual",selected="자동")
    updateSelectInput(session,"priority",selected=priorities[1])
    updateNumericInput(session,"walk",value=5);updateNumericInput(session,"buffer",value=5)
  })
  now <- reactive({invalidateLater(30000,session);Sys.time()})
  cal <- reactive(pick_type(day(),req(input$manual)))
  output$daytag <- renderUI(tagList(span(class="badge",if(cal()$conflict)"시간표 확인 필요" else cal()$type),span(class="soft",cal()$note)))
  output$setting <- renderText(paste0("기차 환승  ·  이동 ",input$walk,"분 + 여유 ",input$buffer,"분"))
  buses <- reactive(bus_day(day(),req(input$dir),req(input$manual)))
  rail <- reactive({
    refresh()
    invalidateLater(1800000,session)
    get_trains(day(),req(input$dir),req(input$station),req(input$mode))
  })
  settings <- reactive({
    w <- c(input$walk,input$buffer)
    validate(need(length(w)==2L && all(is.finite(w) & w==floor(w) & w>=0 & w<=120),"환승시간은 0~120분 사이 정수로 입력하세요."))
    list(day(),input$dir,input$station,input$basis,input$time,input$walk,input$buffer,input$mode,input$manual,req(input$priority),refresh())
  })
  build <- function(station, trains) {
    settings()
    # 오늘은 이미 출발한 첫 교통편을 후보에서 제외한다.
    at <- if(day()==today() && input$mode=="service") now() else NULL
    search_plan(buses(),trains,day(),input$dir,station,input$basis,req(input$time),
                input$walk,input$buffer,input$mode,at,input$priority)
  }
  plan <- reactive(build(input$station,rail()))
  output$notice <- renderUI({
    p <- plan()
    msg <- c(if(input$mode=="test") "시험 모드 · 가상 열차를 사용합니다. 실제 탑승에 이용하지 마세요.",
             if(day()<today()) "지난 날짜의 시간표입니다.",
             if(input$mode=="service" && rail()$status!="ok") rail()$stamp,
             if(p$priority==priorities[2] && !p$by_fare) "총액을 비교할 수 있는 일정이 두 개 미만이어서 시간순으로 추천합니다." else
             if(p$by_fare && p$has_missing) "총액 미확인 일정은 요금 비교에서 제외하고 확인된 일정 뒤에 둡니다.")
    tagList(if(length(msg))div(class="alert",paste(msg,collapse=" ")),
      div(class="compare-note",strong("승하차 장소가 달라요")," ",comparison_notice(input$station),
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
  identity_key <- reactive(digest::digest(list(settings(),plan()$recommended,plan()$following)))
  memo <- new.env(parent=emptyenv())
  chosen <- reactiveVal(NULL)
  compared <- reactiveVal(NULL)
  guide_data <- reactive({
    v <- compared()
    other <- if(!is.null(v) && identical(v$key,identity_key())) v$data
    facts_for(plan(),other=other)
  })
  observeEvent(input$generate,{
    p <- plan(); k <- digest::digest(guide_data())
    if(!nrow(p$recommended) || p$mode=="test") return()
    if(is.null(memo[[k]])) {
      withProgress(message="안내문을 검증하고 있습니다",value=.5,{
        memo[[k]] <- make_guide(guide_data(), model=cfg$gemini_model)
      })
    }
    chosen(list(key=k,answer=memo[[k]]))
    if(memo[[k]]$source=="R") memo[[k]] <- NULL
  })
  output$guidetext <- renderUI({
    p <- plan()
    if(!nrow(p$recommended)) return(tags$p("추천할 수 있는 교통편이 없어 안내를 생성하지 않았습니다."))
    if(p$mode=="test") return(tags$p("시험 모드에서는 외부 AI를 호출하지 않습니다."))
    ans <- chosen()
    generated <- !is.null(ans) && identical(ans$key,digest::digest(guide_data()))
    fallback <- paste(vapply(guide_choices(guide_data()),function(z) z[1],""),collapse=" ")
    txt <- if(generated) ans$answer$text else fallback
    label <- if(!generated) "R 계산 안내 · 요청할 때만 AI 호출" else if(ans$answer$source=="Gemini") "Gemini · R 검증 완료" else "AI 사용 불가 · R 계산 안내"
    tagList(tags$p(txt),span(class="soft",label))
  })
  observeEvent(input$both,{
    s <- setdiff(stations,input$station)
    other <- get_trains(day(),input$dir,s,input$mode)
    compared(list(key=identity_key(),data=build(s,other)))
  })
  output$comparison <- renderUI({
    v <- compared()
    if(is.null(v)||!identical(v$key,identity_key()))return(span(class="soft","같은 조건으로 두 역의 출발·도착 시각을 비교하세요."))
    tagList(span(class="soft","두 역 비교는 기차와 시내버스 환승편 기준입니다."),
      lapply(list(plan(),v$data),function(p){
        x <- best_rail(p)
        div(class="mini",strong(p$station),if(nrow(x))paste(when(x$departure,p$day),"→",when(x$arrival,p$day),
                   "·",x$duration_min,"분 ·",won(x$total_fare)) else "조회 가능한 환승 일정 없음")
      }))
  })
  output$timetable_note <- renderText(paste(day(),input$dir,switch(input$table,버스=cal()$type,셔틀="학교 셔틀버스",기차=input$station)))
  output$upcoming <- renderUI({
    b <- buses()
    if(input$table=="기차") return(span(class="soft",rail()$stamp))
    if(input$table=="셔틀")return(shuttle_info(shuttle_day(day(),input$dir),input$dir))
    if(!nrow(b)) return("게시된 운행편 없음")
    if(cal()$conflict) return(cal()$note)
    b <- b[which(b$verified),,drop=FALSE]
    if(!nrow(b)) return("검증된 운행편이 없습니다.")
    valid <- b$dep>=now()
    left <- if(day()<today())"지난 운행일" else if(day()>today()) paste("선택 날짜",nrow(b),"편") else if(!any(valid))"막차 출발 시각이 지났습니다." else {
      n <- which(valid)[1]; paste("다음 버스",hm(b$dep[n]),"·",bus_name(b[n,]),"·",ceiling(mins(b$dep[n],now())),"분 후")
    }
    div(class="up",strong(left),span(paste("첫차",hm(b$dep[1]),"· 막차",hm(tail(b$dep,1)),"· 게시 시간표 기준")))
  })
  output$timetable <- renderUI({
    if(input$table=="버스") {
      if(!cal()$conflict) bus_table(buses(),input$dir)
    } else if(input$table=="셔틀")shuttle_table(shuttle_day(day(),input$dir)) else train_table(rail()$trains,day())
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
          " · ",rail()$stamp," · ",tags$a(href="https://www.data.go.kr/data/15098552/openapi.do",target="_blank","TAGO 열차정보"),
          " · 실시간 지연과 좌석은 코레일에서 확인하세요."))
}
shinyApp(ui,server)
