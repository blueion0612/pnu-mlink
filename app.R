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
              tags$link(rel="stylesheet",href="style.css"),tags$script(src="app.js",defer=NA)),
    div(class="top", div(class="wrap mast",div(class="logo",HTML(mark),"PNU M:LINK"),
      div(class="tagline","부산과 밀양을 잇다."),div(id="clock",date_stamp(Sys.time())))),
    tags$main(class="wrap", div(class="headline",
      div(tags$h1("밀양캠퍼스 통학 플래너"),uiOutput("daytag",inline=TRUE)),
      tags$img(src="landscape.svg",alt="",class="panorama")),
      div(class="layout",
        div(class="panel formpanel",div(class="rowtitle",h2("통학 조건"),actionButton("reset","초기화")),
          segment("dir","이동 방향",c("등교","하교")),
          segment("station","이용 역",stations),
          tags$label("이용 날짜",`for`="day"),tags$input(type="date",id="day",class="day",value=format(local_date(start))),
          segment("basis","검색 기준",setNames(c("출발","도착"),c("출발시간 기준","도착시간 기준"))),
          div(class="pair",selectInput("time","희망 시각",slots,hm(start),selectize=FALSE),
              selectInput("manual","버스 시간표",c("자동",types),selectize=FALSE)),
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
          segment("table","교통편 선택",c("버스","기차")),uiOutput("upcoming"),uiOutput("timetable")),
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
    updateNumericInput(session,"walk",value=5);updateNumericInput(session,"buffer",value=5)
  })
  now <- reactive({invalidateLater(30000,session);Sys.time()})
  cal <- reactive(pick_type(day(),req(input$manual)))
  output$daytag <- renderUI(tagList(span(class="badge",if(cal()$conflict)"시간표 확인 필요" else cal()$type),span(class="soft",cal()$note)))
  output$setting <- renderText(paste0("환승 설정  ·  이동 ",input$walk,"분 + 여유 ",input$buffer,"분"))
  buses <- reactive(bus_day(day(),req(input$dir),req(input$manual)))
  rail <- reactive({
    refresh()
    invalidateLater(1800000,session)
    get_trains(day(),req(input$dir),req(input$station),req(input$mode))
  })
  settings <- reactive({
    w <- c(input$walk,input$buffer)
    validate(need(length(w)==2L && all(is.finite(w) & w==floor(w) & w>=0 & w<=120),"환승시간은 0~120분 사이 정수로 입력하세요."))
    list(day(),input$dir,input$station,input$basis,input$time,input$walk,input$buffer,input$mode,input$manual,refresh())
  })
  build <- function(station, trains) {
    settings()
    # 오늘은 이미 출발한 첫 교통편을 후보에서 제외한다.
    at <- if(day()==today() && input$mode=="service") now() else NULL
    search_plan(buses(),trains,day(),input$dir,station,input$basis,req(input$time),
                input$walk,input$buffer,input$mode,at)
  }
  plan <- reactive(build(input$station,rail()))
  output$notice <- renderUI({
    if(input$mode=="test") return(div(class="alert","시험 모드 · 가상 열차를 사용합니다. 실제 탑승에 이용하지 마세요."))
    msg <- c(if(day()<today()) "지난 날짜의 시간표입니다.",
             if(rail()$status!="ok") rail()$stamp,
             if(input$dir=="하교") "하교 소요시간은 학교 출발부터 밀양역발까지의 차이입니다. 역환승 편은 제외했습니다.")
    if(length(msg)) div(class="alert",paste(msg,collapse=" "))
  })
  output$itineraries <- renderUI({
    p <- plan()
    if(cal()$conflict) return(div(class="panel empty",ico("clock"),h2("버스 시간표를 직접 선택하세요"),cal()$note))
    if(!nrow(p$recommended)) return(div(class="panel empty",ico("clock"),h2("조건에 맞는 통학 일정이 없습니다"),
       if(!nrow(rail()$trains)) rail()$stamp else "막차와 환승 여유를 확인하거나 날짜와 희망 시각을 바꿔 보세요.",
       tags$a(href="#schedule","전체 시간표 보기 ↓")))
    tagList(card(p,p$recommended,TRUE),
      if(nrow(p$following)) card(p,p$following,FALSE) else div(class="panel nonext","다음 통학 일정이 없습니다."))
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
    lapply(list(plan(),v$data),function(p)div(class="mini",strong(p$station),
      if(nrow(p$recommended)) paste(when(p$recommended$departure,p$day),"→",when(p$recommended$arrival,p$day),
                                   "·",p$recommended$duration_min,"분") else "조회 가능한 일정 없음"))
  })
  output$timetable_note <- renderText(paste(day(),input$dir,if(input$table=="버스") cal()$type else input$station))
  output$upcoming <- renderUI({
    b <- buses()
    if(input$table=="기차") return(span(class="soft",rail()$stamp))
    if(!nrow(b)) return("게시된 운행편 없음")
    if(cal()$conflict) return(cal()$note)
    b <- b[which(b$verified),,drop=FALSE]
    if(!nrow(b)) return("검증된 운행편이 없습니다.")
    valid <- b$dep>=now()
    left <- if(day()<today())"지난 운행일" else if(!any(valid))"막차 출발 시각이 지났습니다." else {
      n <- which(valid)[1]; paste("다음 버스",hm(b$dep[n]),"·",bus_name(b[n,]),"·",ceiling(mins(b$dep[n],now())),"분 후")
    }
    div(class="up",strong(left),span(paste("첫차",hm(b$dep[1]),"· 막차",hm(tail(b$dep,1)),"· 게시 시간표 기준")))
  })
  output$timetable <- renderUI({
    if(input$table=="버스") {
      if(!cal()$conflict) bus_table(buses(),input$dir)
    } else train_table(rail()$trains,day())
  })
  output$origin <- renderUI(div(tags$a(href=cfg$bus_url,target="_blank","밀양시 버스 시간표")," 확인 ",cfg$checked,
          " · ",rail()$stamp," · ",tags$a(href="https://www.data.go.kr/data/15098552/openapi.do",target="_blank","TAGO 열차정보"),
          " · 실시간 지연과 좌석은 코레일에서 확인하세요."))
}
shinyApp(ui,server)
