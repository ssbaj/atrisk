.fmt <- function(x) format(x, digits = 6)

.summary_lines <- function(s) c(
  paste0("표본 수(n): ", s$n), paste0("평균(Mean): ", .fmt(s$mean)),
  paste0("표준편차(Std): ", .fmt(s$std)), paste0("왜도(Skewness): ", .fmt(s$skewness)),
  paste0("첨도(Excess Kurtosis): ", .fmt(s$kurtosis)), "",
  sprintf("1%%: %s   5%%: %s   10%%: %s", .fmt(s$p1), .fmt(s$p5), .fmt(s$p10)),
  sprintf("90%%: %s   95%%: %s   99%%: %s", .fmt(s$p90), .fmt(s$p95), .fmt(s$p99)))

.params_str <- function(p) paste(names(p), signif(unlist(p), 4), sep = "=", collapse = ", ")

.num_or_null <- function(x) if (is.null(x) || is.na(x)) NULL else x

plot_generated <- function(g) {
  full <- g$full
  xr <- range(full); if (xr[1] == xr[2]) xr <- xr + c(-1, 1)
  edges <- seq(xr[1], xr[2], length.out = 41)
  h <- hist(full, breaks = edges, plot = FALSE)
  keep <- (is.null(g$a) | h$mids >= (if (is.null(g$a)) -Inf else g$a)) &
    (is.null(g$b) | h$mids <= (if (is.null(g$b)) Inf else g$b))
  xs <- if (g$dist$discrete) seq(floor(xr[1]), ceiling(xr[2])) else seq(xr[1], xr[2], length.out = 300)
  ys <- g$dist$d(xs)
  hd <- ifelse(keep, h$density, 0)
  plot(NA, xlim = xr, ylim = c(0, max(hd, ys, na.rm = TRUE) * 1.05), xlab = "", ylab = "density",
       main = g$label)
  rect(h$breaks[-length(h$breaks)], 0, h$breaks[-1], hd, col = "#4682B4D9", border = "#4682B4")
  lines(xs, ys, col = "red", lwd = 2)
  legend("topright", "이론적 분포", col = "red", lwd = 2, bty = "n")
}

plot_corr <- function(res) {
  A <- res$achieved; k <- nrow(A); nm <- colnames(res$data)
  op <- par(mar = c(6, 6, 3, 1)); on.exit(par(op))
  image(seq_len(k), seq_len(k), t(A[k:1, ]), zlim = c(-1, 1), col = hcl.colors(50, "RdBu", rev = TRUE),
        axes = FALSE, xlab = "", ylab = "", main = "생성된 변수간 상관계수")
  axis(1, seq_len(k), nm, las = 2); axis(2, seq_len(k), rev(nm), las = 1)
  text(rep(seq_len(k), each = k), rep(seq_len(k), k), sprintf("%.2f", t(A[k:1, ])[cbind(rep(seq_len(k), each = k), rep(seq_len(k), k))]))
}

plot_fit <- function(x, fit) {
  hist(x, breaks = "FD", freq = FALSE, col = "#00000030", border = "white", main = fit$best$label, xlab = "")
  xs <- seq(min(x), max(x), length.out = 300)
  lines(xs, fit$best$dist$d(xs), col = "red", lwd = 2)
}

.fmt_matrix <- function(M, names) {
  dimnames(M) <- list(substr(names, 1, 8), substr(names, 1, 8))
  paste(capture.output(print(round(M, 3))), collapse = "\n")
}

# 결과를 R 전역환경에 저장. `made`(앱이 만든 이름)에 없는 기존 객체는 덮어쓰지 않는다.
.save_object <- function(name, value, made, envir = globalenv()) {
  name <- trimws(name)
  if (make.names(name) != name) stop("R 변수명으로 쓸 수 없는 이름입니다: ", name)
  if (exists(name, envir = envir, inherits = FALSE) && !name %in% made)
    stop("이미 있는 객체입니다. 다른 이름을 입력하세요: ", name)
  assign(name, value, envir = envir)
  union(made, name)
}

# "v" 또는 "df$v"를 찾아 한 컬럼 data.frame으로 돌려준다. 입력문을 eval하지 않는다.
.load_vector <- function(text, envir = globalenv()) {
  text <- trimws(text)
  p <- gsub("`", "", trimws(strsplit(text, "$", fixed = TRUE)[[1]]))
  if (!length(p) %in% 1:2 || !all(nzchar(p))) stop("Vector 이름 또는 df$변수 형태로 입력하세요.")
  x <- get0(p[1], envir = envir)
  if (length(p) == 2) x <- if (is.data.frame(x) && p[2] %in% names(x)) x[[p[2]]]
  if (!is.numeric(x) || !is.null(dim(x))) stop("숫자형 Vector를 찾을 수 없습니다: ", text)
  setNames(data.frame(as.numeric(x)), text)
}

#' Risk Simulation Toolkit Shiny 앱 실행
#' 대화형 세션에서는 콘솔을 막지 않고 실행되므로, 저장한 객체를 앱을 켠 채로 쓸 수 있다.
#' 종료하려면 반환값의 `$stop()`을 호출한다.
#' @param ... [shiny::startApp()] / [shiny::runApp()]에 전달할 인자
#' @export
run_atrisk <- function(...) {
  # Rscript는 바로 끝나 버리므로 대화형이 아니면 기존처럼 막고 실행한다.
  if (!interactive()) return(shiny::runApp(.atrisk_app(), ...))
  app <- shiny::startApp(.atrisk_app(), ...)
  message("앱 종료: app <- run_atrisk() 로 받은 뒤 app$stop()")
  invisible(app)
}

.atrisk_app <- function() {
  dist_names <- names(DIST_CONFIG)
  default_extra <- function(nm) switch(nm, df = 5, df1 = 5, df2 = 10, n = 10, p = 0.5, low = 0, high = 1, 0)

  ui <- shiny::navbarPage(
    "Risk Simulation Toolkit",
    shiny::tabPanel("① 분포 생성기",
      shiny::wellPanel(
        # Bootstrap collapse: 다시 펼칠 때 Shiny가 그래프를 새로 그린다.
        shiny::tags$button("예시 박스 접기/펼치기", type = "button", class = "btn btn-default",
                           `data-toggle` = "collapse", `data-target` = "#g_box", `aria-expanded` = "true"),
        shiny::actionButton("g_prev", "Previous Dist"),
        shiny::actionButton("g_next", "Next Dist"),
        shiny::div(id = "g_box", class = "collapse in",
          shiny::uiOutput("g_example"),
          # 예 1·2는 윗줄, 예 3·4는 아랫줄
          lapply(list(1:2, 3:4), function(row) shiny::fluidRow(lapply(row, function(i)
            shiny::column(6, shiny::uiOutput(paste0("g_case", i)),
                          shiny::plotOutput(paste0("g_case_plot", i), height = "200px"))))),
          shiny::helpText("공통: a~b 지정 시 범위 밖 값이 제거되어 자료수가 줄고 평균/표준편차도 달라짐. 예시 순서와 수치는 설명용 가정임."))),
      shiny::sidebarLayout(
        shiny::sidebarPanel(
          shiny::selectInput("g_dist", "분포 선택", dist_names),
          shiny::uiOutput("g_params"),
          shiny::numericInput("g_n", "자료수(n)", 1000, min = 2),
          shiny::numericInput("g_seed", "랜덤시드(선택)", NA),
          shiny::numericInput("g_a", "최소값 a(선택)", NA),
          shiny::numericInput("g_b", "최대값 b(선택)", NA),
          shiny::actionButton("g_go", "생성"), shiny::br(), shiny::br(),
          shiny::downloadButton("g_dl", "엑셀로 저장"),
          shiny::actionButton("g_vec", "벡터로 저장")),
        shiny::mainPanel(shiny::verbatimTextOutput("g_text"), shiny::plotOutput("g_plot")))),
    shiny::tabPanel("② 다변수 상관관계 생성기",
      shiny::fluidPage(
        shiny::fluidRow(
          shiny::column(2, shiny::numericInput("c_k", "변수 개수(2~15)", 3, 2, 15)),
          shiny::column(2, shiny::numericInput("c_n", "자료수(n)", 1000, 10)),
          shiny::column(2, shiny::numericInput("c_seed", "랜덤시드(선택)", NA))),
        shiny::actionButton("c_go", "생성"),
        shiny::downloadButton("c_dl", "엑셀로 저장"),
        shiny::actionButton("c_df", "데이터프레임으로 저장"),
        shiny::hr(style = "border-top: 2px dashed #999;"),
        shiny::uiOutput("c_tables"),
        shiny::verbatimTextOutput("c_text"), shiny::plotOutput("c_plot"))),
    shiny::tabPanel("③ 데이터 분포 적합",
      shiny::sidebarLayout(
        shiny::sidebarPanel(
          shiny::actionButton("f_vec", "Vector 불러오기"), shiny::hr(),
          shiny::fileInput("f_file", "엑셀 파일 불러오기", accept = c(".xlsx", ".xls")),
          shiny::selectInput("f_col", "변수 선택 (숫자형 컬럼)", character()),
          shiny::actionButton("f_go", "분포 적합 실행")),
        shiny::mainPanel(shiny::verbatimTextOutput("f_text"), shiny::plotOutput("f_plot")))))

  server <- function(input, output, session) {
    made <- character()
    # 이름은 버튼을 누르면 뜨는 창에서 받는다. 실패하면 창을 닫지 않는다.
    ask_name <- function(id, label, ok) shiny::showModal(shiny::modalDialog(
      shiny::textInput(id, label),
      footer = shiny::tagList(shiny::modalButton("취소"), shiny::actionButton(ok, "확인"))))
    save_as <- function(name, value) tryCatch({
      made <<- .save_object(name, value, made)
      shiny::removeModal()
      # 콘솔 명령 없이 생긴 객체라 RStudio Environment 창은 직접 새로 고쳐야 한다.
      if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
        rstudioapi::executeCommand("refreshEnvironment", quiet = TRUE)
      shiny::showNotification(paste("R 전역환경에 저장했습니다:", trimws(name)), type = "message")
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error"))

    # ---- ① 분포 생성 ----
    output$g_params <- shiny::renderUI({
      cfg <- DIST_CONFIG[[input$g_dist]]
      shiny::tagList(
        if ("mean" %in% cfg$needs) shiny::numericInput("g_mean", "평균", 0),
        if ("std" %in% cfg$needs) shiny::numericInput("g_std", "표준편차", 1),
        lapply(cfg$extra, function(e) shiny::numericInput(paste0("g_x_", e), e, default_extra(e))))
    })
    # 예시 박스는 아래 "분포 선택"과 연동하지 않고 Previous/Next Dist로만 넘긴다.
    ex_i <- shiny::reactiveVal(1)
    shiny::observeEvent(input$g_next, ex_i(ex_i() %% length(dist_names) + 1))
    shiny::observeEvent(input$g_prev, ex_i((ex_i() - 2) %% length(dist_names) + 1))
    ex_dist <- shiny::reactive(dist_names[ex_i()])
    output$g_example <- shiny::renderUI({
      e <- DIST_EXAMPLES[[ex_dist()]]
      shiny::tagList(
        shiny::h4(sprintf("%s (%d/%d)", ex_dist(), ex_i(), length(dist_names))),
        shiny::p(shiny::strong("특징: "), e$feature),
        shiny::p(shiny::strong("사용: "), e$use),
        shiny::p(shiny::strong("주의: "), e$note))
    })
    lapply(1:4, function(i) {
      output[[paste0("g_case", i)]] <- shiny::renderUI({
        x <- DIST_EXAMPLES[[ex_dist()]]$cases[[i]]
        shiny::p(shiny::strong(paste0("예 ", i, ". ", x$example)), shiny::br(), .example_inputs(x))
      })
      output[[paste0("g_case_plot", i)]] <- shiny::renderPlot(plot_example(ex_dist(), i))
    })
    gen <- shiny::eventReactive(input$g_go, {
      cfg <- DIST_CONFIG[[input$g_dist]]
      extra <- lapply(setNames(cfg$extra, cfg$extra), function(e) input[[paste0("g_x_", e)]])
      tryCatch(generate_distribution(input$g_dist, input$g_mean, input$g_std, input$g_n,
                                     .num_or_null(input$g_seed), .num_or_null(input$g_a),
                                     .num_or_null(input$g_b), extra),
               error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
    })
    shiny::observeEvent(input$g_vec, {
      if (!input$g_go) return(shiny::showNotification("먼저 '생성'을 실행하세요.", type = "warning"))
      shiny::req(gen())
      ask_name("g_vname", "Vector 이름", "g_vec_ok")
    })
    shiny::observeEvent(input$g_vec_ok, save_as(input$g_vname, gen()$data))
    output$g_text <- shiny::renderText({
      g <- gen(); shiny::req(g)
      paste(c(sprintf("[생성 분포]  %s  (R: %s)", g$label, DIST_CONFIG[[g$label]]$r_name),
              paste0("파라미터: ", .params_str(g$params)), "",
              sprintf("전체 생성 수: %d   잘라낸 후 남은 수: %d", length(g$full), length(g$data)),
              .summary_lines(g$summary)), collapse = "\n")
    })
    output$g_plot <- shiny::renderPlot({ g <- gen(); shiny::req(g); plot_generated(g) })
    output$g_dl <- shiny::downloadHandler("generated.xlsx", function(file) {
      g <- gen(); shiny::req(g)
      writexl::write_xlsx(list(data = data.frame(generated = g$data),
                               summary = as.data.frame(g$summary)), file)
    })

    # ---- ② 다변수 상관관계 ----
    output$c_tables <- shiny::renderUI({
      k <- input$c_k; shiny::req(k >= 2, k <= 15)
      rows <- lapply(seq_len(k), function(i) shiny::fluidRow(
        shiny::column(2, shiny::textInput(paste0("c_name", i), "이름", paste0("Var", i))),
        shiny::column(3, shiny::selectInput(paste0("c_dist", i), "분포", dist_names)),
        shiny::column(7, shiny::uiOutput(paste0("c_params", i)))))
      # 아래쪽 삼각형: j번째 변수의 줄에 V1 ~ V(j-1)과의 상관계수를 놓는다. 좁은 화면에서는 가로 스크롤.
      cors <- lapply(seq(2, k), function(j) shiny::div(style = "display: flex; gap: 12px;",
        lapply(seq_len(j - 1), function(i) shiny::div(style = "flex: none; width: 110px;",
          shiny::numericInput(paste0("c_r", i, "_", j), sprintf("V%d-V%d", i, j), 0, -1, 1, 0.1)))))
      shiny::tagList(shiny::h5("변수 설정 (이름 / 분포 / 분포별 입력값)"), rows,
                     shiny::h5("변수간 상관계수 (아래쪽 삼각형, 범위 -1~1)"),
                     shiny::div(style = "overflow-x: auto;", cors))
    })
    # 분포별 입력란은 ① 분포 생성기와 같은 구성(DIST_CONFIG의 needs/extra)
    lapply(1:15, function(i) output[[paste0("c_params", i)]] <- shiny::renderUI({
      shiny::req(input[[paste0("c_dist", i)]])
      cfg <- DIST_CONFIG[[input[[paste0("c_dist", i)]]]]
      field <- function(id, label, value) shiny::div(style = "flex: 1; max-width: 140px;",
        shiny::numericInput(id, label, value))
      shiny::div(style = "display: flex; gap: 12px;",
        if ("mean" %in% cfg$needs) field(paste0("c_mean", i), "평균", 0),
        if ("std" %in% cfg$needs) field(paste0("c_std", i), "표준편차", 1),
        lapply(cfg$extra, function(e) field(paste0("c_x", i, "_", e), e, default_extra(e))))
    }))
    cres <- shiny::eventReactive(input$c_go, {
      k <- input$c_k
      shiny::req(k >= 2, k <= 15)
      vars <- lapply(seq_len(k), function(i) {
        dist <- input[[paste0("c_dist", i)]]
        extra <- DIST_CONFIG[[dist]]$extra
        list(name = input[[paste0("c_name", i)]], dist = dist,
             mean = input[[paste0("c_mean", i)]], std = input[[paste0("c_std", i)]],
             extra = lapply(setNames(extra, extra), function(e) input[[paste0("c_x", i, "_", e)]]))
      })
      M <- diag(k)
      for (i in seq_len(k - 1)) for (j in seq(i + 1, k)) M[i, j] <- M[j, i] <- input[[paste0("c_r", i, "_", j)]]
      tryCatch(generate_correlated(vars, M, input$c_n, .num_or_null(input$c_seed)),
               error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
    })
    shiny::observeEvent(input$c_df, {
      if (!input$c_go) return(shiny::showNotification("먼저 '생성'을 실행하세요.", type = "warning"))
      shiny::req(cres())
      ask_name("c_dfname", "data.frame 이름", "c_df_ok")
    })
    shiny::observeEvent(input$c_df_ok, save_as(input$c_dfname, cres()$data))
    output$c_text <- shiny::renderText({
      r <- cres(); shiny::req(r); nm <- colnames(r$data)
      lines <- c("[변수별 요약 통계]", unlist(lapply(seq_along(nm), function(i) { s <- r$summary[[i]]
        c(sprintf("%-10s (dist=%-8s) mean=%s std=%s skew=%s kurt=%s", nm[i], r$dist_names[i],
                  signif(s$mean, 4), signif(s$std, 4), signif(s$skewness, 3), signif(s$kurtosis, 3)),
          sprintf("%-10s 1%%=%s 5%%=%s 10%%=%s 90%%=%s 95%%=%s 99%%=%s", "", signif(s$p1, 4), signif(s$p5, 4),
                  signif(s$p10, 4), signif(s$p90, 4), signif(s$p95, 4), signif(s$p99, 4)))})),
        "", "[목표 상관계수(입력값)]", .fmt_matrix(r$target, nm),
        "", "[생성 결과의 실제 상관계수(표본)]", .fmt_matrix(r$achieved, nm))
      paste(lines, collapse = "\n")
    })
    output$c_plot <- shiny::renderPlot({ r <- cres(); shiny::req(r); plot_corr(r) })
    output$c_dl <- shiny::downloadHandler("correlated.xlsx", function(file) {
      r <- cres(); shiny::req(r)
      writexl::write_xlsx(list(
        data = r$data,
        summary = cbind(variable = colnames(r$data), do.call(rbind, lapply(r$summary, as.data.frame))),
        correlation = cbind(variable = colnames(r$data), as.data.frame(r$achieved))), file)
    })

    # ---- ③ 분포 적합 ----
    # 엑셀 파일과 Vector 중 마지막에 불러온 것이 적합 대상
    fdata <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$f_file, {
      fdata(tryCatch(readxl::read_excel(input$f_file$datapath), error = function(e) {
        shiny::showNotification(paste("엑셀 파일을 읽을 수 없습니다:", conditionMessage(e)), type = "error"); NULL }))
    })
    shiny::observeEvent(input$f_vec, ask_name("f_vname", "Vector 이름 (또는 df$변수)", "f_vec_ok"))
    shiny::observeEvent(input$f_vec_ok, {
      tryCatch({ fdata(.load_vector(input$f_vname)); shiny::removeModal() },
               error = function(e) shiny::showNotification(conditionMessage(e), type = "error"))
    })
    shiny::observeEvent(fdata(), {
      num <- names(Filter(is.numeric, fdata()))
      if (!length(num)) shiny::showNotification("숫자형 컬럼이 없습니다.", type = "warning")
      shiny::updateSelectInput(session, "f_col", choices = num)
    })
    fres <- shiny::eventReactive(input$f_go, {
      shiny::req(fdata(), input$f_col)
      x <- na.omit(fdata()[[input$f_col]])
      tryCatch(c(fit_distribution(x), list(x = as.numeric(x))),
               error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
    })
    output$f_text <- shiny::renderText({
      f <- fres(); shiny::req(f); t <- f$table
      lines <- c(sprintf("[연속형 분포 적합 결과 - %d개 분포와 원자료 비교 (적률법)]", nrow(t)),
                 paste0("  최적합 분포: ", t$dist[1]), paste0("파라미터: ", t$params[1]),
                 paste0("적합 점수(SSE, 낮을수록 좋음): ", .fmt(t$sse[1])), "", .summary_lines(f$summary), "",
                 "[전체 비교 결과 - 적합도(SSE) 오름차순]",
                 sprintf("  %2d. %-28s SSE=%s  params=(%s)%s", t$rank, t$dist, .fmt(t$sse), t$params,
                         ifelse(t$rank == 1, " ★", "")))
      if (!is.null(f$discrete)) {
        lines <- c(lines, "", "[이산분포 후보 (정수형 데이터, SSE는 연속형과 직접 비교 불가)]",
                   if (length(f$discrete)) vapply(f$discrete, function(r)
                     sprintf("  %-32s params=(%s)  SSE=%s", r$label, .params_str(r$params), .fmt(r$score)), "")
                   else "  적합 가능한 이산분포 후보가 없습니다.",
                   "  ※ 초기하분포는 모집단 크기(M)를 데이터만으로 알 수 없어 자동적합에서 제외했습니다.")
      }
      paste(lines, collapse = "\n")
    })
    output$f_plot <- shiny::renderPlot({ f <- fres(); shiny::req(f); plot_fit(f$x, f) })
  }
  shiny::shinyApp(ui, server)
}
