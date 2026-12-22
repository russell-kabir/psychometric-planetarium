# =============================================================================
#  Tab 9 sub-tab — Cut-scores, ROC and Youden's J   カットオフ・ROC・ユーデンの J
#  A score is used to classify people against a criterion (e.g., FLCA as a
#  screen, a placement test against an oral interview). Youden's J = sens +
#  spec − 1 picks the cut-off where the ROC curve is furthest above chance.
#  Base R only. References: Youden (1950); Fluss et al. (2005); Perkins &
#  Schisterman (2006); Zweig & Campbell (1993); Ewald (2006); STARD 2015.
# =============================================================================

yj_sc <- list(
  flca = list(en = "FLCA as a screen for speaking avoidance", ja = "スピーキング回避のスクリーニングとしての FLCA",
    score = c("FLCA mean (1–5)", "FLCA 平均（1〜5）"), pos = c("avoids speaking (teacher observation)", "発話を回避（教員の観察）"),
    neg = c("participates", "参加する"), m0 = 2.8, s0 = .7, d = 1.0, sdr = 1, base = .25, dir = "high", lo = 1, hi = 5, res = 1 / 15,
    story_en = "Teachers observed which students repeatedly avoided speaking in an 8-week course. Could the FLCA, given in week 1, flag them early? Higher anxiety = flagged.",
    story_ja = "8週間の授業で、発話を繰り返し回避した学生を教員が観察した。第1週に実施した FLCA で、早い段階でその学生を見つけられるだろうか。不安が高いほど要注意。"),
  place = list(en = "Placement test → advanced speaking class", ja = "プレースメントテスト → 上級スピーキングクラス",
    score = c("Placement test (0–100)", "プレースメントテスト（0〜100）"), pos = c("B1+ on an oral interview", "口頭面接で B1 以上"),
    neg = c("below B1", "B1 未満"), m0 = 50, s0 = 12, d = 1.6, sdr = 1, base = .4, dir = "high", lo = 0, hi = 100, res = 1,
    story_en = "A written placement test decides who joins the advanced speaking class. The criterion is a CEFR B1+ rating on an oral interview. Where should the line be drawn?",
    story_ja = "筆記のプレースメントテストで上級スピーキングクラスに入る学生を決める。基準は口頭面接での CEFR B1 以上の評定。どこに線を引くべきか。"),
  wb = list(en = "Well-being screen: languishing students", ja = "ウェルビーイングのスクリーニング：ラングィッシングの学生",
    score = c("MHC-SF total (0–70)", "MHC-SF 合計（0〜70）"), pos = c("languishing (interview)", "ラングィッシング（面接）"),
    neg = c("not languishing", "ラングィッシングではない"), m0 = 45, s0 = 10, d = 1.5, sdr = 1.2, base = .12, dir = "low", lo = 0, hi = 70, res = 1,
    story_en = "Can a short well-being scale identify students a counsellor would judge to be languishing? Here a LOW score is the positive result, and positives are rare.",
    story_ja = "短いウェルビーイング尺度で、カウンセラーがラングィッシングと判断する学生を見つけられるか。ここでは得点が低いことが陽性で、陽性はまれである。"))

yj_sim <- function(sc, n, base, d, sdr, seed) {
  p <- yj_sc[[sc]]; set.seed(seed)
  n1 <- max(5, round(n * base)); n0 <- max(5, n - n1)
  z0 <- rnorm(n0); z1 <- rnorm(n1, if (p$dir == "high") d else -d, sdr)
  sc_ <- function(z) pmin(p$hi, pmax(p$lo, round((p$m0 + p$s0 * z) / p$res) * p$res))
  data.frame(score = c(sc_(z0), sc_(z1)), y = c(rep(0L, n0), rep(1L, n1)))
}

# ROC at every distinct cut-off. "high": positive if score >= c ; "low": positive if score <= c
yj_roc <- function(s, y, dir = "high") {
  if (dir == "low") s <- -s
  u <- sort(unique(s), decreasing = TRUE)
  P <- sum(y == 1); N <- sum(y == 0)
  tp <- vapply(u, function(c) sum(s[y == 1] >= c), 0); fp <- vapply(u, function(c) sum(s[y == 0] >= c), 0)
  sens <- tp / P; spec <- 1 - fp / N
  cut <- if (dir == "low") -u else u
  data.frame(cut = cut, sens = sens, spec = spec, J = sens + spec - 1, tp = tp, fp = fp, fn = P - tp, tn = N - fp)
}
yj_auc <- function(s, y, dir = "high") {
  if (dir == "low") s <- -s
  r <- rank(s); n1 <- sum(y == 1); n0 <- sum(y == 0)
  A <- (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  Q1 <- A / (2 - A); Q2 <- 2 * A^2 / (1 + A)
  se <- sqrt((A * (1 - A) + (n1 - 1) * (Q1 - A^2) + (n0 - 1) * (Q2 - A^2)) / (n1 * n0))   # Hanley & McNeil (1982)
  c(auc = A, lo = max(0, A - 1.96 * se), hi = min(1, A + 1.96 * se))
}
yj_best <- function(R) R[which.max(R$J), ]
yj_cost_best <- function(R, prev, cr) {   # cr = cost of a false negative / cost of a false positive
  ec <- cr * prev * (1 - R$sens) + (1 - prev) * (1 - R$spec)
  R[which.min(ec), ]
}
yj_at <- function(s, y, c, dir) {
  pos <- if (dir == "high") s >= c else s <= c
  tp <- sum(pos & y == 1); fp <- sum(pos & y == 0); fn <- sum(!pos & y == 1); tn <- sum(!pos & y == 0)
  sens <- tp / (tp + fn); spec <- tn / (tn + fp)
  list(tp = tp, fp = fp, fn = fn, tn = tn, sens = sens, spec = spec, J = sens + spec - 1, acc = (tp + tn) / length(y))
}
yj_ppv <- function(sens, spec, p) c(ppv = sens * p / (sens * p + (1 - spec) * (1 - p)), npv = spec * (1 - p) / (spec * (1 - p) + (1 - sens) * p))

youden_ui <- function() {
  nav_panel(L("Cut-scores & Youden's J", "カットオフとユーデンの J"), value = "youden",
    layout_sidebar(sidebar = sidebar(width = 320,
        rb("yj_src", L("Data", "データ"), c("sim", "upload"), c("Simulate a scenario", "Upload a CSV"), c("シナリオをシミュレーション", "CSV を読み込む")),
        conditionalPanel("input.yj_src == 'sim'",
          sel("yj_sc", L("Scenario", "シナリオ"), setNames(names(yj_sc), Lc(vapply(yj_sc, `[[`, "", "en"), vapply(yj_sc, `[[`, "", "ja")))),
          uiOutput("yj_story"),
          sliderInput("yj_n", L("Students", "学生数"), 40, 2000, 200, step = 20),
          sliderInput("yj_base", L("Share who are positive on the criterion", "基準で陽性の割合"), .05, .6, .25, step = .01),
          sliderInput("yj_d", L("Separation of the two groups (d)", "2群の分離（d）"), 0, 3, 1, step = .05),
          sliderInput("yj_sdr", L("SD of positives ÷ SD of negatives", "陽性群の SD ÷ 陰性群の SD"), .5, 2, 1, step = .05),
          actionButton("yj_new", L("New sample", "新しい標本"), class = "btn-sm")),
        conditionalPanel("input.yj_src == 'upload'",
          fileInput("yj_file", L("CSV: one row per person", "CSV：1行 = 1人"), accept = ".csv"),
          sel("yj_cs", L("Score column", "得点の列"), character(0)),
          sel("yj_cy", L("Criterion column (0/1 or two labels)", "基準の列（0/1 または2つのラベル）"), character(0)),
          uiOutput("yj_posval"),
          rb("yj_dir", L("A positive result is a…", "陽性とするのは…"), c("high", "low"), c("high score", "low score"), c("高い得点", "低い得点"), inline = TRUE)),
        tags$hr(),
        uiOutput("yj_cut_ui"),
        actionButton("yj_snap", L("Jump to the Youden-optimal cut-off", "ユーデン最適のカットオフへ"), class = "btn-sm btn-primary"),
        tags$hr(),
        div(class = "mini-label", L("Where the test will be used", "テストを使う場面")),
        sliderInput("yj_prev", L("Prevalence in that population", "その母集団での有病率（陽性率）"), .01, .7, .25, step = .01),
        sliderInput("yj_cr", L("A missed positive costs … × a false alarm", "陽性の見逃しのコスト ＝ 誤警報の … 倍"), .2, 10, 1, step = .1)),
      uiOutput("yj_tiles"),
      layout_columns(col_widths = c(6, 6),
        card(card_header(L("The two groups and the cut-off", "2つの群とカットオフ")), plotlyOutput("yj_dist", height = "320px")),
        card(card_header(L("ROC curve: Youden's J is the tallest vertical gap above chance", "ROC 曲線：ユーデンの J はチャンス線からの最も高い縦の隔たり")), plotlyOutput("yj_roc", height = "320px"))),
      layout_columns(col_widths = c(6, 6),
        card(card_header(L("J (and expected cost) at every cut-off", "各カットオフでの J（と期待コスト）")), plotlyOutput("yj_jcurve", height = "280px")),
        card(card_header(L("Classification at the current cut-off", "現在のカットオフでの分類")), uiOutput("yj_table"))),
      layout_columns(col_widths = c(6, 6),
        card(card_header(L("How stable is the 'optimal' cut-off?", "「最適」なカットオフはどれくらい安定しているか")), plotlyOutput("yj_boot", height = "250px", fill = FALSE), uiOutput("yj_boot_text")),
        card(card_header(L("Read this before you report a cut-off", "カットオフを報告する前に")), uiOutput("yj_notes"))),
      layout_columns(col_widths = c(6, 6),
        card(card_header(L("Base rates: 100 students in the population where the test will be used", "基準率：テストを使う母集団の学生 100 人")),
             plotlyOutput("yj_icons", height = "330px", fill = FALSE), uiOutput("yj_icon_text")),
        card(card_header(L("Signal detection: sensitivity d′ and criterion c at the current cut-off", "信号検出：現在のカットオフでの感度 d′ と判断基準 c")),
             plotlyOutput("yj_sdt", height = "280px", fill = FALSE), uiOutput("yj_sdt_text")))))
}

youden_server <- function(input, output, session, tt, lg) {
  sc <- reactive(yj_sc[[input$yj_sc %||% "flca"]])
  observeEvent(input$yj_sc, { p <- sc(); updateSliderInput(session, "yj_base", value = p$base); updateSliderInput(session, "yj_d", value = p$d)
    updateSliderInput(session, "yj_sdr", value = p$sdr); updateSliderInput(session, "yj_prev", value = p$base) }, ignoreInit = TRUE)
  output$yj_story <- renderUI({ p <- sc(); div(class = "prompt", P(p$story_en, p$story_ja)) })
  seed <- reactiveVal(1); observeEvent(input$yj_new, seed(seed() + 1))

  up <- reactive({ f <- input$yj_file; if (is.null(f)) return(NULL); tryCatch(utils::read.csv(f$datapath, check.names = FALSE), error = function(e) NULL) })
  observeEvent(up(), { d <- up(); req(d); num <- names(d)[vapply(d, is.numeric, TRUE)]; two <- names(d)[vapply(d, function(v) length(unique(stats::na.omit(v))) == 2, TRUE)]
    updateSelectInput(session, "yj_cs", choices = num, selected = num[1]); updateSelectInput(session, "yj_cy", choices = names(d), selected = if (length(two)) two[1] else names(d)[1]) })
  output$yj_posval <- renderUI({ d <- up(); req(d, input$yj_cy %in% names(d)); v <- sort(unique(as.character(stats::na.omit(d[[input$yj_cy]]))))
    sel("yj_pv", L("Value that means 'positive'", "「陽性」を表す値"), v, if ("1" %in% v) "1" else v[length(v)]) })

  dat <- reactive({
    if (identical(input$yj_src, "upload") && !is.null(up()) && isTRUE(input$yj_cs %in% names(up())) && isTRUE(input$yj_cy %in% names(up())) && !is.null(input$yj_pv)) {
      d <- up(); out <- data.frame(score = as.numeric(d[[input$yj_cs]]), y = as.integer(as.character(d[[input$yj_cy]]) == input$yj_pv))
      out <- out[is.finite(out$score) & !is.na(d[[input$yj_cy]]), ]
      validate(need(length(unique(out$y)) == 2, "The criterion needs both positive and negative cases"))
      list(d = out, dir = input$yj_dir %||% "high", lab = c(input$yj_cs, input$yj_cs), pos = c("positive", "陽性"), neg = c("negative", "陰性"), res = NULL, sim = FALSE)
    } else {
      p <- sc()
      list(d = yj_sim(input$yj_sc %||% "flca", input$yj_n %||% 200, input$yj_base %||% p$base, input$yj_d %||% p$d, input$yj_sdr %||% p$sdr, seed()),
           dir = p$dir, lab = p$score, pos = p$pos, neg = p$neg, res = p$res, sim = TRUE)
    }
  })
  roc <- reactive({ x <- dat(); yj_roc(x$d$score, x$d$y, x$dir) })
  best <- reactive(yj_best(roc()))
  cbest <- reactive(yj_cost_best(roc(), input$yj_prev %||% .25, input$yj_cr %||% 1))
  auc <- reactive({ x <- dat(); yj_auc(x$d$score, x$d$y, x$dir) })

  output$yj_cut_ui <- renderUI({
    x <- dat(); r <- range(x$d$score); st <- if (is.null(x$res)) signif(diff(r) / 200, 2) else if (x$res < 1) .01 else x$res
    sliderInput("yj_cut", L(sprintf("Cut-off (%s %s c → positive)", if (x$dir == "high") "score ≥" else "score ≤", ""), sprintf("カットオフ（得点 %s c → 陽性）", if (x$dir == "high") "≥" else "≤")),
                min = r[1], max = r[2], value = best()$cut, step = st)
  })
  observeEvent(input$yj_snap, updateSliderInput(session, "yj_cut", value = best()$cut))
  cut <- reactive({ c <- input$yj_cut; R <- roc(); r <- range(dat()$d$score)
    if (is.null(c) || c < r[1] - 1e-9 || c > r[2] + 1e-9) best()$cut else R$cut[which.min(abs(R$cut - c))] })   # snap to an observed score
  cur <- reactive({ x <- dat(); yj_at(x$d$score, x$d$y, cut(), x$dir) })

  output$yj_tiles <- renderUI({
    x <- dat(); b <- best(); a <- auc(); k <- cur(); pv <- yj_ppv(k$sens, k$spec, input$yj_prev %||% .25); cb_ <- cbest()
    f <- function(v, d = 2) sub("^(-?)0\\.", "\\1.", formatC(v, format = "f", digits = d))
    div(class = "yj-tiles",
      div(class = "stat", div(class = "stat-v", f(a["auc"])), div(class = "stat-l", L(sprintf("AUC, 95%% CI [%s, %s]", f(a["lo"]), f(a["hi"])), sprintf("AUC、95%% CI [%s, %s]", f(a["lo"]), f(a["hi"]))))),
      div(class = "stat", div(class = "stat-v", f(b$J)), div(class = "stat-l", L(sprintf("max J at c = %s", format(round(b$cut, 3))), sprintf("最大の J（c = %s）", format(round(b$cut, 3)))))),
      div(class = "stat stat-cur", div(class = "stat-v", f(k$J)), div(class = "stat-l", L(sprintf("J at your cut-off (c = %s)", format(round(cut(), 3))), sprintf("あなたのカットオフでの J（c = %s）", format(round(cut(), 3)))))),
      div(class = "stat", div(class = "stat-v", sprintf("%s / %s", f(k$sens), f(k$spec))), div(class = "stat-l", L("sensitivity / specificity", "感度 / 特異度"))),
      div(class = "stat", div(class = "stat-v", sprintf("%s / %s", f(pv["ppv"]), f(pv["npv"]))), div(class = "stat-l", L("PPV / NPV at that prevalence", "その有病率での PPV / NPV"))),
      div(class = "stat stat-cost", div(class = "stat-v", format(round(cb_$cut, 3))), div(class = "stat-l", L("cost-optimal cut-off", "コスト最適のカットオフ"))))
  })

  output$yj_dist <- renderPlotly({
    x <- dat(); d <- x$d; c <- cut()
    br <- pretty(range(d$score), 30)
    h <- function(v) { hh <- graphics::hist(v, breaks = br, plot = FALSE); hh$density / max(1e-9, max(hh$density)) }
    mids <- (br[-1] + br[-length(br)]) / 2
    h0 <- graphics::hist(d$score[d$y == 0], breaks = br, plot = FALSE)$counts; h1 <- graphics::hist(d$score[d$y == 1], breaks = br, plot = FALSE)$counts
    plot_ly() |>
      add_bars(x = mids, y = h0, name = tt(x$neg[1], x$neg[2]), marker = list(color = "rgba(139,147,165,.55)")) |>
      add_bars(x = mids, y = h1, name = tt(x$pos[1], x$pos[2]), marker = list(color = "rgba(217,84,44,.6)")) |>
      layout(barmode = "overlay", bargap = .02, xaxis = list(title = tt(x$lab[1], x$lab[2])), yaxis = list(title = tt("students", "学生数")),
             shapes = list(list(type = "line", x0 = c, x1 = c, yref = "paper", y0 = 0, y1 = 1, line = list(color = "#1d2230", width = 3)),
                           list(type = "rect", xref = "x", yref = "paper", x0 = if (x$dir == "high") c else min(br), x1 = if (x$dir == "high") max(br) else c, y0 = 0, y1 = 1,
                                fillcolor = "rgba(18,135,122,.07)", line = list(width = 0))),
             annotations = list(list(x = c, y = 1.04, yref = "paper", text = tt("flagged →", "陽性と判定 →"), showarrow = FALSE, xanchor = if (x$dir == "high") "left" else "right", font = list(size = 11, color = "#12877a"))),
             legend = list(orientation = "h", y = -.3)) |> pl_clean()
  })

  output$yj_roc <- renderPlotly({
    R <- roc(); b <- best(); k <- cur(); cb_ <- cbest()
    fpr <- c(0, 1 - R$spec, 1); tpr <- c(0, R$sens, 1)
    plot_ly() |>
      add_lines(x = c(0, 1), y = c(0, 1), line = list(color = "#c9c3b6", dash = "dot"), name = tt("chance", "チャンス"), hoverinfo = "none") |>
      add_lines(x = fpr, y = tpr, line = list(color = pal$blue, width = 3, shape = "hv"), name = "ROC", hoverinfo = "x+y") |>
      add_segments(x = 1 - b$spec, xend = 1 - b$spec, y = 1 - b$spec, yend = b$sens, line = list(color = pal$gold, width = 4), name = sprintf("J = %.2f", b$J)) |>
      add_markers(x = 1 - b$spec, y = b$sens, marker = list(size = 13, color = pal$gold, line = list(color = "#fff", width = 2)), name = tt("Youden-optimal", "ユーデン最適")) |>
      add_markers(x = 1 - cb_$spec, y = cb_$sens, marker = list(size = 12, symbol = "diamond", color = pal$purple), name = tt("cost-optimal", "コスト最適")) |>
      add_markers(x = 1 - k$spec, y = k$sens, marker = list(size = 12, symbol = "x", color = "#1d2230"), name = tt("your cut-off", "あなたのカットオフ")) |>
      layout(xaxis = list(title = tt("1 − specificity (false-alarm rate)", "1 − 特異度（誤警報率）"), range = c(0, 1)),
             yaxis = list(title = tt("sensitivity (hit rate)", "感度（的中率）"), range = c(0, 1)), legend = list(orientation = "h", y = -.35)) |> pl_clean()
  })

  output$yj_jcurve <- renderPlotly({
    R <- roc(); prev <- input$yj_prev %||% .25; cr <- input$yj_cr %||% 1
    ec <- cr * prev * (1 - R$sens) + (1 - prev) * (1 - R$spec)
    o <- order(R$cut)
    plot_ly() |>
      add_lines(x = R$cut[o], y = R$J[o], name = "J", line = list(color = pal$gold, width = 3, shape = "hv")) |>
      add_lines(x = R$cut[o], y = R$sens[o], name = tt("sensitivity", "感度"), line = list(color = pal$red, width = 1.5, dash = "dot", shape = "hv")) |>
      add_lines(x = R$cut[o], y = R$spec[o], name = tt("specificity", "特異度"), line = list(color = "#8b93a5", width = 1.5, dash = "dot", shape = "hv")) |>
      add_lines(x = R$cut[o], y = ec[o], name = tt("expected cost", "期待コスト"), yaxis = "y2", line = list(color = pal$purple, width = 2, shape = "hv")) |>
      layout(xaxis = list(title = tt("cut-off", "カットオフ")), yaxis = list(title = "", range = c(0, 1)),
             yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, title = tt("cost", "コスト")),
             shapes = list(list(type = "line", x0 = cut(), x1 = cut(), yref = "paper", y0 = 0, y1 = 1, line = list(color = "#1d2230", width = 2))),
             legend = list(orientation = "h", y = -.35), margin = list(r = 50)) |> pl_clean()
  })

  output$yj_table <- renderUI({
    x <- dat(); k <- cur()
    tagList(tags$table(class = "table table-sm yj-cm",
      tags$thead(tags$tr(tags$th(""), tags$th(L(paste("Criterion:", x$pos[1]), paste0("基準：", x$pos[2]))), tags$th(L(paste("Criterion:", x$neg[1]), paste0("基準：", x$neg[2]))))),
      tags$tbody(
        tags$tr(tags$th(L("Test: flagged", "テスト：陽性")), tags$td(class = "cm-tp", k$tp, tags$small(L(" true positives", " 真陽性"))), tags$td(class = "cm-fp", k$fp, tags$small(L(" false alarms", " 偽陽性")))),
        tags$tr(tags$th(L("Test: not flagged", "テスト：陰性")), tags$td(class = "cm-fn", k$fn, tags$small(L(" missed", " 偽陰性"))), tags$td(class = "cm-tn", k$tn, tags$small(L(" true negatives", " 真陰性")))))),
      div(class = "eq", HTML(sprintf("J = sensitivity + specificity − 1 = %.3f + %.3f − 1 = <b>%.3f</b>", k$sens, k$spec, k$J))),
      P(sprintf("Accuracy %.1f%% in this sample. Accuracy depends on the base rate; J does not, because it averages the two error rates (Youden, 1950).", 100 * k$acc),
        sprintf("この標本での正解率は %.1f%%。正解率は基準率に左右されるが、J は2つの誤り率を平均するので左右されない（Youden, 1950）。", 100 * k$acc), cls = "small-note"))
  })

  boot <- reactive({
    x <- dat(); d <- x$d; set.seed(7)
    i1 <- which(d$y == 1); i0 <- which(d$y == 0)
    cuts <- replicate(300, { s <- c(sample(i1, replace = TRUE), sample(i0, replace = TRUE)); yj_best(yj_roc(d$score[s], d$y[s], x$dir))$cut })
    val <- if (x$sim) {
      v <- yj_sim(input$yj_sc %||% "flca", input$yj_n %||% 200, input$yj_base %||% .25, input$yj_d %||% 1, input$yj_sdr %||% 1, seed() + 1000)
      yj_at(v$score, v$y, best()$cut, x$dir)$J
    } else {   # split-half: choose on one half, evaluate on the other, swap, average
      set.seed(9); h <- sample(rep(1:2, length.out = nrow(d)))
      mean(vapply(1:2, function(k) { a <- d[h == k, ]; b <- d[h != k, ]; yj_at(b$score, b$y, yj_best(yj_roc(a$score, a$y, x$dir))$cut, x$dir)$J }, 0))
    }
    list(cuts = cuts, ci = stats::quantile(cuts, c(.025, .975)), val = val)
  })
  output$yj_boot <- renderPlotly({
    b <- boot()
    plot_ly(x = b$cuts, type = "histogram", nbinsx = 30, marker = list(color = "rgba(227,161,39,.6)", line = list(color = "#fff", width = 1)), name = "boot") |>
      layout(xaxis = list(title = tt("Youden-optimal cut-off in 300 bootstrap samples", "300個のブートストラップ標本でのユーデン最適カットオフ")), yaxis = list(title = ""),
             shapes = list(list(type = "line", x0 = best()$cut, x1 = best()$cut, yref = "paper", y0 = 0, y1 = 1, line = list(color = "#1d2230", width = 2))), showlegend = FALSE) |> pl_clean()
  })
  output$yj_boot_text <- renderUI({
    b <- boot(); x <- dat()
    P(sprintf("95%% bootstrap interval for the cut-off: %s to %s. J was %.2f in the sample used to choose the cut-off, but %.2f %s. The 'optimal' cut-off is fitted to this sample, so its J is optimistic (Ewald, 2006).",
              format(signif(b$ci[1], 4)), format(signif(b$ci[2], 4)), best()$J, b$val, if (x$sim) "in a fresh sample from the same population" else "under split-half cross-validation"),
      sprintf("カットオフの95%%ブートストラップ区間：%s〜%s。J は、カットオフを選んだ標本では %.2f だったが、%s では %.2f だった。「最適」なカットオフはこの標本に合わせたものなので、その J は楽観的である（Ewald, 2006）。",
              format(signif(b$ci[1], 4)), format(signif(b$ci[2], 4)), best()$J, if (x$sim) "同じ母集団からの新しい標本" else "折半交差検証", b$val), cls = "small-note")
  })
  output$yj_notes <- renderUI(tagList(
    tags$ul(class = "yj-notes",
      LI("Youden's J treats a miss and a false alarm as equally bad, whatever the prevalence. If missing an anxious student is worse than a false alarm, raise the cost slider and follow the purple diamond (Zweig & Campbell, 1993; Perkins & Schisterman, 2006).",
         "ユーデンの J は、有病率にかかわらず、見逃しと誤警報を同じくらい悪いものとして扱う。不安の強い学生を見逃すほうが誤警報より悪いなら、コストのスライダーを上げて紫のひし形を追おう（Zweig & Campbell, 1993; Perkins & Schisterman, 2006）。"),
      LI("Sensitivity, specificity and J do not depend on prevalence; PPV and NPV do. Move the prevalence slider: with rare positives, most flagged students can be false alarms even when J is high.",
         "感度・特異度・J は有病率に依存しないが、PPV と NPV は依存する。有病率のスライダーを動かそう。陽性がまれだと、J が高くても陽性と判定された学生の多くが誤警報になりうる。"),
      LI("A cut-off chosen to maximize J in one sample overstates how well it works. Report a bootstrap CI for the cut-off and validate it in a new sample (Fluss, Faraggi & Reiser, 2005; Ewald, 2006).",
         "ある標本で J を最大にするように選んだカットオフは、性能を過大に見せる。カットオフのブートストラップ CI を報告し、新しい標本で検証しよう（Fluss, Faraggi & Reiser, 2005; Ewald, 2006）。"),
      LI("J needs a criterion you trust. If the 'gold standard' is itself a rating (an interview, a teacher's observation), its reliability limits everything here, and its own validity needs arguing (tab 9, validity argument).",
         "J には信頼できる基準が必要である。「ゴールドスタンダード」自体が評定（面接や教員の観察）なら、その信頼性がここでのすべてを制約し、その妥当性にも論証が必要である（タブ9、妥当性の論証）。"),
      LI("Without a criterion, cut scores come from standard setting (Angoff, bookmark): judgment, not data. Either way, who is placed or flagged is a consequence to evaluate (Messick; tab 2, edumetric vs psychometric).",
         "基準がなければ、カットスコアはスタンダード・セッティング（アンゴフ法、ブックマーク法）で決まる。データではなく判断である。いずれにしても、誰が配置され、誰が陽性と判定されるかは評価すべき結果である（Messick；タブ2、教育測定と心理測定）。"),
      LI("Report using STARD 2015: the criterion, how and by whom it was assessed, the 2 × 2 table, sensitivity and specificity with CIs, and whether the cut-off was prespecified.",
         "STARD 2015 に従って報告しよう：基準、それを誰がどのように評価したか、2 × 2 表、CI つきの感度と特異度、カットオフが事前に決められていたかどうか。")),
    div(class = "mini-label", L("In R", "R では")),
    code_box("library(pROC)",
             sprintf("r <- roc(criterion ~ score, data = d, direction = \"%s\")   # controls %s cases", if (dat()$dir == "high") "<" else ">", if (dat()$dir == "high") "<" else ">"),
             "auc(r); ci.auc(r)", "coords(r, \"best\", best.method = \"youden\", ret = c(\"threshold\", \"sensitivity\", \"specificity\"))",
             "ci.coords(r, \"best\", best.method = \"youden\")         # bootstrap CI",
             "# cost-sensitive: coords(r, \"best\", best.method = \"youden\", best.weights = c(cost_ratio, prevalence))",
             "# or: cutpointr::cutpointr(d, score, criterion, method = maximize_metric, metric = youden, boot_runs = 1000)")))

  # ---- base rates as an icon array (Spiegelhalter; Pinker, Rationality) ----
  icon_counts <- reactive({
    x <- cur(); p <- input$yj_prev %||% .25; pos <- round(100 * p); tp <- round(pos * x$sens); fp <- round((100 - pos) * (1 - x$spec))
    c(tp = tp, fn = pos - tp, fp = fp, tn = 100 - pos - fp)
  })
  output$yj_icons <- renderPlotly({
    k <- icon_counts(); cls <- rep(c("tp", "fn", "fp", "tn"), k)
    col <- c(tp = "#c2412d", fn = "#f0b6a6", fp = "#e0a526", tn = "#c9ced4")
    nm <- c(tp = tt("anxious, flagged", "不安が高い・陽性判定"), fn = tt("anxious, missed", "不安が高い・見逃し"), fp = tt("not anxious, flagged (false alarm)", "不安は高くない・陽性判定（誤警報）"), tn = tt("not anxious, cleared", "不安は高くない・陰性判定"))
    xs <- (seq_len(100) - 1) %% 10; ys <- (seq_len(100) - 1) %/% 10
    p <- plot_ly()
    for (g in c("tp", "fn", "fp", "tn")) { w <- which(cls == g); if (length(w))
      p <- add_markers(p, x = xs[w], y = ys[w], name = sprintf("%s (%d)", nm[[g]], length(w)), marker = list(size = 20, symbol = "circle", color = col[[g]], line = list(color = "#fff", width = 1)), hoverinfo = "name") }
    p |> layout(xaxis = list(visible = FALSE, range = c(-.7, 9.7)), yaxis = list(visible = FALSE, autorange = "reversed", scaleanchor = "x"),
                legend = list(orientation = "h", y = -.05), margin = list(t = 5, b = 5)) |> pl_clean()
  })
  output$yj_icon_text <- renderUI({
    k <- icon_counts(); fl <- k[["tp"]] + k[["fp"]]; ppv <- if (fl > 0) k[["tp"]] / fl else NA
    tagList(
      P(sprintf("Of 100 students, %d are truly highly anxious, and the test flags %d of them. Of the %d who are not, it also flags %d. So of the %d students flagged, only %d (%.0f%%) are truly highly anxious.",
                k[["tp"]] + k[["fn"]], k[["tp"]], k[["fp"]] + k[["tn"]], k[["fp"]], fl, k[["tp"]], 100 * ppv),
        sprintf("学生 100 人のうち、本当に不安が高いのは %d 人で、テストはそのうち %d 人を陽性と判定する。不安が高くない %d 人のうち、%d 人も陽性と判定される。つまり陽性と判定された %d 人のうち、本当に不安が高いのは %d 人（%.0f%%）だけである。",
                k[["tp"]] + k[["fn"]], k[["tp"]], k[["fp"]] + k[["tn"]], k[["fp"]], fl, k[["tp"]], 100 * ppv)),
      P("Move the prevalence slider in the sidebar. Sensitivity and specificity stay the same, but when the condition is rare most positives are false alarms. Spiegelhalter recommends exactly this format, counts of people rather than conditional probabilities, and Pinker's Rationality explains base-rate neglect with the same arithmetic.",
        "サイドバーの有病率のスライダーを動かそう。感度と特異度は変わらないが、該当者がまれなときは陽性のほとんどが誤警報になる。Spiegelhalter はまさにこの形式、つまり条件つき確率ではなく人数で示すことを勧めており、Pinker の『Rationality』も同じ計算で基準率の無視を説明している。", cls = "small-note"))
  })
  sdt <- reactive({ x <- cur(); H <- min(max(x$sens, .005), .995); FA <- min(max(1 - x$spec, .005), .995)
    list(H = H, FA = FA, d = qnorm(H) - qnorm(FA), c = -(qnorm(H) + qnorm(FA)) / 2, lam = qnorm(1 - FA)) })
  output$yj_sdt <- renderPlotly({
    s <- sdt(); z <- seq(-4, 4 + max(0, s$d), by = .02)
    plot_ly() |>
      add_lines(x = z, y = dnorm(z), name = tt("noise: not anxious", "ノイズ：不安は高くない"), line = list(color = "#9aa3ad", width = 3), fill = "tozeroy", fillcolor = "rgba(154,163,173,.15)") |>
      add_lines(x = z, y = dnorm(z, s$d), name = tt("signal: highly anxious", "信号：不安が高い"), line = list(color = "#c2412d", width = 3), fill = "tozeroy", fillcolor = "rgba(194,65,45,.12)") |>
      layout(shapes = list(list(type = "line", x0 = s$lam, x1 = s$lam, y0 = 0, y1 = .45, line = list(color = "#1d2230", width = 2)),
                           list(type = "line", x0 = s$d / 2, x1 = s$d / 2, y0 = 0, y1 = .45, line = list(color = "#7b5ea7", dash = "dot"))),
             annotations = list(list(x = s$lam, y = .46, text = tt("cut", "カット"), showarrow = FALSE), list(x = s$d / 2, y = .43, text = "c = 0", showarrow = FALSE, font = list(color = "#7b5ea7", size = 11))),
             xaxis = list(title = tt("evidence (z units of the noise distribution)", "証拠（ノイズ分布の z 単位）")), yaxis = list(visible = FALSE),
             legend = list(orientation = "h", y = -.45), margin = list(t = 10, b = 90)) |> pl_clean()
  })
  output$yj_sdt_text <- renderUI({
    s <- sdt()
    P(sprintf("Hit rate %.2f and false-alarm rate %.2f give d′ = %.2f (how far apart the two groups are; fixed by the test) and c = %+.2f (where you put the cut; a choice). c > 0 is a cautious criterion, c < 0 a liberal one. Under equal variances, Youden's J is largest at c = 0, the dotted line. Pinker's Rationality devotes a chapter to signal detection: a better test raises d′; a different policy only moves c.",
              s$H, s$FA, s$d, s$c),
      sprintf("ヒット率 %.2f と誤警報率 %.2f から、d′ = %.2f（2 群の離れ具合。テストによって決まる）と c = %+.2f（カットの位置。選択である）が得られる。c > 0 は慎重な基準、c < 0 は寛大な基準である。等分散のもとでは、ユーデンの J は点線の c = 0 で最大になる。Pinker の『Rationality』は信号検出に 1 章を割いている：よりよいテストは d′ を上げ、方針の違いは c を動かすだけである。",
              s$H, s$FA, s$d, s$c), cls = "small-note")
  })
}
