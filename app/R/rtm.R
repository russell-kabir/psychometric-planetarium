# =============================================================================
#  Tab 13 sub-tab — Regression to the mean in pre/post studies   平均への回帰
#  Galton's discovery (Spiegelhalter, The Art of Statistics): extreme scores
#  on an imperfect measure are partly luck, so a group selected for extreme
#  pre-test scores moves toward the mean at post-test, treatment or not.
#  Select the most anxious students for a "workshop", vary reliability and
#  the true effect, and add a randomized control group. Base R.
# =============================================================================

rm_sim <- function(n, rel, eff, selp, ctrl, seed) {
  set.seed(seed)
  T <- rnorm(n); e1 <- rnorm(n, 0, sqrt((1 - rel) / rel)); e2 <- rnorm(n, 0, sqrt((1 - rel) / rel))
  pre <- T + e1; cut <- quantile(pre, 1 - selp); sel <- pre >= cut          # high = more anxious
  grp <- ifelse(sel, "work", "rest")
  if (ctrl) { idx <- which(sel); cg <- sample(idx, floor(length(idx) / 2)); grp[cg] <- "ctrl" }
  post <- T - ifelse(grp == "work", eff, 0) + e2                            # the workshop lowers anxiety by eff (true-score SD units)
  sc <- function(x) 50 + 10 * x / sqrt(1 / rel)
  data.frame(pre = sc(pre), post = sc(post), grp = grp, stringsAsFactors = FALSE)
}

rm_ui <- function() {
  nav_panel(L("Regression to the mean", "平均への回帰"), value = "rtm",
    layout_sidebar(fillable = FALSE, sidebar = sidebar(width = 320,
        sliderInput("rm_rel", L("Reliability of the anxiety scale", "不安尺度の信頼性"), .3, .95, .6, step = .05),
        sliderInput("rm_sel", L("Select the most anxious … for the workshop", "ワークショップに選ぶ最も不安の高い学生の割合"), .05, .5, .2, step = .05),
        sliderInput("rm_eff", L("True effect of the workshop (SD units)", "ワークショップの真の効果（SD 単位）"), 0, 1, 0, step = .05),
        checkboxInput("rm_ctrl", L("Randomly assign half of the selected students to a waiting-list control", "選ばれた学生の半数を無作為に待機リスト対照群に割り当てる"), FALSE),
        sliderInput("rm_n", L("Students screened", "スクリーニングした学生数"), 100, 2000, 400, step = 100),
        actionButton("rm_seed", L("New sample", "新しい標本"), icon = icon("shuffle"), class = "btn-sm")),
      P("A teacher gives the FLCA scale in week 1, invites the most anxious students to an anxiety-reduction workshop, and measures again in week 8. Their anxiety falls. Did the workshop work? Start with the true effect at 0.",
        "教員が第 1 週に FLCA 尺度を実施し、最も不安の高い学生を不安軽減ワークショップに招き、第 8 週に再び測定する。彼らの不安は下がった。ワークショップは効いたのか。真の効果を 0 にした状態から始めよう。", cls = "small-note"),
      uiOutput("rm_tiles"),
      layout_columns(col_widths = c(7, 5),
        card(card_header(L("Week 1 vs week 8: everyone, with the selected students highlighted", "第 1 週と第 8 週：全員（選ばれた学生を強調）")), plotlyOutput("rm_scatter", height = "440px", fill = FALSE)),
        card(card_header(L("Group means before and after", "前後の群平均")), plotlyOutput("rm_bars", height = "300px", fill = FALSE), uiOutput("rm_text"))),
      card(card_header(L("Why it happens, and what to do about it", "なぜ起こるのか、どうすればよいか")), uiOutput("rm_notes"))))
}

rm_server <- function(input, output, session, tt, lg) {
  ttf <- function(en, ja, ...) tt(sprintf(en, ...), sprintf(ja, ...))
  d <- reactive(rm_sim(input$rm_n %||% 400, input$rm_rel %||% .6, input$rm_eff %||% 0, input$rm_sel %||% .2, isTRUE(input$rm_ctrl), 5 + (input$rm_seed %||% 0)))
  stats <- reactive({ x <- d(); ag <- function(g) { s <- x[x$grp == g, ]; c(pre = mean(s$pre), post = mean(s$post), n = nrow(s)) }
    list(w = ag("work"), c = if (any(x$grp == "ctrl")) ag("ctrl") else NULL, r = ag("rest")) })
  output$rm_tiles <- renderUI({
    s <- stats(); rel <- input$rm_rel %||% .6; pred <- (1 - rel) * (s$w[["pre"]] - 50)
    div(class = "bx-tiles mx-tiles",
      div(class = "stat", div(class = "stat-v", sprintf("%+.1f", s$w[["post"]] - s$w[["pre"]])), div(class = "stat-l", L("change in the workshop group", "ワークショップ群の変化"))),
      div(class = "stat", div(class = "stat-v", sprintf("%+.1f", -pred)), div(class = "stat-l", L("change expected from regression alone: −(1 − reliability) × (pre − mean)", "回帰だけで期待される変化：−(1 − 信頼性) × (事前 − 平均)"))),
      div(class = "stat", div(class = "stat-v", if (is.null(s$c)) "—" else sprintf("%+.1f", s$c[["post"]] - s$c[["pre"]])), div(class = "stat-l", L("change in the untreated control group", "処遇なしの対照群の変化"))),
      div(class = "stat", div(class = "stat-v", if (is.null(s$c)) "—" else sprintf("%+.1f", (s$w[["post"]] - s$w[["pre"]]) - (s$c[["post"]] - s$c[["pre"]]))), div(class = "stat-l", L("workshop minus control: the honest estimate", "ワークショップ − 対照群：誠実な推定値"))))
  })
  output$rm_scatter <- renderPlotly({
    x <- d(); col <- c(work = "#c2412d", ctrl = "#7b5ea7", rest = "#c9ced4")
    nm <- c(work = tt("workshop", "ワークショップ"), ctrl = tt("waiting-list control", "待機リスト対照群"), rest = tt("not selected", "選ばれなかった学生"))
    p <- plot_ly()
    for (g in c("rest", "ctrl", "work")) if (any(x$grp == g)) { s <- x[x$grp == g, ]
      p <- add_markers(p, x = s$pre, y = s$post, name = nm[[g]], marker = list(size = 6, color = col[[g]], opacity = if (g == "rest") .5 else .85), hoverinfo = "none") }
    fit <- lm(post ~ pre, x); xr <- range(x$pre)
    p |> add_lines(x = xr, y = predict(fit, data.frame(pre = xr)), name = tt("regression line", "回帰直線"), line = list(color = "#1d2230", width = 2)) |>
      layout(shapes = list(list(type = "line", x0 = 20, x1 = 80, y0 = 20, y1 = 80, line = list(dash = "dash", color = "#9aa3ad"))),
             xaxis = list(title = tt("anxiety, week 1", "不安（第 1 週）"), range = c(20, 80)), yaxis = list(title = tt("anxiety, week 8", "不安（第 8 週）"), range = c(20, 80)),
             legend = list(orientation = "h", y = -.18)) |> pl_clean()
  })
  output$rm_bars <- renderPlotly({
    s <- stats(); grp <- c(tt("workshop", "ワークショップ"), if (!is.null(s$c)) tt("control", "対照群"), tt("not selected", "選ばれなかった"))
    pre <- c(s$w[["pre"]], if (!is.null(s$c)) s$c[["pre"]], s$r[["pre"]]); post <- c(s$w[["post"]], if (!is.null(s$c)) s$c[["post"]], s$r[["post"]])
    plot_ly(x = grp, y = pre, type = "bar", name = tt("week 1", "第 1 週"), marker = list(color = "#9aa3ad"), text = sprintf("%.1f", pre), textposition = "outside") |>
      add_bars(y = post, name = tt("week 8", "第 8 週"), marker = list(color = "#12877a"), text = sprintf("%.1f", post), textposition = "outside") |>
      layout(barmode = "group", xaxis = list(type = "category", categoryorder = "array", categoryarray = grp, title = ""), yaxis = list(title = tt("mean anxiety (T-score)", "平均不安（T 得点）"), range = c(30, 75)),
             legend = list(orientation = "h", y = -.2), margin = list(t = 10)) |> pl_clean()
  })
  output$rm_text <- renderUI({
    P("Notice that the students who were not selected drift upward by the same logic: their lucky low scores were not repeated either. Nobody's true anxiety changed.",
      "選ばれなかった学生も同じ理屈で上方へ動くことに注目しよう：彼らのたまたま低かった得点も繰り返されなかった。誰の真の不安も変わっていない。", cls = "small-note")
  })
  output$rm_notes <- renderUI({
    tagList(
      P("A week-1 score is true anxiety plus luck: a bad day, a scary class, a misread item. Students selected for extreme scores were, on average, also unlucky that week. In week 8 their luck is average again, so they move toward the mean, whatever the workshop did. The less reliable the scale, the bigger this fake improvement: at reliability 1 it disappears.",
        "第 1 週の得点は真の不安に運を加えたものである：体調の悪い日、怖い授業、項目の読み違い。極端な得点で選ばれた学生は、平均してその週は運も悪かった。第 8 週には運が平均に戻るので、ワークショップが何をしたかにかかわらず、平均の方へ動く。尺度の信頼性が低いほど、この見かけの改善は大きくなる：信頼性 1 では消える。"),
      tags$ul(
        LI("Galton found that tall parents had children shorter than themselves on average, and named it 'regression towards mediocrity'. Spiegelhalter uses it to explain why speed cameras placed at accident blackspots seem to work.",
           "Galton は、背の高い親の子どもは平均すると親より低いことを見出し、「凡庸への回帰」と名づけた。Spiegelhalter は、事故多発地点に設置したスピードカメラが効いているように見える理由をこれで説明している。"),
        LI("Remedies: a randomized control group selected the same way (tick the box), selecting on one measurement and analysing a second, independent baseline, or using reliable scales.",
           "対策：同じ方法で選んだ無作為の対照群（チェックボックスを入れる）、選抜に使った測定とは別の独立したベースラインで分析する、信頼性の高い尺度を使う。"),
        LI("Where else? The best speakers in an oral test score lower on the retest; the class with the worst mid-term 'improves' after a teacher change; a 'sophomore slump'.",
           "他にはどこで？ スピーキング・テストで最も得点の高かった学生は再テストで下がる。中間試験が最悪だったクラスは担当教員の交代後に「改善」する。「2 年目のジンクス」。")),
      P("This is the main threat to the natural trajectory experiment in Diamond's table (previous sub-tab), and the reason the CLPM sub-tab separates stable traits from occasion-specific fluctuation.",
        "これは前のサブタブの Diamond の表にある自然軌跡実験に対する主要な脅威であり、CLPM のサブタブが安定した特性と機会特有の変動を分ける理由でもある。", cls = "small-note"))
  })
}
