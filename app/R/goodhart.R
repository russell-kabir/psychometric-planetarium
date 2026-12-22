# =============================================================================
#  Tab 9 sub-tab — Campbell's law, Goodhart's law and washback
#  キャンベルの法則・グッドハートの法則・波及効果
#  When a score becomes a target, effort shifts from the skill to the test,
#  scores rise, the skill does not, and the score's validity falls.
#  Campbell (1979); Goodhart (1975) in Strathern's (1997) wording; Harford,
#  The Data Detective; washback (Alderson & Wall, 1993); Messick's
#  consequential aspect of validity. Base R.
# =============================================================================

gh_sim <- function(press, n = 400, seed = 9) {
  set.seed(seed); S0 <- rnorm(n); g <- rbeta(n, .4, .4); t <- press * g
  S <- S0 + .6 * (1 - t); X <- S + 2.5 * t + rnorm(n, 0, .4)
  data.frame(S = S, X = X, g = g)
}

gh_ui <- function() {
  nav_panel(L("Campbell's law & washback", "キャンベルの法則と波及効果"), value = "goodhart",
    layout_sidebar(fillable = FALSE, sidebar = sidebar(width = 320,
        sliderInput("gh_press", L("Stakes attached to the score (0 = none, 1 = promotion, graduation or entry depend on it)", "得点に付随する重大性（0 = なし、1 = 昇進・卒業・入学が左右される）"), 0, 1, .2, step = .05),
        P("Each student splits study time between building the skill and learning test tricks (question-type drills, memorized templates). Students differ in how much they game the test; higher stakes push everyone further toward the test.",
          "各学生は学習時間を、技能を伸ばすことと、テストのコツ（設問形式のドリル、暗記したテンプレート）を覚えることに配分する。テスト対策への傾き方には個人差があり、重大性が高まるほど全員がテスト寄りになる。", cls = "small-note")),
      uiOutput("gh_tiles"),
      layout_columns(col_widths = c(6, 6),
        card(card_header(L("As the stakes rise", "重大性が高まるにつれて")), plotlyOutput("gh_curve", height = "360px", fill = FALSE)),
        card(card_header(L("Score vs real speaking skill at the current stakes", "現在の重大性での得点と実際のスピーキング能力")), plotlyOutput("gh_scatter", height = "360px", fill = FALSE))),
      card(card_header(L("Three names for one idea", "一つの考えの三つの名前")), uiOutput("gh_text"))))
}

gh_server <- function(input, output, session, tt, lg) {
  ttf <- function(en, ja, ...) tt(sprintf(en, ...), sprintf(ja, ...))
  grid <- reactive({ ps <- seq(0, 1, by = .05)
    t(vapply(ps, function(p) { d <- gh_sim(p); c(p = p, X = mean(d$X), S = mean(d$S), r = cor(d$X, d$S)) }, c(p = 0, X = 0, S = 0, r = 0))) })
  cur <- reactive(gh_sim(input$gh_press %||% .2))
  output$gh_tiles <- renderUI({
    d <- cur(); d0 <- gh_sim(0)
    div(class = "bx-tiles",
      div(class = "stat", div(class = "stat-v", sprintf("%+.2f", mean(d$X) - mean(d0$X))), div(class = "stat-l", L("change in mean test score vs no stakes", "重大性なしと比べた平均得点の変化"))),
      div(class = "stat", div(class = "stat-v", sprintf("%+.2f", mean(d$S) - mean(d0$S))), div(class = "stat-l", L("change in mean real skill", "実際の能力の平均の変化"))),
      div(class = "stat", div(class = "stat-v", sprintf("%.2f", cor(d$X, d$S))), div(class = "stat-l", L("validity: r(score, real skill)", "妥当性：r（得点, 実際の能力）"))))
  })
  output$gh_curve <- renderPlotly({
    G <- as.data.frame(grid()); p0 <- input$gh_press %||% .2
    plot_ly(G, x = ~p) |>
      add_lines(y = ~X, name = tt("mean test score", "平均得点"), line = list(color = "#c2412d", width = 3)) |>
      add_lines(y = ~S, name = tt("mean real skill", "実際の能力の平均"), line = list(color = "#12877a", width = 3)) |>
      add_lines(y = ~r, name = tt("validity r", "妥当性 r"), yaxis = "y2", line = list(color = "#1d2230", dash = "dash", width = 2)) |>
      layout(shapes = list(list(type = "line", x0 = p0, x1 = p0, y0 = 0, y1 = 1, yref = "paper", line = list(color = "#9aa3ad"))),
             xaxis = list(title = tt("stakes", "重大性")), yaxis = list(title = tt("mean (SD units)", "平均（SD 単位）")),
             yaxis2 = list(overlaying = "y", side = "right", range = c(0, 1), title = "r", showgrid = FALSE),
             legend = list(orientation = "h", y = -.35), margin = list(r = 50, b = 90)) |> pl_clean()
  })
  output$gh_scatter <- renderPlotly({
    d <- cur()
    plot_ly(d, x = ~S, y = ~X, type = "scatter", mode = "markers", marker = list(size = 6, color = ~g, colorscale = list(c(0, "#12877a"), c(1, "#c2412d")), showscale = TRUE,
            colorbar = list(title = tt("gaming", "テスト対策"), len = .6)), hoverinfo = "none") |>
      layout(xaxis = list(title = tt("real speaking skill", "実際のスピーキング能力"), range = c(-3.5, 3.5)), yaxis = list(title = tt("test score", "テスト得点"), range = c(-3.5, 6))) |> pl_clean()
  })
  output$gh_text <- renderUI({
    tagList(
      tags$ul(
        LI("Campbell's law (Campbell, 1979): the more a quantitative indicator is used for social decision-making, the more it is subject to corruption pressures and the more it distorts the processes it was meant to monitor.",
           "キャンベルの法則（Campbell, 1979）：量的な指標が社会的な意思決定に使われるほど、それは歪める圧力にさらされ、本来監視するはずだった過程そのものを歪めるようになる。"),
        LI("Goodhart's law, in Marilyn Strathern's (1997) wording: when a measure becomes a target, it ceases to be a good measure. Harford's Data Detective gives examples from hospital waiting times to police statistics.",
           "グッドハートの法則（Marilyn Strathern（1997）の言い方）：測定値が目標になると、それはよい測定値ではなくなる。Harford の『Data Detective』は、病院の待ち時間から警察の統計まで例を挙げている。"),
        LI("Washback (Alderson & Wall, 1993): the effect of a test on teaching and learning, positive or negative. A speaking test that rewards memorized templates teaches templates; one that rewards interaction teaches interaction.",
           "波及効果（Alderson & Wall, 1993）：テストが教授と学習に及ぼす影響で、正にも負にもなる。暗記したテンプレートに報いるスピーキング・テストはテンプレートを教え、やりとりに報いるテストはやりとりを教える。")),
      P("In Japan: TOEIC targets for promotion, English requirements for graduation or entrance, and yearly national achievement-test rankings of prefectures. Messick's consequential aspect of validity asks you to evaluate these social consequences as part of validity, not as an afterthought. Add them to the validity argument builder (first sub-tab).",
        "日本では：昇進のための TOEIC の目標点、卒業や入学の英語要件、都道府県別の全国学力調査の毎年の順位。Messick の妥当性の結果的側面は、こうした社会的な帰結を、後回しではなく妥当性の一部として評価することを求める。最初のサブタブの妥当性の論証ビルダーに加えよう。", cls = "small-note"))
  })
}
