# =============================================================================
#  Tab 5 sub-tab — Ring the bell: item development as a carnival game
#  鐘を鳴らせ：縁日のゲームとしての項目開発
#  DeVellis's analogy (Scale Development, IRT chapter): a strength tester at a
#  fair. Swinging the mallet = responding; ringing the bell = passing or
#  endorsing the item. Strength = θ; the force needed = difficulty b; a clean
#  versus a faint, disputed ring = discrimination a; a bell that rings without
#  enough force = false positive (c). Students swing, build the ICC from the
#  swings, compare classical p (depends on the crowd) with b (does not), and
#  see why a scale needs bells at several heights. Base R.
# =============================================================================

bl_p <- function(th, a, b, c) c + (1 - c) / (1 + exp(-1.7 * a * (th - b)))
bl_info <- function(th, a, b, c) { p <- bl_p(th, a, b, c); (1.7 * a)^2 * ((p - c)^2 / (1 - c)^2) * ((1 - p) / p) }
bl_presets <- list(adult = c(b = 1, a = 1.5, c = 0), kids = c(b = -1, a = 1.5, c = 0), rusty = c(b = 1, a = .45, c = 0), loose = c(b = 1, a = 1.5, c = .25))

bl_ui <- function() {
  nav_panel(L("Ring the bell (item development)", "鐘を鳴らせ（項目開発）"), value = "bell",
    layout_sidebar(fillable = FALSE, sidebar = sidebar(width = 320,
        rb("bl_pre", L("Apparatus", "装置"), names(bl_presets),
           c("Adult bell", "Children's bell (lighter weight)", "Rusty bell (faint, disputed rings)", "Loose bell (sometimes rings by itself)"),
           c("大人用の鐘", "子ども用の鐘（軽い重り）", "錆びた鐘（かすかで判定が割れる音）", "緩んだ鐘（ひとりでに鳴ることがある）")),
        sliderInput("bl_b", L("Force needed to ring the bell = difficulty b", "鐘を鳴らすのに必要な力 ＝ 困難度 b"), -2.5, 2.5, 1, step = .1),
        sliderInput("bl_a", L("How cleanly it rings = discrimination a", "鳴り方の明瞭さ ＝ 識別力 a"), .2, 3, 1.5, step = .05),
        sliderInput("bl_c", L("Rings without enough force = false positive c", "力が足りなくても鳴る ＝ 偽陽性 c"), 0, .4, 0, step = .01),
        tags$hr(),
        sliderInput("bl_th", L("Your strength θ", "あなたの力 θ"), -3, 3, .5, step = .1),
        sliderInput("bl_mu", L("Average strength of today's crowd", "今日の客の平均的な力"), -2, 2, 0, step = .1),
        layout_columns(col_widths = c(6, 6),
          actionButton("bl_swing", L("Swing!", "振れ！"), icon = icon("hammer"), class = "btn-primary btn-sm"),
          actionButton("bl_crowd", L("Let 50 people swing", "50 人に振らせる"), icon = icon("users"), class = "btn-sm")),
        actionButton("bl_reset", L("Clear the swings", "記録を消す"), class = "btn-sm mt-2")),
      uiOutput("bl_tiles"),
      layout_columns(col_widths = c(4, 8),
        card(card_header(L("The strength tester", "力試しの装置")), plotlyOutput("bl_tower", height = "460px", fill = FALSE)),
        card(card_header(L("Item characteristic curve, built from the swings", "スイングから作る項目特性曲線")), plotlyOutput("bl_icc", height = "460px", fill = FALSE))),
      card(card_header(L("The analogy, piece by piece", "たとえの対応関係")), uiOutput("bl_map")),
      card(card_header(L("From one bell to a scale: where should the bells hang?", "1 つの鐘から尺度へ：鐘をどこに吊るすべきか")),
        layout_columns(col_widths = c(4, 8),
          div(rb("bl_set", NULL, c("same", "spread", "crowd"),
                 c("Five bells at the same height as yours", "Five bells spread from −2 to +2", "Five bells around today's crowd (average ± 1)"),
                 c("あなたの鐘と同じ高さに 5 つ", "−2 から +2 に散らして 5 つ", "今日の客のまわり（平均 ± 1）に 5 つ")),
              uiOutput("bl_set_text")),
          plotlyOutput("bl_tif", height = "320px", fill = FALSE)))))
}

bl_server <- function(input, output, session, tt, lg) {
  observeEvent(input$bl_pre, {
    v <- bl_presets[[input$bl_pre]]
    updateSliderInput(session, "bl_b", value = v[["b"]]); updateSliderInput(session, "bl_a", value = v[["a"]]); updateSliderInput(session, "bl_c", value = v[["c"]])
  }, ignoreInit = TRUE)
  par <- reactive(list(a = input$bl_a %||% 1.5, b = input$bl_b %||% 1, c = input$bl_c %||% 0))
  sw <- reactiveVal(data.frame(theta = numeric(0), h = numeric(0), ring = logical(0), fluke = logical(0), crowd = logical(0)))
  swing_one <- function(th, crowd) {
    p <- par(); h <- th + rlogis(length(th), 0, 1 / (1.7 * p$a)); ring <- h > p$b
    fluke <- !ring & runif(length(th)) < p$c
    data.frame(theta = th, h = h, ring = ring | fluke, fluke = fluke, crowd = crowd)
  }
  observeEvent(input$bl_swing, sw(rbind(sw(), swing_one(input$bl_th %||% .5, FALSE))))
  observeEvent(input$bl_crowd, sw(rbind(sw(), swing_one(rnorm(50, input$bl_mu %||% 0, 1), TRUE))))
  observeEvent(list(input$bl_reset, input$bl_b, input$bl_a, input$bl_c), sw(sw()[0, ]), ignoreInit = TRUE)

  output$bl_tiles <- renderUI({
    p <- par(); th <- input$bl_th %||% .5; mu <- input$bl_mu %||% 0
    g <- seq(-5, 5, by = .02); w <- dnorm(g, mu, 1); pval <- sum(bl_p(g, p$a, p$b, p$c) * w) / sum(w)
    d <- sw()
    div(class = "bx-tiles mx-tiles",
      div(class = "stat", div(class = "stat-v", sprintf("%.0f%%", 100 * bl_p(th, p$a, p$b, p$c))), div(class = "stat-l", L("chance that you ring it", "あなたが鳴らす確率"))),
      div(class = "stat", div(class = "stat-v", sprintf("%.2f", pval)), div(class = "stat-l", L("classical p: share of today's crowd that rings it", "古典的な p：今日の客のうち鳴らす人の割合"))),
      div(class = "stat", div(class = "stat-v", sprintf("%.2f", bl_info(th, p$a, p$b, p$c))), div(class = "stat-l", L("information at your strength", "あなたの力での情報量"))),
      div(class = "stat", div(class = "stat-v", if (nrow(d)) sprintf("%d / %d", sum(d$ring), nrow(d)) else "0"), div(class = "stat-l", L("rings / swings so far", "これまでの鳴った回数 / スイング数"))))
  })
  output$bl_tower <- renderPlotly({
    p <- par(); th <- input$bl_th %||% .5; mu <- input$bl_mu %||% 0; d <- sw()
    half <- log(3) / (1.7 * p$a); g <- seq(-3.5, 3.5, by = .02); dens <- dnorm(g, mu, 1)
    pl <- plot_ly() |>
      add_polygons(x = c(-1.15 + 1.6 * dens, rep(-1.15, length(g))), y = c(g, rev(g)), line = list(color = "#9aa3ad"), fillcolor = "rgba(154,163,173,.25)", hoverinfo = "none", name = "crowd")
    if (nrow(d)) {
      dd <- tail(d, 60); set.seed(3); jx <- runif(nrow(dd), .3, 1.05)
      pl <- add_markers(pl, x = jx, y = pmin(pmax(dd$h, -3.4), 3.4), marker = list(size = 7, color = ifelse(dd$fluke, "#e0a526", ifelse(dd$ring, "#12877a", "#c2412d")), opacity = .7),
                        hovertemplate = "θ = %{customdata:.1f}<extra></extra>", customdata = dd$theta, name = "swings")
      last <- tail(d, 1)
      pl <- add_markers(pl, x = 0, y = min(max(last$h, -3.4), 3.4), marker = list(size = 20, symbol = "square", color = if (last$ring) "#12877a" else "#c2412d", line = list(color = "#1d2230", width = 1)),
                        hoverinfo = "none", name = "puck")
    }
    pl |> add_markers(x = 0, y = p$b + .12, marker = list(size = 30, color = "#e0a526", line = list(color = "#8a6410", width = 2)), hoverinfo = "none", name = "bell") |>
      layout(showlegend = FALSE,
             shapes = list(
               list(type = "rect", x0 = -.06, x1 = .06, y0 = -3.5, y1 = p$b, fillcolor = "#d9dde2", line = list(width = 0), layer = "below"),
               list(type = "rect", x0 = -.35, x1 = .35, y0 = p$b - half, y1 = p$b + half, fillcolor = "rgba(224,165,38,.18)", line = list(width = 0), layer = "below"),
               list(type = "line", x0 = -1.15, x1 = 1.1, y0 = th, y1 = th, line = list(color = "#1d2230", dash = "dash"))),
             annotations = list(
               list(x = -1.1, y = th, text = tt("your θ", "あなたの θ"), showarrow = FALSE, yanchor = "bottom", xanchor = "left", font = list(size = 11)),
               list(x = .38, y = p$b, text = tt("faint-ring zone", "かすかに鳴る範囲"), showarrow = FALSE, xanchor = "left", font = list(size = 11, color = "#8a6410")),
               list(x = -1.1, y = -3.35, text = tt("crowd", "客"), showarrow = FALSE, xanchor = "left", font = list(size = 11, color = "#6b7480")),
               list(x = .7, y = 3.45, text = tt("recent swings", "最近のスイング"), showarrow = FALSE, font = list(size = 11, color = "#6b7480"))),
             xaxis = list(range = c(-1.2, 1.15), showticklabels = FALSE, showgrid = FALSE, zeroline = FALSE, title = ""),
             yaxis = list(range = c(-3.5, 3.6), title = tt("force (θ scale)", "力（θ の尺度）"), zeroline = FALSE), margin = list(t = 10)) |> pl_clean()
  })
  output$bl_icc <- renderPlotly({
    p <- par(); th <- input$bl_th %||% .5; mu <- input$bl_mu %||% 0; d <- sw(); x <- seq(-3.5, 3.5, by = .02)
    pl <- plot_ly() |>
      add_lines(x = x, y = .25 * dnorm(x, mu, 1) / dnorm(0), line = list(color = "#9aa3ad"), fill = "tozeroy", fillcolor = "rgba(154,163,173,.15)", name = tt("crowd", "客"), hoverinfo = "none") |>
      add_lines(x = x, y = bl_p(x, p$a, p$b, p$c), line = list(color = "#12877a", width = 3), name = tt("model ICC", "モデルの ICC"),
                hovertemplate = "θ = %{x:.1f}: p = %{y:.2f}<extra></extra>")
    if (nrow(d)) {
      br <- seq(-3.5, 3.5, by = .5); bin <- cut(d$theta, br, include.lowest = TRUE)
      ag <- aggregate(cbind(ring = as.numeric(d$ring), theta = d$theta) ~ bin, data = data.frame(d, bin = bin), FUN = mean)
      n <- as.vector(table(bin)[as.character(ag$bin)])
      pl <- add_markers(pl, x = ag$theta, y = ag$ring, marker = list(size = 6 + 2 * sqrt(n), color = "#c2412d", opacity = .75), name = tt("observed share ringing", "鳴った割合（観測）"),
                        text = n, hovertemplate = "θ ≈ %{x:.1f}: %{y:.2f} (n = %{text})<extra></extra>")
    }
    pl |> layout(shapes = list(list(type = "line", x0 = th, x1 = th, y0 = 0, y1 = 1, line = list(dash = "dash", color = "#1d2230")),
                               list(type = "line", x0 = p$b, x1 = p$b, y0 = 0, y1 = 1, line = list(dash = "dot", color = "#e0a526", width = 2))),
                 annotations = list(list(x = p$b, y = 1.02, text = "b", showarrow = FALSE, font = list(color = "#8a6410"))),
                 xaxis = list(title = tt("strength θ", "力 θ")), yaxis = list(title = tt("p(ring the bell)", "p（鐘が鳴る）"), range = c(0, 1.06)),
                 legend = list(orientation = "h", y = -.18)) |> pl_clean()
  })
  output$bl_map <- renderUI({
    rows <- list(
      c("Strength of the person swinging", "Latent trait θ (e.g., speaking anxiety, self-efficacy)", "振る人の力", "潜在特性 θ（例：スピーキング不安、自己効力感）"),
      c("Ringing the bell", "Passing or endorsing the item", "鐘が鳴る", "項目に通過する・肯定する"),
      c("Force needed to send the weight to the bell", "Difficulty b: the θ at which half ring it", "重りを鐘まで飛ばすのに必要な力", "困難度 b：半数が鳴らす θ"),
      c("A crisp ring just above that force; a faint ring that observers dispute", "Discrimination a: how sharply the item separates people below and above b", "その力をわずかに超えると澄んだ音、判定が割れるかすかな音", "識別力 a：b の上下の人を項目がどれだけ鋭く分けるか"),
      c("The bell rings without enough force (a lucky or wild swing)", "False positive c (guessing, acquiescence)", "力が足りないのに鐘が鳴る（まぐれや乱暴なスイング）", "偽陽性 c（当て推量、黙従傾向）"),
      c("A children's machine versus an adults' machine", "Matching item difficulty to the population you will measure", "子ども用の機械と大人用の機械", "測定する集団に項目の困難度を合わせる"))
    tagList(
      tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th(L("At the fair", "縁日では")), tags$th(L("In the scale", "尺度では")))),
        tags$tbody(lapply(rows, function(r) tags$tr(tags$td(L(r[1], r[3])), tags$td(L(r[2], r[4])))))),
      P("Try it. (1) Swing a few times at your θ, then let the crowd swing: the red dots trace the ICC. (2) Move today's crowd up and down: the classical p changes, the bell's height b does not. This is why IRT item parameters are said to be sample-independent, and classical difficulty is not. (3) Switch to the rusty bell: the faint-ring zone widens, the ICC flattens, and information drops. (4) Switch to the loose bell: weak swingers sometimes ring it, so the curve no longer starts at zero.",
        "試してみよう。(1) 自分の θ で何回か振り、次に客に振らせる：赤い点が ICC をなぞる。(2) 今日の客を上下に動かす：古典的な p は変わるが、鐘の高さ b は変わらない。IRT の項目パラメータが標本に依存しないと言われ、古典的な困難度がそうでない理由である。(3) 錆びた鐘に切り替える：かすかに鳴る範囲が広がり、ICC は平らになり、情報量が下がる。(4) 緩んだ鐘に切り替える：力の弱い人も時々鳴らすので、曲線はゼロから始まらなくなる。"),
      P("Writing items is building bells. For FLCA, an item that only very anxious students endorse ('I tremble when I know I'm going to be called on', an FLCAS item) is a high bell; one most students endorse ('I get a little nervous before speaking') is a low bell. Vague or double-barrelled wording makes a rusty bell. DeVellis & Thorpe (2022), Scale Development, 5th ed., chapter on item response theory.",
        "項目を書くことは、鐘を作ることである。FLCA でいえば、非常に不安の強い学生だけが肯定する項目（FLCAS の項目「当てられるとわかると震える」）は高い鐘、ほとんどの学生が肯定する項目（「話す前に少し緊張する」）は低い鐘である。曖昧な言い回しや二重質問は錆びた鐘を作る。DeVellis & Thorpe（2022）『Scale Development』第 5 版、項目反応理論の章。", cls = "small-note"))
  })
  bells <- reactive({
    p <- par(); mu <- input$bl_mu %||% 0
    switch(input$bl_set %||% "same", same = rep(p$b, 5), spread = seq(-2, 2, 1), crowd = mu + seq(-1, 1, .5))
  })
  output$bl_tif <- renderPlotly({
    p <- par(); mu <- input$bl_mu %||% 0; x <- seq(-3.5, 3.5, by = .02); bs <- bells()
    info <- Reduce(`+`, lapply(bs, function(b) bl_info(x, p$a, b, p$c)))
    plot_ly() |>
      add_lines(x = x, y = info, line = list(color = "#12877a", width = 3), name = tt("test information (5 bells)", "テスト情報量（鐘 5 つ）"), hovertemplate = "θ = %{x:.1f}: I = %{y:.2f}<extra></extra>") |>
      add_lines(x = x, y = max(info) * dnorm(x, mu, 1) / dnorm(0), line = list(color = "#9aa3ad"), fill = "tozeroy", fillcolor = "rgba(154,163,173,.15)", name = tt("today's crowd", "今日の客"), hoverinfo = "none") |>
      add_markers(x = bs, y = rep(0, 5), marker = list(size = 14, color = "#e0a526", symbol = "triangle-up"), name = tt("bell heights", "鐘の高さ"), hoverinfo = "none") |>
      layout(xaxis = list(title = tt("strength θ", "力 θ")), yaxis = list(title = tt("information (precision)", "情報量（精度）")), legend = list(orientation = "h", y = -.25)) |> pl_clean()
  })
  output$bl_set_text <- renderUI({
    switch(input$bl_set %||% "same",
      same = P("Five identical bells measure very precisely near one height and hardly at all elsewhere. Useful for a pass/fail screen (a cut-off, tab 9), poor for describing a whole class.",
               "同じ 5 つの鐘は、ある高さの近くでは非常に精密に測るが、それ以外ではほとんど測らない。合否の判定（カットオフ、タブ 9）には役立つが、クラス全体を記述するには向かない。"),
      spread = P("Bells at different heights give moderate precision across a wide range: the logic of writing easy, medium and hard items into one scale.",
                 "高さの異なる鐘は、広い範囲でほどほどの精度を与える：易しい項目、中程度の項目、難しい項目を一つの尺度に入れる論理である。"),
      crowd = P("Bells hung where today's crowd actually is give the most information for these people. Move the crowd slider: a scale built for one population can be too easy or too hard for another (the children's machine at an adults' fair).",
                "今日の客が実際にいるあたりに吊るした鐘は、この人たちについて最も多くの情報を与える。客のスライダーを動かそう：ある集団のために作った尺度は、別の集団には易しすぎたり難しすぎたりする（大人の縁日に置かれた子ども用の機械）。"))
  })
}
