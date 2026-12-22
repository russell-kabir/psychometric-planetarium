# =============================================================================
#  Tab 9 sub-tab — Noise audit for essay raters   評定者のノイズ監査
#  Kahneman, Sibony & Sunstein (2021), Noise: error = bias² + noise²; system
#  noise = level noise (harsh vs lenient raters) + pattern noise (rater ×
#  essay idiosyncrasies); occasion noise (the same rater on another day).
#  Simulated raters score the same essays twice. Decision-hygiene toggles,
#  averaging k raters, and the generalizability-theory view (persons × raters
#  × occasions is one more slice of the Data Box). Base R.
# =============================================================================

nz_sim <- function(lvl, pat, occ, bias, disc, seed, ne = 30, nr = 6) {
  set.seed(seed)
  T <- rnorm(ne, 5, 1.2); Lr <- rnorm(nr, 0, lvl)
  P <- matrix(rnorm(ne * nr, 0, pat), ne, nr)
  if (disc) P <- .7 * P[, 1] + sqrt(1 - .7^2) * P          # raters talk first: errors become correlated
  O1 <- matrix(rnorm(ne * nr, 0, occ), ne, nr); O2 <- matrix(rnorm(ne * nr, 0, occ), ne, nr)
  base <- sweep(P, 2, Lr, "+") + T + bias
  dn <- list(paste0("E", 1:ne), paste0("R", 1:nr))
  S1 <- base + O1; S2 <- base + O2; dimnames(S1) <- dn; dimnames(S2) <- dn
  list(T = T, S1 = S1, S2 = S2, Lr = Lr)
}

# variance components for a crossed persons × raters design (one score per cell)
nz_vc <- function(S) {
  np <- nrow(S); nr <- ncol(S); g <- mean(S)
  msp <- nr * sum((rowMeans(S) - g)^2) / (np - 1); msr <- np * sum((colMeans(S) - g)^2) / (nr - 1)
  res <- S - outer(rowMeans(S), rep(1, nr)) - outer(rep(1, np), colMeans(S)) + g
  mse <- sum(res^2) / ((np - 1) * (nr - 1))
  c(p = max(0, (msp - mse) / nr), r = max(0, (msr - mse) / np), pr = mse)
}

nz_ui <- function() {
  nav_panel(L("Noise audit (raters)", "ノイズ監査（評定者）"), value = "noise",
    layout_sidebar(fillable = FALSE, sidebar = sidebar(width = 320,
        div(class = "mini-label", L("Sources of error", "誤差の源")),
        sliderInput("nz_bias", L("Shared bias (all raters too lenient +, too harsh −)", "共通のバイアス（全員が甘い +、辛い −）"), -1, 1, .3, step = .05),
        sliderInput("nz_lvl", L("Level noise: SD of rater severity", "レベル・ノイズ：評定者の厳しさの SD"), 0, 1.5, .6, step = .05),
        sliderInput("nz_pat", L("Pattern noise: rater × essay idiosyncrasy", "パターン・ノイズ：評定者 × エッセイの癖"), 0, 1.5, .5, step = .05),
        sliderInput("nz_occ", L("Occasion noise: same rater, another day", "機会ノイズ：同じ評定者の別の日"), 0, 1.5, .4, step = .05),
        div(class = "mini-label", L("Decision hygiene", "意思決定の衛生")),
        checkboxGroupInput("nz_hyg", NULL, choiceValues = c("anchor", "std", "indep"), selected = "indep",
          choiceNames = list(L("Rubric with anchor essays (pattern noise × 0.5)", "アンカー・エッセイつきのルーブリック（パターン・ノイズ × 0.5）"),
                             L("Standardize each rater's scores (removes level noise)", "評定者ごとに得点を標準化（レベル・ノイズを除去）"),
                             L("Score independently before any discussion", "話し合う前に独立して採点"))),
        sliderInput("nz_k", L("Raters averaged per essay (k)", "エッセイごとに平均する評定者数（k）"), 1, 6, 1, step = 1),
        actionButton("nz_seed", L("New essays and raters", "新しいエッセイと評定者"), icon = icon("shuffle"), class = "btn-sm")),
      P("Thirty essays, six raters, each essay scored twice on a 1–9 band. Noise is unwanted variability in judgments that should be identical (Kahneman, Sibony & Sunstein, 2021). Unlike bias, you cannot see it in a single judgment: you need an audit in which several judges score the same cases.",
        "30 本のエッセイを 6 人の評定者が 1〜9 の段階で 2 回ずつ採点する。ノイズとは、本来同じであるべき判断のばらつきである（Kahneman, Sibony & Sunstein, 2021）。バイアスと違い、一つの判断の中には見えない：複数の判断者が同じ事例を採点する監査が必要である。", cls = "small-note"),
      uiOutput("nz_tiles"),
      layout_columns(col_widths = c(7, 5),
        card(card_header(L("The audit: every rater, every essay (first occasion; truth on the left)", "監査：すべての評定者・すべてのエッセイ（1 回目、左端は真の値）")), plotlyOutput("nz_heat", height = "460px", fill = FALSE)),
        card(card_header(L("The error equation: MSE = bias² + noise²", "誤差の方程式：MSE = バイアス² + ノイズ²")), plotlyOutput("nz_bar", height = "300px", fill = FALSE), uiOutput("nz_bar_text"))),
      layout_columns(col_widths = c(6, 6),
        card(card_header(L("Monday vs Friday: rater R1 scores the same essays twice", "月曜と金曜：評定者 R1 が同じエッセイを 2 回採点")), plotlyOutput("nz_occ_plot", height = "320px", fill = FALSE)),
        card(card_header(L("Generalizability theory: how many raters do you need?", "一般化可能性理論：評定者は何人必要か")), plotlyOutput("nz_g", height = "260px", fill = FALSE), uiOutput("nz_g_text"))),
      card(card_header(L("From the book to your rubric", "本からあなたのルーブリックへ")), uiOutput("nz_notes"))))
}

nz_server <- function(input, output, session, tt, lg) {
  ttf <- function(en, ja, ...) tt(sprintf(en, ...), sprintf(ja, ...))
  hyg <- reactive(input$nz_hyg %||% "indep")
  par <- reactive(list(lvl = input$nz_lvl %||% .6, pat = (input$nz_pat %||% .5) * (if ("anchor" %in% hyg()) .5 else 1),
                       occ = input$nz_occ %||% .4, bias = input$nz_bias %||% .3, disc = !("indep" %in% hyg())))
  sim <- reactive({ p <- par(); s <- nz_sim(p$lvl, p$pat, p$occ, p$bias, p$disc, 11 + (input$nz_seed %||% 0))
    if ("std" %in% hyg()) { g <- mean(s$S1); adj <- colMeans(s$S1) - g; s$S1 <- sweep(s$S1, 2, adj); s$S2 <- sweep(s$S2, 2, adj) }
    s })
  k <- reactive(input$nz_k %||% 1)
  decomp <- reactive({
    s <- sim(); E <- s$S1 - s$T; kk <- k()
    lvl <- colMeans(E) - mean(E)                                      # level noise: rater main effects
    pat <- E - outer(rep(1, nrow(E)), colMeans(E)) - (rowMeans(E) - mean(E)) %o% rep(1, ncol(E))
    occ <- (s$S1 - s$S2) / sqrt(2)
    msek <- mean(vapply(1:6, function(j) { cols <- ((j - 1 + 0:(kk - 1)) %% 6) + 1; mean((rowMeans(s$S1[, cols, drop = FALSE]) - s$T)^2) }, 0))
    list(bias = mean(E), lvl = mean(lvl^2), pat = mean(pat^2), occ = mean(occ^2), mse1 = mean(E^2), msek = msek,
         pair = mean(abs(s$S1[, 1] - s$S1[, 2])))
  })
  output$nz_tiles <- renderUI({
    d <- decomp(); s <- sim(); kk <- k()
    pd <- mean(vapply(1:nrow(s$S1), function(i) mean(abs(outer(s$S1[i, ], s$S1[i, ], "-"))[upper.tri(diag(6))]), 0))
    div(class = "bx-tiles mx-tiles",
      div(class = "stat", div(class = "stat-v", sprintf("%.2f", pd)), div(class = "stat-l", L("noise audit: average gap between two raters on the same essay (band points)", "ノイズ監査：同じエッセイに対する 2 人の評定者の平均の差（段階点）"))),
      div(class = "stat", div(class = "stat-v", sprintf("%+.2f", d$bias)), div(class = "stat-l", L("bias: average error of all scores", "バイアス：全得点の平均誤差"))),
      div(class = "stat", div(class = "stat-v", sprintf("%.2f", d$mse1)), div(class = "stat-l", L("MSE of one rater's score", "評定者 1 人の得点の MSE"))),
      div(class = "stat", div(class = "stat-v", sprintf("%.2f", d$msek)), div(class = "stat-l", L(sprintf("MSE of the average of %d rater(s)", kk), sprintf("%d 人の評定者の平均の MSE", kk)))))
  })
  output$nz_heat <- renderPlotly({
    s <- sim(); M <- cbind(Truth = s$T, s$S1); o <- order(s$T); M <- M[o, ]
    plot_ly(x = colnames(M), y = rownames(M), z = M, type = "heatmap", colorscale = "Viridis", zmin = 1, zmax = 9,
            hovertemplate = "%{y} · %{x}: %{z:.1f}<extra></extra>", colorbar = list(title = "", len = .6)) |>
      layout(xaxis = list(type = "category", side = "top"), yaxis = list(type = "category", autorange = "reversed", title = tt("essays, weakest to strongest", "エッセイ（弱い順）")),
             shapes = list(list(type = "line", x0 = .5, x1 = .5, y0 = -.5, y1 = nrow(M) - .5, line = list(color = "#fff", width = 3)))) |> pl_clean()
  })
  output$nz_bar <- renderPlotly({
    d <- decomp(); kk <- k(); f <- if ("indep" %in% hyg()) 1 / kk else 1 / kk + (1 - 1 / kk) * .49
    comp <- c(d$bias^2, d$lvl, d$pat, d$occ)
    nm <- c(tt("bias²", "バイアス²"), tt("level noise²", "レベル・ノイズ²"), tt("pattern noise²", "パターン・ノイズ²"), tt("occasion noise²", "機会ノイズ²"))
    cols <- c("#7b5ea7", "#c2412d", "#e0a526", "#9aa3ad")
    xs <- c(tt("one rater", "評定者 1 人"), ttf("average of %d", "%d 人の平均", kk))
    p <- plot_ly()
    for (i in 1:4) p <- add_bars(p, x = xs, y = c(comp[i], if (i == 1) comp[i] else comp[i] * (if (i == 2 && "std" %in% hyg()) 1 else f)), name = nm[i], marker = list(color = cols[i]),
                                 hovertemplate = paste0(nm[i], ": %{y:.3f}<extra></extra>"))
    layout(p, barmode = "stack", yaxis = list(title = tt("mean squared error (band points²)", "平均二乗誤差（段階点²）")), xaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = xs),
           legend = list(orientation = "h", y = -.2), margin = list(t = 10)) |> pl_clean()
  })
  output$nz_bar_text <- renderUI({
    P("Averaging independent raters divides every kind of noise by k, but leaves bias untouched: if every rater is lenient, the average is lenient too. Untick 'Score independently' and the raters' errors become correlated, so averaging helps much less (the wisdom of crowds needs independent crowds).",
      "独立した評定者を平均すると、あらゆるノイズは k 分の 1 になるが、バイアスはそのまま残る：全員が甘ければ平均も甘い。「独立して採点」のチェックを外すと評定者の誤差が相関し、平均の効果はずっと小さくなる（群衆の知恵には独立した群衆が必要である）。", cls = "small-note")
  })
  output$nz_occ_plot <- renderPlotly({
    s <- sim(); x <- s$S1[, 1]; y <- s$S2[, 1]
    plot_ly(x = x, y = y, type = "scatter", mode = "markers", marker = list(size = 9, color = "#12877a"), text = rownames(s$S1), hovertemplate = "%{text}: %{x:.1f} → %{y:.1f}<extra></extra>") |>
      layout(shapes = list(list(type = "line", x0 = 1, x1 = 9, y0 = 1, y1 = 9, line = list(dash = "dash", color = "#9aa3ad"))),
             xaxis = list(title = tt("Monday", "月曜"), range = c(1, 9)), yaxis = list(title = tt("Friday", "金曜"), range = c(1, 9)),
             title = list(text = ttf("r = %.2f between two scorings by the same rater", "同じ評定者の 2 回の採点の r = %.2f", cor(x, y)), font = list(size = 12))) |> pl_clean()
  })
  output$nz_g <- renderPlotly({
    v <- nz_vc(sim()$S1); kk <- 1:10
    G <- v[["p"]] / (v[["p"]] + v[["pr"]] / kk); Phi <- v[["p"]] / (v[["p"]] + (v[["r"]] + v[["pr"]]) / kk)
    plot_ly(x = kk, y = G, type = "scatter", mode = "lines+markers", name = tt("G (relative: ranking students)", "G（相対：学生の順位づけ）"), line = list(color = "#12877a", width = 3)) |>
      add_trace(y = Phi, name = tt("Φ (absolute: pass/fail on a band)", "Φ（絶対：段階での合否）"), line = list(color = "#c2412d", width = 3)) |>
      layout(shapes = list(list(type = "line", x0 = k(), x1 = k(), y0 = 0, y1 = 1, line = list(dash = "dash")), list(type = "line", x0 = 1, x1 = 10, y0 = .8, y1 = .8, line = list(dash = "dot", color = "#9aa3ad"))),
             xaxis = list(title = tt("raters averaged", "平均する評定者数"), dtick = 1), yaxis = list(title = tt("dependability", "信頼度"), range = c(0, 1)), legend = list(orientation = "h", y = -.45), margin = list(b = 90)) |> pl_clean()
  })
  output$nz_g_text <- renderUI({
    v <- nz_vc(sim()$S1); tot <- sum(v)
    P(sprintf("Estimated variance components: essays %.0f%%, raters (level noise) %.0f%%, essay × rater + residual %.0f%%. Level noise hurts absolute decisions (Φ) but not rankings (G), because a harsh rater lowers everyone equally. This is generalizability theory: persons × raters × occasions is another slice of the Data Box (tab 3).",
              100 * v[["p"]] / tot, 100 * v[["r"]] / tot, 100 * v[["pr"]] / tot),
      sprintf("推定された分散成分：エッセイ %.0f%%、評定者（レベル・ノイズ）%.0f%%、エッセイ × 評定者 + 残差 %.0f%%。レベル・ノイズは絶対的な判定（Φ）を損なうが、順位づけ（G）は損なわない。厳しい評定者は全員を等しく下げるからである。これが一般化可能性理論である：人 × 評定者 × 機会は、データボックス（タブ 3）のもう一つの面である。",
              100 * v[["p"]] / tot, 100 * v[["r"]] / tot, 100 * v[["pr"]] / tot), cls = "small-note")
  })
  output$nz_notes <- renderUI({
    tagList(
      tags$ul(
        LI("Level noise: some raters are simply harsher. Fix: calibration sessions, or standardize each rater's scores, or make sure every student meets the same mix of raters.",
           "レベル・ノイズ：単に厳しい評定者がいる。対策：較正セッション、評定者ごとの得点の標準化、あるいはすべての学生が同じ組み合わせの評定者に当たるようにする。"),
        LI("Pattern noise: one rater punishes article errors, another loves a personal anecdote. Fix: an analytic rubric with anchor essays, scoring one criterion at a time across all essays (the book's 'mediating assessments protocol').",
           "パターン・ノイズ：ある評定者は冠詞の誤りに厳しく、別の評定者は個人的なエピソードを好む。対策：アンカー・エッセイつきの分析的ルーブリック、全エッセイを 1 つの観点ずつ採点する（本書の「媒介評価プロトコル」）。"),
        LI("Occasion noise: tired on Friday, generous after a good essay. Fix: shuffle the order, take breaks, re-score a sample to check drift.",
           "機会ノイズ：金曜は疲れている、よいエッセイの後は甘くなる。対策：順序をシャッフルする、休憩をとる、一部を再採点してずれを確認する。"),
        LI("Independence: share scores only after everyone has scored. Discussion first creates a cascade, and the second opinion stops being a second opinion.",
           "独立性：全員が採点し終えてから得点を共有する。先に話し合うと同調の連鎖が起こり、セカンドオピニオンがセカンドオピニオンでなくなる。")),
      P("For your own ratings (e.g., ICNALE GRA or speaking tests): report rater agreement and the variance due to raters, not just an overall α. Many-facet Rasch measurement (FACETS) and G-theory both estimate rater severity directly.",
        "自分の評定（例：ICNALE GRA やスピーキング・テスト）では、全体の α だけでなく、評定者間の一致と評定者による分散も報告しよう。多相ラッシュ測定（FACETS）と G 理論は、どちらも評定者の厳しさを直接推定する。", cls = "small-note"))
  })
}
