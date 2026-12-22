# =============================================================================
#  Tab 11 sub-tab — Forking paths, the multiverse and GRIM   分岐する小道
#  Ritchie (2020), Science Fictions; Gelman & Loken's "garden of forking
#  paths"; Simmons, Nelson & Simonsohn (2011) "false-positive psychology";
#  Steegen et al. (2016) multiverse; Simonsohn et al. (2020) specification
#  curve; Brown & Heathers (2017) GRIM test. Base R.
# =============================================================================

fk_study <- function(eff, nmax = 40) {
  n <- 2 * nmax; g <- rep(0:1, nmax); C <- rnorm(n); f <- rbinom(n, 1, .5); com <- rnorm(n)
  Y <- sapply(1:3, function(j) .45 * C + .6 * com + sqrt(1 - .45^2 - .6^2) * rnorm(n) + eff * g)
  list(g = g, C = C, f = f, Y = cbind(total = rowMeans(Y), Y))
}
fk_t <- function(y, g) {
  a <- y[g == 1]; b <- y[g == 0]; na <- length(a); nb <- length(b)
  if (na < 3 || nb < 3) return(c(d = NA, p = 1))
  sp <- sqrt(((na - 1) * var(a) + (nb - 1) * var(b)) / (na + nb - 2)); d <- (mean(a) - mean(b)) / sp
  c(d = d, p = 2 * pt(-abs(d / sqrt(1 / na + 1 / nb)), na + nb - 2))
}
fk_paths <- function(opts) {
  expand.grid(dv = if ("dv" %in% opts) 1:4 else 1, out = if ("out" %in% opts) 0:1 else 0, cov = if ("cov" %in% opts) 0:1 else 0,
              n = if ("stop" %in% opts) c(20, 30, 40) else 40, sub = if ("sub" %in% opts) 0:2 else 0)
}
fk_run <- function(s, P) {
  t(vapply(seq_len(nrow(P)), function(i) {
    r <- P[i, ]; keep <- rep(c(TRUE, FALSE), c(2 * r$n, 80 - 2 * r$n))
    if (r$sub == 1) keep <- keep & s$f == 1; if (r$sub == 2) keep <- keep & s$f == 0
    y <- s$Y[keep, r$dv]; g <- s$g[keep]; cc <- s$C[keep]
    if (r$cov == 1) y <- y - cov(y, cc) / var(cc) * cc
    if (r$out == 1) { z <- (y - mean(y)) / sd(y); y <- y[abs(z) <= 2]; g <- g[abs(z) <= 2] }
    fk_t(y, g) }, c(d = 0, p = 0)))
}
fk_dv_en <- c("total score", "subscale 1 (communication apprehension)", "subscale 2 (test anxiety)", "subscale 3 (fear of negative evaluation)")
fk_dv_ja <- c("合計得点", "下位尺度 1（コミュニケーション不安）", "下位尺度 2（テスト不安）", "下位尺度 3（否定的評価への恐れ）")

# GRIM: is a reported mean possible for n people answering k integer items?
fk_grim <- function(m, n, k, dec) {
  N <- n * k; tot <- round(m * N) + (-2:2); cand <- tot / N
  ok <- any(abs(round(cand, dec) - m) < 1e-9)
  list(ok = ok, cand = unique(round(cand, dec)), applicable = N < 10^dec)
}

fk_ui <- function() {
  nav_panel(L("Forking paths & GRIM", "分岐する小道と GRIM"), value = "forking",
    P("Ritchie's Science Fictions describes how honest researchers can still produce false findings: every analysis involves choices, and if the choice is made after seeing the data, one of the many paths will usually 'work'. Gelman and Loken call this the garden of forking paths.",
      "Ritchie の『Science Fictions』は、誠実な研究者でも誤った知見を生み出しうる仕組みを描いている：どの分析にも選択が含まれ、データを見た後で選べば、多くの小道のどれかがたいてい「うまくいく」。Gelman と Loken はこれを「分岐する小道の庭」と呼んだ。", cls = "small-note"),
    layout_columns(col_widths = c(4, 8),
      card(card_header(L("A shadowing study with no real effect", "真の効果がないシャドーイング研究")),
        P("Each run simulates 200 labs (100 when there are more than 40 paths; with every option ticked this can take 20–30 seconds in the browser). Two groups of up to 40 students (shadowing vs regular class), three FLCA subscales, a prior TOEIC score, and gender. Which choices will the analyst allow themselves after seeing the data?",
          "1 回の実行で 200 の研究室（小道が 40 本を超えると 100）をシミュレーションする（すべての選択肢にチェックを入れるとブラウザでは 20〜30 秒かかることがある）。最大 40 人ずつの 2 群（シャドーイング群と通常授業群）、FLCA の 3 つの下位尺度、事前の TOEIC 得点、性別。データを見た後で、分析者はどの選択を自分に許すか。", cls = "small-note"),
        checkboxGroupInput("fk_opts", NULL, choiceValues = c("dv", "out", "cov", "stop", "sub"), selected = c("dv", "out"),
          choiceNames = list(L("Report whichever outcome works (total or one of 3 subscales)", "うまくいった結果を報告する（合計か 3 下位尺度のどれか）"),
                             L("Drop 'outliers' (|z| > 2) or not", "「外れ値」（|z| > 2）を除くかどうか"),
                             L("Control for TOEIC or not", "TOEIC を統制するかどうか"),
                             L("Peek at n = 20, 30, 40 per group and stop when p < .05", "各群 n = 20、30、40 で途中確認し、p < .05 で止める"),
                             L("Also test women and men separately", "女性と男性を別々にも検定する"))),
        sliderInput("fk_eff", L("True effect (d)", "真の効果（d）"), 0, .8, 0, step = .05),
        actionButton("fk_run", L("Run the simulated labs", "シミュレーションの研究室を実行"), icon = icon("play"), class = "btn-sm btn-primary")),
      card(card_header(L("How often does at least one path give p < .05?", "少なくとも 1 つの小道で p < .05 となる頻度")),
        layout_columns(col_widths = c(6, 6), plotlyOutput("fk_rate", height = "300px", fill = FALSE), uiOutput("fk_rate_text")))),
    card(card_header(L("The multiverse: every defensible analysis of one dataset (specification curve)", "マルチバース：一つのデータセットのすべての妥当な分析（仕様曲線）")),
      layout_columns(col_widths = c(9, 3), plotlyOutput("fk_multi", height = "460px", fill = FALSE),
        div(actionButton("fk_mseed", L("New dataset", "新しいデータセット"), icon = icon("shuffle"), class = "btn-sm"), uiOutput("fk_multi_text")))),
    card(card_header(L("GRIM: is this mean even possible?", "GRIM：その平均値はそもそもありうるか")),
      layout_columns(col_widths = c(4, 8),
        div(numericInput("fk_gm", L("Reported mean", "報告された平均"), 5.19, step = .01),
            numericInput("fk_gn", L("Sample size n", "標本サイズ n"), 28, min = 1, step = 1),
            numericInput("fk_gk", L("Integer items averaged into the score", "得点に平均された整数項目の数"), 1, min = 1, step = 1),
            numericInput("fk_gd", L("Decimals reported", "報告された小数点以下の桁数"), 2, min = 1, max = 3, step = 1)),
        uiOutput("fk_grim"))),
    PB("Pre-registration does not forbid exploring; it labels which analyses were planned. Which of the forks above would you write into a pre-registration for your own study, and which would you report as exploratory?",
       "事前登録は探索を禁じるものではない。どの分析が計画されたものかを明示するものである。上の分岐のうち、あなた自身の研究の事前登録にはどれを書き込み、どれを探索的分析として報告するだろうか。"))
}

fk_server <- function(input, output, session, tt, lg) {
  ttf <- function(en, ja, ...) tt(sprintf(en, ...), sprintf(ja, ...))
  res <- eventReactive(input$fk_run, {
    opts <- input$fk_opts %||% character(0); P <- fk_paths(opts); eff <- input$fk_eff %||% 0
    set.seed(2024 + (input$fk_run %||% 0)); nsim <- if (nrow(P) > 40) 100 else 200
    out <- withProgress(message = tt("Running the labs…", "研究室を実行中…"), value = 0, {
      t(vapply(1:nsim, function(i) { if (i %% 20 == 0) incProgress(20 / nsim); s <- fk_study(eff); r <- fk_run(s, P); c(planned = r[1, "p"], any = min(r[, "p"])) }, c(planned = 0, any = 0))) })
    list(planned = mean(out[, "planned"] < .05), any = mean(out[, "any"] < .05), npath = nrow(P), eff = eff, nsim = nsim)
  }, ignoreNULL = FALSE)
  output$fk_rate <- renderPlotly({
    r <- res(); y <- 100 * c(r$planned, r$any)
    x <- c(tt("planned", "計画どおり"), ttf("best of %d", "%d 本の最良", r$npath))
    plot_ly(x = x, y = y, type = "bar", marker = list(color = c("#9aa3ad", "#c2412d")), text = sprintf("%.0f%%", y), textposition = "outside") |>
      layout(xaxis = list(type = "category", categoryorder = "array", categoryarray = x, title = "", tickangle = 0), yaxis = list(title = tt("% of labs with p < .05", "p < .05 の研究室の %"), range = c(0, 100)),
             shapes = if (r$eff == 0) list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 5, y1 = 5, line = list(dash = "dash"))) else list(), margin = list(t = 10)) |> pl_clean()
  })
  output$fk_rate_text <- renderUI({
    r <- res()
    if (r$eff == 0) P(sprintf("The true effect is zero, so every 'significant' result is a false positive. One planned test: %.0f%% (it should be about 5%%). Allowing %d paths: %.0f%%. Simmons, Nelson & Simonsohn (2011) showed that four such common choices together can push the false-positive rate above 60%%.",
                              100 * r$planned, r$npath, 100 * r$any),
                      sprintf("真の効果はゼロなので、「有意」な結果はすべて偽陽性である。計画した 1 つの検定：%.0f%%（約 5%% のはず）。%d 本の小道を許すと：%.0f%%。Simmons, Nelson & Simonsohn（2011）は、このようなよくある選択を四つ組み合わせると偽陽性率が 60%% を超えうることを示した。",
                              100 * r$planned, r$npath, 100 * r$any))
    else P(sprintf("With a real effect (d = %.2f), the planned test has %.0f%% power. Forking raises the hit rate to %.0f%%, but also inflates the reported effect sizes: the path that 'worked' is usually the one with the luckiest noise.", r$eff, 100 * r$planned, 100 * r$any),
           sprintf("真の効果がある場合（d = %.2f）、計画した検定の検出力は %.0f%%。分岐によって的中率は %.0f%% に上がるが、報告される効果量も膨らむ：「うまくいった」小道は、たいてい最も幸運なノイズをもつ小道である。", r$eff, 100 * r$planned, 100 * r$any))
  })
  multi <- reactive({
    set.seed(77 + (input$fk_mseed %||% 0)); s <- fk_study(input$fk_eff %||% 0)
    P <- fk_paths(c("dv", "out", "cov", "stop", "sub")); r <- fk_run(s, P); P$d <- r[, "d"]; P$p <- r[, "p"]
    P <- P[order(P$d), ]; P$rank <- seq_len(nrow(P)); P
  })
  output$fk_multi <- renderPlotly({
    P <- multi(); sig <- P$p < .05
    top <- plot_ly(P, x = ~rank, y = ~d, type = "scatter", mode = "markers", marker = list(size = 6, color = ifelse(sig, "#c2412d", "#9aa3ad")),
                   text = sprintf("d = %.2f, p = %.3f", P$d, P$p), hoverinfo = "text", showlegend = FALSE) |>
      layout(yaxis = list(title = tt("effect (d)", "効果（d）"), zeroline = TRUE))
    rows <- list(dv = paste0(tt("DV ", "従属変数 "), c("tot", "s1", "s2", "s3"))[P$dv], out = ifelse(P$out == 1, tt("outliers dropped", "外れ値除外"), NA),
                 cov = ifelse(P$cov == 1, tt("TOEIC controlled", "TOEIC 統制"), NA), n = paste0("n = ", P$n), sub = c(NA, tt("women", "女性"), tt("men", "男性"))[P$sub + 1])
    lev <- c(paste0(tt("DV ", "従属変数 "), c("tot", "s1", "s2", "s3")), tt("outliers dropped", "外れ値除外"), tt("TOEIC controlled", "TOEIC 統制"), "n = 20", "n = 30", "n = 40", tt("women", "女性"), tt("men", "男性"))
    yy <- unlist(rows); xx <- rep(P$rank, length(rows)); keep <- !is.na(yy)
    bot <- plot_ly(x = xx[keep], y = yy[keep], type = "scatter", mode = "markers", marker = list(size = 4, color = rep(ifelse(sig, "#c2412d", "#6b7480"), length(rows))[keep]),
                   hoverinfo = "none", showlegend = FALSE) |>
      layout(yaxis = list(type = "category", categoryorder = "array", categoryarray = rev(lev), title = ""))
    subplot(top, bot, nrows = 2, heights = c(.5, .5), shareX = TRUE, titleY = TRUE) |>
      layout(xaxis = list(title = tt("specifications, sorted by effect", "効果の大きさ順に並べた仕様")), margin = list(l = 120)) |> pl_clean()
  })
  output$fk_multi_text <- renderUI({
    P <- multi()
    P(sprintf("%d analyses of the same data. %d (%.0f%%) reach p < .05 (red). A paper reporting one of them looks clean; the curve shows the whole garden. Steegen et al. (2016) call this a multiverse analysis; Simonsohn et al. (2020) a specification curve.",
              nrow(P), sum(P$p < .05), 100 * mean(P$p < .05)),
      sprintf("同じデータの %d 通りの分析。そのうち %d（%.0f%%）が p < .05（赤）に達する。そのうちの 1 つだけを報告する論文はきれいに見えるが、この曲線は庭全体を見せる。Steegen ら（2016）はこれをマルチバース分析、Simonsohn ら（2020）は仕様曲線と呼ぶ。",
              nrow(P), sum(P$p < .05), 100 * mean(P$p < .05)), cls = "small-note")
  })
  output$fk_grim <- renderUI({
    req(is.numeric(input$fk_gm), is.numeric(input$fk_gn))
    m <- input$fk_gm; n <- input$fk_gn; k <- input$fk_gk %||% 1; dec <- input$fk_gd %||% 2
    if (any(is.na(c(m, n, k, dec))) || n < 1) return(NULL)
    g <- fk_grim(m, round(n), round(k), round(dec))
    tagList(
      div(class = paste("dm-fb", if (g$ok) "ok" else "no"),
        P(if (g$ok) sprintf("Consistent: %s can arise from %d people × %d item(s).", format(m, nsmall = dec), round(n), round(k))
          else sprintf("Inconsistent: no total of %d integer responses gives a mean of %s. The nearest possible means are %s.", round(n) * round(k), format(m, nsmall = dec), paste(format(setdiff(g$cand, m), nsmall = dec), collapse = ", ")),
          if (g$ok) sprintf("整合的：%s は %d 人 × %d 項目から生じうる。", format(m, nsmall = dec), round(n), round(k))
          else sprintf("不整合：%d 個の整数回答の合計から平均 %s は得られない。最も近い可能な平均は %s。", round(n) * round(k), format(m, nsmall = dec), paste(format(setdiff(g$cand, m), nsmall = dec), collapse = "、")))),
      if (!g$applicable) P("Warning: with n × items ≥ 10^decimals, almost every mean is possible, so GRIM cannot detect anything here.",
                           "注意：n × 項目数 ≥ 10^桁数 のときはほとんどすべての平均がありうるため、GRIM はここでは何も検出できない。", cls = "small-note"),
      P("How it works: a mean of integer responses is a total divided by n × items, so only certain values exist. Brown & Heathers (2017) checked published means this way and found many that could not have come from the reported sample sizes. An inconsistency may be a typo or a misreported n, so ask the authors before assuming anything worse. Try M = 3.48, n = 25 (possible) and M = 5.19, n = 28 (impossible).",
        "仕組み：整数回答の平均は、合計を n × 項目数で割ったものなので、特定の値しか存在しない。Brown & Heathers（2017）はこの方法で公刊論文の平均を確認し、報告された標本サイズからは生じえない平均を多数見つけた。不整合は誤植や n の誤記の可能性もあるので、悪い想定をする前に著者に問い合わせよう。M = 3.48、n = 25（可能）と M = 5.19、n = 28（不可能）を試そう。", cls = "small-note"))
  })
}
