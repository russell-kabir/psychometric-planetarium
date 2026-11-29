# =============================================================================
#  MDS map — multidimensional scaling as an addendum to the MTMM matrix
#  多次元尺度法（MDS）マップ
# =============================================================================

# Implied MTMM correlation matrix: x_tm = λ T_t + μ M_m + e (methods uncorrelated)
mtmm_R <- function(lt, lm, phi) {
  lm <- min(lm, sqrt(max(0, 1 - lt^2)))
  Phi <- matrix(c(1, -phi, -phi * .8, -phi, 1, phi, -phi * .8, phi, 1), 3)
  trait <- rep(1:3, 3); method <- rep(1:3, each = 3)
  R <- outer(1:9, 1:9, Vectorize(function(i, j) if (i == j) 1 else lt^2 * Phi[trait[i], trait[j]] + lm^2 * (method[i] == method[j])))
  list(R = R, trait = trait, method = method)
}

# Simulated English-vowel dissimilarities.
# Positions: approximate adult-male F1/F2 means in the spirit of Hillenbrand et al. (1995), converted to Bark.
# "Japanese L1 listener" compresses contrasts absent from the five-vowel system of Japanese (illustrative only).
vowels <- data.frame(
  v  = c("i", "ɪ", "e", "ɛ", "æ", "ɑ", "ɔ", "o", "ʊ", "u", "ʌ", "ɝ"),
  kw = c("heed", "hid", "hayed", "head", "had", "hod", "hawed", "hoed", "hood", "who'd", "hud", "heard"),
  F1 = c(342, 427, 476, 580, 588, 768, 652, 497, 469, 378, 623, 474),
  F2 = c(2322, 2034, 2089, 1799, 1952, 1333, 997, 910, 1122, 997, 1200, 1379),
  jp = c("i", "i", "e", "e", "a", "a", "o", "o", "u", "u", "a", "a"),   # nearest Japanese category
  stringsAsFactors = FALSE)
bark <- function(f) 26.81 * f / (1960 + f) - 0.53

vowel_D <- function(listener = "en", noise = .15, seed = 1) {
  set.seed(seed)
  X <- cbind(bark(vowels$F1), bark(vowels$F2))
  D <- as.matrix(dist(X))
  if (listener == "jp") {                      # same-category pairs are heard as much more similar
    same <- outer(vowels$jp, vowels$jp, "==")
    D[same] <- D[same] * .25
  }
  E <- matrix(rnorm(length(D), 0, noise), nrow(D)); E <- (E + t(E)) / 2
  D <- pmax(D + E * mean(D), .05); diag(D) <- 0
  dimnames(D) <- list(vowels$v, vowels$v)
  D
}

# Parse pasted text: a correlation matrix (square, header row) or raw data (rows = people)
parse_pasted <- function(txt) {
  txt <- trimws(txt %||% "")
  if (!nzchar(txt)) return(NULL)
  sep <- if (grepl("\t", txt)) "\t" else ","
  df <- tryCatch(utils::read.table(text = txt, sep = sep, header = TRUE, check.names = FALSE, stringsAsFactors = FALSE), error = function(e) NULL)
  if (is.null(df)) return(list(error = TRUE))
  if (!is.numeric(df[[1]])) { rn <- as.character(df[[1]]); df <- df[-1]; } else rn <- NULL
  df <- df[vapply(df, is.numeric, TRUE)]
  if (ncol(df) < 3) return(list(error = TRUE))
  M <- as.matrix(df)
  is_cor <- nrow(M) == ncol(M) && isTRUE(all.equal(M, t(M), check.attributes = FALSE, tolerance = 1e-6)) && all(abs(diag(M) - 1) < 1e-6)
  if (is_cor) { dimnames(M) <- list(colnames(M), colnames(M)); return(list(R = M, kind = "cor")) }
  if (nrow(M) < 5) return(list(error = TRUE))
  R <- stats::cor(M, use = "pairwise.complete.obs")
  list(R = R, kind = "raw", n = nrow(M))
}

cor_to_D <- function(R) { D <- 2 * (1 - R); D[D < 0] <- 0; D <- sqrt(D); diag(D) <- 0; D }

# Run MDS; keeps axes oriented consistently so the map doesn't flip as sliders move
run_mds <- function(D, k = 2, method = "metric") {
  n <- nrow(D); k <- min(k, n - 1)
  cm <- stats::cmdscale(D, k = k, eig = TRUE)
  X <- cm$points
  if (method == "nonmetric") {
    Dj <- D; off <- Dj[upper.tri(Dj)]
    if (any(off <= 0)) Dj[Dj <= 0 & row(Dj) != col(Dj)] <- 1e-4
    fit <- tryCatch(MASS::isoMDS(Dj, y = X, k = k, trace = FALSE), error = function(e) NULL)
    if (!is.null(fit)) X <- fit$points
  }
  X <- scale(X, scale = FALSE)
  for (j in seq_len(ncol(X))) if (X[which.max(abs(X[, j])), j] < 0) X[, j] <- -X[, j]
  dh <- as.matrix(dist(X))
  d0 <- D[upper.tri(D)]; d1 <- dh[upper.tri(dh)]
  disp <- if (method == "nonmetric") { o <- order(d0); f <- stats::isoreg(d0[o], d1[o])$yf; r <- numeric(length(d0)); r[o] <- f; r } else d0 * sum(d0 * d1) / sum(d0^2)
  stress <- sqrt(sum((d1 - disp)^2) / sum(d1^2))
  ev <- pmax(cm$eig, 0)
  list(X = X, stress = stress, d0 = d0, d1 = d1, disp = disp, ev = ev[seq_len(min(length(ev), 8))] / sum(ev), k = k)
}

stress_label <- function(s) {
  if (s < .025) c("excellent", "非常に良い") else if (s < .05) c("good", "良い") else if (s < .1) c("fair", "まずまず")
  else if (s < .2) c("poor", "不十分") else c("very poor", "非常に不十分")
}

# ---- UI -----------------------------------------------------------------------
mds_ui <- function() {
  nav_panel(L("MDS map", "MDS マップ"),
    layout_sidebar(
      sidebar = sidebar(width = 330,
        rb("mds_src", L("Data", "データ"), c("mtmm", "vowel", "paste"),
           c("MTMM matrix (3 traits × 3 methods)", "L2 vowel perception (simulated)", "Paste your own matrix or data"),
           c("MTMM 行列（3 特性 × 3 方法）", "L2 母音の知覚（シミュレーション）", "自分の行列やデータを貼り付ける")),
        conditionalPanel("input.mds_src == 'mtmm'",
          sliderInput("mds_trait", L("Trait loading", "特性の負荷量"), 0, .95, .7, step = .05),
          sliderInput("mds_meth", L("Method loading", "方法の負荷量"), 0, .8, .35, step = .05),
          sliderInput("mds_phi", L("Correlation between traits", "特性間の相関"), -.5, .9, .3, step = .05)),
        conditionalPanel("input.mds_src == 'vowel'",
          rb("mds_listener", L("Listener", "聞き手"), c("en", "jp"),
             c("English L1 listener", "Japanese L1 listener"), c("英語を L1 とする聞き手", "日本語を L1 とする聞き手")),
          sliderInput("mds_noise", L("Response noise", "反応のノイズ"), 0, .5, .15, step = .05)),
        conditionalPanel("input.mds_src == 'paste'",
          textAreaInput("mds_text", L("Paste CSV (with a header row)", "CSV を貼り付け（1 行目は見出し）"), rows = 7,
                        placeholder = Lc("A correlation matrix, or raw data with one person per row (Excel copy-paste works)",
                                         "相関行列、または 1 行 1 人の生データ（Excel からのコピー＆ペーストも可）"))),
        hr(),
        rb("mds_method", L("MDS type", "MDS の種類"), c("metric", "nonmetric"),
           c("Metric (classical, Torgerson)", "Nonmetric (Kruskal, rank order only)"), c("計量 MDS（古典的、Torgerson）", "非計量 MDS（Kruskal、順序のみ）")),
        rb("mds_k", L("Dimensions", "次元数"), c("2", "3"), c("2D", "3D"), c("2 次元", "3 次元"), inline = TRUE)),
      layout_columns(col_widths = c(7, 5),
        card(card_header(uiOutput("mds_head", inline = TRUE)), plotlyOutput("mds_map", height = "480px")),
        card(card_header(L("How good is the map?", "地図の当てはまり")),
          uiOutput("mds_fit"),
          plotlyOutput("mds_shep", height = "230px"),
          plotlyOutput("mds_eig", height = "170px"))),
      layout_columns(col_widths = c(7, 5),
        card(card_header(L("Reading the map", "地図の読み方")), uiOutput("mds_text_out")),
        card(card_header(L("MDS in a nutshell", "MDS の要点")),
          tags$ol(
            LIo("Start from (dis)similarities: here d = √(2(1 − r)), so r = 1 → 0 and r = 0 → 1.41.", "（非）類似度から出発する。ここでは d = √(2(1 − r)) とし、r = 1 なら 0、r = 0 なら 1.41。"),
            LIo("Find points in 2 or 3 dimensions whose distances reproduce those dissimilarities as well as possible.", "その非類似度をできるだけよく再現する距離をもつ点を、2 次元か 3 次元に配置する。"),
            LIo("Judge fit with stress (Kruskal: < .05 good, > .20 poor) and the Shepard plot.", "当てはまりはストレス（Kruskal：.05 未満で良い、.20 を超えると不十分）とシェパード図で判断する。"),
            LIo("Name the dimensions afterwards, from what separates the points. MDS does not name them for you.", "次元の名前は、点を分けているものを見て後からつける。MDS は名前をつけてくれない。")),
          P("MDS vs. factor analysis: FA asks which latent variables cause the correlations; MDS only asks how to draw them faithfully in a few dimensions. FA assumes a measurement model, while MDS is a map with no causal claim.",
            "MDS と因子分析：因子分析は「どの潜在変数が相関を生むか」を問い、MDS は「少ない次元でどう忠実に描くか」だけを問う。因子分析は測定モデルを仮定し、MDS は因果を主張しない地図である。", cls = "small-note"),
          code_box("D  <- sqrt(2 * (1 - R))            # correlations → distances",
                   "m  <- cmdscale(D, k = 2, eig = TRUE) # metric MDS",
                   "nm <- MASS::isoMDS(D, k = 2)        # nonmetric; nm$stress is in %",
                   "smacof::mds(D, ndim = 2, type = 'ordinal')  # modern alternative"),
          P("Further reading: Borg & Groenen (2005) Modern multidimensional scaling; Kruskal (1964) Psychometrika 29, 1–27; Davison (1983) Multidimensional scaling.",
            "参考文献：Borg & Groenen (2005)、Kruskal (1964) Psychometrika 29, 1–27、Davison (1983)。", cls = "small-note"))),
      card(review_box("mds")))
  )
}

# ---- Server --------------------------------------------------------------------
mds_server <- function(input, output, session, tt, lg) {
  tr_en <- c("Anxiety", "Self-efficacy", "WTC"); tr_ja <- c("不安", "自己効力感", "積極性")
  me_en <- c("Self", "Teacher", "Observed"); me_ja <- c("自己", "教員", "観察")

  mds_in <- reactive({
    src <- input$mds_src %||% "mtmm"
    if (src == "mtmm") {
      m <- mtmm_R(input$mds_trait, input$mds_meth, input$mds_phi)
      lab <- switch(lg(), ja = paste0(tr_ja[m$trait], "・", me_ja[m$method]), paste0(tr_en[m$trait], "·", me_en[m$method]))
      list(D = cor_to_D(m$R), lab = lab, src = src, trait = m$trait, method = m$method)
    } else if (src == "vowel") {
      D <- vowel_D(input$mds_listener %||% "en", input$mds_noise %||% .15)
      list(D = D, lab = paste0("/", vowels$v, "/ ", vowels$kw), src = src, group = vowels$jp)
    } else {
      p <- parse_pasted(input$mds_text)
      validate(need(!is.null(p), tt("Paste a correlation matrix or raw data to draw the map.", "地図を描くには、相関行列か生データを貼り付けてください。")))
      validate(need(is.null(p$error), tt("Could not read that. Use a header row and at least 3 numeric columns (and 5+ rows for raw data).",
                                          "読み取れませんでした。1 行目に見出しを入れ、数値の列を 3 つ以上（生データなら 5 行以上）にしてください。")))
      list(D = cor_to_D(p$R), lab = colnames(p$R), src = src, kind = p$kind, n = p$n)
    }
  })
  mds_fit <- reactive({ d <- mds_in(); run_mds(d$D, as.integer(input$mds_k %||% "2"), input$mds_method %||% "metric") })

  output$mds_head <- renderUI({
    switch(input$mds_src %||% "mtmm",
      mtmm = L("MTMM measures as a map: color = trait, shape = method", "MTMM の測定を地図にする：色＝特性、形＝方法"),
      vowel = L("English vowels as heard by the listener (simulated)", "聞き手が知覚した英語の母音（シミュレーション）"),
      paste = L("Your variables as a map", "あなたの変数の地図"))
  })

  output$mds_map <- renderPlotly({
    d <- mds_in(); f <- mds_fit(); X <- f$X
    k3 <- f$k == 3
    ax <- function(i) tt(paste("Dimension", i), paste0("次元 ", i))
    cols <- c(pal$red, pal$blue, pal$green); syms2 <- c("circle", "square", "diamond"); syms3 <- c("circle", "square", "diamond")
    if (d$src == "mtmm") {
      tn <- if (lg() == "ja") tr_ja else tr_en; mn <- if (lg() == "ja") me_ja else me_en
      df <- data.frame(x = X[, 1], y = X[, 2], z = if (k3) X[, 3] else 0, lab = d$lab,
                       tr = factor(tn[d$trait], levels = tn), me = factor(mn[d$method], levels = mn))
      p <- if (k3) plot_ly(df, x = ~x, y = ~y, z = ~z, type = "scatter3d", mode = "markers+text", text = ~lab,
                           color = ~tr, colors = cols, symbol = ~me, symbols = syms3, marker = list(size = 7))
           else plot_ly(df, x = ~x, y = ~y, type = "scatter", mode = "markers+text", text = ~lab,
                        textposition = c("top center", "bottom center", "middle right")[d$method],
                        color = ~tr, colors = cols, symbol = ~me, symbols = syms2, marker = list(size = 14, opacity = .85))
    } else if (d$src == "vowel") {
      jl <- c(i = "/i/", e = "/e/", a = "/a/", o = "/o/", u = "/u/")
      df <- data.frame(x = X[, 1], y = X[, 2], z = if (k3) X[, 3] else 0, lab = d$lab,
                       g = paste(tt("nearest Japanese", "最も近い日本語母音"), jl[d$group]))
      p <- if (k3) plot_ly(df, x = ~x, y = ~y, z = ~z, type = "scatter3d", mode = "markers+text", text = ~lab, color = ~g, marker = list(size = 6))
           else plot_ly(df, x = ~x, y = ~y, type = "scatter", mode = "markers+text", text = ~lab, textposition = "top center", color = ~g, marker = list(size = 12))
    } else {
      df <- data.frame(x = X[, 1], y = X[, 2], z = if (k3) X[, 3] else 0, lab = d$lab)
      p <- if (k3) plot_ly(df, x = ~x, y = ~y, z = ~z, type = "scatter3d", mode = "markers+text", text = ~lab, marker = list(size = 6, color = pal$blue))
           else plot_ly(df, x = ~x, y = ~y, type = "scatter", mode = "markers+text", text = ~lab, textposition = "top center", marker = list(size = 12, color = pal$blue))
    }
    if (k3) p <- p |> layout(scene = scene3d(ax(1), ax(2), ax(3), aspectmode = "data"))
    else p <- p |> layout(xaxis = list(title = ax(1), zeroline = FALSE), yaxis = list(title = ax(2), zeroline = FALSE, scaleanchor = "x"))
    p |> layout(legend = list(orientation = "h", y = -.15)) |> pl_clean()
  })

  output$mds_fit <- renderUI({
    f <- mds_fit(); s <- stress_label(f$stress)
    P(sprintf("Stress-1 = %.3f (%s). Kruskal's rule of thumb: < .05 good, > .20 poor.", f$stress, s[1]),
      sprintf("ストレス-1 = %.3f（%s）。Kruskal の目安：.05 未満で良い、.20 を超えると不十分。", f$stress, s[2]))
  })
  output$mds_shep <- renderPlotly({
    f <- mds_fit(); o <- order(f$d0)
    plot_ly() |>
      add_markers(x = f$d0, y = f$d1, marker = list(color = pal$blue, size = 6, opacity = .7), name = tt("Pairs", "ペア")) |>
      add_lines(x = f$d0[o], y = f$disp[o], line = list(color = pal$red, shape = if ((input$mds_method %||% "metric") == "nonmetric") "hv" else "linear"),
                name = tt("Fit", "当てはめ")) |>
      layout(title = list(text = tt("Shepard plot", "シェパード図"), font = list(size = 12)), showlegend = FALSE,
             xaxis = list(title = tt("Input dissimilarity", "入力した非類似度")), yaxis = list(title = tt("Map distance", "地図上の距離")),
             margin = list(t = 30)) |> pl_clean()
  })
  output$mds_eig <- renderPlotly({
    f <- mds_fit(); k <- f$k
    plot_ly(x = seq_along(f$ev), y = f$ev, type = "bar",
            marker = list(color = ifelse(seq_along(f$ev) <= k, pal$blue, "#d9d3c7"))) |>
      layout(title = list(text = tt("Share of variance per dimension (metric)", "次元ごとの分散の割合（計量）"), font = list(size = 11)),
             xaxis = list(title = "", dtick = 1), yaxis = list(title = "", tickformat = ".0%"), margin = list(t = 30)) |> pl_clean()
  })

  output$mds_text_out <- renderUI({
    d <- mds_in(); f <- mds_fit()
    if (d$src == "mtmm") {
      dh <- as.matrix(dist(f$X))
      same_t <- outer(d$trait, d$trait, "==") & !diag(9); same_m <- outer(d$method, d$method, "==") & !diag(9)
      wt <- mean(dh[same_t]); wm <- mean(dh[same_m])
      by_trait <- wt < wm
      tagList(
        P(sprintf("Average map distance within the same trait = %.2f; within the same method = %.2f.", wt, wm),
          sprintf("同じ特性どうしの地図上の平均距離 = %.2f、同じ方法どうし = %.2f。", wt, wm)),
        if (by_trait) P("The measures cluster by TRAIT: the three ways of measuring anxiety land together. This is the picture of convergent and discriminant validity.",
                        "測定は「特性」ごとにまとまっている。不安の三つの測り方が近くに集まる。収束的妥当性と弁別的妥当性が成り立っている姿である。", cls = "verdict-ok")
        else P("The measures cluster by METHOD: all self-reports sit together whatever they claim to measure. Method variance is winning, which is the Campbell & Fiske warning sign.",
               "測定は「方法」ごとにまとまっている。何を測るとしていても、自己報告どうしが近くに集まる。方法分散が勝っており、Campbell & Fiske の警告サインである。", cls = "verdict-bad"),
        P("The first dimensions show whichever shared variance is larger. When trait loading > method loading, dimensions 1–2 separate the traits and the method structure is pushed into dimensions 3–4 (see the variance bars). In 2D, the three measures of a trait can then sit on top of each other.",
          "最初の次元には、共有された分散のうち大きいほうが現れる。特性の負荷量 > 方法の負荷量なら、次元 1・2 が特性を分け、方法の構造は次元 3・4 に押しやられる（分散の棒グラフを見よう）。そのため 2 次元では、同じ特性の三つの測定が重なることがある。"),
        P("Stress is high for MTMM matrices because every measure also keeps its own unique (error) variance, which spreads all nine points apart in directions no low-dimensional map can show. Switch to 3D and watch stress fall. The lesson: a poor fit can be informative, not just a failure.",
          "MTMM 行列でストレスが高くなるのは、どの測定も固有の（誤差）分散をもち、それが 9 つの点を低次元の地図では表せない方向に押し広げるからである。3 次元に切り替えるとストレスが下がる。教訓：当てはまりの悪さは失敗であるだけでなく、情報でもある。", cls = "small-note"),
        PB("Try it: lower the trait loading to about .5 and raise the method loading to about .8. The map regroups by method. Then compare with the heatmap in the MTMM tab: which display makes the problem easier to see?",
           "やってみよう：特性の負荷量を .5 くらいに下げ、方法の負荷量を .8 くらいに上げる。地図は方法ごとにまとまり直す。そのあと MTMM タブのヒートマップと比べてみよう。問題が見えやすいのはどちらの表示か？"))
    } else if (d$src == "vowel") {
      tagList(
        P("With an English L1 listener the map recovers the vowel quadrilateral: one dimension tracks tongue height (F1) and the other front–back position (F2). MDS found these dimensions from dissimilarities alone; nobody told it about formants.",
          "英語を L1 とする聞き手では、地図に母音四角形が現れる。一つの次元は舌の高さ（F1）、もう一つは前後の位置（F2）に対応する。MDS は非類似度だけからこれらの次元を見つけた。フォルマントの情報は与えていない。"),
        P("Switch to a Japanese L1 listener: pairs that map onto one Japanese vowel (/i/–/ɪ/, /u/–/ʊ/, /æ/–/ʌ/–/ɑ/) collapse together. The perceptual space has fewer distinctions, as in the Perceptual Assimilation Model (Best & Tyler, 2007) and Flege's Speech Learning Model.",
          "日本語を L1 とする聞き手に切り替えると、日本語の一つの母音に対応するペア（/i/–/ɪ/、/u/–/ʊ/、/æ/–/ʌ/–/ɑ/）が重なる。知覚空間の区別が少なくなる。知覚同化モデル（Best & Tyler, 2007）や Flege の音声学習モデルと同じ考え方である。"),
        P("Simulated data: positions follow approximate formant means in the style of Hillenbrand et al. (1995); the Japanese-listener compression is illustrative, not empirical.",
          "シミュレーションによるデータ：位置は Hillenbrand ら（1995）の形式の近似的なフォルマント平均に基づく。日本語話者の聞き手における圧縮は説明のためのもので、実測値ではない。", cls = "small-note"),
        PB("Measurement link: if a listening test scores /ɪ/ vs. /i/ items, what construct does it measure for Japanese learners: hearing, or knowledge of spelling? That is a construct-irrelevant variance question.",
           "測定とのつながり：リスニングテストで /ɪ/ と /i/ を区別する項目を採点するとき、日本人学習者について何を測っていることになるか。聞き取りか、つづりの知識か。これは構成概念と無関係な分散の問題である。"))
    } else {
      tagList(
        P(if (identical(d$kind, "raw")) sprintf("Correlations computed from %d rows of raw data.", d$n) else "Read as a correlation matrix.",
          if (identical(d$kind, "raw")) sprintf("%d 行の生データから相関を計算した。", d$n) else "相関行列として読み込んだ。"),
        P("Look for clusters (subscales?), isolated items (poorly fitting or measuring something else?), and the order of points along each dimension. Then check whether a factor analysis (tab 4) tells the same story.",
          "まとまり（下位尺度か？）、孤立した項目（当てはまりが悪いか、別のものを測っているか？）、各次元に沿った点の並びを探そう。そのうえで因子分析（タブ 4）が同じ話をするか確かめよう。"),
        P("Nothing you paste leaves your browser.", "貼り付けたデータはブラウザの外に送信されません。", cls = "small-note"))
    }
  })
}
