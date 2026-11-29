# =============================================================================
#  Dialect space 方言空間 — vowel spaces and an MDS of dialects
#  Demo data are SIMULATED (illustrative patterns only). Real SPADE measures
#  (Stuart-Smith, Sonderegger & Mielke, 2024; https://osf.io/4jfrm/) are not
#  bundled: students download them under SPADE's own terms and load the file here.
# =============================================================================

lex <- data.frame(
  set = c("FLEECE", "KIT", "FACE", "DRESS", "TRAP", "LOT", "THOUGHT", "GOAT", "FOOT", "GOOSE", "STRUT", "NURSE"),
  F1 = c(342, 427, 476, 580, 588, 768, 652, 497, 469, 378, 623, 474),
  F2 = c(2322, 2034, 2089, 1799, 1952, 1333, 997, 910, 1122, 997, 1200, 1379), stringsAsFactors = FALSE)

# Illustrative dialect patterns (direction only; magnitudes are invented)
dialect_shifts <- list(
  "General American (sim.)"  = list(),
  "Southern British (sim.)"  = list(GOOSE = c(0, 600), GOAT = c(0, 250), TRAP = c(120, -150), STRUT = c(0, 150)),
  "Northern English (sim.)"  = list(STRUT = c(-150, -80), FACE = c(-60, 0), GOAT = c(-60, 0), TRAP = c(150, -200)),
  "Scottish (sim.)"          = list(FOOT = c(-90, 300), GOOSE = c(0, 400), LOT = c(-120, -250), FACE = c(-80, 0)),
  "Canadian (sim.)"          = list(TRAP = c(80, -320), DRESS = c(70, -100), KIT = c(40, -80), LOT = c(-100, -330)),
  "Southern US (sim.)"       = list(FACE = c(160, -250), DRESS = c(-80, 180), KIT = c(-40, 150), GOOSE = c(0, 450)))

sim_dialects <- function(n_spk = 8, seed = 3) {
  set.seed(seed)
  female_share <- c(.5, .25, .75, .5, .9, .1)              # deliberately unbalanced: why normalize?
  out <- list()
  for (d in seq_along(dialect_shifts)) {
    nm <- names(dialect_shifts)[d]; sh <- dialect_shifts[[d]]
    for (s in seq_len(n_spk)) {
      fem <- runif(1) < female_share[d]; k <- if (fem) 1.17 else 1        # vocal-tract scaling
      ofs <- rnorm(2, 0, c(25, 60))
      for (v in seq_len(nrow(lex))) {
        b <- c(lex$F1[v], lex$F2[v]); if (!is.null(sh[[lex$set[v]]])) b <- b + sh[[lex$set[v]]]
        for (tok in 1:3) out[[length(out) + 1]] <- data.frame(
          dialect = nm, speaker = paste0(substr(nm, 1, 3), s), sex = if (fem) "F" else "M", vowel = lex$set[v],
          F1 = k * (b[1] + ofs[1]) + rnorm(1, 0, 30), F2 = k * (b[2] + ofs[2]) + rnorm(1, 0, 80))
      }
    }
  }
  do.call(rbind, out)
}
dialect_demo <- sim_dialects()

guess_col <- function(nms, pats) { i <- which(grepl(paste(pats, collapse = "|"), nms, ignore.case = TRUE)); if (length(i)) nms[i[1]] else nms[1] }

normalize_vowels <- function(df, method) {
  if (method == "lobanov") {
    for (f in c("F1", "F2")) df[[f]] <- ave(df[[f]], df$speaker, FUN = function(x) (x - mean(x, na.rm = TRUE)) / stats::sd(x, na.rm = TRUE))
  } else if (method == "nearey") {
    g <- ave(log(df$F1) + log(df$F2), df$speaker, FUN = function(x) mean(x, na.rm = TRUE) / 2)
    df$F1 <- log(df$F1) - g; df$F2 <- log(df$F2) - g
  }
  df
}

dialect_ui <- function() {
  nav_panel(L("Dialect space", "方言空間"),
    layout_sidebar(
      sidebar = sidebar(width = 330,
        rb("dl_src", L("Data", "データ"), c("demo", "file"),
           c("Simulated demo (6 dialects)", "Load a SPADE vowel file (CSV)"), c("シミュレーションのデモ（6 方言）", "SPADE の母音ファイルを読み込む（CSV）")),
        conditionalPanel("input.dl_src == 'file'",
          fileInput("dl_file", L("CSV file", "CSV ファイル"), accept = c(".csv", ".tsv", ".txt")),
          uiOutput("dl_map")),
        rb("dl_norm", L("Speaker normalization", "話者による正規化"), c("none", "lobanov", "nearey"),
           c("None (raw Hz)", "Lobanov (z within speaker)", "Nearey (log-mean)"), c("なし（Hz のまま）", "Lobanov（話者内で z 化）", "Nearey（対数平均）"), selected = "lobanov"),
        uiOutput("dl_pick"),
        rb("dl_mds_k", L("MDS dimensions", "MDS の次元数"), c("2", "3"), c("2D", "3D"), c("2 次元", "3 次元"), inline = TRUE),
        hr(),
        P("SPADE: acoustic measures from 39 corpora (≈2,200 h, ≈8,600 speakers). Download the vowel formant measures from the SPADE OSF repository and cite Stuart-Smith, Sonderegger & Mielke (2024), doi:10.5255/UKDA-SN-854959. Files are read in your browser only.",
          "SPADE：39 コーパス（約 2,200 時間、約 8,600 名の話者）の音響測定値。SPADE の OSF リポジトリから母音フォルマントの測定値をダウンロードし、Stuart-Smith, Sonderegger & Mielke (2024), doi:10.5255/UKDA-SN-854959 を引用してください。ファイルはブラウザ内でのみ読み込まれます。", cls = "small-note"),
        tags$a(href = "https://osf.io/4jfrm/", target = "_blank", "osf.io/4jfrm"), " · ",
        tags$a(href = "https://spade.glasgow.ac.uk/", target = "_blank", "spade.glasgow.ac.uk")),
      layout_columns(col_widths = c(6, 6),
        card(card_header(L("Vowel spaces (dialect means)", "母音空間（方言ごとの平均）")), plotlyOutput("dl_space", height = "470px")),
        card(card_header(L("Dialects as a map (MDS of vowel systems)", "方言の地図（母音体系の MDS）")), plotlyOutput("dl_mds", height = "470px"))),
      layout_columns(col_widths = c(7, 5),
        card(card_header(L("Reading the two plots", "二つの図の読み方")), uiOutput("dl_text")),
        card(review_box("mds")))
    ))
}

dialect_server <- function(input, output, session, tt, lg) {
  raw <- reactive({
    if ((input$dl_src %||% "demo") == "demo") return(dialect_demo)
    f <- input$dl_file; validate(need(!is.null(f), tt("Choose a CSV file, or switch to the demo.", "CSV ファイルを選ぶか、デモに切り替えてください。")))
    sep <- if (grepl("\\.tsv$|\\.txt$", f$name, ignore.case = TRUE)) "\t" else ","
    d <- tryCatch(utils::read.csv(f$datapath, sep = sep, check.names = FALSE, stringsAsFactors = FALSE), error = function(e) NULL)
    validate(need(!is.null(d) && ncol(d) >= 4, tt("Could not read the file.", "ファイルを読み込めませんでした。")))
    d
  })
  output$dl_map <- renderUI({
    d <- raw(); n <- names(d)
    tagList(
      sel("dl_c_dialect", L("Dialect / corpus column", "方言・コーパスの列"), n, guess_col(n, c("dialect", "corpus", "variety", "region"))),
      sel("dl_c_speaker", L("Speaker column", "話者の列"), n, guess_col(n, c("speaker", "spk", "talker"))),
      sel("dl_c_vowel", L("Vowel column", "母音の列"), n, guess_col(n, c("lexical", "vowel", "phone", "label"))),
      sel("dl_c_f1", "F1", n, guess_col(n, c("^F1", "f1"))),
      sel("dl_c_f2", "F2", n, guess_col(n, c("^F2", "f2"))))
  })
  std <- reactive({
    d <- raw()
    if ((input$dl_src %||% "demo") == "file") {
      req(input$dl_c_dialect, input$dl_c_f2)
      d <- data.frame(dialect = as.character(d[[input$dl_c_dialect]]), speaker = as.character(d[[input$dl_c_speaker]]),
                      vowel = as.character(d[[input$dl_c_vowel]]), F1 = suppressWarnings(as.numeric(d[[input$dl_c_f1]])),
                      F2 = suppressWarnings(as.numeric(d[[input$dl_c_f2]])), stringsAsFactors = FALSE)
      d <- d[stats::complete.cases(d) & d$F1 > 0 & d$F2 > 0, ]
      validate(need(nrow(d) > 20, tt("Too few complete rows after mapping columns.", "列を対応づけた後の完全な行が少なすぎます。")))
    }
    normalize_vowels(d, input$dl_norm %||% "lobanov")
  })
  output$dl_pick <- renderUI({
    d <- std(); dl <- sort(unique(d$dialect)); vw <- names(sort(table(d$vowel), decreasing = TRUE))
    tagList(
      selectizeInput("dl_dialects", L("Dialects to show", "表示する方言"), dl, selected = head(dl, 6), multiple = TRUE),
      selectizeInput("dl_vowels", L("Vowels used", "使う母音"), vw, selected = head(vw, 12), multiple = TRUE))
  })
  means <- reactive({
    d <- std(); dsel <- input$dl_dialects; vsel <- input$dl_vowels
    if (length(dsel)) d <- d[d$dialect %in% dsel, ]; if (length(vsel)) d <- d[d$vowel %in% vsel, ]
    validate(need(length(unique(d$dialect)) >= 2, tt("Select at least two dialects.", "方言を二つ以上選んでください。")))
    # speaker means first, then dialect means (speakers, not tokens, are the sampling unit)
    sm <- stats::aggregate(cbind(F1, F2) ~ dialect + speaker + vowel, data = d, FUN = mean)
    stats::aggregate(cbind(F1, F2) ~ dialect + vowel, data = sm, FUN = mean)
  })
  output$dl_space <- renderPlotly({
    m <- means(); nr <- (input$dl_norm %||% "lobanov")
    unit <- switch(nr, none = "Hz", lobanov = "z", nearey = "log")
    plot_ly(m, x = ~F2, y = ~F1, color = ~dialect, text = ~vowel, type = "scatter", mode = "markers+text",
            textposition = "top center", textfont = list(size = 9), marker = list(size = 8, opacity = .85),
            colors = c(pal$blue, pal$red, pal$gold, pal$purple, pal$teal, pal$grey, pal$green, pal$ink)) |>
      layout(xaxis = list(autorange = "reversed", title = paste0("F2 (", unit, ") ← ", tt("front", "前舌"))),
             yaxis = list(autorange = "reversed", title = paste0("F1 (", unit, ") ← ", tt("high", "高"))),
             legend = list(orientation = "h", y = -.2, font = list(size = 10))) |> pl_clean()
  })
  dmds <- reactive({
    m <- means()
    w <- reshape(m, idvar = "dialect", timevar = "vowel", direction = "wide")
    X <- as.matrix(w[, -1, drop = FALSE]); rownames(X) <- w$dialect
    X <- X[, colSums(is.na(X)) == 0, drop = FALSE]
    validate(need(ncol(X) >= 4, tt("Too few vowels shared by all selected dialects.", "選んだ方言すべてに共通する母音が少なすぎます。")))
    D <- as.matrix(dist(X)); f <- run_mds(D, as.integer(input$dl_mds_k %||% "2"), "metric")
    list(f = f, lab = rownames(X), nv = ncol(X) / 2)
  })
  output$dl_mds <- renderPlotly({
    r <- dmds(); X <- r$f$X; k3 <- r$f$k == 3
    ax <- function(i) tt(paste("Dimension", i), paste0("次元 ", i))
    pad <- function(v) { r <- range(v); w <- max(diff(r), 1e-6); c(r[1] - .35 * w, r[2] + .35 * w) }
    p <- if (k3) plot_ly(x = X[, 1], y = X[, 2], z = X[, 3], text = r$lab, type = "scatter3d", mode = "markers+text", marker = list(size = 7, color = pal$blue)) |>
                 layout(scene = scene3d(ax(1), ax(2), ax(3), aspectmode = "data"))
         else plot_ly(x = X[, 1], y = X[, 2], text = r$lab, type = "scatter", mode = "markers+text", textposition = "top center", marker = list(size = 13, color = pal$blue)) |>
                 layout(xaxis = list(title = ax(1), zeroline = FALSE, range = pad(X[, 1])), yaxis = list(title = ax(2), zeroline = FALSE, range = pad(X[, 2])))
    p |> layout(annotations = list(list(x = 1, y = 0, xref = "paper", yref = "paper", xanchor = "right", showarrow = FALSE,
                                        text = sprintf("stress-1 = %.3f · %d %s", r$f$stress, r$nv, tt("vowels", "母音"))))) |> pl_clean()
  })
  output$dl_text <- renderUI({
    demo <- (input$dl_src %||% "demo") == "demo"
    tagList(
      if (demo) P("Simulated demo: each dialect gets textbook-style patterns, such as GOOSE-fronting in the South of England, TRAP-backing and the LOT–THOUGHT merger in Canada, FOOT–GOOSE in Scotland, a STRUT without the FOOT–STRUT split in the North, and the Southern US shift. Magnitudes are invented for teaching.",
                  "シミュレーションのデモ：各方言に教科書的なパターンを与えている。例えば、イングランド南部の GOOSE の前舌化、カナダの TRAP の後退と LOT–THOUGHT の合流、スコットランドの FOOT–GOOSE、北部で FOOT–STRUT が分裂していない STRUT、米国南部の母音推移などである。大きさは教育用に作ったものである。", cls = "small-note"),
      P("Left: each point is a dialect's average vowel (averaged over speakers first, so that talkative speakers do not dominate). Right: dialects become points, and dialects with similar vowel systems sit close together.",
        "左：各点は方言ごとの母音の平均（まず話者ごとに平均し、発話の多い話者が支配しないようにしている）。右：方言が点になり、母音体系の似た方言どうしが近くに並ぶ。"),
      P("Measurement lesson: set normalization to 'None'. In the demo the dialects differ in how many women were recorded (from 10% to 90%), and raw Hz mixes vocal-tract size with dialect. That is construct-irrelevant variance, and Lobanov normalization removes it. Watch the dialect map rearrange.",
        "測定の教訓：正規化を「なし」にしてみよう。デモでは方言ごとに録音された女性の割合が異なり（10% から 90%）、Hz のままでは声道の大きさと方言が混ざる。これは構成概念と無関係な分散であり、Lobanov 正規化がそれを取り除く。方言の地図が並び替わる様子を見よう。", cls = "verdict-bad"),
      PB("Connections: Data Box (speakers × vowels × dialects), G-theory (how much variance is speaker vs. dialect?), and measurement invariance (is 'the same vowel' comparable across corpora recorded differently?). For your learners: which of these Englishes is the target of a 'native-like' pronunciation test?",
         "つながり：データボックス（話者 × 母音 × 方言）、G 理論（分散のうち話者と方言はそれぞれどれくらいか）、測定不変性（異なる方法で録音されたコーパス間で「同じ母音」は比較可能か）。学習者にとって：「母語話者並み」の発音テストは、これらの英語のうちどれを目標にしているのか。"))
  })
}
