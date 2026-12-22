# =============================================================================
#  Measurement invariance: the steps (tab 9) and theory construction (tab 13)
#  測定不変性のステップ（タブ 9）と理論構築（タブ 13）
#  A small two-group, one-factor CFA fitted by maximum likelihood to population
#  moments (n = 300 per group), so fit indices are exact and stable. Five
#  life-satisfaction items on a 1–7 scale (labels after the SWLS; Diener et al.,
#  1985). Steps follow Pendergast et al. (2017): configural → metric →
#  scalar → strict, with partial invariance. The theory-construction sub-tab
#  formalizes rival explanations of a group difference (Borsboom et al., 2021)
#  and shows which invariance pattern each predicts. Base R (nlminb).
# =============================================================================

mi_items <- c("Ideal", "Conditions", "Satisfied", "Important things", "Change nothing")
mi_items_ja <- c("理想に近い", "生活条件", "満足", "大切なもの", "変えたくない")
mi_A <- list(lam = c(1.2, 1.1, 1.3, 1.0, 0.9), tau = c(4.4, 4.6, 4.8, 4.5, 3.8), th = c(.6, .7, .5, .9, 1.2), psi = 1, kap = 0)
mi_steps <- c("configural", "metric", "scalar", "strict")

mi_moments <- function(P) list(S = P$psi * tcrossprod(P$lam) + diag(P$th), m = P$tau + P$lam * P$kap)

# unpack a parameter vector for a given step; `free` = items whose group-B parameters are freed (partial invariance)
mi_unpack <- function(x, step, free) {
  k <- match(step, mi_steps); i <- 0; take <- function(n) { v <- x[i + seq_len(n)]; i <<- i + n; v }
  lam1 <- take(5); tau1 <- take(5); th1 <- exp(take(5))
  lam2 <- lam1; if (k == 1) lam2 <- take(5) else if (length(free)) lam2[free] <- take(length(free))
  tau2 <- tau1; if (k <= 2) tau2 <- take(5) else if (length(free)) tau2[free] <- take(length(free))
  th2 <- th1; if (k <= 3) th2 <- exp(take(5)) else if (length(free)) th2[free] <- exp(take(length(free)))
  psi2 <- if (k == 1) 1 else exp(take(1)); kap2 <- if (k <= 2) 0 else take(1)
  list(A = list(lam = lam1, tau = tau1, th = th1, psi = 1, kap = 0), B = list(lam = lam2, tau = tau2, th = th2, psi = psi2, kap = kap2), n = i)
}
mi_start <- function(step, free, MA, MB) {
  k <- match(step, mi_steps); sA <- sqrt(diag(MA$S)); lam <- .8 * sA; th <- log(.4 * diag(MA$S))
  c(lam, MA$m, th, if (k == 1) .8 * sqrt(diag(MB$S)) else if (length(free)) lam[free],
    if (k <= 2) MB$m else if (length(free)) MB$m[free], if (k <= 3) log(.4 * diag(MB$S)) else if (length(free)) th[free],
    if (k >= 2) 0, if (k >= 3) 0)
}
mi_F <- function(S, m, P) {
  M <- mi_moments(P); Si <- tryCatch(solve(M$S), error = function(e) NULL); if (is.null(Si)) return(1e6)
  d <- m - M$m
  as.numeric(determinant(M$S)$modulus) + sum(diag(S %*% Si)) - as.numeric(determinant(S)$modulus) - 5 + as.numeric(t(d) %*% Si %*% d)
}
mi_fit <- function(TA, TB, step, free = integer(0), n = 300) {
  MA <- mi_moments(TA); MB <- mi_moments(TB)
  f <- function(x) { u <- mi_unpack(x, step, free); .5 * mi_F(MA$S, MA$m, u$A) + .5 * mi_F(MB$S, MB$m, u$B) }
  x0 <- mi_start(step, free, MA, MB)
  o <- nlminb(x0, f, control = list(eval.max = 4000, iter.max = 2000, rel.tol = 1e-12))
  u <- mi_unpack(o$par, step, free); N <- 2 * n
  chi <- max(0, N * o$objective); df <- 2 * (15 + 5) - u$n
  Fb <- .5 * (sum(log(diag(MA$S))) - as.numeric(determinant(MA$S)$modulus)) + .5 * (sum(log(diag(MB$S))) - as.numeric(determinant(MB$S)$modulus))
  chib <- N * Fb; dfb <- 2 * 10
  cfi <- 1 - max(chi - df, 0) / max(chib - dfb, chi - df, 1e-12)
  rmsea <- sqrt(max((chi - df) / (df * N), 0)) * sqrt(2)
  list(step = step, chi = chi, df = df, cfi = cfi, rmsea = rmsea, A = u$A, B = u$B)
}
mi_ladder <- function(TA, TB, free = integer(0)) lapply(mi_steps, function(s) mi_fit(TA, TB, s, if (s == "configural") integer(0) else free))
mi_tab <- function(L) {
  d <- data.frame(step = vapply(L, `[[`, "", "step"), chi = vapply(L, `[[`, 0, "chi"), df = vapply(L, `[[`, 0, "df"),
                  cfi = vapply(L, `[[`, 0, "cfi"), rmsea = vapply(L, `[[`, 0, "rmsea"))
  d$dcfi <- c(NA, diff(d$cfi)); d$drmsea <- c(NA, diff(d$rmsea)); ok <- c(TRUE, d$dcfi[-1] > -.01 & d$drmsea[-1] < .015)
  first <- which(!ok)[1]; if (!is.na(first) && first < length(ok)) ok[(first + 1):length(ok)] <- NA   # stop at the first failed step
  d$ok <- ok; d
}
mi_kappa_lat <- function(fit) fit$B$kap / sqrt(1)          # latent mean difference in group-A SD units (ψ_A = 1)
mi_obs_d <- function(TA, TB) { MA <- mi_moments(TA); MB <- mi_moments(TB); s <- sqrt((sum(MA$S) + sum(MB$S)) / 2); (sum(MB$m) - sum(MA$m)) / s }

mi_step_lab <- function(tt) c(configural = tt("Configural", "配置"), metric = tt("Metric (weak)", "計量（弱）"), scalar = tt("Scalar (strong)", "スカラー（強）"), strict = tt("Strict", "厳密"))

mi_tab_ui <- function(d, tt) {
  lab <- mi_step_lab(tt)
  tags$table(class = "table table-sm mi-table",
    tags$thead(tags$tr(tags$th(""), tags$th("χ²"), tags$th("df"), tags$th("CFI"), tags$th("RMSEA"), tags$th("ΔCFI"), tags$th("ΔRMSEA"), tags$th(""))),
    tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(class = if (isFALSE(d$ok[i])) "bad" else if (is.na(d$ok[i])) "skip",
      tags$td(lab[[d$step[i]]]), tags$td(sprintf("%.1f", d$chi[i])), tags$td(d$df[i]), tags$td(sprintf("%.3f", d$cfi[i])), tags$td(sprintf("%.3f", d$rmsea[i])),
      tags$td(if (is.na(d$dcfi[i])) "" else sprintf("%+.3f", d$dcfi[i])), tags$td(if (is.na(d$drmsea[i])) "" else sprintf("%+.3f", d$drmsea[i])),
      tags$td(if (i == 1) "" else if (is.na(d$ok[i])) tt("not tested", "未検定") else if (d$ok[i]) "✓" else "✗")))))
}

# ---- tab 9 sub-tab: the steps ---------------------------------------------------------
mi_ui <- function() {
  nav_panel(L("Invariance steps (MGCFA)", "不変性のステップ（多母集団 CFA）"), value = "mi",
    layout_sidebar(fillable = FALSE, sidebar = sidebar(width = 330,
        div(class = "mini-label", L("What is really different in group B?", "B 群で本当に違うものは何か")),
        sel("mi_item", L("Item that behaves differently", "異なる振る舞いをする項目"), setNames(1:5, mi_items), selected = 5),
        sliderInput("mi_dlam", L("Its loading (slope) differs by", "その負荷量（傾き）の差"), -.8, .8, 0, step = .05),
        sliderInput("mi_dtau", L("Its intercept (threshold) differs by", "その切片（閾値）の差"), -1.5, 1.5, .8, step = .05),
        sliderInput("mi_dth", L("Its residual variance is multiplied by", "その残差分散の倍率"), .3, 3, 1, step = .05),
        sliderInput("mi_kap", L("True latent mean difference (B − A, SD units)", "真の潜在平均の差（B − A、SD 単位）"), -1, 1, .3, step = .05),
        sliderInput("mi_psi", L("Latent variance in group B", "B 群の潜在分散"), .4, 2, 1, step = .05),
        tags$hr(),
        rb("mi_step", L("Model step shown in the plots", "グラフに示すモデルのステップ"), mi_steps, c("Configural", "Metric (weak)", "Scalar (strong)", "Strict"),
           c("配置", "計量（弱）", "スカラー（強）", "厳密"), selected = "scalar"),
        checkboxInput("mi_partial", L("Partial invariance: free the flagged item in group B", "部分不変：指摘された項目を B 群で自由推定する"), FALSE)),
      P("Pendergast et al. (2017) describe measurement equivalence as a staircase of nested multi-group CFA models: each step forces one more kind of parameter to be equal across groups and asks whether fit gets meaningfully worse. Here each item's expected score is a line: slope = loading, height = intercept, band = residual SD. Group A solid, group B dashed; the thin grey lines are the truth.",
        "Pendergast ら（2017）は、測定等価性を入れ子になった多母集団 CFA モデルの階段として説明している：各ステップで、もう 1 種類のパラメータを集団間で等しいと仮定し、適合が意味のある程度悪化するかを問う。ここでは各項目の期待得点を直線で表す：傾き＝負荷量、高さ＝切片、帯＝残差の SD。A 群は実線、B 群は破線、細い灰色の線が真の値である。", cls = "small-note"),
      card(card_header(uiOutput("mi_head", inline = TRUE)), plotlyOutput("mi_lines", height = "330px", fill = FALSE), uiOutput("mi_step_text")),
      layout_columns(col_widths = c(7, 5),
        card(card_header(L("Fit at each step (n = 300 per group)", "各ステップの適合（各群 n = 300）")), uiOutput("mi_table"), plotlyOutput("mi_cfi", height = "220px", fill = FALSE)),
        card(card_header(L("What would you conclude about the group means?", "集団の平均について何を結論するか")), plotlyOutput("mi_means", height = "260px", fill = FALSE), uiOutput("mi_mean_text"))),
      PB("Pendergast et al. note that strict invariance is often treated as optional, but comparing observed sum scores quietly assumes it. Which step does your own comparison (e.g., two universities, two years, two language versions) actually need?",
         "Pendergast らは、厳密不変性はしばしば任意とみなされると述べているが、観測された合計得点を比較することは暗黙のうちにそれを仮定している。あなた自身の比較（例：二つの大学、二つの年度、二つの言語版）が実際に必要とするのはどのステップだろうか。")))
}

mi_server <- function(input, output, session, tt, lg) {
  TB <- reactive({
    j <- as.integer(input$mi_item %||% 5); B <- mi_A
    B$lam[j] <- B$lam[j] + (input$mi_dlam %||% 0); B$tau[j] <- B$tau[j] + (input$mi_dtau %||% .8); B$th[j] <- B$th[j] * (input$mi_dth %||% 1)
    B$kap <- input$mi_kap %||% .3; B$psi <- input$mi_psi %||% 1; B
  })
  free <- reactive(if (isTRUE(input$mi_partial)) as.integer(input$mi_item %||% 5) else integer(0))
  lad <- reactive(mi_ladder(mi_A, TB(), free()))
  cur <- reactive(lad()[[match(input$mi_step %||% "scalar", mi_steps)]])
  output$mi_head <- renderUI({ s <- input$mi_step %||% "scalar"; lab <- mi_step_lab(tt)
    L(paste0("What the ", lab[[s]], " model assumes: item lines for group A (solid) and B (dashed)"), paste0(lab[[s]], "モデルの仮定：A 群（実線）と B 群（破線）の項目の直線")) })
  output$mi_lines <- renderPlotly({
    f <- cur(); T <- TB(); eta <- seq(-2.5, 2.5, length.out = 41); j0 <- as.integer(input$mi_item %||% 5)
    nm <- if (lg() == "ja") mi_items_ja else mi_items
    pl <- lapply(1:5, function(j) {
      p <- plot_ly()
      p <- add_lines(p, x = eta, y = mi_A$tau[j] + mi_A$lam[j] * eta, line = list(color = "#c9ced4", width = 1, dash = "dot"), hoverinfo = "none", showlegend = FALSE)
      p <- add_lines(p, x = eta, y = T$tau[j] + T$lam[j] * eta, line = list(color = "#c9ced4", width = 1, dash = "dot"), hoverinfo = "none", showlegend = FALSE)
      for (g in c("A", "B")) { P <- f[[g]]; y <- P$tau[j] + P$lam[j] * eta; sd <- sqrt(P$th[j]); col <- if (g == "A") "18,135,122" else "194,65,45"
        p <- add_ribbons(p, x = eta, ymin = y - sd, ymax = y + sd, fillcolor = sprintf("rgba(%s,.10)", col), line = list(width = 0), hoverinfo = "none", showlegend = FALSE)
        p <- add_lines(p, x = eta, y = y, line = list(color = sprintf("rgb(%s)", col), width = if (j == j0) 3.5 else 2, dash = if (g == "A") "solid" else "dash"),
                       name = if (j == 1) paste(tt("group", "群"), g) else NULL, showlegend = j == 1, legendgroup = g,
                       hovertemplate = sprintf("%s · λ = %.2f, τ = %.2f, θ = %.2f<extra>%s</extra>", g, P$lam[j], P$tau[j], P$th[j], nm[j])) }
      layout(p, annotations = list(list(text = paste0(if (j == j0) "▶ " else "", nm[j]), x = .5, y = 1.08, xref = "paper", yref = "paper", showarrow = FALSE, font = list(size = 12))),
             xaxis = list(title = "η", range = c(-2.5, 2.5)), yaxis = list(range = c(0.5, 8.5), title = if (j == 1) tt("expected item score (1–7)", "期待項目得点（1〜7）") else ""))
    })
    subplot(pl, nrows = 1, shareY = TRUE, titleX = TRUE, titleY = TRUE, margin = .015) |> layout(legend = list(orientation = "h", y = -.25), margin = list(t = 40)) |> pl_clean()
  })
  output$mi_step_text <- renderUI({
    s <- input$mi_step %||% "scalar"
    txt <- list(
      configural = c("Same items, same factor, in both groups; every number free. Passing it means the construct has the same shape (Pendergast et al.: the 'same pattern of fixed and free parameters'). It licenses no comparison of numbers yet.",
                     "両群で同じ項目が同じ因子に負荷し、数値はすべて自由。これを満たせば構成概念は同じ形をもつ（Pendergast らの言う「固定・自由パラメータの同じパターン」）。まだ数値の比較は何も許されない。"),
      metric = c("Loadings equal: the lines become parallel within each item (same slope, i.e., one unit of the construct moves the item by the same amount). Licenses comparing correlations, regression slopes and factor variances across groups.",
                 "負荷量が等しい：各項目の直線が平行になる（同じ傾き。構成概念 1 単位が項目を同じだけ動かす）。集団間で相関、回帰の傾き、因子分散を比べることが許される。"),
      scalar = c("Intercepts (thresholds, with ordinal items) equal too: the lines coincide, so people with the same latent level get the same expected score. Licenses comparing latent means. If one item's intercept really differs, the model must squeeze that difference into the latent mean or into misfit.",
                 "切片（順序項目なら閾値）も等しい：直線が一致し、同じ潜在水準の人は同じ期待得点をとる。潜在平均の比較が許される。ある項目の切片が本当に違う場合、モデルはその差を潜在平均か不適合のどちらかに押し込まなければならない。"),
      strict = c("Residual variances equal too: the bands have the same width. Needed before comparing observed sum or mean scores, because only then is the noise the same in both groups. Pendergast et al. treat this step as optional for latent comparisons.",
                 "残差分散も等しい：帯の幅が同じになる。観測された合計点や平均点を比べる前に必要である。両群のノイズが同じになるのはこのときだけだからである。Pendergast らは、潜在変数の比較についてはこのステップを任意としている。"))
    P(txt[[s]][1], txt[[s]][2], cls = "small-note")
  })
  output$mi_table <- renderUI({ d <- mi_tab(lad()); tagList(mi_tab_ui(d, tt),
    P("Rule of thumb for rejecting a step: CFI drops by .010 or more (Cheung & Rensvold, 2002), together with RMSEA rising by .015 or more (Chen, 2007). With very large samples χ² rejects almost everything, so the change in fit indices is used instead.",
      "ステップを棄却する経験則：CFI が .010 以上低下（Cheung & Rensvold, 2002）し、RMSEA が .015 以上上昇（Chen, 2007）。標本が非常に大きいと χ² はほとんどすべてを棄却するため、適合指標の変化が代わりに使われる。", cls = "small-note")) })
  output$mi_cfi <- renderPlotly({
    d <- mi_tab(lad()); lab <- unname(mi_step_lab(tt)[d$step])
    plot_ly(x = lab, y = d$cfi, type = "scatter", mode = "lines+markers", marker = list(size = 12, color = ifelse(is.na(d$ok), "#c9ced4", ifelse(d$ok, "#12877a", "#c2412d"))), line = list(color = "#9aa3ad"),
            hovertemplate = "%{x}: CFI = %{y:.3f}<extra></extra>") |>
      layout(xaxis = list(type = "category", categoryorder = "array", categoryarray = lab, title = ""), yaxis = list(title = "CFI", range = c(min(.85, min(d$cfi) - .01), 1.005)), margin = list(t = 10)) |> pl_clean()
  })
  output$mi_means <- renderPlotly({
    L <- lad(); T <- TB(); trueK <- T$kap
    sc <- L[[3]]$B$kap; obs <- mi_obs_d(mi_A, T)
    x <- c(tt("true latent", "真の潜在"), tt("scalar model", "スカラーモデル"), tt("observed sum score (d)", "観測合計点（d）"))
    y <- c(trueK, sc, obs)
    plot_ly(x = x, y = y, type = "bar", marker = list(color = c("#9aa3ad", "#12877a", "#e0a526")), text = sprintf("%+.2f", y), textposition = "outside", hoverinfo = "none") |>
      layout(xaxis = list(type = "category", categoryorder = "array", categoryarray = x, title = ""), yaxis = list(title = tt("B − A (SD units)", "B − A（SD 単位）"), range = range(c(y, 0)) + c(-.3, .3)), margin = list(t = 10)) |> pl_clean()
  })
  output$mi_mean_text <- renderUI({
    L <- lad(); T <- TB(); sc <- L[[3]]$B$kap
    P(sprintf("The truth is %+.2f. A scalar model that ignores the noninvariant item estimates %+.2f; tick 'Partial invariance' to free that item and the estimate returns to the truth (when the remaining items are invariant). The observed sum-score difference mixes the true difference with the item's bias.", T$kap, sc),
      sprintf("真の値は %+.2f。不変でない項目を無視したスカラーモデルは %+.2f と推定する。「部分不変」にチェックを入れてその項目を自由推定すると、（残りの項目が不変なら）推定値は真の値に戻る。観測された合計点の差は、真の差と項目のバイアスを混ぜ合わせている。", T$kap, sc), cls = "small-note")
  })
}

# ---- tab 13 sub-tab: theory construction --------------------------------------------
tc_theories <- c("none", "refgroup", "acq", "ers", "item")
tc_ui <- function() {
  nav_panel(L("Theory construction (TCM)", "理論構築（TCM）"), value = "tcm",
    P("Borsboom et al. (2021) propose five steps: (1) identify a phenomenon, (2) write a prototheory, (3) formalize it, (4) check whether the formal model reproduces the phenomenon, (5) evaluate it. Here the phenomenon is a familiar one: people on an island report higher life satisfaction than people on the mainland. Formalize rival explanations as generative models of the item responses and see what each one predicts for invariance testing.",
      "Borsboom ら（2021）は五つのステップを提案している：(1) 現象を特定する、(2) 原理論を書く、(3) それを形式化する、(4) 形式モデルが現象を再現するかを確かめる、(5) 評価する。ここでの現象はよく知られたものである：島の人々は本土の人々より高い生活満足度を報告する。対立する説明を項目反応の生成モデルとして形式化し、それぞれが不変性の検定について何を予測するかを見よう。", cls = "small-note"),
    layout_columns(col_widths = c(4, 8),
      card(card_header(L("Steps 2–3: prototheory, formalized", "ステップ 2〜3：原理論とその形式化")),
        rb("tc_th", L("Rival explanation (in addition to any true difference)", "対立する説明（真の差に加えて）"), tc_theories,
           c("None: only a true difference", "Reference-group effect", "Acquiescence (agreeing more)", "Extreme responding", "One item means something different"),
           c("なし：真の差のみ", "参照集団効果", "黙従傾向（よく同意する）", "極端回答傾向", "ある項目の意味が異なる")),
        sliderInput("tc_true", L("True well-being difference (island − mainland, SD)", "真のウェルビーイングの差（島 − 本土、SD）"), -.6, .8, .2, step = .05),
        sliderInput("tc_str", L("Strength of the rival mechanism", "対立するメカニズムの強さ"), 0, 1, .5, step = .05),
        uiOutput("tc_formal")),
      card(card_header(L("Step 4: what does each theory predict?", "ステップ 4：各理論は何を予測するか")),
        layout_columns(col_widths = c(6, 6), div(uiOutput("tc_table"), plotlyOutput("tc_cfi", height = "200px", fill = FALSE)),
                       div(plotlyOutput("tc_means", height = "260px", fill = FALSE), uiOutput("tc_verdict"))))),
    card(card_header(L("Step 5: evaluate, and what invariance testing cannot tell you", "ステップ 5：評価、そして不変性の検定が教えてくれないこと")), uiOutput("tc_notes")))
}

tc_server <- function(input, output, session, tt, lg) {
  TB <- reactive({
    th <- input$tc_th %||% "none"; d <- input$tc_true %||% .2; s <- input$tc_str %||% .5; B <- mi_A; B$kap <- d
    if (th == "refgroup") B$kap <- d - 1.0 * s                       # islanders judge against a lower local standard: shifts the anchor of the latent scale
    if (th == "acq") B$tau <- B$tau + .6 * s                         # adds the same amount to every item regardless of content
    if (th == "ers") { k <- 1 + .6 * s; B$lam <- B$lam * k; B$th <- B$th * k^2; B$tau <- 4 + (B$tau - 4) * k }   # stretches responses away from the midpoint
    if (th == "item") B$tau[5] <- B$tau[5] + 1.2 * s                # 'change almost nothing' read as contentment, not appraisal
    B
  })
  lad <- reactive(mi_ladder(mi_A, TB()))
  output$tc_formal <- renderUI({
    th <- input$tc_th %||% "none"
    f <- list(none = c("Island: η ~ N(δ, 1); x_ij = τ_j + λ_j η + ε. Same items, same meaning.", "島：η ~ N(δ, 1)；x_ij = τ_j + λ_j η + ε。同じ項目、同じ意味。"),
              refgroup = c("Islanders rate themselves against a local standard r lower than the mainland's: x_ij = τ_j + λ_j(η − r) + ε. Every item moves in proportion to its loading.",
                           "島の人は本土より r だけ低い地元の基準で自分を評価する：x_ij = τ_j + λ_j(η − r) + ε。すべての項目が負荷量に比例して動く。"),
              acq = c("Islanders add a constant a to every answer: x_ij = τ_j + a + λ_j η + ε. All five items here are positively keyed, as in the SWLS.",
                      "島の人はすべての回答に定数 a を加える：x_ij = τ_j + a + λ_j η + ε。ここでの 5 項目は SWLS と同様にすべて正方向の項目である。"),
              ers = c("Islanders stretch answers away from the midpoint by a factor k: x_ij = 4 + k(τ_j − 4 + λ_j η + ε).", "島の人は回答を中点から k 倍に引き伸ばす：x_ij = 4 + k(τ_j − 4 + λ_j η + ε)。"),
              item = c("For islanders, 'If I could live my life over, I would change almost nothing' expresses contentment with fate rather than an appraisal: its intercept shifts by c.",
                       "島の人にとって「人生をやり直せるとしても、ほとんど何も変えない」は、評価ではなく運命への満足を表す：その切片が c だけずれる。"))
    P(f[[th]][1], f[[th]][2], cls = "td-formula mi-formal")
  })
  output$tc_table <- renderUI(mi_tab_ui(mi_tab(lad()), tt))
  output$tc_cfi <- renderPlotly({
    d <- mi_tab(lad()); lab <- unname(mi_step_lab(tt)[d$step])
    plot_ly(x = lab, y = d$cfi, type = "scatter", mode = "lines+markers", marker = list(size = 11, color = ifelse(is.na(d$ok), "#c9ced4", ifelse(d$ok, "#12877a", "#c2412d"))), line = list(color = "#9aa3ad"), hoverinfo = "y") |>
      layout(xaxis = list(type = "category", categoryorder = "array", categoryarray = lab, title = ""), yaxis = list(title = "CFI", range = c(min(.85, min(d$cfi) - .01), 1.005)), margin = list(t = 10)) |> pl_clean()
  })
  output$tc_means <- renderPlotly({
    L <- lad(); T <- TB(); trueD <- input$tc_true %||% .2
    x <- c(tt("true well-being", "真のウェルビーイング"), tt("scalar model", "スカラーモデル"), tt("observed scores", "観測得点"))
    y <- c(trueD, L[[3]]$B$kap, mi_obs_d(mi_A, T))
    plot_ly(x = x, y = y, type = "bar", marker = list(color = c("#9aa3ad", "#12877a", "#e0a526")), text = sprintf("%+.2f", y), textposition = "outside", hoverinfo = "none") |>
      layout(xaxis = list(type = "category", categoryorder = "array", categoryarray = x, title = ""), yaxis = list(title = tt("island − mainland (SD)", "島 − 本土（SD）"), range = range(c(y, 0)) + c(-.3, .3)), margin = list(t = 10)) |> pl_clean()
  })
  output$tc_verdict <- renderUI({
    d <- mi_tab(lad()); L <- lad(); err <- L[[3]]$B$kap - (input$tc_true %||% .2)
    fail <- d$step[!is.na(d$ok) & !d$ok]; passed <- !length(fail)
    P(sprintf("Invariance testing: %s. Error in the scalar-model mean difference: %+.2f SD.", if (passed) "all steps pass" else paste("fails at the", fail[1], "step"), err),
      sprintf("不変性の検定：%s。スカラーモデルの平均差の誤差：%+.2f SD。", if (passed) "すべてのステップを通過" else paste0(fail[1], " のステップで棄却"), err))
  })
  output$tc_notes <- renderUI({
    tagList(
      tags$ul(
        LI("Reference-group effect: every step passes, yet the mean difference is wrong. A shift of the whole latent scale is invisible to invariance tests; only an external criterion (behaviour, health, an objective anchor, vignettes) can catch it. This is the logic Kusano & Jami (2025) used with subjective SES and GDP.",
           "参照集団効果：すべてのステップを通過するのに、平均差は誤っている。潜在尺度全体のずれは不変性の検定には見えない。外的基準（行動、健康、客観的なアンカー、ビネット）だけがそれを捉えられる。これは Kusano & Jami（2025）が主観的 SES と GDP で用いた論理である。"),
        LI("Acquiescence with all items positively keyed looks almost like a true difference; balanced keying (some reversed items) would expose it as intercept non-invariance.",
           "すべて正方向の項目での黙従傾向は、真の差とほとんど区別できない。項目の方向をそろえない（逆転項目を含める）と、切片の非不変として露わになる。"),
        LI("Extreme responding stretches loadings and residuals together: metric invariance survives through the factor variance, intercept shifts stay small when item means sit near the midpoint, and strict invariance fails because the residual variances grow. Meanwhile the latent mean difference is inflated.",
           "極端回答傾向は負荷量と残差を一緒に引き伸ばす：計量不変性は因子分散を通じて保たれ、項目平均が中点に近いと切片のずれは小さいままで、残差分散が大きくなるため厳密不変性が棄却される。その間に潜在平均の差は過大になる。"),
        LI("One item with a different meaning produces the textbook pattern: scalar fails, and partial invariance (freeing that item, tab 9) recovers the true difference.",
           "意味の異なる項目が一つあると、教科書どおりのパターンになる：スカラーが棄却され、部分不変（その項目を自由推定、タブ 9）で真の差が回復する。")),
      P("This is the point where the debate in your reading list meets theory construction: a non-invariant result is not just a hurdle (Fischer et al.) or an irrelevance (Kusano et al.) but a prediction that some theories make and others do not. Write the theory down formally first, and the invariance pattern becomes evidence for or against it.",
        "ここで文献リストの論争が理論構築と出会う：非不変の結果は、単なる障害（Fischer ら）でも無関係なもの（Kusano ら）でもなく、ある理論は予測し、別の理論は予測しない予測である。まず理論を形式的に書き下せば、不変性のパターンはそれを支持または否定する証拠になる。", cls = "small-note"))
  })
}
