# =============================================================================
#  Tab 3 sub-tab — From the Data Box to Σ = ΛΦΛ′ + Θ   データボックスから Σ へ
#  Companion to the class worksheet. Six steps: slice → standardize →
#  R = Z′Z/n (average products) → factor hypothesis → residuals → another slice.
#  The worksheet numbers (5 students × 3 anxiety items) are built in, so
#  students can check every hand calculation. A simulated Data Box (persons ×
#  6 items × weeks) with separate between- and within-person factor
#  correlations shows why the slice decides what a factor means (ergodicity;
#  Molenaar, 2004). Base R + MASS.
# =============================================================================

bx_wz <- matrix(c(1.5, .5, 0, -.5, -1.5,  .5, 1.5, 0, -1.5, -.5,  0, .5, 1.5, -.5, -1.5), 5, 3,
                dimnames = list(paste0("S", 1:5), paste0("A", 1:3)))
bx_lam0 <- c(.8, .7, .6, .9, .8, .5)
bx_items <- c("A1", "A2", "A3", "B1", "B2", "B3")

# z-scores with the n divisor, so that R = Z'Z / n exactly
bx_zstd <- function(M) {
  m <- colMeans(M); C <- sweep(M, 2, m); s <- sqrt(colMeans(C^2)); s[s == 0] <- 1
  sweep(C, 2, s, "/")
}

# persons × 6 items × weeks. Items A1–A3 load on anxiety, B1–B3 on self-efficacy.
# Each factor = trait (between-person, correlation phb) + state (week-to-week, correlation phw).
bx_box <- function(N, W, tr, phb, phw, seed) {
  set.seed(seed)
  Tm <- MASS::mvrnorm(N, c(0, 0), matrix(c(1, phb, phb, 1), 2))
  Y <- array(NA_real_, c(N, 6, W), dimnames = list(paste0("P", 1:N), bx_items, paste0("W", 1:W)))
  fac <- c(1, 1, 1, 2, 2, 2)
  for (w in 1:W) {
    S <- MASS::mvrnorm(N, c(0, 0), matrix(c(1, phw, phw, 1), 2))
    for (j in 1:6) {
      f <- fac[j]; l <- bx_lam0[j]
      x <- l * (sqrt(tr) * Tm[, f] + sqrt(1 - tr) * S[, f]) + sqrt(1 - l^2) * rnorm(N)
      Y[, j, w] <- pmin(5, pmax(1, round(3 + .9 * x, 1)))
    }
  }
  Y
}

bx_sigma <- function(lam, k, phi = 0) {
  p <- length(lam); Lm <- matrix(0, p, k)
  if (k == 1) Lm[, 1] <- lam else { h <- p / 2; Lm[1:h, 1] <- lam[1:h]; Lm[(h + 1):p, 2] <- lam[(h + 1):p] }
  Ph <- if (k == 1) matrix(1) else matrix(c(1, phi, phi, 1), 2)
  C <- Lm %*% Ph %*% t(Lm); th <- 1 - diag(C)
  list(L = Lm, Phi = Ph, theta = th, S = C + diag(th, p))
}

# unweighted least squares on the off-diagonal (the diagonal is fitted exactly by Θ)
bx_fit_uls <- function(M, k, lam0, phi0 = 0) {
  p <- ncol(M); up <- upper.tri(M)
  f <- function(par) { s <- bx_sigma(par[1:p], k, if (k == 2) tanh(par[p + 1]) else 0)$S; sum((M - s)[up]^2) }
  par0 <- c(lam0, if (k == 2) atanh(max(-.95, min(.95, phi0))))
  o <- optim(par0, f, method = "BFGS", control = list(maxit = 500, reltol = 1e-12))
  list(lam = pmax(-.99, pmin(.99, o$par[1:p])), phi = if (k == 2) tanh(o$par[p + 1]) else 0)
}

# heatmap with numbers and an optional highlighted cell (j = column, i = row)
bx_heat <- function(M, xl, yl, zr = c(-1, 1), scale = div_scale, nums = TRUE, hl = NULL, fmt = "%.2f", hov = "%{y} × %{x}: %{z:.2f}") {
  p <- plot_ly(x = xl, y = yl, z = M, type = "heatmap", colorscale = scale, zmin = zr[1], zmax = zr[2],
               hovertemplate = paste0(hov, "<extra></extra>"), showscale = FALSE)
  if (nums && length(M) <= 160)
    p <- add_annotations(p, x = rep(xl, each = length(yl)), y = rep(yl, length(xl)), text = sprintf(fmt, { v <- as.vector(M); v[abs(v) < .005] <- 0; v }),
                         showarrow = FALSE, font = list(size = if (length(M) > 60) 9.5 else 12, color = "#1d2230"))
  shp <- if (is.null(hl)) list() else list(list(type = "rect", xref = "x", yref = "y", x0 = hl[1] - 1.5, x1 = hl[1] - .5,
                                                y0 = hl[2] - 1.5, y1 = hl[2] - .5, line = list(color = "#1d2230", width = 3)))
  layout(p, yaxis = list(autorange = "reversed", type = "category"), xaxis = list(type = "category", side = "top"),
         shapes = shp, margin = list(t = 40, l = 50, r = 10, b = 10)) |> pl_clean()
}

bx_steps_en <- c("1 Slice (A)", "2 Standardize (B)", "3 Average the products (B–C)", "4 Factor hypothesis (D–E)", "5 Residuals (D)", "6 Another slice (F)")
bx_steps_ja <- c("1 面を選ぶ（A）", "2 標準化（B）", "3 積の平均（B〜C）", "4 因子仮説（D〜E）", "5 残差（D）", "6 別の面（F）")

bx_ui <- function() {
  nav_panel(L("From the box to Σ = ΛΦΛ′ + Θ", "ボックスから Σ = ΛΦΛ′ + Θ へ"), value = "boxsigma",
    layout_sidebar(fillable = FALSE, sidebar = sidebar(width = 330,
        rb("bx_src", L("Data", "データ"), c("ws", "sim"), c("Worksheet: 5 students × 3 items", "Simulated Data Box: persons × 6 items × weeks"),
           c("ワークシート：5 人 × 3 項目", "シミュレーションのデータボックス：人 × 6 項目 × 週")),
        conditionalPanel("input.bx_src == 'ws'",
          rb("bx_tech_w", L("Slice (technique)", "面（技法）"), c("R", "Q"), c("R: correlate items over students", "Q: correlate students over items"),
             c("R：学生を通じて項目間の相関", "Q：項目を通じて学生間の相関"))),
        conditionalPanel("input.bx_src == 'sim'",
          rb("bx_tech_s", L("Slice (technique)", "面（技法）"), c("R", "P", "Q"),
             c("R: items over persons, one week", "P: items over weeks, one person", "Q: persons over items, one week"),
             c("R：1 週の人を通じて項目間の相関", "P：1 人の週を通じて項目間の相関", "Q：1 週の項目を通じて人と人の相関")),
          sliderInput("bx_w", L("Week used for R and Q", "R と Q で使う週"), 1, 40, 1, step = 1),
          sliderInput("bx_p", L("Person used for P", "P で使う人"), 1, 60, 1, step = 1),
          checkboxInput("bx_rowstd", L("Q: also standardize each person's row (a true Q correlation)", "Q：各人の行も標準化する（本来の Q 相関）"), FALSE),
          div(class = "mini-label", L("How the box was made", "ボックスの作り方")),
          sliderInput("bx_N", L("Persons", "人数"), 20, 200, 60, step = 10),
          sliderInput("bx_W", L("Weeks", "週数"), 8, 60, 40, step = 1),
          sliderInput("bx_tr", L("Trait share of each factor (stable between people)", "各因子に占める特性の割合（人の間で安定）"), .1, .9, .7, step = .05),
          sliderInput("bx_phb", L("Between-person φ (traits)", "個人間の φ（特性）"), -.9, .9, -.5, step = .05),
          sliderInput("bx_phw", L("Within-person φ (weekly states)", "個人内の φ（週ごとの状態）"), -.9, .9, .4, step = .05),
          actionButton("bx_seed", L("Resample", "再サンプリング"), icon = icon("shuffle"), class = "btn-sm")),
        tags$hr(),
        div(class = "mini-label", L("Your factor hypothesis (steps 4–5)", "あなたの因子仮説（ステップ 4〜5）")),
        uiOutput("bx_model_ui"),
        actionButton("bx_fit", L("Fit: least-squares loadings", "当てはめ：最小二乗の負荷量"), class = "btn-sm btn-primary")),
      card(rb("bx_step", NULL, as.character(1:6), bx_steps_en, bx_steps_ja, inline = TRUE), uiOutput("bx_head")),
      conditionalPanel("input.bx_step == '1'",
        card(card_header(L("X: the slice you cut from the box", "X：ボックスから切り出した面")), plotlyOutput("bx_x_heat", height = "430px", fill = FALSE), uiOutput("bx_s1_text"))),
      conditionalPanel("input.bx_step == '2'",
        layout_columns(col_widths = c(8, 4),
          card(card_header(L("Z: every column now has mean 0 and SD 1", "Z：各列が平均 0・SD 1 になった")), plotlyOutput("bx_z_heat", height = "430px", fill = FALSE)),
          card(card_header(L("Check", "確認")), uiOutput("bx_z_check")))),
      conditionalPanel("input.bx_step == '3'",
        layout_columns(col_widths = c(5, 7),
          card(card_header(L("One cell: the products, row by row", "1 つのセル：行ごとの積")), uiOutput("bx_pair_ui"),
               plotlyOutput("bx_prod", height = "300px", fill = FALSE), uiOutput("bx_r_text")),
          card(card_header(uiOutput("bx_r_head", inline = TRUE)), plotlyOutput("bx_r_heat", height = "430px", fill = FALSE)))),
      conditionalPanel("input.bx_step == '4'",
        layout_columns(col_widths = c(5, 7),
          card(card_header(L("Λ, Φ and Θ", "Λ・Φ・Θ")), uiOutput("bx_lam_tab")),
          card(card_header(L("Σ = ΛΦΛ′ + Θ: the correlations your hypothesis predicts", "Σ = ΛΦΛ′ + Θ：仮説が予測する相関")), plotlyOutput("bx_sig_heat", height = "430px", fill = FALSE)))),
      conditionalPanel("input.bx_step == '5'",
        layout_columns(col_widths = c(7, 5),
          card(card_header(L("Residuals R − Σ: what the factors leave unexplained", "残差 R − Σ：因子で説明しきれない部分")), plotlyOutput("bx_res_heat", height = "430px", fill = FALSE)),
          card(card_header(L("How well does it fit?", "どの程度当てはまるか")), uiOutput("bx_res_text")))),
      conditionalPanel("input.bx_step == '6'",
        layout_columns(col_widths = c(6, 6),
          card(card_header(L("Between people: R slice (one week, all persons)", "個人間：R の面（1 週・全員）")), plotlyOutput("bx_erg_b", height = "380px", fill = FALSE)),
          card(card_header(L("Within one person: P slice (one person, all weeks)", "個人内：P の面（1 人・全週）")), plotlyOutput("bx_erg_w", height = "380px", fill = FALSE))),
        card(uiOutput("bx_erg_text")))))
}

bx_server <- function(input, output, session, tt, lg) {
  src <- reactive(input$bx_src %||% "ws")
  tech <- reactive(if (src() == "ws") input$bx_tech_w %||% "R" else input$bx_tech_s %||% "R")
  observeEvent(input$bx_N, updateSliderInput(session, "bx_p", max = input$bx_N))
  observeEvent(input$bx_W, updateSliderInput(session, "bx_w", max = input$bx_W))

  box <- reactive(bx_box(input$bx_N %||% 60, input$bx_W %||% 40, input$bx_tr %||% .7, input$bx_phb %||% -.5,
                         input$bx_phw %||% .4, 42 + (input$bx_seed %||% 0)))

  sl <- reactive({
    t <- tech()
    if (src() == "ws") {
      if (t == "Q") return(list(X = t(bx_wz), Z = t(bx_wz), t = "Q", rows = c("items", "項目"), cols = c("students", "学生"), raw = FALSE))
      return(list(X = bx_wz, Z = bx_wz, t = "R", rows = c("students", "学生"), cols = c("items", "項目"), raw = FALSE))
    }
    Y <- box(); w <- min(input$bx_w %||% 1, dim(Y)[3]); p <- min(input$bx_p %||% 1, dim(Y)[1])
    if (t == "P") { X <- t(Y[p, , ]); return(list(X = X, Z = bx_zstd(X), t = "P", rows = c("weeks", "週"), cols = c("items", "項目"), raw = TRUE, who = p)) }
    X <- Y[, , w]
    if (t == "R") return(list(X = X, Z = bx_zstd(X), t = "R", rows = c("persons", "人"), cols = c("items", "項目"), raw = TRUE, who = w))
    idx <- seq_len(min(10, nrow(X))); Zq <- t(bx_zstd(X)[idx, , drop = FALSE])
    if (isTRUE(input$bx_rowstd)) Zq <- bx_zstd(Zq)
    list(X = t(X[idx, , drop = FALSE]), Z = Zq, t = "Q", rows = c("items", "項目"), cols = c("persons (first 10)", "人（最初の 10 人）"), raw = TRUE, who = w)
  })
  Rm <- reactive({ s <- sl(); crossprod(s$Z) / nrow(s$Z) })

  output$bx_head <- renderUI({
    s <- sl(); n <- nrow(s$Z); p <- ncol(s$Z)
    st <- as.integer(input$bx_step %||% "1")
    en <- c(sprintf("Cut a %d × %d slice: %d %s (rows) × %d %s (columns). The columns are what will be correlated.", n, p, n, s$rows[1], p, s$cols[1]),
            "Turn every column into z-scores. Now a product of two z-scores is large and positive when both are far from average in the same direction.",
            sprintf("Average the products: R = Z′Z / n, with n = %d. Each cell is one dot product divided by n.", n),
            "State a hypothesis: which columns share a factor, how strongly each loads (λ), and how the factors correlate (φ).",
            "Subtract. Small residuals mean the hypothesis reproduces R; a large one points to the pair it misses.",
            "Keep the equation, change the slice. Between people and within one person, the same items can tell different stories.")
    ja <- c(sprintf("%d × %d の面を切り出す：%d の%s（行）× %d の%s（列）。相関をとるのは列である。", n, p, n, s$rows[2], p, s$cols[2]),
            "各列を z 得点にする。すると、2 つの z 得点の積は、両方が同じ向きに平均から離れているときに大きな正の値になる。",
            sprintf("積を平均する：R = Z′Z / n（n = %d）。各セルは 1 つの内積を n で割ったものである。", n),
            "仮説を立てる：どの列が因子を共有するか、それぞれの負荷の強さ（λ）、因子間の相関（φ）。",
            "引き算をする。残差が小さければ仮説は R を再現している。大きな残差は、仮説が取りこぼしているペアを指す。",
            "式はそのまま、面を変える。個人間と 1 人の個人内では、同じ項目が異なる話をすることがある。")
    P(en[st], ja[st], cls = "small-note")
  })

  # ---- step 1 / 2 ----
  output$bx_x_heat <- renderPlotly({
    s <- sl(); X <- s$X
    if (s$raw) bx_heat(X, colnames(X), rownames(X), zr = c(1, 5), scale = "Viridis", fmt = "%.1f", hov = "%{y} · %{x}: %{z:.1f}")
    else bx_heat(X, colnames(X), rownames(X), zr = c(-2, 2), fmt = "%.1f", hov = "%{y} · %{x}: z = %{z:.1f}")
  })
  output$bx_s1_text <- renderUI({
    s <- sl()
    if (!s$raw) return(P("The worksheet gives these scores already standardized, so steps 1 and 2 look the same. Rows S1–S5 are students; A1–A3 are anxiety items.",
                         "ワークシートの得点はすでに標準化されているため、ステップ 1 と 2 は同じに見える。行 S1〜S5 は学生、A1〜A3 は不安の項目である。", cls = "small-note"))
    P("Raw 1–5 item scores. A1–A3 are anxiety items and B1–B3 self-efficacy items. Change the slice in the sidebar and watch the rows change meaning: persons, weeks, or (for Q) items.",
      "1〜5 の素点。A1〜A3 は不安の項目、B1〜B3 は自己効力感の項目。サイドバーで面を変えると、行の意味（人、週、あるいは Q では項目）が変わる。", cls = "small-note")
  })
  output$bx_z_heat <- renderPlotly({ s <- sl(); bx_heat(s$Z, colnames(s$Z), rownames(s$Z), zr = c(-2.5, 2.5), fmt = "%.2f", hov = "%{y} · %{x}: z = %{z:.2f}") })
  output$bx_z_check <- renderUI({
    s <- sl(); Z <- s$Z; m <- colMeans(Z); v <- colMeans(sweep(Z, 2, m)^2)
    show <- seq_len(min(ncol(Z), 10))
    tagList(
      tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th(""), tags$th(L("mean", "平均")), tags$th(L("mean of z²", "z² の平均")))),
        tags$tbody(lapply(show, function(j) tags$tr(tags$td(colnames(Z)[j]), tags$td(sprintf("%.2f", m[j] + 0)), tags$td(sprintf("%.2f", mean(Z[, j]^2))))))),
      P("Worksheet B4: the mean of a column's squared z-scores is 1. That is why every diagonal cell of R will be 1.",
        "ワークシート B4：ある列の z 得点の 2 乗の平均は 1。だから R の対角セルはすべて 1 になる。", cls = "small-note"),
      if (s$t == "Q" && !isTRUE(input$bx_rowstd) && src() == "sim")
        P("Q note: here the items were standardized across persons, but each person's column was not re-standardized, so its mean of z² need not be 1. Tick the Q option in the sidebar to make it a true correlation.",
          "Q の注：ここでは項目を人の間で標準化したが、各人の列は再標準化していないため、z² の平均は 1 とは限らない。サイドバーの Q のオプションにチェックを入れると本来の相関になる。", cls = "small-note"))
  })

  # ---- step 3 ----
  output$bx_pair_ui <- renderUI({
    s <- sl(); cn <- colnames(s$Z); ch <- setNames(seq_along(cn), cn)
    layout_columns(col_widths = c(6, 6),
      sel("bx_pa", L("Column", "列"), ch, selected = isolate(input$bx_pa) %||% 1),
      sel("bx_pb", L("with column", "と列"), ch, selected = isolate(input$bx_pb) %||% 2))
  })
  pair <- reactive({ p <- ncol(sl()$Z); a <- min(as.integer(input$bx_pa %||% 1), p); b <- min(as.integer(input$bx_pb %||% 2), p); c(a, b) })
  output$bx_prod <- renderPlotly({
    s <- sl(); Z <- s$Z; ab <- pair(); pr <- Z[, ab[1]] * Z[, ab[2]]; r <- mean(pr)
    rl <- rownames(Z)
    plot_ly(x = rl, y = pr, type = "bar", marker = list(color = ifelse(pr >= 0, "#12877a", "#c2412d")),
            hovertemplate = paste0("%{x}: ", colnames(Z)[ab[1]], " × ", colnames(Z)[ab[2]], " = %{y:.2f}<extra></extra>")) |>
      layout(xaxis = list(type = "category", title = ""), yaxis = list(title = tt("product of z-scores", "z 得点の積"), zeroline = TRUE),
             shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = r, y1 = r, line = list(color = "#1d2230", dash = "dash"))),
             annotations = list(list(xref = "paper", yref = "paper", x = 1, y = 1.04, yanchor = "bottom", xanchor = "right", showarrow = FALSE,
                                     text = tt(sprintf("dashed line: mean = %.2f", r), sprintf("破線：平均 = %.2f", r)))), margin = list(t = 30)) |> pl_clean()
  })
  output$bx_r_text <- renderUI({
    s <- sl(); Z <- s$Z; ab <- pair(); pr <- Z[, ab[1]] * Z[, ab[2]]; n <- nrow(Z); cn <- colnames(Z)
    big <- which.max(abs(pr))
    tagList(
      P(sprintf("Sum of products = %.2f; ÷ n = %d gives %s–%s = %.2f, the outlined cell on the right.", sum(pr), n, cn[ab[1]], cn[ab[2]], mean(pr)),
        sprintf("積の合計 = %.2f。n = %d で割ると %s–%s = %.2f（右の枠で囲んだセル）。", sum(pr), n, cn[ab[1]], cn[ab[2]], mean(pr))),
      P(sprintf("The biggest contribution comes from %s (%.2f): someone far from average on both columns. Worksheet B3 asks the same question.", rownames(Z)[big], pr[big]),
        sprintf("最も大きく寄与しているのは %s（%.2f）：両方の列で平均から大きく離れている。ワークシート B3 と同じ問いである。", rownames(Z)[big], pr[big]), cls = "small-note"),
      code_box("# z-scores with the n divisor", "Z <- scale(X) * sqrt(n / (n - 1))", "R <- t(Z) %*% Z / n   # = cor(X)"))
  })
  output$bx_r_head <- renderUI({
    s <- sl(); n <- nrow(s$Z)
    if (s$t == "Q") L(sprintf("Q: Z′Z / %d correlates %s (here the transposed slice, so the columns are people)", n, s$cols[1]),
                      sprintf("Q：Z′Z / %d で%sの間の相関をとる（転置した面なので列は人）", n, s$cols[2]))
    else L(sprintf("R = Z′Z / %d: every pair of %s", n, s$cols[1]), sprintf("R = Z′Z / %d：%sのすべてのペア", n, s$cols[2]))
  })
  output$bx_r_heat <- renderPlotly({ R <- Rm(); bx_heat(R, colnames(R), rownames(R), hl = pair(), hov = "%{y} × %{x}: %{z:.3f}") })

  # ---- steps 4–5: the model ----
  pdim <- reactive(ncol(sl()$Z))
  output$bx_model_ui <- renderUI({
    s <- sl(); p <- ncol(s$Z)
    if (s$t == "Q") return(tagList(
      rb("bx_kq", L("Number of person types (factors)", "人のタイプ（因子）の数"), c("1", "2"), c("1", "2"), c("1", "2"), selected = "2", inline = TRUE),
      P("In Q the 'variables' are people, so loadings say how strongly each person resembles a type. The Fit button is not needed: Σ is built from the first principal axes of the Q matrix.",
        "Q では「変数」が人なので、負荷量は各人がどれだけそのタイプに似ているかを表す。当てはめボタンは不要：Σ は Q 行列の第 1 主軸から作られる。", cls = "small-note")))
    defs <- if (p == 3) bx_lam0[1:3] else bx_lam0
    labs <- colnames(s$Z)
    tagList(
      if (p == 6) rb("bx_k", L("Factors", "因子数"), c("2", "1"), c("2: anxiety + self-efficacy", "1: one general factor"), c("2：不安 + 自己効力感", "1：一般因子 1 つ"), inline = TRUE),
      lapply(seq_len(p), function(i) sliderInput(paste0("bx_l", i), sprintf("λ %s", labs[i]), -.99, .99, defs[i], step = .01)),
      if (p == 6) conditionalPanel("input.bx_k == '2'", sliderInput("bx_phi", L("φ between the two factors", "2 因子間の φ"), -.99, .99, -.5, step = .01)))
  })
  kf <- reactive(if (sl()$t == "Q") as.integer(input$bx_kq %||% "2") else if (pdim() == 6) as.integer(input$bx_k %||% "2") else 1L)
  lam <- reactive({
    p <- pdim(); defs <- if (p == 3) bx_lam0[1:3] else bx_lam0
    vapply(seq_len(p), function(i) input[[paste0("bx_l", i)]] %||% defs[i], 0)
  })
  model <- reactive({
    s <- sl(); R <- Rm(); k <- kf()
    if (s$t == "Q") {
      e <- eigen(R, symmetric = TRUE); k <- min(k, sum(e$values > 1e-8))
      Lm <- e$vectors[, 1:k, drop = FALSE] %*% diag(sqrt(pmax(e$values[1:k], 0)), k)
      for (j in 1:k) if (sum(Lm[, j]) < 0) Lm[, j] <- -Lm[, j]
      C <- Lm %*% t(Lm); th <- diag(R) - diag(C)
      return(list(L = Lm, Phi = diag(k), theta = th, S = C + diag(th, nrow(R)), k = k, q = TRUE))
    }
    m <- bx_sigma(lam(), k, input$bx_phi %||% -.5); m$k <- k; m$q <- FALSE; m
  })
  observeEvent(input$bx_fit, {
    s <- sl(); if (s$t == "Q") return()
    f <- bx_fit_uls(Rm(), kf(), lam(), input$bx_phi %||% -.5)
    for (i in seq_along(f$lam)) updateSliderInput(session, paste0("bx_l", i), value = round(f$lam[i], 2))
    if (kf() == 2) updateSliderInput(session, "bx_phi", value = round(f$phi, 2))
  })
  output$bx_lam_tab <- renderUI({
    m <- model(); s <- sl(); lab <- colnames(s$Z); k <- ncol(m$L)
    fl <- if (m$q) paste0(tt("Type ", "タイプ "), 1:k) else if (k == 1) "F" else c(tt("F1 anxiety", "F1 不安"), tt("F2 self-efficacy", "F2 自己効力感"))
    h2 <- rowSums((m$L %*% m$Phi) * m$L)
    tagList(
      tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th(""), lapply(fl, tags$th), tags$th(L("h² (communality)", "h²（共通性）")), tags$th("θ = 1 − h²"))),
        tags$tbody(lapply(seq_along(lab), function(i) tags$tr(tags$td(lab[i]),
          lapply(1:k, function(j) tags$td(if (m$L[i, j] == 0 && !m$q) "0" else sprintf("%.2f", m$L[i, j]))),
          tags$td(sprintf("%.2f", h2[i])), tags$td(sprintf("%.2f", m$theta[i])))))),
      if (k == 2 && !m$q) P(sprintf("Φ = [1, %.2f; %.2f, 1]", m$Phi[1, 2], m$Phi[1, 2]), sprintf("Φ = [1, %.2f; %.2f, 1]", m$Phi[1, 2], m$Phi[1, 2])),
      if (!m$q) P("Path rule = matrix rule: an implied correlation is λ × λ for two items on the same factor, and λ × φ × λ across factors (worksheet E1–E2). The zeros in Λ are part of the hypothesis.",
                  "経路の規則＝行列の規則：同じ因子の 2 項目の予測相関は λ × λ、因子をまたぐ場合は λ × φ × λ（ワークシート E1〜E2）。Λ の 0 も仮説の一部である。", cls = "small-note"),
      code_box("Sigma <- Lambda %*% Phi %*% t(Lambda)", "diag(Sigma) <- 1          # Θ = 1 − h² fills the diagonal"))
  })
  output$bx_sig_heat <- renderPlotly({ m <- model(); R <- Rm(); bx_heat(m$S, colnames(R), rownames(R), hov = "%{y} × %{x}: Σ = %{z:.3f}") })
  output$bx_res_heat <- renderPlotly({
    m <- model(); R <- Rm(); E <- R - m$S; diag(E) <- 0
    bx_heat(E, colnames(R), rownames(R), zr = c(-.3, .3), fmt = "%.2f", hov = "%{y} × %{x}: R − Σ = %{z:.3f}")
  })
  output$bx_res_text <- renderUI({
    m <- model(); R <- Rm(); E <- R - m$S; up <- upper.tri(E); p <- ncol(R); k <- ncol(m$L)
    rmsr <- sqrt(mean(E[up]^2)); w <- which(abs(E) == max(abs(E[up])) & up, arr.ind = TRUE)[1, ]
    npar <- if (m$q) NA else p + (k == 2)
    dfv <- p * (p - 1) / 2 - npar
    tagList(
      div(class = "bx-tiles",
        div(class = "stat", div(class = "stat-v", sprintf("%.3f", rmsr)), div(class = "stat-l", L("RMSR (off-diagonal)", "RMSR（非対角）"))),
        div(class = "stat", div(class = "stat-v", sprintf("%+.2f", E[w[1], w[2]])), div(class = "stat-l", L(sprintf("largest: %s–%s", rownames(R)[w[1]], colnames(R)[w[2]]), sprintf("最大：%s–%s", rownames(R)[w[1]], colnames(R)[w[2]])))),
        if (!m$q) div(class = "stat", div(class = "stat-v", dfv), div(class = "stat-l", L("degrees of freedom", "自由度")))),
      if (!m$q) P(sprintf("%d correlations − %d free parameters (%d loadings%s) = %d df. %s", p * (p - 1) / 2, npar, p, if (k == 2) " + φ" else "", dfv,
                          if (dfv == 0) "With df = 0 a perfect fit proves nothing: there was nothing left to test (worksheet D3–D4)."
                          else "Positive df means the hypothesis could fail, so a good fit is real evidence (worksheet D4, E5)."),
                  sprintf("%d 個の相関 − %d 個の自由パラメータ（負荷量 %d 個%s）＝ 自由度 %d。%s", p * (p - 1) / 2, npar, p, if (k == 2) " + φ" else "", dfv,
                          if (dfv == 0) "自由度 0 では完全な当てはまりは何も証明しない：検証すべきものが残っていないからである（ワークシート D3〜D4）。"
                          else "自由度が正なら仮説は外れうるので、よい当てはまりは本当の証拠になる（ワークシート D4、E5）。")),
      P("A positive residual: the items correlate more than the hypothesis predicts (raise a loading, or a factor is missing). A negative one: less than predicted. Press Fit to let least squares choose the loadings, then compare with your own.",
        "正の残差：項目は仮説の予測より強く相関している（負荷量を上げるか、因子が足りない）。負の残差：予測より弱い。「当てはめ」を押して最小二乗に負荷量を選ばせ、自分の値と比べよう。", cls = "small-note"),
      if (src() == "sim" && kf() == 1) P("Try one factor for all six items: the A–B residuals grow. That is the evidence for two factors (and for discriminant validity, worksheet E4).",
                                         "6 項目すべてに因子 1 つを試すと、A–B の残差が大きくなる。これが 2 因子の証拠（そして弁別的妥当性の証拠、ワークシート E4）である。", cls = "small-note"))
  })

  # ---- step 6: same algebra, different slice ----
  erg <- reactive({
    Y <- box(); w <- min(input$bx_w %||% 1, dim(Y)[3]); p <- min(input$bx_p %||% 1, dim(Y)[1])
    Rb <- cor(Y[, , w]); Rw <- cor(t(Y[p, , ]))
    Cw <- do.call(rbind, lapply(seq_len(dim(Y)[1]), function(i) { M <- t(Y[i, , ]); sweep(M, 2, colMeans(M)) }))
    Rp <- cor(Cw)
    ab <- function(R) mean(R[1:3, 4:6])
    list(Rb = Rb, Rw = Rw, Rp = Rp, b = ab(Rb), w = ab(Rw), pw = ab(Rp), wk = w, who = p)
  })
  output$bx_erg_b <- renderPlotly({ e <- erg(); bx_heat(e$Rb, bx_items, bx_items) })
  output$bx_erg_w <- renderPlotly({ e <- erg(); bx_heat(e$Rw, bx_items, bx_items) })
  output$bx_erg_text <- renderUI({
    e <- erg()
    tagList(
      div(class = "bx-tiles",
        div(class = "stat", div(class = "stat-v", sprintf("%+.2f", e$b)), div(class = "stat-l", L(sprintf("mean A–B r between people (week %d)", e$wk), sprintf("個人間の A–B 平均 r（第 %d 週）", e$wk)))),
        div(class = "stat", div(class = "stat-v", sprintf("%+.2f", e$w)), div(class = "stat-l", L(sprintf("mean A–B r within person %d", e$who), sprintf("人 %d の個人内 A–B 平均 r", e$who)))),
        div(class = "stat", div(class = "stat-v", sprintf("%+.2f", e$pw)), div(class = "stat-l", L("pooled within-person (all persons)", "全員の個人内をプールした値")))),
      P("This box was built with one φ for stable traits (between people) and another for weekly states (within people). The R slice mixes both, weighted by the trait share; the P slice sees only the states. Same items, same Σ = ΛΦΛ′ + Θ, different φ: the anxiety–self-efficacy link is not the same question at the two levels.",
        "このボックスは、安定した特性（個人間）の φ と、週ごとの状態（個人内）の φ を別々に設定して作られている。R の面は特性の割合に応じて両者を混ぜ、P の面は状態だけを見る。同じ項目、同じ Σ = ΛΦΛ′ + Θ でも φ が異なる：不安と自己効力感の関係は、二つのレベルで同じ問いではない。"),
      P("Try it: set the two φ sliders equal and the slices agree (an ergodic box). Pull them apart and they disagree. Then switch the slice to P and fit the model in steps 4–5 for one person. Note how few weeks one person gives you.",
        "試してみよう：二つの φ スライダーを等しくすると面どうしが一致する（エルゴード的なボックス）。離すと一致しなくなる。次に面を P に切り替え、ステップ 4〜5 で 1 人のモデルを当てはめよう。1 人から得られる週がいかに少ないかにも注意。", cls = "small-note"),
      P("Molenaar (2004); Fisher, Medaglia & Jeronimus (2018). Related tabs: 12 Multilevel (centering separates the two levels) and 13 Causal reasoning (CLPM vs within-person).",
        "Molenaar（2004）、Fisher, Medaglia & Jeronimus（2018）。関連タブ：12 多層モデル（中心化で二つのレベルを分ける）、13 因果推論（CLPM と個人内）。", cls = "small-note"))
  })
}
