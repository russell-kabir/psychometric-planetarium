# =============================================================================
#  Tab 3b — Matrix lab   行列ラボ
#  Three intuition pumps that sit between the Data Box (tab 3) and Factor
#  space (tab 4):
#   (a) a 2 × 2 matrix as a machine that moves arrows: most arrows turn,
#       eigenvectors only stretch, and the stretch is the eigenvalue;
#   (b) matrix multiplication cell by cell (row of A · column of B), using the
#       worksheet's own products: C1, Z′Z/n, λλ′ and ΛΦΛ′;
#   (c) eigen-decomposition of a correlation matrix, rebuilt one λvv′ layer
#       at a time: the bridge from R to components and factors.
#  Base R + MASS.
# =============================================================================

mx_presets <- list(
  corr  = list(m = c(1, .6, .6, 1),   en = "Correlation matrix [1 r; r 1]", ja = "相関行列 [1 r; r 1]"),
  diag  = list(m = c(1.5, 0, 0, .5),  en = "Stretch along the axes",       ja = "軸方向の伸縮"),
  shear = list(m = c(1, 0, .8, 1),    en = "Shear",                        ja = "せん断"),
  rot   = list(m = c(.71, .71, -.71, .71), en = "Rotation by 45°",         ja = "45° 回転"),
  flip  = list(m = c(0, 1, 1, 0),     en = "Reflection (swap x and y)",    ja = "鏡映（x と y の入れ替え）"),
  proj  = list(m = c(.5, .5, .5, .5), en = "Projection onto the diagonal", ja = "対角線への射影"))

# m is filled by column: c(a11, a21, a12, a22)
mx_A <- function(a11, a12, a21, a22) matrix(c(a11, a21, a12, a22), 2)

mx_eig <- function(A) {
  e <- eigen(A)
  if (is.complex(e$values) && any(abs(Im(e$values)) > 1e-9)) return(list(real = FALSE, values = e$values))
  list(real = TRUE, values = Re(e$values), vectors = Re(e$vectors))
}

mx_num <- function(x) vapply(x, function(v) { v <- round(v, 3); if (abs(v) < 5e-4) v <- 0; s <- format(v); if (v < 0) paste0("(", s, ")") else s }, "")

# heatmap with a highlighted row, column or cell
mx_heat <- function(M, rl = rownames(M), cl = colnames(M), row = NULL, col = NULL, cell = NULL, zr = NULL, fmt = "%.2f") {
  m <- max(abs(M), 1e-9, na.rm = TRUE); zr <- zr %||% c(-m, m)
  v <- as.vector(M); v[!is.na(v) & abs(v) < .005] <- 0
  box <- function(x0, x1, y0, y1, w = 3) list(type = "rect", xref = "x", yref = "y", x0 = x0, x1 = x1, y0 = y0, y1 = y1, line = list(color = "#1d2230", width = w))
  shp <- list()
  if (!is.null(row)) shp <- c(shp, list(box(-.5, ncol(M) - .5, row - 1.5, row - .5)))
  if (!is.null(col)) shp <- c(shp, list(box(col - 1.5, col - .5, -.5, nrow(M) - .5)))
  if (!is.null(cell)) shp <- c(shp, list(box(cell[2] - 1.5, cell[2] - .5, cell[1] - 1.5, cell[1] - .5, 4)))
  plot_ly(x = cl, y = rl, z = M, type = "heatmap", colorscale = div_scale, zmin = zr[1], zmax = zr[2], showscale = FALSE,
          hovertemplate = "%{y} · %{x}: %{z:.3f}<extra></extra>") |>
    add_annotations(x = rep(cl, each = nrow(M)), y = rep(rl, ncol(M)), text = sprintf(fmt, v), showarrow = FALSE,
                    font = list(size = if (length(M) > 30) 10 else 13, color = "#1d2230")) |>
    layout(xaxis = list(type = "category", side = "top"), yaxis = list(type = "category", autorange = "reversed"),
           shapes = shp, margin = list(t = 30, l = 40, r = 10, b = 10)) |> pl_clean()
}

mx_ui <- function() {
  nav_panel(L("3b Matrix lab", "3b 行列ラボ"), value = "t3b",
    navset_card_tab(
      mb_ui(),
      # ---- (b) multiplication ----
      nav_panel(L("Multiplication, cell by cell", "掛け算をセルごとに"),
        layout_sidebar(fillable = FALSE, sidebar = sidebar(width = 320,
            rb("mx_mm", L("Product", "積"), c("c1", "zz", "outer", "lpl"),
               c("Worksheet C1: [1 2; 3 4] × [5 6; 7 8]", "Z′ × Z (worksheet B–C), then ÷ n", "λ × λ′ (worksheet D): a multiplication table", "(ΛΦ) × Λ′ (worksheet E)"),
               c("ワークシート C1：[1 2; 3 4] × [5 6; 7 8]", "Z′ × Z（ワークシート B〜C）、その後 ÷ n", "λ × λ′（ワークシート D）：掛け算の九九表", "(ΛΦ) × Λ′（ワークシート E）")),
            uiOutput("mx_cell_ui"),
            P("Rule: cell (i, j) of A × B = row i of A, dotted with column j of B. The inner sizes must match: (r × k)(k × c) = (r × c).",
              "規則：A × B のセル (i, j) ＝ A の第 i 行と B の第 j 列の内積。内側のサイズが一致しなければならない：(r × k)(k × c) = (r × c)。", cls = "small-note")),
          card(uiOutput("mx_mm_text")),
          layout_columns(col_widths = c(4, 4, 4),
            card(card_header(uiOutput("mx_hA", inline = TRUE)), plotlyOutput("mx_A", height = "360px", fill = FALSE)),
            card(card_header(uiOutput("mx_hB", inline = TRUE)), plotlyOutput("mx_B", height = "360px", fill = FALSE)),
            card(card_header(uiOutput("mx_hC", inline = TRUE)), plotlyOutput("mx_C", height = "360px", fill = FALSE))))),
      # ---- (a) eigen intuition ----
      nav_panel(L("A matrix moves arrows", "行列は矢印を動かす"),
        layout_sidebar(fillable = FALSE, sidebar = sidebar(width = 320,
            sel("mx_pre", L("Start from", "出発点"), setNames(names(mx_presets), Lc(vapply(mx_presets, `[[`, "", "en"), vapply(mx_presets, `[[`, "", "ja")))),
            tags$p(class = "mx-sum", "A = [a11 a12; a21 a22]"),
            layout_columns(col_widths = c(6, 6),
              sliderInput("mx_a11", "a11", -2, 2, 1, step = .05), sliderInput("mx_a12", "a12", -2, 2, .6, step = .05),
              sliderInput("mx_a21", "a21", -2, 2, .6, step = .05), sliderInput("mx_a22", "a22", -2, 2, 1, step = .05)),
            sliderInput("mx_th", L("Direction of the arrow v (degrees): press ▶ to sweep", "矢印 v の向き（度）：▶ で一周させる"), 0, 360, 20, step = 2,
                        animate = animationOptions(interval = 140, loop = TRUE)),
            checkboxInput("mx_grid", L("Show the transformed grid", "変換後の格子を表示"), TRUE),
            checkboxInput("mx_cloud", L("Show z-score data with this correlation matrix", "この相関行列をもつ z 得点のデータを表示"), TRUE)),
          uiOutput("mx_tiles"),
          layout_columns(col_widths = c(7, 5),
            card(card_header(L("v (dark) and Av (orange): the circle of all unit arrows becomes the teal ellipse", "v（濃色）と Av（オレンジ）：すべての単位矢印の円がティールの楕円になる")),
                 plotlyOutput("mx_plane", height = "520px", fill = FALSE)),
            card(card_header(L("How much does A turn each arrow?", "A は各矢印をどれだけ回すか")),
                 plotlyOutput("mx_turn", height = "300px", fill = FALSE), uiOutput("mx_eig_text"))))),
      # ---- (c) eigen-decomposition of R ----
      nav_panel(L("R rebuilt from eigenvectors", "固有ベクトルから R を組み立て直す"),
        layout_sidebar(fillable = FALSE, sidebar = sidebar(width = 320,
            rb("mx_er", L("Correlation matrix", "相関行列"), c("ws", "e", "eq"),
               c("Worksheet R (3 anxiety items)", "Part E model (6 items, 2 factors)", "p items, all correlated r"),
               c("ワークシートの R（不安 3 項目）", "Part E のモデル（6 項目・2 因子）", "p 項目、すべて相関 r")),
            conditionalPanel("input.mx_er == 'eq'",
              sliderInput("mx_p", L("Items p", "項目数 p"), 3, 10, 6, step = 1),
              sliderInput("mx_r", L("Common correlation r", "共通の相関 r"), 0, .9, .4, step = .05)),
            uiOutput("mx_k_ui")),
          uiOutput("mx_eig_tiles"),
          card(card_header(L("R, the first k layers λvv′, and what is left", "R、最初の k 層 λvv′、そして残り")),
            layout_columns(col_widths = c(4, 4, 4),
              div(h6(class = "mx-ph", "R"), plotlyOutput("mx_R0", height = "360px", fill = FALSE)),
              div(h6(class = "mx-ph", uiOutput("mx_hRk", inline = TRUE)), plotlyOutput("mx_Rk", height = "360px", fill = FALSE)),
              div(h6(class = "mx-ph", L("R − rebuilt", "R − 再構成")), plotlyOutput("mx_Re", height = "360px", fill = FALSE)))),
          layout_columns(col_widths = c(5, 7),
            card(card_header(L("Eigenvalues: the p units of variance, shared out", "固有値：p 単位の分散の配分")), plotlyOutput("mx_scree", height = "280px", fill = FALSE)),
            card(card_header(L("Directions and loadings", "向きと負荷量")), uiOutput("mx_load"), uiOutput("mx_rebuild_text"))))))
  )
}

mx_server <- function(input, output, session, tt, lg) {
  # ======== (a) ========
  observeEvent(input$mx_pre, {
    m <- mx_presets[[input$mx_pre]]$m
    updateSliderInput(session, "mx_a11", value = m[1]); updateSliderInput(session, "mx_a21", value = m[2])
    updateSliderInput(session, "mx_a12", value = m[3]); updateSliderInput(session, "mx_a22", value = m[4])
  }, ignoreInit = TRUE)
  A <- reactive(mx_A(input$mx_a11 %||% 1, input$mx_a12 %||% .6, input$mx_a21 %||% .6, input$mx_a22 %||% 1))
  ev <- reactive(mx_eig(A()))
  vv <- reactive({ th <- (input$mx_th %||% 20) * pi / 180; v <- c(cos(th), sin(th)); list(v = v, Av = as.vector(A() %*% v), th = th) })
  turn_deg <- function(v, w) atan2(v[1] * w[2] - v[2] * w[1], sum(v * w)) * 180 / pi
  is_corr <- reactive({ a <- A(); isTRUE(all.equal(a[1, 2], a[2, 1])) && all(eigen(a, symmetric = TRUE, only.values = TRUE)$values >= -1e-9) })

  output$mx_tiles <- renderUI({
    a <- A(); x <- vv(); e <- ev(); ratio <- sqrt(sum(x$Av^2)); tn <- turn_deg(x$v, x$Av)
    f <- function(v) sprintf("%.2f", v + 0)
    lam <- if (e$real) paste(f(e$values), collapse = " , ") else tt("complex (no real eigenvectors)", "複素数（実の固有ベクトルなし）")
    div(class = "bx-tiles mx-tiles",
      div(class = "stat", div(class = "stat-v", sprintf("%s → %s", paste0("(", f(x$v[1]), ", ", f(x$v[2]), ")"), paste0("(", f(x$Av[1]), ", ", f(x$Av[2]), ")"))), div(class = "stat-l", "v → Av")),
      div(class = "stat", div(class = "stat-v", sprintf("× %.2f, %+.0f°", ratio, tn)), div(class = "stat-l", L("stretch and turn of this arrow", "この矢印の伸びと回転"))),
      div(class = "stat", div(class = "stat-v", lam), div(class = "stat-l", L("eigenvalues λ1, λ2", "固有値 λ1, λ2"))),
      div(class = "stat", div(class = "stat-v", sprintf("%.2f / %.2f", sum(diag(a)), det(a))), div(class = "stat-l", L("trace = λ1 + λ2 / det = λ1 × λ2", "トレース = λ1 + λ2 / 行列式 = λ1 × λ2"))))
  })
  output$mx_plane <- renderPlotly({
    a <- A(); x <- vv(); e <- ev()
    t <- seq(0, 2 * pi, length.out = 181); circ <- rbind(cos(t), sin(t)); ell <- a %*% circ
    sv <- max(svd(a)$d, 1); lim <- max(1.6, 1.2 * sv)
    p <- plot_ly()
    if (isTRUE(input$mx_cloud) && is_corr()) {
      set.seed(5); Z <- MASS::mvrnorm(300, c(0, 0), a)
      p <- add_markers(p, x = Z[, 1], y = Z[, 2], marker = list(size = 4, color = "#9aa3ad", opacity = .35), hoverinfo = "none", name = "data")
    }
    if (isTRUE(input$mx_grid)) {
      g <- seq(-1, 1, by = .5); s <- seq(-1, 1, length.out = 21)
      gx <- unlist(lapply(g, function(c0) { P <- a %*% rbind(rep(c0, length(s)), s); c(P[1, ], NA) }))
      gy <- unlist(lapply(g, function(c0) { P <- a %*% rbind(rep(c0, length(s)), s); c(P[2, ], NA) }))
      hx <- unlist(lapply(g, function(c0) { P <- a %*% rbind(s, rep(c0, length(s))); c(P[1, ], NA) }))
      hy <- unlist(lapply(g, function(c0) { P <- a %*% rbind(s, rep(c0, length(s))); c(P[2, ], NA) }))
      p <- add_paths(p, x = c(gx, hx), y = c(gy, hy), line = list(color = "rgba(18,135,122,.22)", width = 1), hoverinfo = "none", name = "grid")
    }
    p <- p |>
      add_paths(x = circ[1, ], y = circ[2, ], line = list(color = "#9aa3ad", dash = "dot"), hoverinfo = "none", name = "unit circle") |>
      add_paths(x = ell[1, ], y = ell[2, ], line = list(color = "#12877a", width = 2.5), hoverinfo = "none", name = "A × circle")
    ann <- list(
      list(x = x$v[1], y = x$v[2], ax = 0, ay = 0, axref = "x", ayref = "y", xref = "x", yref = "y", showarrow = TRUE, arrowhead = 2, arrowsize = 1.2, arrowwidth = 2.5, arrowcolor = "#1d2230", text = ""),
      list(x = x$Av[1], y = x$Av[2], ax = 0, ay = 0, axref = "x", ayref = "y", xref = "x", yref = "y", showarrow = TRUE, arrowhead = 2, arrowsize = 1.2, arrowwidth = 3, arrowcolor = "#c2412d", text = ""),
      list(x = x$v[1] * 1.12, y = x$v[2] * 1.12, text = "v", showarrow = FALSE, font = list(size = 15, color = "#1d2230")),
      list(x = x$Av[1] * 1.08 + .06, y = x$Av[2] * 1.08 + .06, text = "Av", showarrow = FALSE, font = list(size = 15, color = "#c2412d")))
    if (e$real) for (i in 1:2) {
      u <- e$vectors[, i]
      p <- add_paths(p, x = c(-lim, lim) * u[1], y = c(-lim, lim) * u[2], line = list(color = "#7b5ea7", dash = "dash", width = 1.5), hoverinfo = "none", name = paste0("eigen", i))
      ann <- c(ann, list(list(x = .92 * lim * u[1], y = .92 * lim * u[2], text = sprintf("λ%d = %.2f", i, e$values[i]), showarrow = FALSE,
                              bgcolor = "rgba(255,255,255,.8)", font = list(color = "#7b5ea7", size = 13))))
    }
    layout(p, showlegend = FALSE, annotations = ann,
           xaxis = list(range = c(-lim, lim), zeroline = TRUE, title = ""), yaxis = list(range = c(-lim, lim), zeroline = TRUE, scaleanchor = "x", title = "")) |> pl_clean()
  })
  output$mx_turn <- renderPlotly({
    a <- A(); e <- ev(); th <- seq(0, 360, by = 1)
    tn <- vapply(th, function(d) { v <- c(cos(d * pi / 180), sin(d * pi / 180)); turn_deg(v, as.vector(a %*% v)) }, 0)
    st <- vapply(th, function(d) { v <- c(cos(d * pi / 180), sin(d * pi / 180)); sqrt(sum((a %*% v)^2)) }, 0)
    cur <- input$mx_th %||% 20
    shp <- list(list(type = "line", x0 = cur, x1 = cur, y0 = -180, y1 = 180, line = list(color = "#1d2230", width = 1)))
    if (e$real) for (i in 1:2) { ang <- (atan2(e$vectors[2, i], e$vectors[1, i]) * 180 / pi) %% 180
      for (a0 in c(ang, ang + 180)) shp <- c(shp, list(list(type = "line", x0 = a0, x1 = a0, y0 = -180, y1 = 180, line = list(color = "#7b5ea7", dash = "dash", width = 1)))) }
    plot_ly(x = th, y = tn, type = "scatter", mode = "lines", line = list(color = "#c2412d"), name = tt("turn (°)", "回転（°）"),
            text = sprintf("× %.2f", st), hovertemplate = "θ = %{x}°<br>turn %{y:.0f}°<br>stretch %{text}<extra></extra>") |>
      layout(shapes = shp, xaxis = list(title = tt("direction of v (°)", "v の向き（°）"), dtick = 45),
             yaxis = list(title = tt("angle from v to Av (°)", "v から Av への角度（°）"), range = c(-185, 185), dtick = 90), margin = list(t = 10)) |> pl_clean()
  })
  output$mx_eig_text <- renderUI({
    a <- A(); e <- ev(); sym <- isTRUE(all.equal(a[1, 2], a[2, 1]))
    tagList(
      P("Press ▶ and watch the orange arrow. Most directions get turned. Where the curve crosses 0° (same direction) or ±180° (flipped), A only stretches the arrow: that direction is an eigenvector, and the stretch factor is its eigenvalue.",
        "▶ を押してオレンジの矢印を見よう。ほとんどの向きは回される。曲線が 0°（同じ向き）や ±180°（逆向き）を横切るところでは、A は矢印を伸ばすだけである。その向きが固有ベクトルで、伸びの倍率が固有値である。"),
      if (!e$real) P("This matrix turns every arrow, so it has no real eigenvectors (try the rotation preset).", "この行列はすべての矢印を回すので、実の固有ベクトルをもたない（回転のプリセットを試そう）。", cls = "small-note"),
      if (sym) P(sprintf("A symmetric matrix (like every correlation matrix) has perpendicular eigenvectors: the axes of the ellipse. For [1 r; r 1] they always sit at 45° and 135°, with λ = 1 + r and 1 − r. Here λ1 = %.2f: the long axis of the data cloud, the direction where the two variables share the most variance. That is the first principal component, and the seed of a factor.",
                         if (e$real) e$values[1] else NA),
                 sprintf("対称行列（すべての相関行列がそう）の固有ベクトルは直交し、楕円の軸になる。[1 r; r 1] では常に 45° と 135° にあり、λ = 1 + r と 1 − r。ここでは λ1 = %.2f：データの雲の長軸であり、2 変数が最も多くの分散を共有する向きである。これが第 1 主成分であり、因子の種である。",
                         if (e$real) e$values[1] else NA), cls = "small-note"),
      if (isTRUE(input$mx_cloud) && !is_corr()) P("The data cloud is shown only for a symmetric matrix with no negative eigenvalues (a possible correlation or covariance matrix).",
                                                    "データの雲は、負の固有値をもたない対称行列（相関行列・共分散行列になりうる行列）のときだけ表示される。", cls = "small-note"))
  })

  # ======== (b) ========
  mm <- reactive({
    w <- input$mx_mm %||% "c1"
    if (w == "c1") return(list(A = matrix(1:4, 2, byrow = TRUE, dimnames = list(c("r1", "r2"), c("k1", "k2"))),
                               B = matrix(5:8, 2, byrow = TRUE, dimnames = list(c("k1", "k2"), c("c1", "c2"))), n = 1,
                               nm = c("A", "B", "C = AB")))
    if (w == "zz") return(list(A = t(bx_wz), B = bx_wz, n = 5, nm = c("Z′ (items × students)", "Z (students × items)", "Z′Z (÷ 5 = R)")))
    lam <- c(.8, .7, .6)
    if (w == "outer") return(list(A = matrix(lam, 3, dimnames = list(c("A1", "A2", "A3"), "F")), B = matrix(lam, 1, dimnames = list("F", c("A1", "A2", "A3"))), n = 1,
                                  nm = c("λ (3 × 1)", "λ′ (1 × 3)", "λλ′ (3 × 3)")))
    Lm <- matrix(0, 6, 2, dimnames = list(bx_items, c("F1", "F2"))); Lm[1:3, 1] <- bx_lam0[1:3]; Lm[4:6, 2] <- bx_lam0[4:6]
    Ph <- matrix(c(1, -.5, -.5, 1), 2, dimnames = list(c("F1", "F2"), c("F1", "F2")))
    list(A = Lm %*% Ph, B = t(Lm), n = 1, nm = c("ΛΦ (6 × 2)", "Λ′ (2 × 6)", "ΛΦΛ′ (6 × 6)"))
  })
  output$mx_cell_ui <- renderUI({
    m <- mm(); rn <- rownames(m$A); cn <- colnames(m$B)
    w <- input$mx_mm %||% "c1"
    layout_columns(col_widths = c(6, 6),
      sel("mx_i", L("Row i of A", "A の行 i"), setNames(seq_along(rn), rn), selected = if (w == "lpl") 1 else 1),
      sel("mx_j", L("Column j of B", "B の列 j"), setNames(seq_along(cn), cn), selected = if (w == "lpl") 4 else 2))
  })
  ij <- reactive({ m <- mm(); c(min(as.integer(input$mx_i %||% 1), nrow(m$A)), min(as.integer(input$mx_j %||% 2), ncol(m$B))) })
  output$mx_hA <- renderUI({ m <- mm(); span(m$nm[1]) })
  output$mx_hB <- renderUI({ m <- mm(); span(m$nm[2]) })
  output$mx_hC <- renderUI({ m <- mm(); span(m$nm[3]) })
  output$mx_A <- renderPlotly({ m <- mm(); mx_heat(m$A, row = ij()[1]) })
  output$mx_B <- renderPlotly({ m <- mm(); mx_heat(m$B, col = ij()[2]) })
  output$mx_C <- renderPlotly({ m <- mm(); C <- m$A %*% m$B; dimnames(C) <- list(rownames(m$A), colnames(m$B)); mx_heat(C, cell = ij()) })
  output$mx_mm_text <- renderUI({
    m <- mm(); k <- ij(); a <- m$A[k[1], ]; b <- m$B[, k[2]]; s <- sum(a * b)
    terms <- paste(paste(mx_num(a), "×", mx_num(b)), collapse = " + ")
    rn <- rownames(m$A)[k[1]]; cn <- colnames(m$B)[k[2]]
    w <- input$mx_mm %||% "c1"
    extra_en <- switch(w, c1 = "Worksheet C1.", zz = sprintf("Divide by n = 5: r = %.2f. Every correlation is this dot product of two z-score columns, averaged (worksheet B1–B2).", s / 5),
                       outer = "A 1-column matrix times a 1-row matrix gives a full table: every cell is one loading times another. This is the one-factor hypothesis (worksheet D1).",
                       lpl = "ΛΦ first mixes the factors (each item's row now says how it relates to F1 and to F2), then × Λ′ finishes the path: item → factor → φ → factor → item. Pick A1 and B1 to see λ × φ × λ (worksheet E1–E2).")
    extra_ja <- switch(w, c1 = "ワークシート C1。", zz = sprintf("n = 5 で割る：r = %.2f。すべての相関は、2 つの z 得点の列のこの内積を平均したものである（ワークシート B1〜B2）。", s / 5),
                       outer = "1 列の行列に 1 行の行列を掛けると、表全体ができる：各セルは負荷量と負荷量の積。これが 1 因子の仮説である（ワークシート D1）。",
                       lpl = "ΛΦ はまず因子を混ぜ（各項目の行は F1 と F2 との関係を表す）、× Λ′ で経路を完成させる：項目 → 因子 → φ → 因子 → 項目。A1 と B1 を選ぶと λ × φ × λ が見える（ワークシート E1〜E2）。")
    tagList(
      tags$p(class = "mx-sum", sprintf("(%s, %s):  %s = %s", rn, cn, terms, format(round(s, 3)))),
      P(extra_en, extra_ja, cls = "small-note"))
  })

  # ======== (c) ========
  Rr <- reactive({
    w <- input$mx_er %||% "ws"
    if (w == "ws") { R <- crossprod(bx_wz) / 5; return(R) }
    if (w == "e") { R <- bx_sigma(bx_lam0, 2, -.5)$S; dimnames(R) <- list(bx_items, bx_items); return(R) }
    p <- input$mx_p %||% 6; r <- input$mx_r %||% .4; R <- matrix(r, p, p); diag(R) <- 1; nm <- paste0("i", 1:p); dimnames(R) <- list(nm, nm); R
  })
  ed <- reactive({ e <- eigen(Rr(), symmetric = TRUE); V <- e$vectors; for (j in seq_len(ncol(V))) { s0 <- if (abs(V[1, j]) > 1e-6) V[1, j] else sum(V[, j]); if (s0 < 0) V[, j] <- -V[, j] }; list(val = e$values, V = V) })
  output$mx_k_ui <- renderUI({ p <- nrow(Rr()); sliderInput("mx_k", L("Layers kept (k)", "残す層の数（k）"), 1, p, 1, step = 1) })
  kk <- reactive(min(input$mx_k %||% 1, nrow(Rr())))
  Rk <- reactive({ e <- ed(); k <- kk(); M <- e$V[, 1:k, drop = FALSE] %*% diag(e$val[1:k], k) %*% t(e$V[, 1:k, drop = FALSE]); dimnames(M) <- dimnames(Rr()); M })
  output$mx_eig_tiles <- renderUI({
    e <- ed(); p <- length(e$val); k <- kk()
    div(class = "bx-tiles",
      div(class = "stat", div(class = "stat-v", sprintf("%.2f", e$val[1])), div(class = "stat-l", L("λ1, the largest eigenvalue", "最大の固有値 λ1"))),
      div(class = "stat", div(class = "stat-v", sprintf("%d = %.2f", p, sum(e$val))), div(class = "stat-l", L("p = sum of all eigenvalues (the trace)", "p ＝ 固有値の合計（トレース）"))),
      div(class = "stat", div(class = "stat-v", sprintf("%.0f%%", 100 * sum(e$val[1:k]) / p)), div(class = "stat-l", L(sprintf("of the variance in the first %d layer(s)", k), sprintf("最初の %d 層に含まれる分散", k)))))
  })
  output$mx_scree <- renderPlotly({
    e <- ed(); p <- length(e$val); k <- kk()
    plot_ly(x = seq_len(p), y = e$val, type = "bar", marker = list(color = ifelse(seq_len(p) <= k, "#12877a", "#c9ced4")),
            hovertemplate = "λ%{x} = %{y:.3f}<extra></extra>") |>
      layout(shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 1, y1 = 1, line = list(dash = "dot", color = "#1d2230"))),
             xaxis = list(title = tt("component", "成分"), dtick = 1), yaxis = list(title = tt("eigenvalue λ", "固有値 λ")), margin = list(t = 10)) |> pl_clean()
  })
  output$mx_load <- renderUI({
    e <- ed(); k <- kk(); R <- Rr(); Lm <- e$V[, 1:k, drop = FALSE] %*% diag(sqrt(e$val[1:k]), k)
    tagList(
      tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th(""), lapply(1:k, function(j) tags$th(sprintf("v%d", j))), lapply(1:k, function(j) tags$th(sprintf("v%d√λ%d", j, j))))),
        tags$tbody(lapply(seq_len(nrow(R)), function(i) tags$tr(tags$td(rownames(R)[i]),
          lapply(1:k, function(j) tags$td(sprintf("%.2f", e$V[i, j]))), lapply(1:k, function(j) tags$td(sprintf("%.2f", Lm[i, j]))))))),
      P("v is a direction (its squares sum to 1). Scaled by √λ it becomes a column of component loadings: the correlation of each item with that component.",
        "v は向き（2 乗の合計が 1）。√λ を掛けると成分負荷量の列になる：各項目とその成分との相関である。", cls = "small-note"))
  })
  output$mx_hRk <- renderUI(span(sprintf("Σ λvv′ (k = %d)", kk())))
  output$mx_R0 <- renderPlotly(mx_heat(Rr(), zr = c(-1, 1)))
  output$mx_Rk <- renderPlotly(mx_heat(Rk(), zr = c(-1, 1)))
  output$mx_Re <- renderPlotly({ E <- Rr() - Rk(); mx_heat(E, zr = c(-.5, .5)) })
  output$mx_rebuild_text <- renderUI({
    e <- ed(); E <- Rr() - Rk(); off <- E[upper.tri(E)]
    tagList(
      P(sprintf("Each layer λvv′ is a multiplication table, like λλ′ in worksheet D1. All p layers rebuild R exactly (R = VΛV′). With k = %d the largest leftover off-diagonal cell is %.2f, and the diagonal still misses %.2f on average.",
                kk(), max(abs(off)), mean(diag(E))),
        sprintf("各層 λvv′ は、ワークシート D1 の λλ′ と同じく掛け算の表である。p 層すべてで R は正確に再現される（R = VΛV′）。k = %d では、非対角の残りの最大値は %.2f、対角は平均して %.2f 足りない。",
                kk(), max(abs(off)), mean(diag(E)))),
      if ((input$mx_er %||% "ws") == "e") P("Look at v1: anxiety items point one way, self-efficacy items the other. One layer cannot tell two correlated factors from one bipolar dimension (worksheet E4). Add the second layer (k = 2) and the A–B block is rebuilt too.",
        "v1 を見よう：不安の項目は一方へ、自己効力感の項目は反対へ向いている。1 層では、相関する 2 因子と 1 つの両極的な次元を区別できない（ワークシート E4）。2 層目（k = 2）を加えると A–B のブロックも再現される。"),
      P("Principal components try to rebuild the 1s on the diagonal too, so the leftover diagonal never fully goes away with few layers. Factor analysis gives up on the diagonal: Θ (each item's unique variance) absorbs it, and only the off-diagonal must be explained. That is the difference between the eigenvalues here and ΛΦΛ′ + Θ in the step-through (tab 3).",
        "主成分は対角の 1 も再現しようとするため、層が少ないと対角の残りは消えない。因子分析は対角をあきらめる：Θ（各項目の独自分散）がそれを吸収し、説明すべきは非対角だけになる。これが、ここでの固有値とステップ解説（タブ 3）の ΛΦΛ′ + Θ との違いである。", cls = "small-note"),
      P("Next: tab 4 Factor space draws these loadings as arrows and compares the eigenvalues with random data (parallel analysis).",
        "次へ：タブ 4「因子空間」は負荷量を矢印として描き、固有値をランダムデータと比べる（平行分析）。", cls = "small-note"))
  })
}
