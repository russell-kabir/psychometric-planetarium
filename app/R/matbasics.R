# =============================================================================
#  Tab 3b sub-tab — Matrix basics (Revelle, Appendix E)   行列の基礎
#  Seven small steps with Revelle's own numbers: vectors and element-wise
#  arithmetic; the inner product (v1'v2 = 217); outer products and why order
#  matters; mean and variance as inner products with a vector of ones; a
#  matrix as persons × variables (cbind, rbind, transpose); means, deviations,
#  covariances and correlations by matrix multiplication; identity, inverse
#  and multicollinearity. Base R.
# =============================================================================

mb_v1 <- 1:6; mb_v2 <- 7:12; mb_v7 <- 1:4
mb_X <- matrix(c(22, 14, 12, 15, 24, 3, 17, 6, 7, 11, 5, 4, 18, 16, 9, 21, 13, 23, 8, 2, 10, 19, 1, 20), 6, byrow = TRUE,
               dimnames = list(paste0("S", 1:6), paste0("V", 1:4)))
mb_vec <- function(v, nm) matrix(v, 1, dimnames = list(nm, paste0("[", seq_along(v), "]")))

mb_steps_en <- c("1 Vectors", "2 Inner product", "3 Outer product", "4 Mean and variance", "5 Matrices", "6 Covariance → correlation", "7 Identity and inverse")
mb_steps_ja <- c("1 ベクトル", "2 内積", "3 外積", "4 平均と分散", "5 行列", "6 共分散 → 相関", "7 単位行列と逆行列")

mb_ui <- function() {
  nav_panel(L("Matrix basics", "行列の基礎"), value = "mbasics",
    P("Thurstone first used the word 'matrix' in psychology in 1933; before that, data and correlations were just 'tables' (Revelle, Appendix E). A matrix is a convenient way to organise numbers so that one operation does many sums at once. Seven steps, all with Revelle's own numbers:",
      "心理学で初めて「行列」という語を使ったのは 1933 年の Thurstone で、それ以前はデータも相関も単に「表」だった（Revelle 付録 E）。行列は、一つの操作で多くの合計を一度に計算できるように数を整理する便利な方法である。Revelle 自身の数値を使った 7 つのステップ：", cls = "small-note"),
    card(rb("mb_step", NULL, as.character(1:7), mb_steps_en, mb_steps_ja, inline = TRUE)),
    layout_columns(col_widths = c(7, 5),
      card(uiOutput("mb_ctl"), plotlyOutput("mb_p1", height = "250px", fill = FALSE), conditionalPanel("['2','4','6','7'].indexOf(input.mb_step) > -1", plotlyOutput("mb_p2", height = "290px", fill = FALSE))),
      card(uiOutput("mb_txt"))))
}

mb_server <- function(input, output, session, tt, lg) {
  ttf <- function(en, ja, ...) tt(sprintf(en, ...), sprintf(ja, ...))
  st <- reactive(as.integer(input$mb_step %||% "1"))
  output$mb_ctl <- renderUI({
    switch(st(),
      rb("mb_op", L("Operation", "演算"), c("add20", "addv", "times3", "timesv"), c("v1 + 20", "v1 + v2", "v1 × 3", "v1 × v2 (element by element)"), c("v1 + 20", "v1 + v2", "v1 × 3", "v1 × v2（要素ごと）"), inline = TRUE),
      NULL,
      rb("mb_ord", L("Order", "順序"), c("a", "b"), c("v1 (6 × 1) × v7′ (1 × 4)", "v7 (4 × 1) × v1′ (1 × 6)"), c("v1（6 × 1）× v7′（1 × 4）", "v7（4 × 1）× v1′（1 × 6）"), inline = TRUE),
      NULL,
      rb("mb_bind", L("Build", "作り方"), c("c", "r", "x", "xt"), c("cbind(v1, v2, v3)", "rbind(v1, v2, v3)", "X: 6 people × 4 variables", "t(X): transpose"),
         c("cbind(v1, v2, v3)", "rbind(v1, v2, v3)", "X：6 人 × 4 変数", "t(X)：転置"), inline = TRUE),
      rb("mb_cov", L("Show", "表示"), c("x", "d", "c", "r"), c("X", "deviations X − 1m′", "covariance D′D / (n − 1)", "correlation"), c("X", "偏差 X − 1m′", "共分散 D′D / (n − 1)", "相関"), inline = TRUE),
      sliderInput("mb_r", L("Correlation r in R = [1 r; r 1]", "R = [1 r; r 1] の相関 r"), 0, .99, .5, step = .01))
  })
  op <- reactive(input$mb_op %||% "add20")
  output$mb_p1 <- renderPlotly({
    switch(st(),
      { v3 <- switch(op(), add20 = mb_v1 + 20, addv = mb_v1 + mb_v2, times3 = mb_v1 * 3, timesv = mb_v1 * mb_v2)
        rows <- rbind(mb_v1, if (op() %in% c("addv", "timesv")) mb_v2 else rep(if (op() == "add20") 20 else 3, 6), v3)
        rownames(rows) <- c("v1", if (op() %in% c("addv", "timesv")) "v2" else tt("scalar", "スカラー"), tt("result", "結果")); colnames(rows) <- paste0("[", 1:6, "]")
        mx_heat(rows, fmt = "%.0f", zr = c(0, max(rows)), row = 3) },
      { M <- rbind(v1 = mb_v1, v2 = mb_v2, `v1×v2` = mb_v1 * mb_v2); colnames(M) <- paste0("[", 1:6, "]"); mx_heat(M, fmt = "%.0f", zr = c(0, 72), row = 3) },
      { if ((input$mb_ord %||% "a") == "a") { M <- mb_v1 %o% mb_v7; dimnames(M) <- list(paste0("v1[", 1:6, "]"), paste0("v7[", 1:4, "]")) }
        else { M <- mb_v7 %o% mb_v1; dimnames(M) <- list(paste0("v7[", 1:4, "]"), paste0("v1[", 1:6, "]")) }
        mx_heat(M, fmt = "%.0f", zr = c(0, 24)) },
      { v <- 1:7; M <- rbind(`1` = rep(1, 7), v = v, `v − mean` = v - 4, `(v − mean)²` = (v - 4)^2); colnames(M) <- paste0("[", 1:7, "]"); mx_heat(M, fmt = "%.0f", zr = c(-9, 9)) },
      { b <- input$mb_bind %||% "c"; v3 <- mb_v1 + 20
        M <- switch(b, c = cbind(v1 = mb_v1, v2 = mb_v2, v3 = v3), r = rbind(v1 = mb_v1, v2 = mb_v2, v3 = v3),
                    x = matrix(1:24, ncol = 4, dimnames = list(paste0("S", 1:6), paste0("V", 1:4))), xt = t(matrix(1:24, ncol = 4, dimnames = list(paste0("S", 1:6), paste0("V", 1:4)))))
        if (is.null(rownames(M))) rownames(M) <- paste0("[", seq_len(nrow(M)), "]"); if (is.null(colnames(M))) colnames(M) <- paste0("[", seq_len(ncol(M)), "]")
        mx_heat(M, fmt = "%.0f", zr = c(0, 26)) },
      { w <- input$mb_cov %||% "x"; D <- sweep(mb_X, 2, colMeans(mb_X))
        M <- switch(w, x = mb_X, d = D, c = { C <- crossprod(D) / 5; C }, r = cor(mb_X))
        mx_heat(M, fmt = if (w %in% c("x")) "%.0f" else "%.2f", zr = if (w == "x") c(0, 24) else NULL) },
      { C <- matrix(c(3, 2, 2, 4), 2, dimnames = list(c("r1", "r2"), c("c1", "c2"))); Ci <- solve(C)
        M <- cbind(C, Ci, C %*% Ci); colnames(M) <- c("C·1", "C·2", "C⁻¹·1", "C⁻¹·2", "CC⁻¹·1", "CC⁻¹·2"); mx_heat(M, fmt = "%.3f", zr = c(-4, 4)) })
  })
  output$mb_p2 <- renderPlotly({
    req(st() %in% c(2, 4, 6, 7))
    switch(st(),
      NULL,
      { pr <- mb_v1 * mb_v2; cs <- cumsum(pr)
        plot_ly(x = paste0("[", 1:6, "]"), y = pr, type = "bar", name = tt("product", "積"), marker = list(color = "#12877a"), text = pr, textposition = "outside") |>
          add_lines(y = cs, name = tt("running sum", "累積和"), line = list(color = "#c2412d", width = 3)) |>
          layout(xaxis = list(type = "category", title = ""), yaxis = list(title = ""), legend = list(orientation = "h", y = -.2),
                 title = list(text = tt("v1′v2 = 7 + 16 + 27 + 40 + 55 + 72 = 217", "v1′v2 = 7 + 16 + 27 + 40 + 55 + 72 = 217"), font = list(size = 13))) |> pl_clean() },
      NULL,
      { v <- 1:7
        plot_ly(x = v, y = rep(0, 7), type = "scatter", mode = "markers+text", text = v, textposition = "top center", marker = list(size = 14, color = "#12877a"), hoverinfo = "none") |>
          layout(shapes = c(list(list(type = "line", x0 = 4, x1 = 4, y0 = -1, y1 = 1, line = list(color = "#c2412d", dash = "dash"))),
                            lapply(v, function(i) list(type = "line", x0 = 4, x1 = i, y0 = -.4 - .07 * i, y1 = -.4 - .07 * i, line = list(color = "#9aa3ad")))),
                 xaxis = list(title = tt("the deviations: each value's distance from the mean (4)", "偏差：各値の平均（4）からの距離")), yaxis = list(visible = FALSE, range = c(-1.1, .8))) |> pl_clean() },
      NULL,
      { m <- colMeans(mb_X); plot_ly(x = names(m), y = m, type = "bar", marker = list(color = "#12877a"), text = sprintf("%.1f", m), textposition = "outside") |>
          layout(xaxis = list(title = ""), yaxis = list(title = tt("column mean = 1′X / n", "列平均 = 1′X / n"), range = c(0, 19)), title = list(text = tt("Means: one row of ones times X, divided by 6", "平均：1 の行に X を掛け、6 で割る"), font = list(size = 13))) |> pl_clean() },
      { r <- seq(0, .99, by = .01); r0 <- input$mb_r %||% .5
        plot_ly(x = r, y = 1 / (1 - r^2), type = "scatter", mode = "lines", line = list(color = "#c2412d", width = 3), name = "") |>
          add_markers(x = r0, y = 1 / (1 - r0^2), marker = list(size = 12, color = "#1d2230"), name = "") |>
          layout(showlegend = FALSE, xaxis = list(title = "r"), yaxis = list(type = "log", title = tt("diagonal of R⁻¹ = 1 / (1 − r²)", "R⁻¹ の対角 = 1 / (1 − r²)")),
                 title = list(text = ttf("r = %.2f: R⁻¹ = [%.2f %.2f; %.2f %.2f]", "r = %.2f：R⁻¹ = [%.2f %.2f; %.2f %.2f]", r0, 1 / (1 - r0^2), -r0 / (1 - r0^2), -r0 / (1 - r0^2), 1 / (1 - r0^2)), font = list(size = 13))) |> pl_clean() })
  })
  output$mb_txt <- renderUI({
    s <- st()
    en <- list(
      "A vector is a one-dimensional list of numbers: v1 = 1…6 and v2 = 7…12. Adding a constant, adding two vectors of the same length, multiplying by a scalar, or multiplying element by element all work position by position. Nothing is summed yet.",
      "The inner product multiplies position by position and then adds: v1′v2 = 217. One operation, six multiplications and a sum. Every correlation in R = Z′Z / n is an inner product of two z-score columns, divided by n.",
      "A column times a row gives a whole table: the outer product. v1 (6 × 1) × v7′ (1 × 4) is a 6 × 4 multiplication table; reversing the order gives a 4 × 6 table, so ab ≠ ba. The inner sizes (1 and 1) must match; the outer sizes give the result's shape. The one-factor model λλ′ is exactly such a table.",
      "The mean is an inner product with a vector of ones: 1′v = 28, and 28 / 7 = 4. Subtract the mean to get deviations (−3 … 3); the inner product of the deviations with themselves is the sum of squares (28), and dividing by n − 1 = 6 gives the variance 4.67.",
      "Bind vectors side by side (cbind) or on top of each other (rbind) and you have a matrix. The usual data matrix has people in rows and variables in columns: X is 6 × 4. The transpose t(X) swaps them, turning people into columns, exactly the move from R technique to Q technique in the Data Box.",
      "With Revelle's shuffled 6 × 4 matrix: 1′X / n gives the column means; X − 1m′ gives deviations D; D′D / (n − 1) gives the covariance matrix (the same as cov()). Pre- and post-multiplying by a diagonal matrix of 1 / SD turns covariances into correlations (the same as cor()).",
      "The identity matrix I is the 1 of matrix algebra: IA = A. The inverse is the matrix version of dividing: C C⁻¹ = I. For C = [3 2; 2 4], C⁻¹ = [.5 −.25; −.25 .375]. Regression weights need R⁻¹, and as r approaches 1 its entries explode: that is multicollinearity.")
    ja <- list(
      "ベクトルは数の 1 次元の並びである：v1 = 1…6、v2 = 7…12。定数を足す、同じ長さのベクトルを足す、スカラーを掛ける、要素ごとに掛ける、はいずれも位置ごとに計算される。まだ何も合計していない。",
      "内積は、位置ごとに掛けてから足す：v1′v2 = 217。一つの操作で 6 回の掛け算と合計を行う。R = Z′Z / n の相関はどれも、2 つの z 得点の列の内積を n で割ったものである。",
      "列ベクトルに行ベクトルを掛けると表全体ができる：外積である。v1（6 × 1）× v7′（1 × 4）は 6 × 4 の掛け算の表で、順序を逆にすると 4 × 6 の表になる。つまり ab ≠ ba。内側のサイズ（1 と 1）が一致する必要があり、外側のサイズが結果の形になる。1 因子モデルの λλ′ はまさにこの表である。",
      "平均は 1 のベクトルとの内積である：1′v = 28、28 / 7 = 4。平均を引くと偏差（−3 … 3）になり、偏差どうしの内積が平方和（28）、n − 1 = 6 で割ると分散 4.67 になる。",
      "ベクトルを横に並べる（cbind）か縦に積む（rbind）と行列になる。通常のデータ行列は行が人、列が変数である：X は 6 × 4。転置 t(X) はそれを入れ替え、人を列にする。データボックスで R 技法から Q 技法へ移るのと同じ操作である。",
      "Revelle のシャッフルした 6 × 4 行列で：1′X / n で列平均、X − 1m′ で偏差 D、D′D / (n − 1) で共分散行列（cov() と同じ）が得られる。1 / SD の対角行列を前後から掛けると、共分散が相関になる（cor() と同じ）。",
      "単位行列 I は行列代数の 1 である：IA = A。逆行列は割り算の行列版である：C C⁻¹ = I。C = [3 2; 2 4] なら C⁻¹ = [.5 −.25; −.25 .375]。回帰の重みには R⁻¹ が必要で、r が 1 に近づくとその要素は爆発的に大きくなる：これが多重共線性である。")
    code <- list(
      c("v1 <- 1:6; v2 <- 7:12", "v1 + 20; v1 + v2; v1 * 3; v1 * v2"),
      c("v1 %*% v2        # 217", "sum(v1 * v2)     # the same"),
      c("v7 <- 1:4", "v1 %*% t(v7)     # 6 x 4", "v7 %*% t(v1)     # 4 x 6"),
      c("v <- 1:7; one <- rep(1, 7)", "t(one) %*% v / 7                 # mean = 4", "d <- v - 4; t(d) %*% d / (7 - 1)  # var = 4.67"),
      c("X <- matrix(1:24, ncol = 4)", "cbind(v1, v2, v3); rbind(v1, v2, v3); t(X)"),
      c("one <- rep(1, 6); m <- t(one) %*% X / 6", "D <- X - one %*% m", "C <- t(D) %*% D / (6 - 1)            # = cov(X)", "s <- diag(1 / sqrt(diag(C))); s %*% C %*% s  # = cor(X)"),
      c("C <- matrix(c(3, 2, 2, 4), 2)", "solve(C)            # the inverse", "C %*% solve(C)      # the identity I"))
    tagList(P(en[[s]], ja[[s]]), do.call(code_box, as.list(code[[s]])),
      if (s == 7) P("Next: the 'Multiplication, cell by cell' sub-tab, then what a matrix does to arrows (eigenvectors).",
                    "次へ：「掛け算をセルごとに」のサブタブ、それから行列が矢印に何をするか（固有ベクトル）。", cls = "small-note"))
  })
}
