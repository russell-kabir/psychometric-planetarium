# =============================================================================
#  Tab 3 sub-tab — A Theory of Data (Coombs, 1964; Revelle, ch. 2)   データの理論
#  Coombs' 3 × 2 × 2 taxonomy (elements × comparison × number of dyads) as a
#  clickable grid. Each cell opens a worked example taken from Revelle's
#  chapter: a chess round robin, speed-dating proximities, Thurstone scaling
#  of Guilford's vegetables, MDS of airline distances, a Guttman scale,
#  single-peaked attitude items and Coombs unfolding of "how many children".
#  A second card asks what kind of number each procedure yields (Mohs,
#  Beaufort, temperature, Thurstone, win % vs logit) and links to the
#  variable-types section of tab 14. Base R only.
# =============================================================================

td_cells <- data.frame(
  key   = c("pp1o", "pp1p", "oo1o", "oo1p", "po1o", "po1p", "pp2o", "pp2p", "oo2o", "oo2p", "po2o", "po2p"),
  elem  = c("pp", "pp", "oo", "oo", "po", "po", "pp", "pp", "oo", "oo", "po", "po"),
  dy    = c(1, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2),
  comp  = c("o", "p", "o", "p", "o", "p", "o", "p", "o", "p", "o", "p"),
  en    = c("Tournament rankings", "Social networks", "Scaling (Thurstone)", "Similarities", "Ability measurement", "Attitude measurement",
            "Tournament rankings", "Social networks", "Scaling of distances", "Multidimensional scaling", "Ability comparisons", "Preferential choice (unfolding)"),
  ja    = c("トーナメントの順位", "ソーシャル・ネットワーク", "尺度構成（サーストン）", "類似性", "能力の測定", "態度の測定",
            "トーナメントの順位", "ソーシャル・ネットワーク", "距離の尺度構成", "多次元尺度構成法", "能力の比較", "選好選択（アンフォールディング）"),
  ex    = c("chess", "net", "veg", "cities", "gutt", "att", "chess", "net", "cities", "cities", "gutt", "unfold"),
  sect  = c("2.4", "2.5", "2.6.2", "2.6.2, 2.7", "2.9.1; ch. 7–8", "2.9.2", "2.4", "2.5", "2.7", "2.7", "2.9.1", "2.8"),
  q_en  = c("Who beat whom?", "Do you want to see this person again?", "Which of these two vegetables do you prefer?", "How far apart are these two cities?",
            "Can this person pass this item (clear this bar)?", "Does this statement describe you (is it close to where you stand)?",
            "Was A's win over B more decisive than C's win over D?", "Are A and B closer than C and D?", "Is Boston–New York shorter than Atlanta–Miami?",
            "Do different judges stretch the same map in different ways?", "Does Ren clear item 3 by more than Yui clears item 5?", "Would you rather have 2 children or 3?"),
  q_ja  = c("誰が誰に勝ったか？", "この人にまた会いたいか？", "二つの野菜のどちらが好きか？", "二つの都市はどれだけ離れているか？",
            "この人はこの項目に通過できるか（このバーを越えられるか）？", "この文はあなたに当てはまるか（あなたの立ち位置に近いか）？",
            "A の B に対する勝ちは、C の D に対する勝ちより決定的だったか？", "A と B は C と D より近いか？", "ボストン–ニューヨークはアトランタ–マイアミより短いか？",
            "判断者によって同じ地図の伸び方が違うか？", "レンが項目 3 を越える差は、ユイが項目 5 を越える差より大きいか？", "子どもは 2 人と 3 人のどちらがよいか？"),
  stringsAsFactors = FALSE)

td_formula <- function(elem, comp, dy) {
  sb <- function(x, i) sprintf("%s<sub>%s</sub>", x, i)
  a <- switch(elem, pp = c(sb("p", "i"), sb("p", "j"), sb("p", "k"), sb("p", "l")), oo = c(sb("o", "i"), sb("o", "j"), sb("o", "k"), sb("o", "l")),
              po = c(sb("s", "i"), sb("o", "j"), sb("s", "k"), sb("o", "l")))
  if (dy == 1 && comp == "o") return(sprintf("%s > %s", a[1], a[2]))
  if (dy == 1) return(sprintf("|%s − %s| < δ", a[1], a[2]))
  if (comp == "o") return(sprintf("(%s − %s) > (%s − %s)", a[1], a[2], a[3], a[4]))
  sprintf("|%s − %s| < |%s − %s|", a[1], a[2], a[3], a[4])
}

# ---- Revelle's data ----
td_veg <- local({
  m <- matrix(c(.500, .818, .770, .811, .878, .892, .899, .892, .926,  .182, .500, .601, .723, .743, .736, .811, .845, .858,
                .230, .399, .500, .561, .736, .676, .845, .797, .818,  .189, .277, .439, .500, .561, .588, .676, .601, .730,
                .122, .257, .264, .439, .500, .493, .574, .709, .764,  .108, .264, .324, .412, .507, .500, .628, .682, .628,
                .101, .189, .155, .324, .426, .372, .500, .527, .642,  .108, .155, .203, .399, .291, .318, .473, .500, .628,
                .074, .142, .182, .270, .236, .372, .358, .372, .500), 9, byrow = TRUE)
  nm <- c("Turn", "Cab", "Beet", "Asp", "Car", "Spin", "S.Beans", "Peas", "Corn"); dimnames(m) <- list(nm, nm); m
})
td_cities <- local({
  m <- matrix(c(0, 934, 585, 542, 1209, 1942, 605, 751, 2181, 2139, 424,  934, 0, 853, 392, 1769, 2601, 1252, 183, 2492, 2700, 1356,
                585, 853, 0, 598, 918, 1748, 1187, 720, 1736, 1857, 830,  542, 392, 598, 0, 1493, 2305, 922, 209, 2328, 2442, 964,
                1209, 1769, 918, 1493, 0, 836, 1723, 1636, 1023, 951, 1079,  1942, 2601, 1748, 2305, 836, 0, 2345, 2461, 957, 341, 1679,
                605, 1252, 1187, 922, 1723, 2345, 0, 1092, 2733, 2594, 669,  751, 183, 720, 209, 1636, 2461, 1092, 0, 2412, 2577, 1173,
                2181, 2492, 1736, 2328, 1023, 957, 2733, 2412, 0, 681, 2101,  2139, 2700, 1857, 2442, 951, 341, 2594, 2577, 681, 0, 1925,
                424, 1356, 830, 964, 1079, 1679, 669, 1173, 2101, 1925, 0), 11, byrow = TRUE)
  nm <- c("ATL", "BOS", "ORD", "DCA", "DEN", "LAX", "MIA", "JFK", "SEA", "SFO", "MSY"); dimnames(m) <- list(nm, nm); m
})
td_mohs <- data.frame(rank = 1:10, mineral = c("Talc", "Gypsum", "Calcite", "Fluorite", "Apatite", "Orthoclase", "Quartz", "Topaz", "Corundum", "Diamond"),
                      scratch = c(.59, .61, 3.44, 3.05, 5.2, 37.2, 100, 121, 949, 85300))
td_beau <- data.frame(force = 0:12, knots = c(.5, 2, 5, 8.5, 13.5, 19, 24.5, 30.5, 37, 44, 51.5, 59.5, 68),
                      en = c("Calm", "Light air", "Light breeze", "Gentle breeze", "Moderate breeze", "Fresh breeze", "Strong breeze", "Near gale", "Gale", "Strong gale", "Storm", "Violent storm", "Hurricane"))

td_chess <- function(seed = 1) {
  set.seed(seed); p <- seq(-1.5, 1.5, by = .2); n <- length(p); W <- matrix(NA_real_, n, n)
  for (i in 1:(n - 1)) for (j in (i + 1):n) { w <- rbinom(1, 1, 1 / (1 + exp(p[j] - p[i]))); W[i, j] <- w; W[j, i] <- 1 - w }
  dimnames(W) <- list(paste0("P", 1:n), paste0("P", 1:n)); list(W = W, p = p)
}
td_title <- function(p, text) layout(p, title = list(text = text, font = list(size = 12), y = .985, yanchor = "top"), margin = list(t = 78))

td_net <- function(seed = 42) {
  set.seed(seed); M <- matrix(NA_real_, 20, 20)
  M[11:20, 1:10] <- matrix(sample(0:1, 100, TRUE), 10); M[1:10, 11:20] <- matrix(sample(0:1, 100, TRUE), 10)
  nm <- c(paste0("F", 1:10), paste0("M", 1:10)); dimnames(M) <- list(nm, nm); M
}

td_ui <- function() {
  nav_panel(L("A Theory of Data", "データの理論"), value = "theorydata",
    P("Before any slice of the Data Box, ask what was compared with what. Coombs (1964) sorted every kind of datum by three questions: which elements are compared (people, objects, or people with objects), whether the comparison is about order or closeness, and whether one pair or two pairs are compared. Click a cell.",
      "データボックスのどの面を切り出すよりも前に、何と何を比べたのかを問おう。Coombs（1964）は、あらゆるデータを三つの問いで分類した：何を比べるか（人と人、対象と対象、人と対象）、比較は順序か近さか、比べるのは 1 組のペアか 2 組か。セルをクリックしよう。", cls = "small-note"),
    layout_columns(col_widths = c(6, 6),
      card(card_header(L("Coombs' theory of data (Revelle, Table 2.1)", "Coombs のデータ理論（Revelle 表 2.1）")), uiOutput("td_grid"),
           P("Revelle's footnote: add when the measurement is taken and this table grows into Cattell's Data Box (the next sub-tab).",
             "Revelle の脚注：測定の時点を加えると、この表は Cattell のデータボックスに広がる（次のサブタブ）。", cls = "small-note")),
      card(card_header(uiOutput("td_head", inline = TRUE)), uiOutput("td_info"), plotlyOutput("td_fun", height = "230px", fill = FALSE),
           sliderInput("td_sens", L("Sensitivity of the judge (how sharply the probability changes)", "判断者の感度（確率の変わり方の鋭さ）"), .5, 4, 1.5, step = .25))),
    card(card_header(uiOutput("td_ex_head", inline = TRUE)), uiOutput("td_ex_ctl"),
      layout_columns(col_widths = c(6, 6), plotlyOutput("td_ex1", height = "420px", fill = FALSE), plotlyOutput("td_ex2", height = "420px", fill = FALSE)),
      uiOutput("td_ex_text")),
    card(card_header(L("What kind of number comes out? Scale types in Revelle's examples", "どんな数値が得られるか：Revelle の例にみる尺度の水準")),
      layout_columns(col_widths = c(4, 8),
        div(rb("td_st", NULL, c("mohs", "beau", "temp", "thur", "logit"),
               c("Mohs hardness (Table 2.6)", "Beaufort wind force (Table 2.7)", "37 °C = 98.7 °F", "Thurstone vegetable values", "Win % vs logit"),
               c("モース硬度（表 2.6）", "ビューフォート風力階級（表 2.7）", "37 °C = 98.7 °F", "サーストン尺度の野菜の値", "勝率とロジット")),
            uiOutput("td_st_text")),
        plotlyOutput("td_st_plot", height = "380px", fill = FALSE))))
}

td_server <- function(input, output, session, tt, lg) {
  ttf <- function(en, ja, ...) tt(sprintf(en, ...), sprintf(ja, ...))
  sel_key <- reactiveVal("oo1o")
  observeEvent(input$td_cell, sel_key(input$td_cell))
  cell <- reactive(td_cells[td_cells$key == sel_key(), ])

  output$td_grid <- renderUI({
    k <- sel_key(); lab <- c(pp = tt("People × People", "人 × 人"), oo = tt("Objects × Objects", "対象 × 対象"), po = tt("People × Objects", "人 × 対象"))
    btn <- function(key) { r <- td_cells[td_cells$key == key, ]
      tags$button(class = paste("td-cell", if (key == k) "on"), onclick = sprintf("Shiny.setInputValue('td_cell','%s',{priority:'event'})", key),
                  span(class = "en", r$en), div(class = "ja", lang = "ja", r$ja)) }
    tags$table(class = "td-grid",
      tags$thead(tags$tr(tags$th(""), tags$th(colspan = 2, L("One dyad", "ペア 1 組")), tags$th(colspan = 2, L("Two dyads", "ペア 2 組"))),
                 tags$tr(tags$th(""), tags$th(L("Order", "順序")), tags$th(L("Proximity", "近さ")), tags$th(L("Order", "順序")), tags$th(L("Proximity", "近さ")))),
      tags$tbody(lapply(c("pp", "oo", "po"), function(e) tags$tr(tags$th(lab[[e]]),
        lapply(c("1o", "1p", "2o", "2p"), function(s) tags$td(btn(paste0(e, s))))))))
  })
  output$td_head <- renderUI({ r <- cell(); L(r$en, r$ja) })
  output$td_info <- renderUI({
    r <- cell()
    tagList(
      tags$p(class = "td-formula", HTML(td_formula(r$elem, r$comp, r$dy))),
      P(paste("Question asked:", r$q_en), paste0("問い：", r$q_ja)),
      P(if (r$comp == "o") "Order: the further apart the two values, the more surely the first is judged greater (left curve below, an S-shaped trace line)."
        else "Proximity: the closer the two values, the more likely they are judged the same or 'close' (a single-peaked curve).",
        if (r$comp == "o") "順序：二つの値が離れているほど、前者が大きいと判断される確率が高い（下の曲線、S 字型のトレースライン）。"
        else "近さ：二つの値が近いほど、同じ・近いと判断されやすい（単峰型の曲線）。", cls = "small-note"),
      if (r$dy == 2) P("Two dyads: the datum compares two differences, not two values. That is what lets distances, and not just ranks, be recovered (MDS, unfolding).",
                       "ペア 2 組：データは二つの値ではなく、二つの差を比べる。だからこそ順位だけでなく距離が復元できる（MDS、アンフォールディング）。", cls = "small-note"),
      P(sprintf("Revelle, section %s.", r$sect), sprintf("Revelle、%s 節。", r$sect), cls = "small-note"))
  })
  output$td_fun <- renderPlotly({
    r <- cell(); s <- input$td_sens %||% 1.5; d <- seq(-3, 3, by = .05)
    y <- if (r$comp == "o") 1 / (1 + exp(-s * d)) else exp(-(s * d)^2 / 2)
    plot_ly(x = d, y = y, type = "scatter", mode = "lines", line = list(color = if (r$comp == "o") "#12877a" else "#c2412d", width = 3), hoverinfo = "none") |>
      layout(xaxis = list(title = if (r$dy == 1) "A − B" else tt("difference of differences", "差の差")),
             yaxis = list(title = if (r$comp == "o") "p(A > B)" else "p(|A − B| < δ)", range = c(0, 1.02)), margin = list(t = 10)) |> pl_clean()
  })

  # ---- worked example ----
  ex <- reactive(cell()$ex)
  output$td_ex_head <- renderUI({
    switch(ex(), chess = L("Example: a 16-player chess round robin (simulated as in Revelle, Table 2.2)", "例：16 人の総当たりチェス（Revelle 表 2.2 と同様にシミュレーション）"),
           net = L("Example: speed dating, 10 women × 10 men (simulated as in Revelle, Table 2.5)", "例：スピードデート、女性 10 人 × 男性 10 人（Revelle 表 2.5 と同様にシミュレーション）"),
           veg = L("Example: Guilford's vegetables, Thurstone scaling (Revelle, Tables 2.8–2.12)", "例：Guilford の野菜、サーストン尺度構成（Revelle 表 2.8〜2.12）"),
           cities = L("Example: airline distances between 11 US cities, MDS (Revelle, Tables 2.15–2.16)", "例：米国 11 都市間の航空距離、多次元尺度構成法（Revelle 表 2.15〜2.16）"),
           gutt = L("Example: a Guttman scale and the high jump (Revelle, 2.9.1)", "例：ガットマン尺度と走り高跳び（Revelle 2.9.1）"),
           att = L("Example: single-peaked attitude items (Revelle, Fig. 2.10)", "例：単峰型の態度項目（Revelle 図 2.10）"),
           unfold = L("Example: how many children would you like? Coombs unfolding (Revelle, 2.8)", "例：子どもは何人ほしいか？ Coombs のアンフォールディング（Revelle 2.8）"))
  })
  output$td_ex_ctl <- renderUI({
    switch(ex(),
      chess = actionButton("td_reseed", L("Replay the tournament", "トーナメントをやり直す"), icon = icon("shuffle"), class = "btn-sm"),
      unfold = layout_columns(col_widths = c(6, 6),
        sliderInput("td_ideal", L("Your ideal point (0 = no children, 100 = five)", "あなたの理想点（0 = 子どもなし、100 = 5 人）"), 0, 100, 45, step = 1),
        rb("td_jsp", L("Spacing of 0–5 on the joint (J) scale", "共同（J）尺度上の 0〜5 の間隔"), c("eq", "dec"), c("Equal steps", "Shrinking steps (decelerating)"), c("等間隔", "間隔が狭まる（減速型）"), inline = TRUE)),
      att = sliderInput("td_person", L("Where this person stands on neatness", "この人の几帳面さの位置"), -3, 3, 0, step = .1),
      gutt = sliderInput("td_theta", L("Jumper's ability θ", "跳躍者の能力 θ"), -3, 3, .4, step = .1),
      NULL)
  })
  chess <- reactive(td_chess(1 + (input$td_reseed %||% 0)))
  jpos <- reactive(if ((input$td_jsp %||% "eq") == "eq") seq(0, 100, 20) else c(0, 32, 56, 74, 88, 100))
  output$td_ex1 <- renderPlotly({
    switch(ex(),
      chess = { W <- chess()$W; mx_heat(W, zr = c(0, 1), fmt = "%.0f") |> td_title(tt("1 = row player beat column player", "1 = 行の選手が列の選手に勝った")) },
      net = { M <- td_net(); M[is.na(M)] <- .5; plot_ly(x = colnames(M), y = rownames(M), z = M, type = "heatmap", showscale = FALSE,
                colorscale = list(c(0, "#f4efe6"), c(.5, "#e3e6ea"), c(1, "#12877a")), hovertemplate = "%{y} → %{x}: %{z}<extra></extra>") |>
                layout(yaxis = list(autorange = "reversed", type = "category"), xaxis = list(type = "category", side = "top")) |> pl_clean() |>
                td_title(tt("1 = row person wants to see the column person again (grey: not paired)", "1 = 行の人が列の人にまた会いたい（灰色：組まれていない）")) },
      veg = mx_heat(td_veg, zr = c(0, 1), fmt = "%.2f") |> td_title(tt("p(column vegetable chosen over row vegetable)", "p（列の野菜が行の野菜より選ばれる）")),
      cities = mx_heat(td_cities / 1000, zr = c(0, 2.8), fmt = "%.1f") |> td_title(tt("distance (thousands of miles)", "距離（千マイル）")),
      gutt = { G <- matrix(0, 8, 7); for (i in 1:7) G[i + 1, 1:i] <- 1; dimnames(G) <- list(paste0("S", 1:8), paste0("O", 1:7))
               mx_heat(G, zr = c(0, 1), fmt = "%.0f") |> td_title(tt("Perfect Guttman pattern: the total score tells you which items were passed", "完全なガットマン・パターン：合計点で通過した項目がわかる")) },
      att = { th <- seq(-3, 3, by = .05); loc <- c(-1.8, 0, 1.8); cols <- c("#c2412d", "#7b5ea7", "#12877a")
              nm <- c(tt("I am a messy person", "私はだらしない"), tt("My room neatness is about average", "部屋の片付けは人並み"), tt("I am a very neat person", "私はとても几帳面だ"))
              p <- plot_ly()
              for (i in 1:3) p <- add_lines(p, x = th, y = .9 * exp(-(th - loc[i])^2 / (2 * .55)), name = nm[i], line = list(color = cols[i], width = 3))
              pp <- input$td_person %||% 0
              p |> layout(shapes = list(list(type = "line", x0 = pp, x1 = pp, y0 = 0, y1 = 1, line = list(dash = "dash"))),
                          xaxis = list(title = tt("neatness (latent attribute)", "几帳面さ（潜在属性）")), yaxis = list(title = tt("p(endorse)", "p（肯定）"), range = c(0, 1)),
                          legend = list(orientation = "h", y = -.25), title = list(text = tt("Proximity: endorse what is close to you", "近さ：自分に近い文を肯定する"), font = list(size = 12))) |> pl_clean() },
      unfold = { pos <- jpos(); id <- input$td_ideal %||% 45
                 plot_ly() |> add_trace(type = "scatter", x = pos, y = rep(1, 6), text = as.character(0:5), mode = "markers+text", textposition = "top center",
                                          marker = list(size = 16, color = "#12877a"), hoverinfo = "none", name = "J") |>
                   add_trace(type = "scatter", x = abs(pos - id), y = rep(0, 6), text = as.character(0:5), mode = "markers+text", textposition = "top center",
                               marker = list(size = 16, color = "#c2412d"), hoverinfo = "none", name = "I") |>
                   layout(showlegend = FALSE, shapes = list(list(type = "line", x0 = id, x1 = id, y0 = .7, y1 = 1.3, line = list(color = "#1d2230", width = 3)),
                                                            list(type = "line", x0 = 0, x1 = 0, y0 = -.3, y1 = .3, line = list(color = "#1d2230", width = 3))),
                          xaxis = list(title = tt("top: J scale · bottom: folded at your ideal point", "上：J 尺度・下：理想点で折りたたむ"), range = c(-5, 105)),
                          yaxis = list(showticklabels = FALSE, range = c(-.5, 1.6), title = ""), margin = list(t = 10)) |> pl_clean() })
  })
  output$td_ex2 <- renderPlotly({
    switch(ex(),
      chess = { ch <- chess(); sc <- rowMeans(ch$W, na.rm = TRUE)
                plot_ly(x = ch$p, y = sc, text = rownames(ch$W), type = "scatter", mode = "markers+text", textposition = "top center",
                        marker = list(size = 10, color = "#12877a"), hovertemplate = "%{text}: latent %{x:.1f}, wins %{y:.2f}<extra></extra>") |>
                  layout(xaxis = list(title = tt("true (latent) skill", "真の（潜在的な）実力")), yaxis = list(title = tt("proportion of games won", "勝率")),
                         title = list(text = ttf("r = %.2f: winning percentage only approximates skill", "r = %.2f：勝率は実力の近似にすぎない", cor(ch$p, sc)), font = list(size = 12))) |> pl_clean() },
      net = { M <- td_net(); liked <- colMeans(M, na.rm = TRUE); likes <- rowMeans(M, na.rm = TRUE)
              plot_ly(x = likes, y = liked, text = names(liked), type = "scatter", mode = "markers+text", textposition = "top center",
                      marker = list(size = 10, color = ifelse(substr(names(liked), 1, 1) == "F", "#c2412d", "#12877a")), hovertemplate = "%{text}<extra></extra>") |>
                layout(xaxis = list(title = tt("row mean: how many people this person liked", "行平均：この人が好意をもった人の割合")),
                       yaxis = list(title = tt("column mean: how many people liked this person", "列平均：この人に好意をもった人の割合")), showlegend = FALSE) |> pl_clean() },
      veg = { s <- colMeans(qnorm(td_veg)); s <- s - min(s)
              plot_ly(x = names(s), y = s, type = "bar", marker = list(color = "#12877a"), text = sprintf("%.2f", s), textposition = "outside", hovertemplate = "%{x}: %{y:.2f}<extra></extra>") |>
                layout(xaxis = list(type = "category", categoryorder = "array", categoryarray = names(s), title = ""), yaxis = list(title = tt("scale value (z, Turnip = 0)", "尺度値（z、カブ = 0）")),
                       title = list(text = tt("Average z of the choice proportions; model fit GF = .994", "選択率の z の平均；当てはまり GF = .994"), font = list(size = 12))) |> pl_clean() },
      cities = { xy <- -cmdscale(td_cities, k = 2)
                 plot_ly(x = xy[, 1], y = xy[, 2], text = rownames(xy), type = "scatter", mode = "text", textfont = list(size = 14, color = "#12877a"), hoverinfo = "text") |>
                   layout(xaxis = list(title = tt("dimension 1 (sign flipped)", "次元 1（符号を反転）"), zeroline = FALSE), yaxis = list(title = tt("dimension 2 (sign flipped)", "次元 2（符号を反転）"), scaleanchor = "x", zeroline = FALSE),
                          title = list(text = tt("cmdscale(): a map recovered from distances alone", "cmdscale()：距離だけから復元した地図"), font = list(size = 12))) |> pl_clean() },
      gutt = { th <- input$td_theta %||% .4; b <- seq(-2.4, 2.4, length.out = 7); x <- seq(-3, 3, by = .05)
               p <- plot_ly()
               for (j in 1:7) p <- add_lines(p, x = x, y = 1 / (1 + exp(-1.702 * 1.6 * (x - b[j]))), name = paste0("O", j), line = list(width = 2), hoverinfo = "name")
               pass <- sum(b < th)
               p |> layout(shapes = list(list(type = "line", x0 = th, x1 = th, y0 = 0, y1 = 1, line = list(dash = "dash", color = "#1d2230"))),
                           xaxis = list(title = tt("ability θ (bar heights δ marked by the curves' midpoints)", "能力 θ（バーの高さ δ は曲線の中点）")), yaxis = list(title = "p(pass)"),
                           title = list(text = ttf("With error: trace lines. This jumper is expected to clear about %d of 7 bars.", "誤差あり：トレースライン。この跳躍者は 7 本中約 %d 本を越えると期待される。", pass), font = list(size = 12)),
                           showlegend = FALSE) |> pl_clean() },
      att = { pp <- input$td_person %||% 0; loc <- c(-1.8, 0, 1.8); pr <- .9 * exp(-(pp - loc)^2 / (2 * .55))
              plot_ly(x = c(tt("messy", "だらしない"), tt("average", "人並み"), tt("very neat", "とても几帳面")), y = pr, type = "bar", marker = list(color = c("#c2412d", "#7b5ea7", "#12877a")),
                      text = sprintf("%.2f", pr), textposition = "outside") |>
                layout(yaxis = list(range = c(0, 1), title = tt("p(endorse) for this person", "この人の p（肯定）")), xaxis = list(title = ""),
                       title = list(text = tt("A middle item is endorsed by people in the middle and rejected from both sides", "中間の項目は中間の人に肯定され、両側から否定される"), font = list(size = 12))) |> pl_clean() },
      unfold = { pos <- jpos(); id <- input$td_ideal %||% 45; d <- abs(pos - id); o <- order(d)
                 plot_ly(x = as.character(0:5)[o], y = d[o], type = "bar", marker = list(color = "#c2412d"), text = sprintf("%.0f", d[o]), textposition = "outside") |>
                   layout(xaxis = list(type = "category", categoryorder = "array", categoryarray = as.character(0:5)[o], title = tt("preference order (most preferred first)", "選好順（最も好むものから）")),
                          yaxis = list(title = tt("distance from ideal point", "理想点からの距離")),
                          title = list(text = ttf("Your I-scale: %s", "あなたの I 尺度：%s", paste((0:5)[o], collapse = "")), font = list(size = 14))) |> pl_clean() })
  })
  output$td_ex_text <- renderUI({
    switch(ex(),
      chess = P("Each cell is one comparison of two people (order). Row means give a score, but a better player can still lose to a weaker one, so the observed ranking correlates only imperfectly with the latent skill that generated it. Revelle compares raw win %, normal scores and logits as alternative scalings (Table 2.3); the Elo rating used in chess is a logistic scale of this kind.",
                "各セルは 2 人の比較（順序）である。行平均は得点になるが、強い選手でも弱い選手に負けることがあるため、観測された順位は、データを生んだ潜在的な実力と不完全にしか相関しない。Revelle は素の勝率、正規得点、ロジットを別々の尺度化として比較している（表 2.3）。チェスの Elo レーティングはこの種のロジスティック尺度である。"),
      net = P("Each cell asks whether two people are close enough (proximity). The square matrix is not symmetric: being liked (column mean) and liking others (row mean) are different things. A question to keep for later: is the gap between being liked by 50% and 60% the same as between 80% and 90%?",
              "各セルは 2 人が十分に近いかを問う（近さ）。正方行列だが対称ではない：好かれること（列平均）と他者を好むこと（行平均）は別物である。後に残しておく問い：50% と 60% の人に好かれる差は、80% と 90% の差と同じか？"),
      veg = P("Each cell compares two objects (order). Averaging raw proportions predicts impossible probabilities (Corn over Turnip at 1.04); converting to z-scores first gives Thurstone's Case V values, which recreate the data almost perfectly. Revelle's lesson: check the fit, and also compare with simpler alternatives (Table 2.14), because a good fit alone does not prove a model is better.",
              "各セルは二つの対象の比較（順序）である。素の割合を平均すると、ありえない確率（カブよりトウモロコシが 1.04）が予測される。先に z 得点に変換するとサーストンのケース V の値が得られ、データをほぼ完全に再現する。Revelle の教訓：当てはまりを確認し、より単純な代案とも比べること（表 2.14）。当てはまりがよいだけでは、そのモデルの方が優れているとは言えない。"),
      cities = P("Each cell is a distance between two objects (proximity); comparing distances (two dyads) lets cmdscale() rebuild a two-dimensional map. Its axes are arbitrary (the raw solution is upside-down and mirrored), the same rotation problem factor analysis has. MDS is the cousin of factor analysis for proximity data.",
                 "各セルは二つの対象間の距離（近さ）である。距離どうしを比べる（ペア 2 組）ことで、cmdscale() は 2 次元の地図を復元できる。軸は任意（元の解は上下も左右も反転している）で、因子分析と同じ回転の問題をもつ。MDS は、近さのデータに対する因子分析のいとこである。"),
      gutt = P("People are compared with items (order): pass if ability θ exceeds the item's difficulty δ. Revelle's image is a high jump: classical test theory counts bars cleared; IRT knows that bars differ in height. Without error you get a perfect Guttman pattern; with error, S-shaped trace lines. This is the model behind most ability tests and most Likert scales.",
              "人と項目を比べる（順序）：能力 θ が項目の困難度 δ を上回れば通過する。Revelle のたとえは走り高跳びである：古典的テスト理論は越えたバーの数を数え、IRT はバーの高さが異なることを知っている。誤差がなければ完全なガットマン・パターン、誤差があれば S 字型のトレースラインになる。ほとんどの能力テストとリッカート尺度の背後にあるモデルである。"),
      att = P("People are compared with items by closeness: you endorse a statement that sits near you. Extreme items behave like ability items (or reverse-keyed ones), but a middle item is rejected by people on both sides. Chernyshenko et al. (2007) argue this ideal-point model often fits personality items better.",
              "人と項目を近さで比べる：自分の近くにある文を肯定する。両端の項目は能力型の項目（あるいは逆転項目）のように振る舞うが、中間の項目は両側の人に否定される。Chernyshenko ら（2007）は、この理想点モデルの方が性格項目によく当てはまることが多いと論じている。"),
      unfold = P("Each person reports only an order of preference (the I-scale), yet comparing many people's orders reveals distances on the shared J scale. Slide the ideal point: the I-scale changes only when you cross a midpoint (e.g., 2|3). With shrinking steps, some I-scales become possible that equal steps never produce, which is how unfolding recovers metric information from ranks.",
                 "各人は選好の順序（I 尺度）しか報告しないが、多くの人の順序を比べると共有された J 尺度上の距離がわかる。理想点を動かそう：I 尺度が変わるのは中点（例：2|3）を越えたときだけである。間隔が狭まる場合、等間隔では生じない I 尺度が現れる。こうしてアンフォールディングは順位から計量的な情報を取り出す。"))
  })

  # ---- scale types ----
  output$td_st_plot <- renderPlotly({
    switch(input$td_st %||% "mohs",
      mohs = plot_ly(td_mohs, x = ~rank, y = ~scratch, text = ~mineral, type = "scatter", mode = "markers+lines+text", textposition = "top left",
                     marker = list(size = 9, color = "#12877a"), line = list(color = "#9aa3ad")) |>
        layout(yaxis = list(type = "log", title = tt("scratch hardness (log)", "引っかき硬度（対数）")), xaxis = list(title = tt("Mohs rank", "モース硬度"), dtick = 1)) |> pl_clean(),
      beau = plot_ly(td_beau, x = ~force) |>
        add_lines(y = ~knots / max(knots), name = tt("wind speed (knots)", "風速（ノット）"), line = list(color = "#12877a", width = 3)) |>
        add_lines(y = ~knots^2 / max(knots^2), name = tt("force on a sail (∝ speed²)", "帆にかかる力（∝ 風速²）"), line = list(color = "#c2412d", width = 3)) |>
        layout(xaxis = list(title = tt("Beaufort force", "ビューフォート風力"), dtick = 1), yaxis = list(title = tt("share of the hurricane value", "ハリケーン時に対する割合")), legend = list(orientation = "h", y = -.2)) |> pl_clean(),
      temp = { cc <- seq(-20, 45, by = 1)
               plot_ly(x = cc, y = cc * 9 / 5 + 32, type = "scatter", mode = "lines", line = list(color = "#12877a", width = 3), name = "°F") |>
                 add_markers(x = c(10, 20, 37), y = c(50, 68, 98.6), text = c("10 °C = 50 °F", "20 °C = 68 °F", "37 °C = 98.6 °F"), mode = "markers+text", textposition = "top left",
                             marker = list(size = 10, color = "#c2412d"), name = "") |>
                 layout(showlegend = FALSE, xaxis = list(title = "°C"), yaxis = list(title = "°F")) |> pl_clean() },
      thur = { s <- colMeans(qnorm(td_veg)); s <- s - min(s)
               plot_ly(x = names(s), y = s, type = "bar", name = tt("Turnip = 0", "カブ = 0"), marker = list(color = "#12877a")) |>
                 add_bars(y = s + 1, name = tt("same values + 1", "同じ値 + 1"), marker = list(color = "#9aa3ad")) |>
                 layout(barmode = "group", xaxis = list(type = "category", categoryorder = "array", categoryarray = names(s), title = ""), yaxis = list(title = tt("scale value", "尺度値")),
                        legend = list(orientation = "h", y = -.2)) |> pl_clean() },
      logit = { p <- seq(.02, .98, by = .01)
                plot_ly(x = p, y = log(p / (1 - p)), type = "scatter", mode = "lines", line = list(color = "#12877a", width = 3)) |>
                  layout(xaxis = list(title = tt("proportion of games won", "勝率")), yaxis = list(title = "logit = log(p / (1 − p))")) |> pl_clean() })
  })
  output$td_st_text <- renderUI({
    switch(input$td_st %||% "mohs",
      mohs = P("Ordinal. A scratches B, so A is harder; that is all a Mohs rank says. Measured with a sclerometer, one Mohs step ranges from a few percent to a factor of almost 90 (corundum to diamond). Calcite even measures slightly harder than fluorite. Allowed: any order-preserving transformation; medians and ranks, not means.",
               "順序尺度。A が B を引っかけば A の方が硬い。モース硬度が言えるのはそれだけである。スクレロメーターで測ると、モース硬度の 1 段階は数パーセントから約 90 倍（コランダムからダイヤモンド）までさまざまである。方解石は蛍石よりわずかに硬く測定されることさえある。許される変換：順序を保つ任意の変換。中央値や順位はよいが、平均は不可。"),
      beau = P("Roughly interval in wind speed, built from what sailors could see. But what matters to a sailor, the force on the sails, grows with the square of the speed: equal Beaufort steps are not equal steps in danger. The same item can be interval for one purpose and not for another.",
               "風速についてはおおよそ間隔尺度で、船乗りが目で見てわかることから作られた。しかし船乗りにとって重要な帆にかかる力は風速の 2 乗で増える：ビューフォートの等しい 1 段階は、危険の等しい 1 段階ではない。同じ指標が、ある目的には間隔尺度でも、別の目的にはそうでないことがある。"),
      temp = P("Interval. 37 °C and 98.6 °F are the same body temperature. Differences survive the change of units, but ratios do not: 20 °C looks twice 10 °C, yet 68 °F is not twice 50 °F. A true zero (kelvin) is needed for ratios.",
               "間隔尺度。37 °C と 98.6 °F は同じ体温である。差は単位を変えても保たれるが、比は保たれない：20 °C は 10 °C の 2 倍に見えるが、68 °F は 50 °F の 2 倍ではない。比には真のゼロ（ケルビン）が必要である。"),
      thur = P("Interval. Revelle subtracts the Turnip value because the zero point is arbitrary: adding 1 to every vegetable changes nothing about the differences or the predicted choices. So do not say that Corn is liked 'infinitely more' than Turnip.",
               "間隔尺度。ゼロ点は任意なので、Revelle はカブの値を引いている。すべての野菜に 1 を足しても、差も予測される選択も何も変わらない。だから「トウモロコシはカブより無限に好まれる」と言ってはいけない。"),
      logit = P("A proportion is bounded at 0 and 1, so equal steps near the ends mean more than equal steps in the middle. The logit stretches the ends into an unbounded scale on which differences can be added, the step from raw scores to IRT and to the Rasch model.",
               "割合は 0 と 1 で頭打ちになるため、両端近くの等しい 1 歩は、中央の等しい 1 歩より大きな意味をもつ。ロジットは両端を引き伸ばし、差を足し合わせられる上限のない尺度にする。これが素点から IRT やラッシュ・モデルへの一歩である。"))
  })
}
