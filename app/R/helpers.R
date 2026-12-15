# Shared helpers ------------------------------------------------------------

logistic <- function(x) 1 / (1 + exp(-x))

pal <- list(blue = "#12877a", red = "#d9542c", green = "#1f8a52", gold = "#e3a127",
            grey = "#8b93a5", purple = "#6d4fa0", teal = "#3f6e9a", ink = "#1d2230")

alpha_from_R <- function(R) {
  k <- ncol(R); if (k < 2) return(NA_real_)
  (k / (k - 1)) * (1 - k / sum(R))
}

omega_total <- function(L) {           # L = loadings vector from 1-factor model
  s <- sum(L); s^2 / (s^2 + sum(1 - L^2))
}

fisher_ci <- function(r, n, level = .95) {
  z <- atanh(r); se <- 1 / sqrt(n - 3); q <- qnorm(1 - (1 - level) / 2)
  tanh(c(z - q * se, z + q * se))
}

# Unit-sphere wireframe for factor space
sphere_wire <- function(n = 12, m = 60) {
  out <- list()
  th <- seq(0, 2 * pi, length.out = m)
  for (lat in seq(-pi / 2, pi / 2, length.out = n)[-c(1, n)]) {
    out[[length(out) + 1]] <- data.frame(x = cos(lat) * cos(th), y = cos(lat) * sin(th), z = rep(sin(lat), m))
    out[[length(out) + 1]] <- data.frame(x = NA, y = NA, z = NA)
  }
  ph <- seq(-pi / 2, pi / 2, length.out = m)
  for (lon in seq(0, pi, length.out = n / 2 + 1)[-(n / 2 + 1)]) {
    out[[length(out) + 1]] <- data.frame(x = cos(ph) * cos(lon), y = cos(ph) * sin(lon), z = sin(ph))
    out[[length(out) + 1]] <- data.frame(x = cos(ph) * cos(lon + pi), y = cos(ph) * sin(lon + pi), z = sin(ph))
    out[[length(out) + 1]] <- data.frame(x = NA, y = NA, z = NA)
  }
  do.call(rbind, out)
}

# Evenly spread points on a sphere (for network layouts)
fib_sphere <- function(n) {
  i <- seq_len(n) - 0.5
  phi <- acos(1 - 2 * i / n); th <- pi * (1 + sqrt(5)) * i
  cbind(x = cos(th) * sin(phi), y = sin(th) * sin(phi), z = cos(phi))
}

scene3d <- function(xt, yt, zt, ...) {
  base <- list(xaxis = list(title = xt), yaxis = list(title = yt), zaxis = list(title = zt),
               camera = list(eye = list(x = 1.6, y = 1.6, z = 0.9)))
  modifyList(base, list(...))
}

pl_clean <- function(p) {
  p <- plotly::layout(p, font = list(family = "IBM Plex Sans, Noto Sans JP, sans-serif", color = "#1d2230"),
                      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
                      hoverlabel = list(font = list(family = "IBM Plex Sans, Noto Sans JP, sans-serif")))
  plotly::config(p, displaylogo = FALSE, modeBarButtonsToRemove = c("sendDataToCloud", "lasso2d"))
}

# Start-page cards (Seeing Research Design style); clicking one opens its tab
home_cards <- function() {
  cards <- list(
    c("t1", "01", "Japan indicators", "日本の指標", "Nine national indices through a measurement lens, plus a click-through Course of Study timeline.", "九つの全国的な指標を測定のレンズで読む。学習指導要領のクリック式年表も。"),
    c("t2", "02", "Edu vs Psych", "教育測定と心理測定", "Keep items for ranking or for learning, and watch α and d trade off.", "順位づけ用か学習検出用か。α と d のトレードオフを見る。"),
    c("t3", "03", "Data Box", "データボックス", "Coombs' theory of data, Cattell's persons × variables × occasions cube, its six techniques, and the road from a slice to Σ = ΛΦΛ′ + Θ.", "Coombs のデータ理論、人 × 変数 × 機会のキューブ、六つの技法、そして面から Σ = ΛΦΛ′ + Θ への道筋。"),
    c("t3b", "03b", "Matrix lab", "行列ラボ", "Matrices as machines that move arrows: eigenvectors, eigenvalues, multiplication cell by cell, and R rebuilt layer by layer.", "矢印を動かす機械としての行列：固有ベクトル、固有値、セルごとの掛け算、層ごとに組み立て直す R。"),
    c("t4", "04", "Factor space", "因子空間", "Items as vectors on a sphere; rotation, parallel analysis, α and ω.", "球面上のベクトルとしての項目。回転、平行分析、α と ω。"),
    c("t5", "05", "IRT", "項目反応理論", "Two-skill item surfaces, test information, and DIF across EN/JP versions.", "2 技能の項目反応曲面、テスト情報量、英日版間の DIF。"),
    c("t6", "06", "Construct span", "構成概念の幅", "Bandwidth vs. fidelity: why the highest α is not the best test.", "帯域幅と忠実度：最も高い α が最良のテストとは限らない理由。"),
    c("t7", "07", "Nomological net", "法則定立ネットワーク", "A construct's meaning as a 3D web; MTMM and MDS maps.", "構成概念の意味を 3D の網として見る。MTMM と MDS。"),
    c("t8", "08", "Seaworthy?", "耐航性チェック", "Tick the threats to validity and see the holes in the hull.", "妥当性への脅威にチェックを入れ、船体の穴を見る。"),
    c("t9", "09", "Validation", "妥当化", "Build a validity argument from Boateng's nine steps.", "Boateng の 9 ステップから妥当性の論証を組み立てる。"),
    c("t10", "10", "Psycholinguistics", "心理言語学", "Book chapters as constructs; a critical-period surface.", "教科書の各章を構成概念として読む。臨界期の曲面。"),
    c("t11", "11", "Desiderata", "査読チェック", "Reviewer's checklists, cross-references, and a write-up builder.", "査読者のチェックリスト、相互参照、執筆ビルダー。"),
    c("t12", "12", "Multilevel", "多層モデル", "Pooling, shrinkage, ICC, centering, a 3D cross-level view and the Meteyard & Davies checklist.", "プーリング、縮小、ICC、中心化、3D クロスレベル図と Meteyard & Davies のチェックリスト。"),
    c("t13", "13", "Causal reasoning", "因果推論", "DAG lab, Bradford Hill, CLPM vs within-person, Granger causality and Monty Hall.", "DAG 実験室、ブラッドフォード・ヒル、CLPM と個人内、グレンジャー因果、モンティ・ホール。"),
    c("t14", "14", "Concepts", "概念", "A bilingual glossary from Lakatos to MIDJA, variable types, levels of analysis and flourishing.", "ラカトシュから MIDJA までの日英用語集、変数の種類、分析のレベル、フラーリッシング。"))
  lapply(cards, function(x) div(class = "home-card", onclick = sprintf("PP.go('%s')", x[1]),
    span(class = "card-num", x[2]), h4(L(x[3], x[4])), P(x[5], x[6])))
}

lens_card <- function(ind) {
  j <- ind$ja
  tagList(
    h5(L(ind$title, j$title)),
    p(tags$small(class = "text-muted", "Source / 出典: ", ind$source)),
    tags$dl(
      tags$dt(L("Construct it is read as", "読み取られている構成概念")), tags$dd(L(ind$construct, j$construct)),
      tags$dt(L("Unit / denominator", "単位・分母")), tags$dd(L(ind$unit, j$unit)),
      tags$dt(L("Measurement frame", "測定の枠組み")), tags$dd(L(ind$frame, j$frame)),
      tags$dt(L("Validity threats (CIV = construct-irrelevant variance; CU = construct underrepresentation)",
                "妥当性への脅威（CIV＝構成概念と無関係な分散、CU＝構成概念の過少代表）")),
      tags$dd(tags$ul(Map(LI, ind$threats, j$threats))),
      tags$dt(L("Where measurement could improve", "測定を改善できる点")), tags$dd(L(ind$improve, j$improve))
    )
  )
}

code_box <- function(...) tags$pre(class = "code-box", paste(c(...), collapse = "\n"))

or_ph <- function(x, ph) if (is.null(x) || !nzchar(trimws(x))) ph else x

# Diverging scale in the Seeing Research Design palette (negative = accent orange, positive = teal)
div_scale <- list(c(0, "#c2412d"), c(.25, "#e9a487"), c(.5, "#f3eee5"), c(.75, "#7cc3b9"), c(1, "#12877a"))
