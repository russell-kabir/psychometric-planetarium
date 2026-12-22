# =============================================================================
#  Tab 12 — Multilevel models (MLM / HLM)  多層モデル
#  Fitted with nlme (a recommended R package that runs in webR); lme4 syntax is
#  shown alongside for students' own analyses.
#  Sources: Meteyard & Davies (2020, Table 7); McCoach (2010) in Hancock & Mueller,
#  Ch. 10; Larson-Hall (2010) §12.5; Hox, Moerbeek & van de Schoot (2018);
#  Freeman, "A Visual Introduction to Hierarchical Models" (mfviz.com);
#  GDSL, Spatial Modelling for Data Scientists, Ch. 7.
# =============================================================================

mlm_scen <- list(
  efl = list(en = "Japanese EFL: speaking test in intact classes", ja = "日本の EFL：クラス単位のスピーキングテスト",
    g = c("class", "クラス"), y = c("Speaking test score", "スピーキングテスト得点"),
    x = c("FLCA (classroom anxiety, 1–5)", "外国語教室不安 FLCA（1〜5）"),
    w = c("Teacher English use (% of class time)", "教員の英語使用率（授業時間の %）"), s = c("school", "学校"),
    mx = 3, sdxb = .3, sdxw = .7, xlim = c(1, 5), b0 = 60, b1 = -5, tau1 = 4, rho = -.3, sigma = 10,
    wgen = function(J) round(runif(J, 10, 90)), wc = 50, gw = .15, gxw = -.04, icc = .2, J = 40, n = 25, growth = FALSE),
  hox = list(en = "Hox-style popularity data (pupils in classes)", ja = "Hox 型の人気度データ（クラス内の生徒）",
    g = c("class", "クラス"), y = c("Popularity (0–10)", "人気度（0〜10）"), x = c("Extraversion (1–10)", "外向性（1〜10）"),
    w = c("Teacher experience (years)", "教員の経験年数"), s = c("school", "学校"),
    mx = 5, sdxb = .5, sdxw = 1.3, xlim = c(1, 10), b0 = 5.1, b1 = .45, tau1 = .15, rho = -.5, sigma = .75,
    wgen = function(J) sample(2:25, J, TRUE), wc = 14, gw = .09, gxw = -.025, icc = .35, J = 50, n = 20, growth = FALSE),
  growth = list(en = "Repeated measures: weekly SEIC over an 8-week course", ja = "反復測定：8 週間の授業における毎週の SEIC",
    g = c("learner", "学習者"), y = c("SEIC (intercultural communication self-efficacy, 1–7)", "SEIC（異文化コミュニケーション自己効力感、1〜7）"),
    x = c("Week (0 = first class)", "週（0 = 初回）"), w = c("Simulation-based course (0/1)", "シミュレーション型の授業（0/1）"), s = c("section", "クラス"),
    b0 = 4, b1 = .08, tau1 = .06, rho = .1, sigma = .45, wgen = function(J) rep(0:1, length.out = J), wc = .5, gw = 0, gxw = .08,
    icc = .5, J = 40, n = 8, growth = TRUE))

mlm_sim <- function(sc = "efl", J = 40, n = 25, unbal = FALSE, icc = .2, smult = 1, cross = 1, kb = 1, miss = 0, seed = 1) {
  p <- mlm_scen[[sc]]; set.seed(seed)
  nj <- if (p$growth) rep(8L, J) else if (unbal) pmax(3L, as.integer(round(rgamma(J, shape = 1.6, rate = 1.6 / n)))) else rep(as.integer(n), J)
  w <- p$wgen(J)
  tau0 <- sqrt(icc / (1 - icc)) * p$sigma; tau1 <- p$tau1 * smult
  if (tau1 > 0) {
    S <- matrix(c(tau0^2, p$rho * tau0 * tau1, p$rho * tau0 * tau1, tau1^2), 2)
    u <- MASS::mvrnorm(J, c(0, 0), S)
  } else u <- cbind(rnorm(J, 0, tau0), 0)
  ns <- max(2, round(J / 5)); sch <- sample(rep(seq_len(ns), length.out = J))
  if (!p$growth) {  # split the between-class variance: 40% school, 60% class
    v <- rnorm(ns, 0, sqrt(.4) * tau0)[sch]; u[, 1] <- u[, 1] * sqrt(.6)
  } else v <- rep(0, J)
  b0j <- p$b0 + p$gw * (w - p$wc) + u[, 1] + v
  b1j <- p$b1 + cross * p$gxw * (w - p$wc) + u[, 2]
  g <- rep(seq_len(J), nj); N <- length(g)
  if (p$growth) {
    x <- unlist(lapply(nj, function(k) seq_len(k) - 1))
    y <- b0j[g] + b1j[g] * x + rnorm(N, 0, p$sigma)
  } else {
    xb <- p$mx + rnorm(J, 0, p$sdxb)
    x <- pmin(p$xlim[2], pmax(p$xlim[1], xb[g] + rnorm(N, 0, p$sdxw)))
    y <- b0j[g] + b1j[g] * (x - xb[g]) + p$b1 * kb * (xb[g] - p$mx) + rnorm(N, 0, p$sigma)
  }
  pre <- if (p$growth) "L" else "C"
  d <- data.frame(g = factor(sprintf("%s%02d", pre, g)), s = factor(sprintf("S%02d", sch[g])), x = round(x, 2), y = round(y, 2), w = w[g])
  if (miss > 0) { keep <- runif(N) > miss; keep[!duplicated(d$g)] <- TRUE; d <- d[keep, ] }
  if (p$growth) d$s <- NA
  d$g <- droplevels(d$g); rownames(d) <- NULL
  d
}

# Derived columns: x0 = predictor used in the stepper; x1 = level-1 predictor in the ladder
mlm_prep <- function(d, growth = FALSE) {
  d <- d[stats::complete.cases(d[, c("y", "x", "g")]), ]
  d$g <- droplevels(factor(d$g))
  d$xm <- ave(d$x, d$g)
  d$xc <- d$x - d$xm
  d$xmc <- d$xm - mean(d$x)
  d$xg <- d$x - mean(d$x)
  d$wc <- if (all(is.na(d$w))) 0 else d$w - mean(d$w, na.rm = TRUE)
  d$x0 <- if (growth) d$x else d$xg
  d$x1 <- if (growth) d$x else d$xc
  attr(d, "shift") <- if (growth) 0 else mean(d$x)
  attr(d, "growth") <- growth
  d
}

lme_try <- function(fixed, random, d, method = "REML") {
  msg <- NULL
  f <- withCallingHandlers(
    tryCatch(eval(bquote(nlme::lme(fixed = .(fixed), random = .(random), data = d, method = .(method),
                       control = nlme::lmeControl(maxIter = 200, msMaxIter = 200, niterEM = 50, opt = "optim", returnObject = TRUE)))),
             error = function(e) { msg <<- conditionMessage(e); NULL }),
    warning = function(m) { msg <<- conditionMessage(m); invokeRestart("muffleWarning") })
  if (!is.null(f)) attr(f, "msg") <- msg
  f
}

mlm_vc <- function(f) {
  s2 <- f$sigma^2
  re <- as.matrix(f$modelStruct$reStruct)
  out <- list(sigma2 = s2)
  for (nm in names(re)) out[[nm]] <- re[[nm]] * s2
  out
}

mlm_r2 <- function(f, d) {
  v <- mlm_vc(f); vf <- stats::var(stats::fitted(f, level = 0))
  vr <- 0
  for (nm in setdiff(names(v), "sigma2")) {
    S <- v[[nm]]; Z <- cbind(1, d$x1)[, seq_len(ncol(S)), drop = FALSE]
    vr <- vr + mean(rowSums((Z %*% S) * Z))
  }
  tot <- vf + vr + v$sigma2
  c(m = vf / tot, c = (vf + vr) / tot)
}

# ---- model ladder definitions -------------------------------------------------
mlm_models <- function(growth, has_w, has_s) {
  f2 <- if (growth) { if (has_w) y ~ x1 + wc else y ~ x1 } else { if (has_w) y ~ x1 + xmc + wc else y ~ x1 + xmc }
  f4 <- if (has_w) update(f2, . ~ . + x1:wc) else f2
  m <- list(
    M0 = list(fixed = y ~ 1, random = ~ 1 | g, en = "Null (unconditional) model", ja = "ヌルモデル（無条件モデル）", rs = FALSE, cmp = NA, re_only = FALSE),
    M1 = list(fixed = y ~ x1, random = ~ 1 | g, en = "+ level-1 predictor", ja = "+ レベル 1 の予測変数", rs = FALSE, cmp = "M0", re_only = FALSE),
    M2 = list(fixed = f2, random = ~ 1 | g, en = "+ level-2 predictors", ja = "+ レベル 2 の予測変数", rs = FALSE, cmp = "M1", re_only = FALSE),
    M3 = list(fixed = f2, random = ~ x1 | g, en = "+ random slope", ja = "+ ランダム傾き", rs = TRUE, cmp = "M2", re_only = TRUE),
    M4 = list(fixed = f4, random = ~ x1 | g, en = "+ cross-level interaction", ja = "+ クロスレベル交互作用", rs = TRUE, cmp = "M3", re_only = FALSE))
  if (!has_w) m$M4 <- NULL
  if (has_s) {
    last <- m[[length(m)]]
    m$M5 <- list(fixed = last$fixed, random = list(s = ~ 1, g = ~ x1), en = "+ school level (three-level)", ja = "+ 学校レベル（3 層）",
                 rs = TRUE, cmp = names(m)[length(m)], re_only = TRUE)
  }
  m
}

mlm_lme4 <- function(key, growth, has_w, gname = "class", sname = "school") {
  x1 <- if (growth) "week" else "x_cwc"; l2 <- c(if (!growth) "x_classmean", if (has_w) "w")
  fx <- switch(key, M0 = "1", M1 = x1, M2 = paste(c(x1, l2), collapse = " + "), M3 = paste(c(x1, l2), collapse = " + "),
               M4 = paste(c(x1, l2, if (has_w) paste0(x1, ":w")), collapse = " + "), M5 = paste(c(x1, l2, if (has_w) paste0(x1, ":w")), collapse = " + "))
  re <- switch(key, M0 = , M1 = , M2 = sprintf("(1 | %s)", gname), M3 = , M4 = sprintf("(1 + %s | %s)", x1, gname),
               M5 = sprintf("(1 | %s) + (1 + %s | %s:%s)", sname, x1, sname, gname))
  sprintf("lmer(y ~ %s + %s, data = d, REML = FALSE)", fx, re)
}

mlm_eq <- function(key, growth, has_w) {
  X <- if (growth) "TIME<sub>tj</sub>" else "(X<sub>ij</sub> − X̄<sub>j</sub>)"
  i <- if (growth) "tj" else "ij"
  l1 <- if (key == "M0") sprintf("Y<sub>%s</sub> = β<sub>0j</sub> + r<sub>%s</sub>", i, i) else sprintf("Y<sub>%s</sub> = β<sub>0j</sub> + β<sub>1j</sub>%s + r<sub>%s</sub>", i, X, i)
  W <- if (has_w) " + γ<sub>0w</sub>W<sub>j</sub>" else ""
  XB <- if (!growth) " + γ<sub>02</sub>X̄<sub>j</sub>" else ""
  b0 <- switch(key, M0 = , M1 = "β<sub>0j</sub> = γ<sub>00</sub> + u<sub>0j</sub>",
               sprintf("β<sub>0j</sub> = γ<sub>00</sub>%s%s + u<sub>0j</sub>", XB, W))
  if (key == "M5") b0 <- sprintf("β<sub>0jk</sub> = γ<sub>000</sub>%s%s + v<sub>00k</sub> + u<sub>0jk</sub>", XB, W)
  b1 <- switch(key, M0 = NULL, M1 = , M2 = "β<sub>1j</sub> = γ<sub>10</sub>", M3 = "β<sub>1j</sub> = γ<sub>10</sub> + u<sub>1j</sub>",
               if (has_w) "β<sub>1j</sub> = γ<sub>10</sub> + γ<sub>1w</sub>W<sub>j</sub> + u<sub>1j</sub>" else "β<sub>1j</sub> = γ<sub>10</sub> + u<sub>1j</sub>")
  var <- switch(key, M0 = , M1 = , M2 = "u<sub>0j</sub> ~ N(0, τ<sub>00</sub>),  r ~ N(0, σ²)",
                M5 = "v<sub>00k</sub> ~ N(0, τ<sub>school</sub>);  (u<sub>0</sub>, u<sub>1</sub>) ~ N(0, T);  r ~ N(0, σ²)",
                "(u<sub>0j</sub>, u<sub>1j</sub>) ~ N(0, T),  T = [τ<sub>00</sub> τ<sub>01</sub>; τ<sub>01</sub> τ<sub>11</sub>],  r ~ N(0, σ²)")
  div(class = "eq", HTML(paste(c(paste0("<span class='eq-lv'>L1</span> ", l1), paste0("<span class='eq-lv'>L2</span> ", c(b0, b1)),
                                 paste0("<span class='eq-lv'>&nbsp;</span> ", var)), collapse = "<br>")))
}

mlm_term <- function(t, lab) {
  switch(t, "(Intercept)" = c("γ00 intercept", "γ00 切片"), x1 = c(paste0("γ10 ", lab$x[1], " (within)"), paste0("γ10 ", lab$x[2], "（集団内）")),
         xmc = c(paste0("γ02 ", lab$g[1], " mean of X (between)"), paste0("γ02 ", lab$g[2], "平均の X（集団間）")),
         wc = c(paste0("γ0w ", lab$w[1]), paste0("γ0w ", lab$w[2])),
         "x1:wc" = c("γ1w cross-level X × W", "γ1w クロスレベル X × W"), c(t, t))
}

# ---- Meteyard & Davies (2020) Table 7, paraphrased -----------------------------
md_items <- data.frame(
  no = 1:16,
  grp = c("prep", "prep", "model", "model", "model", "model", "model", "model", "cmp", "cmp", "cmp", "conv", "res", "res", "dc", "dc"),
  en = c("Name the software and its version.",
         "Report any a priori power analysis, with the fixed-effect sizes and random-effect variances it assumed.",
         "Report data cleaning, removed data or outliers, and transformations such as centering or standardizing.",
         "Report whether the model's assumptions were checked and met.",
         "Report any transformation used to meet assumptions (e.g., log-transformed response times).",
         "Specify the random effects: the sampling units (learners, items, classes), the data structure, and whether intercepts only or intercepts and slopes.",
         "Derive fixed effects and covariates from explicitly stated research questions or hypotheses.",
         "Give the total number of observations and the number of units for every random effect (e.g., learners, classes, items).",
         "State how models were built and selected (e.g., simple to complex; random effects or fixed effects first).",
         "Name the comparison method (LRT, AIC or BIC) and justify it.",
         "Report every model compared, with equations and comparison results (supplement or script if needed).",
         "Report how non-convergence was handled: every formula tried, how and why it was simplified, and the final model.",
         "Give equations that define each reported model.",
         "Tabulate the final model: fixed effects (estimates, SE or CI, test statistics, p if used); random effects (SD or variance, correlations); a fit measure such as R².",
         "Share the analysis script.",
         "Share the data wherever possible."),
  ja = c("ソフトウェアとそのバージョンを明記する。",
         "事前の検定力分析を行ったなら、想定した固定効果の大きさとランダム効果の分散とともに報告する。",
         "データのクリーニング、除外したデータや外れ値、中心化・標準化などの変換を報告する。",
         "モデルの仮定を確認したか、満たされたかを報告する。",
         "仮定を満たすために用いた変換（例：反応時間の対数変換）を報告する。",
         "ランダム効果を明示する：抽出単位（学習者、項目、クラス）、データ構造、切片のみか切片と傾きか。",
         "固定効果と共変量を、明示した研究課題や仮説から導く。",
         "総観測数と、各ランダム効果の単位数（学習者、クラス、項目など）を示す。",
         "モデルの構築と選択の方法を述べる（例：単純から複雑へ、ランダム効果と固定効果のどちらを先にするか）。",
         "比較方法（LRT、AIC、BIC）を示し、その選択を正当化する。",
         "比較したすべてのモデルを、式と比較結果とともに報告する（必要なら補足資料やスクリプトで）。",
         "収束しなかった場合の対処を報告する：試したすべての式、どのように・なぜ簡略化したか、最終モデル。",
         "報告する各モデルを定義する式を示す。",
         "最終モデルを表にする：固定効果（推定値、SE または CI、検定統計量、用いたなら p 値）、ランダム効果（SD または分散、相関）、R² などの適合度。",
         "分析スクリプトを共有する。",
         "可能な限りデータを共有する。"),
  where = c("auto", "icc", "center", "ladder", "ladder", "stepper", "ladder", "auto", "ladder", "ladder", "ladder", "ladder", "ladder", "ladder", "dl", "dl"),
  mc = c("9", "4", "6, 7", "10", "10", "2", "1", "4", "14", "16", "14, 15", "2", "3", "15–18", "", ""),
  stringsAsFactors = FALSE)
md_groups <- list(prep = c("Preparation for modelling", "モデリングの準備"), model = c("The model", "モデル"),
                  cmp = c("Model comparison", "モデル比較"), conv = c("Convergence", "収束"), res = c("Results", "結果"), dc = c("Data and code", "データとコード"))
md_where <- list(auto = c("filled in automatically below", "下で自動入力"), icc = c("ICC & design effect tab", "ICC と設計効果タブ"),
                 center = c("Centering tab", "中心化タブ"), ladder = c("Model ladder tab", "モデルのはしごタブ"),
                 stepper = c("Pooling stepper", "プーリングの段階図"), dl = c("download buttons below", "下のダウンロードボタン"))
mc_extra <- data.frame(no = c(13, 12, 7, 8, 11, 19),
  en = c("Report and interpret the ICC of the unconditional model.", "Give descriptive statistics (M, SD, correlations) at each level.",
         "Report missing data at every level; higher-level units with missing data drop out by default.", "Longitudinal: describe and justify the shape of the growth trajectory.",
         "Describe the assumed error covariance structure and test plausible alternatives (especially for longitudinal data).",
         "Keep causal language in line with the design: the model fixes the clustering problem, not the inference problem."),
  ja = c("無条件モデルの ICC を報告し解釈する。", "各レベルの記述統計（平均、SD、相関）を示す。",
         "各レベルの欠測を報告する。上位レベルの単位は欠測があると既定で分析から外れる。", "縦断研究：成長軌跡の形を記述し正当化する。",
         "仮定した誤差共分散構造を記述し、妥当な代替構造を検討する（とくに縦断データ）。",
         "因果的な表現は研究デザインに合わせる。モデルが解決するのはクラスタリングの問題であって、推論の問題ではない。"),
  stringsAsFactors = FALSE)

# =============================================================================
mlm_ui <- function() {
  nav_panel(L("12 Multilevel", "12 多層モデル"), value = "t12",
    layout_sidebar(
      sidebar = sidebar(width = 320,
        rb("mlm_src", L("Data", "データ"), c("sim", "upload"), c("Simulate", "Upload a CSV"), c("シミュレーション", "CSV を読み込む")),
        conditionalPanel("input.mlm_src == 'sim'",
          sel("mlm_sc", L("Scenario", "シナリオ"), setNames(names(mlm_scen), Lc(vapply(mlm_scen, `[[`, "", "en"), vapply(mlm_scen, `[[`, "", "ja")))),
          sliderInput("mlm_J", L("Number of groups (classes / learners)", "集団の数（クラス・学習者）"), 8, 100, 40, step = 1),
          conditionalPanel("input.mlm_sc != 'growth'",
            sliderInput("mlm_n", L("Average group size", "集団の平均サイズ"), 3, 40, 25, step = 1),
            checkboxInput("mlm_unbal", L("Unequal class sizes (some very small)", "クラスの人数を不均等にする（ごく少人数のクラスも）"), FALSE)),
          sliderInput("mlm_icc", L("Intercept ICC (true)", "切片の ICC（真値）"), .02, .7, .2, step = .01),
          sliderInput("mlm_smult", L("Slope variability across groups", "集団間の傾きのばらつき"), 0, 2.5, 1, step = .1),
          sliderInput("mlm_cross", L("Cross-level moderation by W", "W によるクロスレベルの調整"), 0, 3, 1, step = .1),
          conditionalPanel("input.mlm_sc != 'growth'",
            sliderInput("mlm_kb", L("Between-group slope ÷ within-group slope", "集団間の傾き ÷ 集団内の傾き"), -2, 3, 1, step = .25)),
          sliderInput("mlm_miss", L("Missing observations (MCAR, %)", "欠測（MCAR、%）"), 0, 40, 0, step = 5),
          actionButton("mlm_new", L("New sample", "新しい標本"), class = "btn-sm")),
        conditionalPanel("input.mlm_src == 'upload'",
          fileInput("mlm_file", L("CSV (long format: one row per observation)", "CSV（ロング形式：1 行 1 観測）"), accept = ".csv"),
          sel("mlm_cy", L("Outcome Y", "結果変数 Y"), character(0)),
          sel("mlm_cx", L("Level-1 predictor X", "レベル 1 の予測変数 X"), character(0)),
          sel("mlm_cg", L("Group (level 2)", "集団（レベル 2）"), character(0)),
          sel("mlm_cw", L("Level-2 predictor W (optional)", "レベル 2 の予測変数 W（任意）"), character(0)),
          sel("mlm_cs", L("Level-3 group (optional)", "レベル 3 の集団（任意）"), character(0)),
          checkboxInput("mlm_utime", L("X is time (repeated measures)", "X は時間（反復測定）"), FALSE)),
        uiOutput("mlm_dinfo"),
        P("Simulated data are generated fresh in your browser; the Hox-style scenario mirrors the structure of the popularity data in Hox, Moerbeek & van de Schoot (2018, Ch. 2), which are themselves simulated.",
          "シミュレーションデータはブラウザ上で毎回生成されます。Hox 型のシナリオは Hox, Moerbeek & van de Schoot (2018, 第 2 章) の人気度データ（それ自体もシミュレーション）の構造にならっています。", cls = "small-note")),
      navset_card_tab(id = "mlm_sub",
        nav_panel(L("Pooling stepper", "プーリングの段階図"), value = "step",
          P("In the spirit of Michael Freeman's visual introduction: step from one line for everyone, to one line per group, to the multilevel compromise.",
            "Michael Freeman の視覚的入門にならい、全員に 1 本の線、集団ごとに 1 本の線、そして多層モデルの折衷へと進む。", cls = "small-note"),
          uiOutput("mlm_pills"),
          layout_columns(col_widths = c(7, 5),
            card(plotlyOutput("mlm_step_plot", height = "470px")),
            card(uiOutput("mlm_step_text"))),
          card(card_header(L("Average slope under each approach", "各手法による平均の傾き")), tableOutput("mlm_step_tab"),
               P("Look at the standard errors: complete pooling treats every observation as independent, so its SE is the smallest, and the most over-confident.",
                 "標準誤差に注目しよう。完全プーリングはすべての観測を独立として扱うため SE が最も小さく、最も自信過剰である。", cls = "small-note"))),
        nav_panel(L("ICC & design effect", "ICC と設計効果"), value = "icc",
          layout_columns(col_widths = c(6, 6),
            card(card_header(L("Where the variance lives (null models)", "分散はどこにあるか（ヌルモデル）")), plotlyOutput("mlm_vpc", height = "230px"), uiOutput("mlm_icc_text")),
            card(card_header(L("Ignore the clustering and see what happens", "クラスタリングを無視するとどうなるか")), tableOutput("mlm_naive"),
                 P("The SE of the level-2 predictor shrinks most when clustering is ignored: the analysis acts as if there were N independent observations of W, when there are only J.",
                   "クラスタリングを無視すると、レベル 2 の予測変数の SE が最も小さくなる。W は J 個しか観測されていないのに、N 個の独立な観測があるかのように扱われるためである。", cls = "small-note"))),
          layout_columns(col_widths = c(5, 7),
            card(card_header(L("Design effect calculator", "設計効果の計算")),
              sliderInput("mlm_de_icc", L("ICC (ρ)", "ICC（ρ）"), 0, .6, .2, step = .01),
              sliderInput("mlm_de_m", L("Cluster size (m)", "クラスターサイズ（m）"), 2, 60, 25, step = 1),
              sliderInput("mlm_de_N", L("Total N", "総 N"), 50, 3000, 1000, step = 50),
              uiOutput("mlm_de_out")),
            card(plotlyOutput("mlm_de_plot", height = "340px"),
              P("Actual Type I error of a naive test of a cluster-level predictor (e.g., a teaching method assigned to whole classes), with equal clusters: α = 2[1 − Φ(1.96/√deff)], deff = 1 + (m − 1)ρ. For a level-1 predictor the inflation is smaller, roughly deff ≈ 1 + (m − 1)ρ_Y ρ_X.",
                "クラスターレベルの予測変数（例：クラス全体に割り当てた指導法）の素朴な検定の実際の第 1 種の誤り率（クラスターの大きさが等しい場合）：α = 2[1 − Φ(1.96/√deff)]、deff = 1 + (m − 1)ρ。レベル 1 の予測変数ではインフレは小さく、おおよそ deff ≈ 1 + (m − 1)ρ_Y ρ_X。", cls = "small-note"))),
          PB("Japanese EFL data are rarely independent: intact classes, the same teacher, the same textbook, and high schools sorted by hensachi. Before you run a t-test on 300 students from 10 classes, what is your effective N?",
             "日本の EFL のデータが独立であることはまれである：同じクラス、同じ教員、同じ教科書、そして偏差値で序列化された高校。10 クラス 300 人の生徒で t 検定をする前に、実効的な N はいくつか。")),
        nav_panel(L("Centering", "中心化"), value = "center",
          uiOutput("mlm_center_note"),
          layout_columns(col_widths = c(7, 5),
            card(plotlyOutput("mlm_center_plot", height = "440px")),
            card(card_header(L("Within, between and contextual effects", "集団内・集団間・文脈効果")), tableOutput("mlm_center_tab"), uiOutput("mlm_center_text"))),
          PB("Set the between/within slider to −1. A learner who is more anxious than their classmates speaks worse, yet more anxious classes score higher on average. Which effect answers your research question, and which one does an uncentered model report?",
             "集団間／集団内のスライダーを −1 にしよう。クラスメートより不安の高い学習者は話す力が低いが、不安の平均が高いクラスほど平均点は高い。あなたの研究課題に答えるのはどちらの効果か。中心化しないモデルが報告するのはどちらか。")),
        sp_ui(),
        nav_panel(L("3D cross-level view", "3D クロスレベル図"), value = "3d",
          layout_columns(col_widths = c(9, 3), fill = FALSE,
            card(plotlyOutput("mlm_3d", height = "640px", fill = FALSE)),
            card(cb("mlm_3d_show", L("Show", "表示"), c("pts", "lines", "surf"), c("observations", "group lines (BLUPs)", "fixed-effect surface"),
                    c("観測値", "集団ごとの線（BLUP）", "固定効果の曲面"), selected = c("pts", "lines", "surf")),
                 uiOutput("mlm_3d_text")))),
        nav_panel(L("Model ladder", "モデルのはしご"), value = "ladder",
          layout_columns(col_widths = c(3, 3, 6),
            rb("mlm_est", L("Estimation", "推定法"), c("ML", "REML"), c("ML (compare models)", "REML (report variances)"), c("ML（モデル比較）", "REML（分散の報告）"), inline = TRUE),
            uiOutput("mlm_pick_ui"),
            P("Fixed effects can only be compared by LRT under ML; REML deviances are comparable only when the fixed part is identical (Larson-Hall, 2010, §12.5.5).",
              "固定効果の比較を LRT で行えるのは ML の場合だけである。REML の逸脱度は、固定部分が同一のときにしか比較できない（Larson-Hall, 2010, §12.5.5）。", cls = "small-note")),
          card(card_header(L("All models compared", "比較したすべてのモデル")), div(class = "table-scroll", uiOutput("mlm_ladder_tab")),
               P("p for added variance components uses the 50:50 χ² mixture, because a variance cannot be negative (the null sits on the boundary). R²m/R²c follow Nakagawa & Schielzeth (2013), with Johnson's extension for random slopes.",
                 "追加した分散成分の p は 50:50 の χ² 混合分布を用いる。分散は負になれず、帰無仮説が境界上にあるためである。R²m/R²c は Nakagawa & Schielzeth (2013) に、ランダム傾きについては Johnson の拡張に従う。", cls = "small-note")),
          layout_columns(col_widths = c(6, 6),
            card(card_header(L("Selected model: equations and code", "選択したモデル：式とコード")), uiOutput("mlm_pick_eq")),
            card(card_header(L("Fixed effects (95% CI) and residual checks", "固定効果（95% CI）と残差の確認")),
                 plotlyOutput("mlm_coef", height = "220px"), plotlyOutput("mlm_qq", height = "230px"))),
          card(card_header(L("Beyond simple nesting: crossed learners × items", "単純な入れ子を超えて：学習者 × 項目の交差")),
            P("In psycholinguistic experiments every learner responds to every item, so learners and items are crossed, not nested. Treating items as fixed is Clark's (1973) 'language-as-fixed-effect fallacy'; crossed random effects fix it (Baayen, Davidson & Bates, 2008). This is the setting Meteyard & Davies (2020) surveyed.",
              "心理言語学の実験では、すべての学習者がすべての項目に反応するので、学習者と項目は入れ子ではなく交差している。項目を固定効果として扱うのは Clark (1973) の「固定効果としての言語の誤謬」であり、交差ランダム効果がこれを解決する（Baayen, Davidson & Bates, 2008）。Meteyard & Davies (2020) が調査したのはこの状況である。"),
            code_box("# lme4: crossed random effects (not nested)",
                     "m <- lmer(log(RT) ~ condition + (1 + condition | learner) + (1 + condition | item), data = d)",
                     "# nested (classes within schools) is written (1 | school/class)  =  (1 | school) + (1 | school:class)",
                     "# Barr et al. (2013): keep it maximal if the design allows; Matuschek et al. (2017): balance power and Type I error"))),
        nav_panel(L("Reporting checklist", "報告チェックリスト"), value = "check",
          layout_columns(col_widths = c(7, 5),
            card(card_header(L("Meteyard & Davies (2020), Table 7: best practice for reporting LMMs (paraphrased)", "Meteyard & Davies (2020) 表 7：LMM の報告のベストプラクティス（要約）")),
                 uiOutput("mlm_md_checks"),
                 div(class = "mini-label", L("Also from McCoach (2010), Reviewer's Guide Ch. 10", "McCoach (2010)、Reviewer's Guide 第 10 章からの追加")),
                 checkboxGroupInput("mlm_mc", NULL, width = "100%", choiceNames = unname(Map(function(n, e, j) span(span(class = "threat-code", paste0("#", n)), L(e, j)), mc_extra$no, mc_extra$en, mc_extra$ja)),
                                    choiceValues = paste0("mc", mc_extra$no))),
            card(fillable = FALSE, card_header(L("Coverage", "カバー率")), uiOutput("mlm_md_cov"), uiOutput("mlm_md_auto"),
                 review_box("mlm"))),
          card(card_header(L("Draft write-up from the current model ladder", "現在のモデルのはしごからの下書き")),
            uiOutput("mlm_report"),
            div(class = "cos-nav",
              downloadButton("mlm_dl_md", L("Report (Markdown)", "報告（Markdown）")),
              downloadButton("mlm_dl_r", L("Analysis script (R, lme4)", "分析スクリプト（R、lme4）")),
              downloadButton("mlm_dl_csv", L("Data (CSV)", "データ（CSV）"))))))
    ))
}

# =============================================================================
mlm_server <- function(input, output, session, tt, lg) {
  seed <- reactiveVal(1)
  observeEvent(input$mlm_new, seed(seed() + 1))
  observeEvent(input$mlm_sc, {
    p <- mlm_scen[[input$mlm_sc]]
    updateSliderInput(session, "mlm_J", value = p$J); updateSliderInput(session, "mlm_icc", value = p$icc)
    if (!p$growth) updateSliderInput(session, "mlm_n", value = p$n)
  }, ignoreInit = TRUE)

  up <- reactive({
    f <- input$mlm_file; if (is.null(f)) return(NULL)
    tryCatch(utils::read.csv(f$datapath, check.names = FALSE), error = function(e) NULL)
  })
  observeEvent(up(), {
    d <- up(); if (is.null(d)) return()
    nm <- names(d); num <- nm[vapply(d, is.numeric, TRUE)]
    gs <- function(p, pool) { h <- grep(p, pool, ignore.case = TRUE, value = TRUE); if (length(h)) h[1] else pool[1] }
    updateSelectInput(session, "mlm_cy", choices = num, selected = gs("score|y$|outcome|test", num))
    updateSelectInput(session, "mlm_cx", choices = num, selected = gs("anx|flca|x$|week|time", setdiff(num, gs("score|y$|outcome|test", num))))
    updateSelectInput(session, "mlm_cg", choices = nm, selected = gs("class|group|id|learner|student", nm))
    updateSelectInput(session, "mlm_cw", choices = c("(none)" = "", num), selected = "")
    updateSelectInput(session, "mlm_cs", choices = c("(none)" = "", nm), selected = "")
  })

  is_up <- reactive(identical(input$mlm_src, "upload") && !is.null(up()) && nzchar(input$mlm_cy %||% "") && nzchar(input$mlm_cg %||% ""))
  sc <- reactive(if (is_up()) NULL else (input$mlm_sc %||% "efl"))
  growth <- reactive(if (is_up()) isTRUE(input$mlm_utime) else isTRUE(mlm_scen[[sc()]]$growth))

  raw <- reactive({
    if (is_up()) {
      u <- up(); w <- input$mlm_cw %||% ""; s <- input$mlm_cs %||% ""
      data.frame(g = factor(u[[input$mlm_cg]]), s = if (nzchar(s)) factor(u[[s]]) else NA, x = u[[input$mlm_cx]], y = u[[input$mlm_cy]],
                 w = if (nzchar(w)) u[[w]] else NA)
    } else {
      p <- mlm_scen[[sc()]]
      mlm_sim(sc(), J = input$mlm_J %||% p$J, n = if (p$growth) 8 else (input$mlm_n %||% p$n), unbal = isTRUE(input$mlm_unbal),
              icc = input$mlm_icc %||% p$icc, smult = input$mlm_smult %||% 1, cross = input$mlm_cross %||% 1, kb = input$mlm_kb %||% 1,
              miss = (input$mlm_miss %||% 0) / 100, seed = seed())
    }
  })
  dat <- reactive(mlm_prep(raw(), growth()))
  has_w <- reactive(!all(is.na(dat()$w)) && stats::sd(dat()$w, na.rm = TRUE) > 0)
  has_s <- reactive(!all(is.na(dat()$s)) && nlevels(droplevels(factor(dat()$s))) > 1)
  lab <- reactive({
    if (is_up()) {
      nm <- function(v, d) if (nzchar(v %||% "")) c(v, v) else d
      list(y = nm(input$mlm_cy, c("Y", "Y")), x = nm(input$mlm_cx, c("X", "X")), w = nm(input$mlm_cw, c("W", "W")),
           g = nm(input$mlm_cg, c("group", "集団")), s = nm(input$mlm_cs, c("level 3", "レベル 3")))
    } else mlm_scen[[sc()]][c("y", "x", "w", "g", "s")]
  })
  T2 <- function(v) tt(v[1], v[2])
  cols <- reactive(grDevices::colorRampPalette(c("#12877a", "#3f6e9a", "#6d4fa0", "#d9542c", "#e3a127", "#1f8a52"))(nlevels(dat()$g)))

  observe({
    d <- dat(); m <- mean(table(d$g))
    v <- tryCatch(mlm_vc(lme_try(y ~ 1, ~ 1 | g, d)), error = function(e) NULL)
    if (!is.null(v)) updateSliderInput(session, "mlm_de_icc", value = round(v$g[1] / (v$g[1] + v$sigma2), 2))
    updateSliderInput(session, "mlm_de_m", value = round(m)); updateSliderInput(session, "mlm_de_N", value = min(3000, 50 * ceiling(nrow(d) / 50)))
  })

  output$mlm_dinfo <- renderUI({
    d <- dat(); nj <- table(d$g)
    div(class = "small-note",
      tags$b(sprintf("N = %d · J = %d", nrow(d), length(nj))), tags$br(),
      L(sprintf("group size %d–%d (mean %.1f)", min(nj), max(nj), mean(nj)), sprintf("集団サイズ %d〜%d（平均 %.1f）", min(nj), max(nj), mean(nj))))
  })

  # ---------------- Pooling stepper ----------------
  step <- reactiveVal(1)
  observeEvent(input$mlm_step_click, step(input$mlm_step_click))
  steps <- list(c("Complete pooling", "完全プーリング"), c("No pooling", "プーリングなし"), c("Random intercepts", "ランダム切片"),
                c("Random slopes", "ランダム傾き"), c("Intercepts + slopes", "切片 + 傾き"), c("Shrinkage", "縮小（シュリンケージ）"))
  output$mlm_pills <- renderUI({
    div(class = "step-pills", lapply(seq_along(steps), function(k)
      tags$button(class = paste("step-pill", if (k == step()) "active"), onclick = sprintf("Shiny.setInputValue('mlm_step_click', %d, {priority: 'event'})", k),
                  span(class = "pill-num", k), L(steps[[k]][1], steps[[k]][2]))))
  })

  fits <- reactive({
    d <- dat()
    np <- do.call(rbind, lapply(split(d, d$g), function(s) {
      if (nrow(s) < 3 || stats::var(s$x0) == 0) return(NULL)
      cf <- stats::coef(stats::lm(y ~ x0, data = s)); data.frame(g = s$g[1], a = cf[1], b = cf[2], n = nrow(s))
    }))
    list(pool = stats::lm(y ~ x0, data = d), np = np,
         ri = lme_try(y ~ x0, ~ 1 | g, d), rs = lme_try(y ~ x0, ~ x0 - 1 | g, d), ris = lme_try(y ~ x0, ~ x0 | g, d))
  })

  line_df <- function(cf, d) {
    sh <- attr(d, "shift"); rg <- tapply(d$x, d$g, range, simplify = FALSE)
    do.call(rbind, lapply(seq_len(nrow(cf)), function(i) {
      r <- rg[[as.character(cf$g[i])]]; data.frame(g = cf$g[i], x = c(r[1], r[2], NA), y = c(cf$a[i] + cf$b[i] * (r - sh), NA))
    }))
  }
  re_cf <- function(f) { if (is.null(f)) return(NULL); cc <- stats::coef(f); data.frame(g = factor(rownames(cc), levels = levels(dat()$g)), a = cc[, 1], b = cc[, 2]) }

  output$mlm_step_plot <- renderPlotly({
    d <- dat(); F <- fits(); k <- step(); cl <- cols(); lb <- lab(); sh <- attr(d, "shift")
    if (k == 6) {
      np <- F$np; pp <- re_cf(F$ris); validate(need(!is.null(np) && !is.null(pp), "Model did not converge"))
      m <- merge(np, pp, by = "g", suffixes = c("_np", "_pp")); fe <- nlme::fixef(F$ris)
      ann <- lapply(seq_len(nrow(m)), function(i) list(x = m$a_pp[i], y = m$b_pp[i], ax = m$a_np[i], ay = m$b_np[i], xref = "x", yref = "y",
                                                     axref = "x", ayref = "y", showarrow = TRUE, arrowhead = 2, arrowsize = 1.3, arrowwidth = 1.4, standoff = 5,
                                                     arrowcolor = "rgba(29,34,48,.5)", text = ""))
      return(plot_ly() |>
        add_markers(data = m, x = ~a_np, y = ~b_np, name = tt("No pooling (own estimate)", "プーリングなし（各集団の推定）"),
                    marker = list(symbol = "circle-open", size = ~ 6 + 2 * sqrt(n), color = pal$red, line = list(width = 1.5)), text = ~paste0(g, " · n = ", n), hoverinfo = "text") |>
        add_markers(data = m, x = ~a_pp, y = ~b_pp, name = tt("Partial pooling (MLM)", "部分プーリング（MLM）"),
                    marker = list(size = ~ 4 + 1.5 * sqrt(n), color = pal$blue), text = ~paste0(g, " · n = ", n), hoverinfo = "text") |>
        add_markers(x = fe[1], y = fe[2], name = tt("Fixed effects (γ00, γ10)", "固定効果（γ00, γ10）"), marker = list(symbol = "cross", size = 16, color = "#1d2230")) |>
        layout(annotations = ann, xaxis = list(title = tt(paste0("Intercept (", if (growth()) "week 0" else "at mean X", ")"), paste0("切片（", if (growth()) "第 0 週" else "X の平均", "）"))),
               yaxis = list(title = tt(paste0("Slope of ", lb$x[1]), paste0(lb$x[2], " の傾き"))), legend = list(orientation = "h", y = -.15)) |> pl_clean())
    }
    p <- plot_ly(colors = cl) |> add_markers(data = d, x = ~x, y = ~y, color = ~g, opacity = .35, marker = list(size = 5),
                                  text = ~paste(g), hoverinfo = "text+x+y", showlegend = FALSE)
    pc <- stats::coef(F$pool)
    xr <- range(d$x)
    pooled <- data.frame(x = xr, y = pc[1] + pc[2] * (xr - sh))
    cf <- switch(k, NULL, F$np[, c("g", "a", "b")], re_cf(F$ri), re_cf(F$rs), re_cf(F$ris))
    if (!is.null(cf)) p <- p |> add_lines(data = line_df(cf, d), x = ~x, y = ~y, color = ~g, line = list(width = 2), showlegend = FALSE, hoverinfo = "none")
    p |> add_lines(data = pooled, x = ~x, y = ~y, name = tt("Complete pooling", "完全プーリング"),
                   line = list(color = "#1d2230", width = if (k == 1) 4 else 2, dash = if (k == 1) "solid" else "dash"), showlegend = TRUE) |>
      layout(xaxis = list(title = T2(lb$x)), yaxis = list(title = T2(lb$y)), legend = list(orientation = "h", y = -.15)) |> pl_clean()
  })

  output$mlm_step_text <- renderUI({
    k <- step(); g <- lab()$g; gr <- growth()
    gx <- if (gr) "TIME<sub>tj</sub>" else "X<sub>ij</sub>"
    info <- list(
      list(en = sprintf("One regression line for everyone. Every observation is treated as independent, so the %s structure is ignored. Standard errors are too small when members of the same %s resemble each other, and the error is worst for %s-level predictors (McCoach, 2010; SAN Ch. 7).", g[1], g[1], g[1]),
           ja = sprintf("全員に 1 本の回帰直線。すべての観測を独立として扱うため、%sの構造は無視される。同じ%sのメンバーが似ていると標準誤差は小さすぎ、%sレベルの予測変数で誤りが最も大きい（McCoach, 2010; SAN 第 7 章）。", g[2], g[2], g[2]),
           eq = sprintf("Y<sub>ij</sub> = β<sub>0</sub> + β<sub>1</sub>%s + e<sub>ij</sub>", gx), code = "lm(y ~ x, data = d)"),
      list(en = sprintf("A separate regression for every %s. Nothing is shared, so small %ss give noisy, extreme lines. You also cannot add %s-level predictors: the dummy for each %s absorbs everything that differs between %ss (the limit of the fixed-effects approach; SAN Ch. 7).", g[1], g[1], g[1], g[1], g[1]),
           ja = sprintf("%sごとに別々の回帰。何も共有しないので、小さな%sでは不安定で極端な線になる。また、%sレベルの予測変数を入れられない。各%sのダミー変数が%s間のあらゆる違いを吸収してしまう（固定効果アプローチの限界；SAN 第 7 章）。", g[2], g[2], g[2], g[2], g[2]),
           eq = sprintf("Y<sub>ij</sub> = β<sub>0j</sub> + β<sub>1j</sub>%s + e<sub>ij</sub>   (J separate fits)", gx), code = sprintf("lmList(y ~ x | %s, data = d)   # lme4 / nlme", g[1])),
      list(en = sprintf("Each %s gets its own intercept u<sub>0j</sub>, drawn from a normal distribution with variance τ<sub>00</sub>; the slope is shared. Estimates are partially pooled: each %s borrows strength from the others.", g[1], g[1]),
           ja = sprintf("各%sは分散 τ<sub>00</sub> の正規分布から得られる独自の切片 u<sub>0j</sub> をもち、傾きは共通である。推定値は部分的にプールされ、各%sはほかの%sから「力を借りる」。", g[2], g[2], g[2]),
           eq = sprintf("Y<sub>ij</sub> = γ<sub>00</sub> + γ<sub>10</sub>%s + u<sub>0j</sub> + e<sub>ij</sub>", gx), code = sprintf("lmer(y ~ x + (1 | %s), data = d)", g[1])),
      list(en = sprintf("One shared intercept, but the effect of X varies across %ss (u<sub>1j</sub>). This is rarely sensible on its own; it is shown, as in Freeman's walkthrough, to make the slope variance τ<sub>11</sub> visible.", g[1]),
           ja = sprintf("切片は共通だが、X の効果が%sによって異なる（u<sub>1j</sub>）。単独で用いることはまれだが、Freeman の解説と同様に、傾きの分散 τ<sub>11</sub> を見えるようにするために示す。", g[2]),
           eq = sprintf("Y<sub>ij</sub> = γ<sub>00</sub> + (γ<sub>10</sub> + u<sub>1j</sub>)%s + e<sub>ij</sub>", gx), code = sprintf("lmer(y ~ x + (0 + x | %s), data = d)", g[1])),
      list(en = "Intercepts and slopes both vary, with covariance τ<sub>01</sub>. For one predictor this is the 'maximal' structure (Barr et al., 2013); whether the data and design support it is a judgment call (Matuschek et al., 2017), and Meteyard & Davies (2020) ask you to report it either way.",
           ja = "切片と傾きの両方が変動し、共分散 τ<sub>01</sub> をもつ。予測変数が 1 つの場合、これが「最大」構造である（Barr et al., 2013）。データとデザインがそれを支えるかは判断の問題であり（Matuschek et al., 2017）、Meteyard & Davies (2020) はいずれにせよ報告することを求めている。",
           eq = sprintf("Y<sub>ij</sub> = (γ<sub>00</sub> + u<sub>0j</sub>) + (γ<sub>10</sub> + u<sub>1j</sub>)%s + e<sub>ij</sub>", gx), code = sprintf("lmer(y ~ x + (1 + x | %s), data = d)", g[1])),
      list(en = sprintf("Each arrow runs from a %s's own estimate (no pooling) to its multilevel estimate (partial pooling). Small or noisy %ss are pulled hardest toward the overall average. Tick 'Unequal class sizes' and watch the smallest circles travel furthest.", g[1], g[1]),
           ja = sprintf("各矢印は、%sごとの推定値（プーリングなし）から多層モデルの推定値（部分プーリング）へ向かう。小さい、またはばらつきの大きい%sほど全体の平均に強く引き寄せられる。「クラスの人数を不均等にする」にチェックを入れ、最も小さな円が最も遠くまで動くのを見よう。", g[2], g[2]),
           eq = "β̂<sub>0j</sub><sup>EB</sup> = λ<sub>j</sub> β̂<sub>0j</sub><sup>OLS</sup> + (1 − λ<sub>j</sub>) γ̂<sub>00</sub>,  λ<sub>j</sub> = τ<sub>00</sub> / (τ<sub>00</sub> + σ²/n<sub>j</sub>)",
           code = sprintf("coef(m)   # fixed + BLUPs per %s\nranef(m)  # deviations u_j", g[1])))
    s <- info[[k]]; s$en <- fixpl(s$en)
    tagList(div(class = "kicker", sprintf("Step %d / 6 · ", k), L(steps[[k]][1], steps[[k]][2])),
            div(class = "eq", HTML(s$eq)), p(L(HTML(s$en), HTML(s$ja))), code_box(s$code),
            div(class = "cos-nav",
                actionButton("mlm_sp", L("← Previous", "← 前へ"), class = "btn-sm", onclick = sprintf("Shiny.setInputValue('mlm_step_click', %d, {priority: 'event'})", max(1, k - 1))),
                actionButton("mlm_sn", L("Next →", "次へ →"), class = "btn-sm btn-primary", onclick = sprintf("Shiny.setInputValue('mlm_step_click', %d, {priority: 'event'})", min(6, k + 1)))))
  })

  output$mlm_step_tab <- renderTable({
    F <- fits(); g <- function(f) if (is.null(f)) c(NA, NA) else summary(f)$tTable[2, 1:2]
    pl <- summary(F$pool)$coefficients[2, 1:2]
    rows <- list(pl, c(mean(F$np$b), stats::sd(F$np$b) / sqrt(nrow(F$np))), g(F$ri), g(F$rs), g(F$ris))
    nm <- sapply(steps[1:5], function(s) tt(s[1], s[2]))
    data.frame(check.names = FALSE, x = nm, b = sprintf("%.3f", sapply(rows, `[`, 1)), se = sprintf("%.3f", sapply(rows, `[`, 2))) |>
      setNames(c(tt("Approach", "手法"), tt("Average slope", "平均の傾き"), tt("SE", "SE")))
  }, striped = TRUE, align = "lrr")

  # ---------------- ICC & design effect ----------------
  nulls <- reactive({
    d <- dat()
    list(two = lme_try(y ~ 1, ~ 1 | g, d), three = if (has_s()) lme_try(y ~ 1, list(s = ~ 1, g = ~ 1), d) else NULL)
  })
  output$mlm_vpc <- renderPlotly({
    n <- nulls(); lb <- lab(); validate(need(!is.null(n$two), "Null model did not converge"))
    v2 <- mlm_vc(n$two); rows <- list(list(lev = tt("Two-level", "2 層"), comp = c(v2[["g"]][1], 0, v2$sigma2)))
    if (!is.null(n$three)) { v3 <- mlm_vc(n$three); rows[[2]] <- list(lev = tt("Three-level", "3 層"), comp = c(v3[["g"]][1], v3[["s"]][1], v3$sigma2)) }
    nm <- c(T2(lb$g), T2(lb$s), tt("within (residual)", "集団内（残差）")); cl <- c(pal$blue, pal$gold, "#c9c3b6")
    p <- plot_ly()
    for (j in 1:3) {
      vals <- sapply(rows, function(r) r$comp[j] / sum(r$comp)); if (all(vals == 0)) next
      p <- add_bars(p, y = sapply(rows, `[[`, "lev"), x = vals, orientation = "h", name = nm[j], marker = list(color = cl[j]),
                    text = sprintf("%.0f%%", 100 * vals), textposition = "inside", hoverinfo = "name+x")
    }
    p |> layout(barmode = "stack", xaxis = list(range = c(0, 1), tickformat = ".0%", title = ""), yaxis = list(title = ""),
                legend = list(orientation = "h", y = -.25), margin = list(l = 10, r = 10, t = 10)) |> pl_clean()
  })
  output$mlm_icc_text <- renderUI({
    n <- nulls(); req(n$two); v <- mlm_vc(n$two); icc <- v$g[1] / (v$g[1] + v$sigma2); g <- lab()$g
    tagList(div(class = "eq", HTML(sprintf("ICC = τ<sub>00</sub> / (τ<sub>00</sub> + σ²) = %.2f / (%.2f + %.2f) = <b>%.3f</b>", v$g[1], v$g[1], v$sigma2, icc))),
      P(fixpl(sprintf("About %.0f%% of the variance lies between %ss. Equivalently, %.2f is the expected correlation between two observations from the same %s (SAN Ch. 7; McCoach desideratum 13).", 100 * icc, g[1], icc, g[1])),
        sprintf("分散の約 %.0f%% が%s間にある。言い換えれば、%.2f は同じ%sの 2 つの観測値の間の期待相関である（SAN 第 7 章；McCoach の要件 13）。", 100 * icc, g[2], icc, g[2]), cls = "small-note"))
  })
  output$mlm_naive <- renderTable({
    d <- dat(); validate(need(has_w(), "Needs a level-2 predictor W"))
    o <- summary(stats::lm(y ~ x1 + wc, data = d))$coefficients
    m <- lme_try(y ~ x1 + wc, ~ 1 | g, d); validate(need(!is.null(m), "MLM did not converge")); t <- summary(m)$tTable
    lb <- lab()
    data.frame(check.names = FALSE, p = c(T2(lb$x), T2(lb$w)),
               a = sprintf("%.3f (%.3f)", o[2:3, 1], o[2:3, 2]), b = sprintf("%.3f (%.3f)", t[2:3, 1], t[2:3, 2]),
               r = sprintf("%.2f×", t[2:3, 2] / o[2:3, 2])) |>
      setNames(c(tt("Predictor", "予測変数"), tt("OLS, ignoring clusters: b (SE)", "OLS（クラスター無視）：b（SE）"),
                 tt("MLM random intercept: b (SE)", "MLM ランダム切片：b（SE）"), tt("SE ratio", "SE 比")))
  }, align = "lrrr")
  output$mlm_de_out <- renderUI({
    r <- input$mlm_de_icc; m <- input$mlm_de_m; N <- input$mlm_de_N
    de <- 1 + (m - 1) * r; a <- 2 * (1 - pnorm(qnorm(.975) / sqrt(de)))
    div(class = "stat-row",
      div(class = "stat", div(class = "stat-v", sprintf("%.2f", de)), div(class = "stat-l", L("design effect", "設計効果"))),
      div(class = "stat", div(class = "stat-v", sprintf("%.0f", N / de)), div(class = "stat-l", L("effective N", "実効 N"))),
      div(class = "stat", div(class = "stat-v", sprintf("%.2f×", sqrt(de))), div(class = "stat-l", L("true SE ÷ naive SE", "真の SE ÷ 素朴な SE"))),
      div(class = "stat", div(class = "stat-v bad", sprintf("%.2f", a)), div(class = "stat-l", L("actual α at nominal .05", "名目 .05 での実際の α"))))
  })
  output$mlm_de_plot <- renderPlotly({
    r <- seq(0, .6, .01); ms <- c(5, 10, 20, 30, 40); p <- plot_ly()
    cl <- grDevices::colorRampPalette(c("#bfe0da", "#12877a", "#1d2230"))(length(ms))
    for (i in seq_along(ms)) p <- add_lines(p, x = r, y = 2 * (1 - pnorm(qnorm(.975) / sqrt(1 + (ms[i] - 1) * r))), name = paste0("m = ", ms[i]), line = list(color = cl[i], width = 2))
    m <- input$mlm_de_m; rr <- input$mlm_de_icc
    p |> add_lines(x = r, y = 2 * (1 - pnorm(qnorm(.975) / sqrt(1 + (m - 1) * r))), name = paste0("m = ", m, " (", tt("yours", "現在"), ")"), line = list(color = pal$red, width = 3.5)) |>
      add_markers(x = rr, y = 2 * (1 - pnorm(qnorm(.975) / sqrt(1 + (m - 1) * rr))), marker = list(size = 12, color = pal$red), showlegend = FALSE) |>
      add_lines(x = c(0, .6), y = c(.05, .05), line = list(color = "#7b7f8a", dash = "dot"), name = tt("nominal α = .05", "名目 α = .05")) |>
      layout(xaxis = list(title = "ICC (ρ)"), yaxis = list(title = tt("actual Type I error", "実際の第 1 種の誤り率"), range = c(0, .8)),
             legend = list(orientation = "h", y = -.2)) |> pl_clean()
  })

  # ---------------- Centering ----------------
  output$mlm_center_note <- renderUI(if (growth()) div(class = "prompt", P("For repeated measures, centering time sets what the intercept means: TIME = 0 at week 0 makes it initial status; centering at the last week makes it final status. The between/within split below is for person-level predictors such as anxiety; switch to a classroom scenario to see it.",
    "反復測定では、時間の中心化によって切片の意味が決まる。第 0 週を TIME = 0 にすると切片は初期状態、最終週で中心化すると最終状態になる。下の集団間／集団内の分解は不安のような個人レベルの予測変数のためのものなので、クラスのシナリオに切り替えて確認しよう。")))
  cfits <- reactive({
    d <- dat()
    list(A = lme_try(y ~ xg, ~ 1 | g, d), B = lme_try(y ~ xc, ~ 1 | g, d), C = lme_try(y ~ xc + xmc, ~ 1 | g, d),
         between = stats::lm(ym ~ xm, data = data.frame(ym = tapply(d$y, d$g, mean), xm = tapply(d$x, d$g, mean))))
  })
  output$mlm_center_plot <- renderPlotly({
    d <- dat(); C <- cfits(); lb <- lab(); xr <- range(d$x); mx <- mean(d$x)
    gm <- data.frame(g = levels(d$g), x = tapply(d$x, d$g, mean), y = tapply(d$y, d$g, mean), n = as.vector(table(d$g)))
    fe <- function(f) if (is.null(f)) c(NA, NA) else nlme::fixef(f)
    a <- fe(C$A); c3 <- fe(C$C); bt <- stats::coef(C$between)
    ln <- function(b0, b1, nm, col, dash = "solid", w = 3) list(x = xr, y = b0 + b1 * (xr - mx), name = nm, col = col, dash = dash, w = w)
    L3 <- list(ln(a[1], a[2], tt("Uncentered / grand-mean (blended)", "中心化なし／全体平均（混合）"), "#1d2230", "dash", 2.5),
               ln(c3[1], c3[2], tt("Within-group slope", "集団内の傾き"), pal$blue),
               list(x = xr, y = bt[1] + bt[2] * xr, name = tt("Between-group slope (group means)", "集団間の傾き（集団平均）"), col = pal$red, dash = "solid", w = 3))
    p <- plot_ly(colors = cols()) |> add_markers(data = d, x = ~x, y = ~y, color = ~g, opacity = .22, marker = list(size = 4), showlegend = FALSE, hoverinfo = "none") |>
      add_markers(data = gm, x = ~x, y = ~y, name = tt(paste(lb$g[1], "means"), paste0(lb$g[2], "平均")),
                  marker = list(symbol = "diamond", size = ~ 5 + sqrt(n), color = pal$red, line = list(color = "#fff", width = 1)), text = ~g, hoverinfo = "text")
    for (l in L3) p <- add_lines(p, x = l$x, y = l$y, name = l$name, line = list(color = l$col, dash = l$dash, width = l$w))
    p |> layout(xaxis = list(title = T2(lb$x)), yaxis = list(title = T2(lb$y)), legend = list(orientation = "h", y = -.18)) |> pl_clean()
  })
  output$mlm_center_tab <- renderTable({
    C <- cfits(); r <- function(f, i) if (is.null(f)) "—" else { t <- summary(f)$tTable; if (i > nrow(t)) "—" else sprintf("%.2f (%.2f)", t[i, 1], t[i, 2]) }
    ctx <- if (is.null(C$C)) "—" else { b <- nlme::fixef(C$C); sprintf("%.2f", b[3] - b[2]) }
    data.frame(check.names = FALSE,
      m = c(tt("A: X grand-mean centered", "A：X を全体平均で中心化"), tt("B: X group-mean centered (CWC)", "B：X を集団平均で中心化（CWC）"), tt("C: CWC + group mean", "C：CWC + 集団平均")),
      w = c(r(C$A, 2), r(C$B, 2), r(C$C, 2)), b = c("—", "—", r(C$C, 3)), cx = c("—", "—", ctx)) |>
      setNames(c(tt("Model", "モデル"), tt("Slope of X", "X の傾き"), tt("Group mean of X", "X の集団平均"), tt("Contextual (between − within)", "文脈効果（集団間 − 集団内）")))
  }, align = "lrrr")
  output$mlm_center_text <- renderUI(P(
    "Model A's single slope blends two different questions. Model C separates the within-group effect (a learner compared with classmates) from the between-group effect (one class compared with another); their difference is the contextual effect (Enders & Tofighi, 2007; McCoach desideratum 6).",
    "モデル A の 1 本の傾きは、2 つの異なる問いを混ぜている。モデル C は集団内の効果（クラスメートと比べた学習者）と集団間の効果（クラス同士の比較）を分け、その差が文脈効果である（Enders & Tofighi, 2007；McCoach の要件 6）。", cls = "small-note"))

  # ---------------- 3D ----------------
  f3 <- reactive({
    d <- dat(); validate(need(has_w(), "The 3D view needs a level-2 predictor W"))
    fx <- if (growth()) y ~ x1 * wc else y ~ x1 * wc + xmc
    lme_try(fx, ~ x1 | g, d)
  })
  output$mlm_3d <- renderPlotly({
    d <- dat(); f <- f3(); validate(need(!is.null(f), "Model did not converge")); lb <- lab(); sh <- input$mlm_3d_show %||% character(0)
    mx <- mean(d$x); mw <- mean(d$w); p <- plot_ly(colors = cols())
    if ("surf" %in% sh) {
      xs <- seq(min(d$x), max(d$x), length.out = 25); ws <- seq(min(d$w), max(d$w), length.out = 25)
      nd <- expand.grid(x = xs, w = ws); nd$x1 <- if (growth()) nd$x else nd$x - mx; nd$wc <- nd$w - mw; nd$xmc <- 0
      z <- matrix(stats::predict(f, newdata = nd, level = 0), nrow = length(xs))
      p <- add_surface(p, x = ws, y = xs, z = z, opacity = .55, showscale = FALSE, colorscale = list(c(0, "#f3eee5"), c(1, "#12877a")),
                       hoverinfo = "none", name = tt("fixed effects", "固定効果"))
    }
    if ("pts" %in% sh) p <- add_markers(p, data = d, x = ~w, y = ~x, z = ~y, color = ~g, opacity = .45, marker = list(size = 2.5), showlegend = FALSE, hoverinfo = "none")
    if ("lines" %in% sh) {
      rg <- do.call(rbind, lapply(split(d, d$g), function(s) {
        xs <- range(s$x); data.frame(g = s$g[1], x = xs, x1 = if (growth()) xs else xs - s$xm[1], xmc = s$xmc[1], wc = s$wc[1], w = s$w[1])
      }))
      rg$yhat <- stats::predict(f, newdata = rg, level = 1)
      rg <- do.call(rbind, lapply(split(rg, rg$g), function(s) rbind(s, s[1, ] |> transform(x = NA, yhat = NA))))
      p <- add_paths(p, data = rg, x = ~w, y = ~x, z = ~yhat, color = ~g, line = list(width = 4), showlegend = FALSE, hoverinfo = "none")
    }
    sh_ <- function(v) T2(c(sub(" \\(.*", "", v[1]), sub("（.*", "", v[2])))
    p |> layout(scene = list(xaxis = list(title = sh_(lb$w)), yaxis = list(title = sh_(lb$x)), zaxis = list(title = sh_(lb$y)),
                             aspectmode = "manual", aspectratio = list(x = 1.1, y = 1.1, z = .75),
                             camera = list(eye = list(x = 1.4, y = -1.3, z = .72))), margin = list(l = 0, r = 0, t = 0, b = 0)) |> pl_clean()
  })
  output$mlm_3d_text <- renderUI({
    f <- f3(); req(f); t <- summary(f)$tTable; lb <- lab()
    tagList(
      div(class = "eq", HTML(sprintf("γ<sub>10</sub> = %.3f<br>γ<sub>1w</sub> (X × W) = %.3f, SE %.3f", t["x1", 1], t["x1:wc", 1], t["x1:wc", 2]))),
      P(sprintf("Each coloured line is one %s's fitted slope, placed at its value of W. The surface is the fixed part. If W moderates the effect of X, the surface twists: the slope along %s changes as you move along %s. Rotate it to see the twist from the side.", lb$g[1], lb$x[1], lb$w[1]),
        sprintf("色のついた各線は、%sごとの当てはめた傾きで、その W の値の位置に置かれている。曲面は固定部分である。W が X の効果を調整していれば曲面はねじれ、%sに沿った傾きが%sに沿って変わる。回転させて横からねじれを見よう。", lb$g[2], lb$x[2], lb$w[2]), cls = "small-note"),
      P("Set 'Cross-level moderation' to 0 in the sidebar: the surface flattens into a plane and the lines become parallel in their tilt.",
        "サイドバーの「クロスレベルの調整」を 0 にすると、曲面は平面になり、線の傾きはそろう。", cls = "small-note"),
      P("McCoach (2010, p. 139) recommends figures of cross-level interactions and predicted values for prototypical cases.",
        "McCoach (2010, p. 139) は、クロスレベル交互作用の図と、典型的なケースの予測値を示すことを勧めている。", cls = "small-note"))
  })

  # ---------------- Model ladder ----------------
  specs <- reactive(mlm_models(growth(), has_w(), has_s()))
  ladder <- reactive({
    d <- dat(); meth <- input$mlm_est %||% "ML"
    lapply(specs(), function(s) lme_try(s$fixed, s$random, d, method = meth))
  })
  output$mlm_pick_ui <- renderUI({
    s <- specs(); sel("mlm_pick", L("Show model", "表示するモデル"), setNames(names(s), Lc(paste(names(s), vapply(s, `[[`, "", "en")), paste(names(s), vapply(s, `[[`, "", "ja")))),
                      selected = isolate(if (!is.null(input$mlm_pick) && input$mlm_pick %in% names(s)) input$mlm_pick else names(s)[length(s)]))
  })
  ladder_df <- reactive({
    S <- specs(); M <- ladder(); d <- dat(); meth <- input$mlm_est %||% "ML"; lb <- lab()
    terms <- c("(Intercept)", "x1", "xmc", "wc", "x1:wc")
    rows <- list()
    for (t in terms) rows[[t]] <- vapply(M, function(f) { if (is.null(f)) return("✕"); tt_ <- summary(f)$tTable; if (!t %in% rownames(tt_)) "" else
      sprintf("%.3f (%.3f)%s", tt_[t, 1], tt_[t, 2], if (t != "(Intercept)" && tt_[t, 5] < .05) "*" else "") }, "")
    vcs <- lapply(M, function(f) if (is.null(f)) NULL else mlm_vc(f))
    gv <- function(f) vapply(vcs, function(v) if (is.null(v)) "" else f(v), "")
    rows$tau00 <- gv(function(v) sprintf("%.3f", v$g[1, 1]))
    rows$tau11 <- gv(function(v) if (ncol(v$g) > 1) sprintf("%.4f", v$g[2, 2]) else "")
    rows$r01 <- gv(function(v) if (ncol(v$g) > 1) sprintf("%.2f", v$g[1, 2] / sqrt(v$g[1, 1] * v$g[2, 2])) else "")
    rows$taus <- gv(function(v) if (!is.null(v[["s"]])) sprintf("%.3f", v[["s"]][1, 1]) else "")
    rows$sigma2 <- gv(function(v) sprintf("%.3f", v$sigma2))
    rows$icc <- c(gv(function(v) sprintf("%.3f", v$g[1, 1] / (v$g[1, 1] + v$sigma2)))[1], rep("", length(M) - 1))
    r2 <- lapply(M, function(f) if (is.null(f)) c(NA, NA) else tryCatch(mlm_r2(f, d), error = function(e) c(NA, NA)))
    rows$r2 <- vapply(r2, function(r) if (is.na(r[1])) "" else sprintf("%.3f / %.3f", r[1], r[2]), "")
    s0 <- if (!is.null(vcs$M0)) vcs$M0$sigma2 else NA
    rows$r2l1 <- vapply(vcs, function(v) if (is.null(v) || is.na(s0)) "" else sprintf("%.3f", 1 - v$sigma2 / s0), "")
    rows$dev <- vapply(M, function(f) if (is.null(f)) "" else sprintf("%.1f", -2 * as.numeric(stats::logLik(f))), "")
    rows$k <- vapply(M, function(f) if (is.null(f)) "" else as.character(attr(stats::logLik(f), "df")), "")
    rows$aic <- vapply(M, function(f) if (is.null(f)) "" else sprintf("%.1f", stats::AIC(f)), "")
    rows$bic <- vapply(M, function(f) if (is.null(f)) "" else sprintf("%.1f", stats::BIC(f)), "")
    rows$lrt <- vapply(names(S), function(k) {
      s <- S[[k]]; if (is.na(s$cmp)) return(""); a <- M[[s$cmp]]; b <- M[[k]]
      if (is.null(a) || is.null(b)) return("")
      if (meth == "REML" && !s$re_only) return("— (REML)")
      dD <- -2 * (as.numeric(stats::logLik(a)) - as.numeric(stats::logLik(b))); df <- attr(stats::logLik(b), "df") - attr(stats::logLik(a), "df")
      p <- if (s$re_only) .5 * stats::pchisq(dD, df, lower.tail = FALSE) + .5 * stats::pchisq(dD, max(df - 1, 0), lower.tail = FALSE) else stats::pchisq(dD, df, lower.tail = FALSE)
      sprintf("Δχ²(%d) = %.1f, p %s%s", df, dD, if (p < .001) "< .001" else sprintf("= %.3f", p), if (s$re_only) "ᵐ" else "")
    }, "")
    rows$conv <- vapply(M, function(f) if (is.null(f)) "✕" else if (is.null(attr(f, "msg"))) "✓" else "⚠", "")
    rows
  })
  output$mlm_ladder_tab <- renderUI({
    R <- ladder_df(); S <- specs(); lb <- lab()
    lbl <- list("(Intercept)" = mlm_term("(Intercept)", lb), x1 = mlm_term("x1", lb), xmc = mlm_term("xmc", lb), wc = mlm_term("wc", lb), "x1:wc" = mlm_term("x1:wc", lb),
                tau00 = c(paste0("τ00 ", lb$g[1], " intercept variance"), paste0("τ00 ", lb$g[2], "切片の分散")),
                tau11 = c("τ11 slope variance", "τ11 傾きの分散"), r01 = c("r01 intercept–slope correlation", "r01 切片と傾きの相関"),
                taus = c(paste0("τ ", lb$s[1], " variance"), paste0("τ ", lb$s[2], "の分散")), sigma2 = c("σ² residual", "σ² 残差"),
                icc = c("ICC", "ICC"), r2 = c("R² marginal / conditional", "R² 周辺 / 条件付き"), r2l1 = c("R²₁ (reduction in σ² vs M0)", "R²₁（M0 からの σ² の減少）"),
                dev = c("Deviance (−2LL)", "逸脱度（−2LL）"), k = c("Parameters", "パラメータ数"), aic = c("AIC", "AIC"), bic = c("BIC", "BIC"),
                lrt = c("LRT vs previous", "前のモデルとの LRT"), conv = c("Converged", "収束"))
    sec <- list(c("Fixed effects: γ (SE); * p < .05", "固定効果：γ（SE）；* p < .05"), c("Random effects", "ランダム効果"), c("Fit", "適合度"))
    start <- c("(Intercept)" = 1, tau00 = 2, r2 = 3)
    head <- tags$tr(tags$th(""), lapply(names(S), function(k) tags$th(title = S[[k]]$en, k, tags$small(class = "lad-h", L(sub("^\\+ ", "+", S[[k]]$en), sub("^\\+ ", "+", S[[k]]$ja))))))
    body <- list()
    for (nm in names(R)) {
      if (all(R[[nm]] == "")) next
      if (nm %in% names(start)) body[[length(body) + 1]] <- tags$tr(class = "sec-row", tags$td(colspan = length(S) + 1, L(sec[[start[nm]]][1], sec[[start[nm]]][2])))
      body[[length(body) + 1]] <- tags$tr(tags$td(L(lbl[[nm]][1], lbl[[nm]][2])), lapply(R[[nm]], tags$td))
    }
    tags$table(class = "table table-sm ladder", tags$thead(head), tags$tbody(body))
  })
  pick <- reactive({ s <- specs(); k <- input$mlm_pick %||% names(s)[length(s)]; if (!k %in% names(s)) names(s)[length(s)] else k })
  output$mlm_pick_eq <- renderUI({
    k <- pick(); f <- ladder()[[k]]; g <- lab()$g; s <- lab()$s
    tagList(mlm_eq(k, growth(), has_w()),
      div(class = "mini-label", "lme4"), code_box(mlm_lme4(k, growth(), has_w(), gsub(" ", "_", g[1]), gsub(" ", "_", s[1]))),
      div(class = "mini-label", L("nlme (used here; Larson-Hall §12.5.3)", "nlme（ここで使用；Larson-Hall §12.5.3）")),
      code_box(sprintf("lme(%s, random = %s, data = d, method = \"%s\")", paste(deparse(specs()[[k]]$fixed), collapse = ""),
                       paste(deparse(specs()[[k]]$random), collapse = ""), input$mlm_est %||% "ML")),
      if (!is.null(f) && !is.null(attr(f, "msg"))) div(class = "prompt", P(paste("Convergence note:", attr(f, "msg")), paste("収束についての注記：", attr(f, "msg")))),
      if (is.null(f)) div(class = "prompt", P("This model did not converge. Meteyard & Davies (2020, item 12) ask you to report the formula, how you simplified it, and why.",
                                              "このモデルは収束しなかった。Meteyard & Davies (2020、項目 12) は、式、どのように簡略化したか、その理由を報告するよう求めている。")))
  })
  output$mlm_coef <- renderPlotly({
    f <- ladder()[[pick()]]; validate(need(!is.null(f), "—")); t <- summary(f)$tTable; lb <- lab()
    t <- t[rownames(t) != "(Intercept)", , drop = FALSE]; validate(need(nrow(t) > 0, "Null model: intercept only"))
    nm <- vapply(rownames(t), function(r) T2(mlm_term(r, lb)), "")
    plot_ly(x = t[, 1], y = factor(nm, levels = rev(nm)), type = "scatter", mode = "markers", marker = list(size = 10, color = pal$blue),
            error_x = list(type = "data", array = 1.96 * t[, 2], color = pal$blue), hoverinfo = "x+y") |>
      add_lines(x = c(0, 0), y = c(nm[1], nm[length(nm)]), line = list(color = "#7b7f8a", dash = "dot"), inherit = FALSE, showlegend = FALSE) |>
      layout(xaxis = list(title = ""), yaxis = list(title = ""), showlegend = FALSE, margin = list(l = 10, r = 10, t = 10)) |> pl_clean()
  })
  output$mlm_qq <- renderPlotly({
    f <- ladder()[[pick()]]; validate(need(!is.null(f), "—"))
    qq <- function(v) { v <- sort(v); data.frame(t = stats::qnorm(stats::ppoints(length(v))), s = (v - mean(v)) / stats::sd(v)) }
    a <- qq(stats::residuals(f, type = "normalized")); re <- nlme::ranef(f); if (!is.data.frame(re)) re <- re[[length(re)]]; b <- qq(re[, 1])
    mk <- function(q, ttl, col) plot_ly(q, x = ~t, y = ~s, type = "scatter", mode = "markers", marker = list(size = 4, color = col), showlegend = FALSE) |>
      add_lines(x = c(-3, 3), y = c(-3, 3), line = list(color = "#7b7f8a", dash = "dot"), inherit = FALSE, showlegend = FALSE) |>
      layout(annotations = list(list(text = ttl, x = .02, y = .98, xref = "paper", yref = "paper", showarrow = FALSE, xanchor = "left", font = list(size = 11))))
    subplot(mk(a, tt("Level-1 residuals", "レベル 1 の残差"), pal$blue), mk(b, tt("Intercept BLUPs", "切片の BLUP"), pal$red), nrows = 1, margin = .06) |>
      layout(margin = list(l = 10, r = 10, t = 10, b = 30)) |> pl_clean()
  })

  # ---------------- Reporting checklist ----------------
  output$mlm_md_checks <- renderUI({
    tagList(lapply(names(md_groups), function(gk) {
      it <- md_items[md_items$grp == gk, ]
      div(class = "dz-sec", h6(L(md_groups[[gk]][1], md_groups[[gk]][2])),
        checkboxGroupInput(paste0("mlm_md_", gk), NULL, width = "100%", choiceValues = paste0("md", it$no),
          choiceNames = unname(lapply(seq_len(nrow(it)), function(i) span(span(class = "threat-code", it$no[i]), L(it$en[i], it$ja[i]),
            span(class = "sec-tag", L(md_where[[it$where[i]]][1], md_where[[it$where[i]]][2])),
            if (nzchar(it$mc[i])) span(class = "sec-tag", paste0("McCoach #", it$mc[i])) else NULL)))))
    }))
  })
  ticked <- reactive(c(unlist(lapply(names(md_groups), function(g) input[[paste0("mlm_md_", g)]])), input$mlm_mc))
  output$mlm_md_cov <- renderUI({
    tk <- ticked(); n1 <- sum(grepl("^md", tk)); n2 <- sum(grepl("^mc", tk))
    bar <- function(lbl, n, N, col) div(class = "cov-row", div(class = "cov-lbl", lbl, span(class = "cov-n", sprintf("%d / %d", n, N))),
                                        div(class = "cov-track", div(class = "cov-fill", style = sprintf("width:%.0f%%; background:%s", 100 * n / N, col))))
    tagList(bar("Meteyard & Davies (2020)", n1, 16, pal$blue), bar(L("McCoach (2010) extras", "McCoach (2010) 追加"), n2, 6, pal$gold))
  })
  output$mlm_md_auto <- renderUI({
    d <- dat(); nj <- table(d$g)
    tags$ul(class = "xref-list",
      tags$li(tags$b("#1 "), sprintf("R %s, nlme %s", paste(R.version$major, R.version$minor, sep = "."), as.character(utils::packageVersion("nlme")))),
      tags$li(tags$b("#8 "), L(fixpl(sprintf("%d observations in %d %ss (size %d–%d)%s", nrow(d), length(nj), lab()$g[1], min(nj), max(nj),
                                       if (has_s()) sprintf("; %d %ss", nlevels(droplevels(factor(d$s))), lab()$s[1]) else "")),
                              sprintf("%d 観測、%d %s（サイズ %d〜%d）%s", nrow(d), length(nj), lab()$g[2], min(nj), max(nj),
                                      if (has_s()) sprintf("；%d %s", nlevels(droplevels(factor(d$s))), lab()$s[2]) else ""))))
  })

  report_md <- reactive({
    d <- dat(); S <- specs(); M <- ladder(); R <- ladder_df(); lb <- lab(); nj <- table(d$g); tk <- ticked()
    k <- names(S)[length(S)]; f <- M[[k]]; v0 <- if (!is.null(M$M0)) mlm_vc(M$M0) else NULL
    icc <- if (!is.null(v0)) v0$g[1] / (v0$g[1] + v0$sigma2) else NA
    l <- lg(); ja <- l == "ja"; both <- l == "both"
    en_txt <- c(
      "## Method",
      sprintf("We fitted linear mixed-effects models in R %s.%s with nlme %s (lme4 syntax is given in the supplementary script). The data comprised %d observations of %s nested in %d %ss (%d–%d per %s, mean %.1f)%s.",
              R.version$major, R.version$minor, as.character(utils::packageVersion("nlme")), nrow(d), lb$y[1], length(nj), lb$g[1], min(nj), max(nj), lb$g[1], mean(nj),
              if (has_s()) sprintf(", which were nested in %d %ss", nlevels(droplevels(factor(d$s))), lb$s[1]) else ""),
      if (!growth()) sprintf("%s was centered within %s (CWC), and the %s mean of %s was entered at level 2 (grand-mean centered) so that within- and between-%s effects are estimated separately%s.",
                             lb$x[1], lb$g[1], lb$g[1], lb$x[1], lb$g[1], if (has_w()) sprintf("; %s was grand-mean centered", lb$w[1]) else "")
      else sprintf("Time was coded so that 0 = %s, making the intercept initial status%s.", "the first occasion", if (has_w()) sprintf("; %s was grand-mean centered", lb$w[1]) else ""),
      sprintf("Models were built from simple to complex: %s. Nested models were compared with likelihood-ratio tests under ML; tests of added variance components used a 50:50 χ² mixture. AIC and BIC are reported for all models. The final model was refitted with REML to report variance components.",
              paste(sprintf("%s (%s)", names(S), vapply(S, `[[`, "", "en")), collapse = ", ")),
      if (any(R$conv != "✓")) sprintf("Convergence: %s.", paste(sprintf("%s %s", names(S), R$conv), collapse = ", ")) else "All models converged.",
      "", "## Results",
      sprintf("The unconditional model gave an ICC of %.3f: %.0f%% of the variance in %s lay between %ss.", icc, 100 * icc, lb$y[1], lb$g[1]),
      if (!is.null(f)) { t <- summary(f)$tTable
        paste(sprintf("In the final model (%s), %s.", k, paste(vapply(rownames(t)[-1], function(r) sprintf("%s γ = %.3f (SE = %.3f, p %s)", mlm_term(r, lb)[1], t[r, 1], t[r, 2],
                                                                                    if (t[r, 5] < .001) "< .001" else sprintf("= %.3f", t[r, 5])), ""), collapse = "; ")),
              sprintf("Marginal / conditional R² = %s.", R$r2[length(R$r2)])) } else "The final model did not converge.",
      "", "| | " %+% paste(names(S), collapse = " | ") %+% " |", "|---|" %+% paste(rep("---", length(S)), collapse = "|") %+% "|",
      vapply(c("(Intercept)", "x1", "xmc", "wc", "x1:wc", "tau00", "tau11", "r01", "taus", "sigma2", "r2", "dev", "aic", "bic", "lrt"), function(nm)
        if (is.null(R[[nm]]) || all(R[[nm]] == "")) NA_character_ else sprintf("| %s | %s |", nm, paste(R[[nm]], collapse = " | ")), "") |> stats::na.omit() |> as.character())
    ja_txt <- c(
      "## 方法",
      sprintf("R %s.%s と nlme %s で線形混合効果モデルを当てはめた（lme4 の構文は補足スクリプトに示す）。データは %d %sに入れ子になった %s の %d 観測からなる（%sあたり %d〜%d、平均 %.1f）%s。",
              R.version$major, R.version$minor, as.character(utils::packageVersion("nlme")), length(nj), lb$g[2], lb$y[2], nrow(d), lb$g[2], min(nj), max(nj), mean(nj),
              if (has_s()) sprintf("。%sはさらに %d %sに入れ子になっている", lb$g[2], nlevels(droplevels(factor(d$s))), lb$s[2]) else ""),
      if (!growth()) sprintf("%sは%sの平均で中心化し（CWC）、%sごとの%sの平均を（全体平均で中心化して）レベル 2 に投入し、%s内と%s間の効果を別々に推定した%s。",
                             lb$x[2], lb$g[2], lb$g[2], lb$x[2], lb$g[2], lb$g[2], if (has_w()) sprintf("。%sは全体平均で中心化した", lb$w[2]) else "")
      else sprintf("時間は初回を 0 とし、切片が初期状態を表すようにした%s。", if (has_w()) sprintf("。%sは全体平均で中心化した", lb$w[2]) else ""),
      sprintf("モデルは単純なものから複雑なものへと構築した：%s。入れ子のモデルは ML による尤度比検定で比較し、追加した分散成分の検定には 50:50 の χ² 混合分布を用いた。すべてのモデルについて AIC と BIC を報告する。最終モデルは分散成分を報告するため REML で再推定した。",
              paste(sprintf("%s（%s）", names(S), vapply(S, `[[`, "", "ja")), collapse = "、")),
      if (any(R$conv != "✓")) sprintf("収束：%s。", paste(sprintf("%s %s", names(S), R$conv), collapse = "、")) else "すべてのモデルが収束した。",
      "", "## 結果",
      sprintf("無条件モデルの ICC は %.3f であり、%sの分散の %.0f%% が%s間にあった。", icc, lb$y[2], 100 * icc, lb$g[2]),
      if (!is.null(f)) { t <- summary(f)$tTable
        paste(sprintf("最終モデル（%s）では、%s。", k, paste(vapply(rownames(t)[-1], function(r) sprintf("%s γ = %.3f（SE = %.3f, p %s）", mlm_term(r, lb)[2], t[r, 1], t[r, 2],
                                                                            if (t[r, 5] < .001) "< .001" else sprintf("= %.3f", t[r, 5])), ""), collapse = "；")),
              sprintf("周辺 / 条件付き R² = %s。", R$r2[length(R$r2)])) } else "最終モデルは収束しなかった。")
    todo_en <- c("", "## Still to report (unticked)", paste0("- M&D #", md_items$no[!paste0("md", md_items$no) %in% tk], ": ", md_items$en[!paste0("md", md_items$no) %in% tk]),
                 paste0("- McCoach #", mc_extra$no[!paste0("mc", mc_extra$no) %in% tk], ": ", mc_extra$en[!paste0("mc", mc_extra$no) %in% tk]))
    todo_ja <- c("", "## まだ報告していない項目（未チェック）", paste0("- M&D #", md_items$no[!paste0("md", md_items$no) %in% tk], "：", md_items$ja[!paste0("md", md_items$no) %in% tk]),
                 paste0("- McCoach #", mc_extra$no[!paste0("mc", mc_extra$no) %in% tk], "：", mc_extra$ja[!paste0("mc", mc_extra$no) %in% tk]))
    out <- if (ja) c(ja_txt, todo_ja) else if (both) c(en_txt, "", ja_txt, todo_en, todo_ja) else c(en_txt, todo_en)
    fixpl(paste(out, collapse = "\n"))
  })
  output$mlm_report <- renderUI(tags$pre(class = "draft-box", report_md()))
  output$mlm_dl_md <- downloadHandler(filename = function() "mlm_report.md", content = function(file) writeLines(report_md(), file, useBytes = TRUE))
  output$mlm_dl_csv <- downloadHandler(filename = function() "mlm_data.csv", content = function(file) {
    d <- dat(); utils::write.csv(d[, c("g", "s", "x", "y", "w")], file, row.names = FALSE) })
  output$mlm_dl_r <- downloadHandler(filename = function() "mlm_analysis.R", content = function(file) {
    S <- specs(); g <- gsub(" ", "_", lab()$g[1]); s <- gsub(" ", "_", lab()$s[1])
    writeLines(c("# Multilevel model ladder (generated by Psychometric Planetarium)",
      "library(lme4); library(lmerTest)   # lmerTest adds Satterthwaite df and p-values",
      "d <- read.csv(\"mlm_data.csv\")",
      sprintf("names(d)[names(d) == \"g\"] <- \"%s\"; names(d)[names(d) == \"s\"] <- \"%s\"", g, s),
      if (growth()) "d$week <- d$x" else c(sprintf("d$x_classmean <- ave(d$x, d$%s)", g), "d$x_cwc <- d$x - d$x_classmean", "d$x_classmean <- d$x_classmean - mean(d$x)"),
      if (has_w()) "d$w <- d$w - mean(d$w)" else NULL, "",
      unlist(lapply(names(S), function(k) sprintf("%s <- %s", k, mlm_lme4(k, growth(), has_w(), g, s)))), "",
      sprintf("anova(%s)   # LRTs (ML); halve p for added variance components", paste(names(S), collapse = ", ")),
      sprintf("final <- update(%s, REML = TRUE); summary(final)", names(S)[length(S)]),
      "performance::icc(M0); performance::r2_nakagawa(final)",
      "confint(final, method = \"profile\")"), file) })
}

`%+%` <- function(a, b) paste0(a, b)
fixpl <- function(x) gsub("\\bclasss\\b", "classes", x)
