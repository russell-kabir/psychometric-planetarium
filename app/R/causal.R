# =============================================================================
#  Tab 13 — Causal reasoning  因果推論
#  DAG lab (back-door criterion, confounders, mediators, colliders, M-bias),
#  Bradford Hill viewpoints, CLPM vs. within-person (RI-CLPM logic),
#  Granger causality, and the Monty Hall problem.
#  All simulations are generated in the browser; scenarios are illustrative.
# =============================================================================

# ---- DAG scenarios -------------------------------------------------------------
dg <- function(id, en, ja, x, y) data.frame(id = id, en = en, ja = ja, x = x, y = y, stringsAsFactors = FALSE)
de <- function(from, to, b) data.frame(from = from, to = to, b = b, stringsAsFactors = FALSE)
dag_sc <- list(
  flca = list(en = "FLCA and speaking self-efficacy", ja = "FLCA とスピーキングの自己効力感",
    nodes = dg(c("Prior", "FLCA", "SSE", "Test"), c("Prior speaking experience (abroad, eikaiwa)", "FLCA (classroom anxiety)", "Speaking self-efficacy", "Speaking test score"),
               c("過去のスピーキング経験（留学・英会話）", "FLCA（教室不安）", "スピーキングの自己効力感", "スピーキングテスト得点"), c(0, -1, 1, 0), c(1, 0, 0, -1)),
    edges = de(c("Prior", "Prior", "FLCA", "FLCA", "SSE"), c("FLCA", "SSE", "SSE", "Test", "Test"), c(-.45, .45, -.35, -.4, .45)),
    X = "FLCA", Y = "SSE",
    story_en = "Does classroom anxiety lower speaking self-efficacy? Students with more speaking experience tend to be both less anxious and more confident, and both anxiety and self-efficacy affect the speaking test.",
    story_ja = "教室不安はスピーキングの自己効力感を下げるのか。スピーキング経験の多い学生は、不安が低く自信も高い傾向がある。また、不安と自己効力感はどちらもスピーキングテストに影響する。"),
  confound = list(en = "Juku, SES and test scores (confounding)", ja = "塾・SES・テスト得点（交絡）",
    nodes = dg(c("SES", "Juku", "Score"), c("Family SES", "Juku attendance", "English exam score"), c("家庭の SES", "塾通い", "英語の試験得点"), c(0, -1, 1), c(1, -.4, -.4)),
    edges = de(c("SES", "SES", "Juku"), c("Juku", "Score", "Score"), c(.55, .5, .15)),
    X = "Juku", Y = "Score",
    story_en = "Does juku raise exam scores? Richer families both send children to juku and provide other advantages, so a raw comparison mixes the juku effect with the SES effect.",
    story_ja = "塾は試験の得点を上げるのか。裕福な家庭は子どもを塾に通わせるだけでなく、ほかの面でも有利なので、単純な比較では塾の効果と SES の効果が混ざってしまう。"),
  mediator = list(en = "Study abroad and speaking (mediation)", ja = "留学とスピーキング（媒介）",
    nodes = dg(c("Abroad", "SSE", "Speak"), c("Study abroad", "Speaking self-efficacy", "Speaking proficiency"), c("留学", "スピーキングの自己効力感", "スピーキング能力"), c(-1, 0, 1), c(-.4, .7, -.4)),
    edges = de(c("Abroad", "SSE", "Abroad"), c("SSE", "Speak", "Speak"), c(.6, .5, .1)),
    X = "Abroad", Y = "Speak",
    story_en = "What is the total effect of studying abroad on speaking proficiency? Part of it runs through self-efficacy. Controlling for the mediator removes that part (overcontrol bias).",
    story_ja = "留学がスピーキング能力に与える総効果はどれくらいか。その一部は自己効力感を通っている。媒介変数を統制すると、その部分が消えてしまう（過剰統制バイアス）。"),
  collider = list(en = "Selective programme (collider / Berkson)", ja = "選抜プログラム（合流点・バークソン）",
    nodes = dg(c("Effort", "Admit", "Aptitude"), c("Study effort", "Admitted to selective programme", "Language aptitude"), c("学習努力", "選抜プログラムへの合格", "言語適性"), c(-1, 0, 1), c(.5, -.6, .5)),
    edges = de(c("Effort", "Aptitude"), c("Admit", "Admit"), c(.6, .6)),
    X = "Effort", Y = "Aptitude",
    story_en = "Effort and aptitude are unrelated in the population, but both help students get into a selective programme. Look only at admitted students (or control for admission) and they appear negatively related.",
    story_ja = "母集団では努力と適性は無関係だが、どちらも選抜プログラムへの合格を助ける。合格者だけを見る（または合格を統制する）と、両者は負の関係にあるように見える。"),
  mbias = list(en = "M-bias (a pre-treatment collider)", ja = "M バイアス（処置前の合流点）",
    nodes = dg(c("U1", "M", "U2", "X", "Y"), c("School reform priority", "PTA English-club funding", "Family SES", "Teacher English use", "Speaking score"),
               c("学校の改革方針", "PTA の英語クラブ予算", "家庭の SES", "教員の英語使用", "スピーキング得点"), c(-1.2, 0, 1.2, -.7, .7), c(1, .45, 1, -.6, -.6)),
    edges = de(c("U1", "U1", "U2", "U2", "X"), c("X", "M", "M", "Y", "Y"), c(.6, .6, .6, .6, .3)),
    X = "X", Y = "Y",
    story_en = "M is measured before the 'treatment', so it looks like a safe control. But it is a collider between two unmeasured causes; adjusting for it opens a path that was closed.",
    story_ja = "M は「処置」の前に測定されているので、安全な統制変数に見える。しかし、測定されていない2つの原因の合流点なので、M を統制すると閉じていた経路が開いてしまう。"))

dag_parents <- function(E, v) E$from[E$to == v]
dag_desc <- function(E, v) { out <- character(0); fr <- v; while (length(fr)) { ch <- unique(E$to[E$from %in% fr]); ch <- setdiff(ch, out); out <- c(out, ch); fr <- ch }; out }
dag_paths <- function(E, X, Y) {
  adj <- function(v) unique(c(E$to[E$from == v], E$from[E$to == v]))
  res <- list()
  rec <- function(path) { v <- path[length(path)]; if (v == Y) { res[[length(res) + 1]] <<- path; return() }
    for (w in adj(v)) if (!w %in% path) rec(c(path, w)) }
  rec(X); res
}
dag_arrow <- function(E, a, b) any(E$from == a & E$to == b)   # TRUE if a -> b
dag_eval <- function(E, X, Y, Z) {
  P <- dag_paths(E, X, Y)
  lapply(P, function(p) {
    k <- length(p); fwd <- vapply(seq_len(k - 1), function(i) dag_arrow(E, p[i], p[i + 1]), TRUE)
    type <- if (all(fwd)) "causal" else if (!fwd[1]) "backdoor" else "noncausal"
    why <- character(0); open <- TRUE
    if (k > 2) for (i in 2:(k - 1)) {
      col <- fwd[i - 1] && !fwd[i]          # a -> v <- b
      v <- p[i]
      if (col) { if (!(v %in% Z || any(dag_desc(E, v) %in% Z))) { open <- FALSE; why <- c(why, sprintf("collider %s not conditioned on", v)) } else why <- c(why, sprintf("collider %s conditioned on → opens", v)) }
      else if (v %in% Z) { open <- FALSE; why <- c(why, sprintf("%s adjusted → blocks", v)) }
    }
    arrows <- paste0(p[1], paste0(vapply(seq_len(k - 1), function(i) paste0(if (fwd[i]) " → " else " ← ", p[i + 1]), ""), collapse = ""))
    list(path = p, str = arrows, type = type, open = open, why = why)
  })
}
dag_total <- function(E, X, Y) { P <- dag_paths(E, X, Y); s <- 0
  for (p in P) { fwd <- vapply(seq_len(length(p) - 1), function(i) dag_arrow(E, p[i], p[i + 1]), TRUE)
    if (all(fwd)) s <- s + prod(vapply(seq_len(length(p) - 1), function(i) E$b[E$from == p[i] & E$to == p[i + 1]], 0)) }
  s }
dag_valid <- function(E, X, Y, Z) {
  ev <- dag_eval(E, X, Y, Z)
  bad_open <- any(vapply(ev, function(e) e$type != "causal" && e$open, TRUE))
  causal_blocked <- any(vapply(ev, function(e) e$type == "causal" && !e$open, TRUE))
  desc <- intersect(Z, dag_desc(E, X))
  list(ok = !bad_open && !length(desc), bad_open = bad_open, desc = desc, causal_blocked = causal_blocked)
}
dag_minimal <- function(E, nodes, X, Y) {
  cand <- setdiff(nodes, c(X, Y, dag_desc(E, X)))
  for (k in 0:length(cand)) { sets <- if (k == 0) list(character(0)) else utils::combn(cand, k, simplify = FALSE)
    for (z in sets) if (dag_valid(E, X, Y, z)$ok) return(z) }
  NULL
}
dag_sim <- function(N, nodes, E, seed) {
  set.seed(seed); vals <- list(); left <- nodes
  while (length(left)) for (v in left) { pa <- dag_parents(E, v); if (all(pa %in% names(vals))) {
    mu <- if (length(pa)) Reduce(`+`, lapply(pa, function(p) E$b[E$from == p & E$to == v] * vals[[p]])) else 0
    vals[[v]] <- mu + rnorm(N); left <- setdiff(left, v) } }
  as.data.frame(vals)
}

# ---- Bradford Hill -------------------------------------------------------------
bh_crit <- data.frame(key = c("strength", "consistency", "specificity", "temporality", "gradient", "plausibility", "coherence", "experiment", "analogy"),
  en = c("Strength", "Consistency", "Specificity", "Temporality", "Biological gradient (dose–response)", "Plausibility", "Coherence", "Experiment", "Analogy"),
  ja = c("関連の強さ", "一貫性", "特異性", "時間性", "量反応関係", "もっともらしさ", "整合性", "実験", "類推"),
  def_en = c("A large association is harder to explain away by bias or confounding (though weak effects can be causal).",
             "The association recurs across samples, settings, measures and researchers.",
             "One cause leads to one specific effect. The weakest viewpoint: most causes in education have many effects.",
             "The cause comes before the effect. The one viewpoint nearly everyone treats as required.",
             "More exposure goes with more effect (e.g., more hours of juku, larger gains).",
             "A credible mechanism exists, given current theory.",
             "The causal reading fits what is already known (theory, other data, the nomological network).",
             "Changing the cause, ideally by random assignment, changes the effect.",
             "Similar causes are known to have similar effects."),
  def_ja = c("大きな関連は、バイアスや交絡で説明しにくい（ただし弱い効果でも因果的でありうる）。",
             "関連が、標本・状況・測定・研究者をこえて繰り返し見られる。",
             "1つの原因が1つの特定の結果をもたらす。最も弱い観点で、教育の原因の多くは多くの結果をもつ。",
             "原因が結果より先に起こる。ほぼ誰もが必須とみなす唯一の観点。",
             "原因への曝露が多いほど効果が大きい（例：塾の時間が長いほど伸びが大きい）。",
             "現在の理論から見て、信頼できるメカニズムがある。",
             "因果的な解釈が、既知のこと（理論、他のデータ、法則定立ネットワーク）と矛盾しない。",
             "原因を（理想的には無作為割り当てで）変えると、結果が変わる。",
             "似た原因が似た結果をもつことが知られている。"),
  design_en = c("Effect sizes, CIs; meta-analysis", "Replication; meta-analysis; invariance across groups", "Discriminant validity; MTMM",
                "Longitudinal design; CLPM vs RI-CLPM; Granger", "Regression with exposure dose; IRT for continuous exposure", "Theory; mechanism studies",
                "Nomological network (tab 7)", "RCTs, cluster RCTs (tab 12), natural experiments", "Findings in related constructs or domains"),
  design_ja = c("効果量・CI；メタ分析", "追試；メタ分析；集団間の不変性", "弁別的妥当性；MTMM", "縦断デザイン；CLPM と RI-CLPM；グレンジャー",
                "曝露量を入れた回帰", "理論；メカニズム研究", "法則定立ネットワーク（タブ7）", "RCT・クラスター RCT（タブ12）・自然実験", "関連する構成概念や領域での知見"),
  stringsAsFactors = FALSE)
bh_claims <- list(
  bully = list(en = "Bullying victimization causes school non-attendance (futōkō)", ja = "いじめ被害が不登校を引き起こす", r = c(2, 2, 1, 2, 2, 3, 3, 0, 2)),
  flca = list(en = "Classroom anxiety (FLCA) lowers L2 speaking performance", ja = "教室不安（FLCA）が L2 のスピーキング成績を下げる", r = c(2, 3, 1, 1, 2, 3, 3, 1, 2)),
  juku = list(en = "Juku attendance raises entrance-exam scores", ja = "塾通いが入試の得点を上げる", r = c(1, 2, 1, 2, 2, 2, 2, 0, 1)),
  abroad = list(en = "Short study abroad improves speaking self-efficacy", ja = "短期留学がスピーキングの自己効力感を高める", r = c(2, 2, 1, 3, 2, 3, 2, 1, 2)))

# ---- UI -------------------------------------------------------------------------
causal_ui <- function() {
  nav_panel(L("13 Causal reasoning", "13 因果推論"), value = "t13",
    navset_card_tab(id = "causal_sub",
      nav_panel(L("DAG lab", "DAG 実験室"), value = "dag",
        layout_sidebar(sidebar = sidebar(width = 320,
            sel("dag_sc", L("Scenario", "シナリオ"), setNames(names(dag_sc), Lc(vapply(dag_sc, `[[`, "", "en"), vapply(dag_sc, `[[`, "", "ja")))),
            uiOutput("dag_story"),
            uiOutput("dag_adj_ui"),
            sliderInput("dag_n", L("Simulated students", "シミュレーションの学生数"), 100, 5000, 1000, step = 100),
            actionButton("dag_new", L("New sample", "新しい標本"), class = "btn-sm"),
            P("A directed acyclic graph (DAG) writes your causal assumptions down. The back-door criterion then says which variables to adjust for: block every non-causal path from X to Y, and do not adjust for anything X causes.",
              "有向非巡回グラフ（DAG）は、因果についての仮定を書き出したものである。バックドア基準は、どの変数を統制すべきかを教えてくれる：X から Y への非因果的な経路をすべてふさぎ、X が引き起こすものは統制しない。", cls = "small-note")),
          layout_columns(col_widths = c(7, 5),
            card(plotlyOutput("dag_plot", height = "380px"), uiOutput("dag_verdict")),
            card(card_header(L("Every path from X to Y", "X から Y へのすべての経路")), uiOutput("dag_paths"))),
          layout_columns(col_widths = c(7, 5),
            card(card_header(L("What the regression says, by adjustment set", "統制する変数ごとの回帰の答え")), plotlyOutput("dag_est", height = "260px")),
            card(card_header(L("Write it down", "書き出す")), uiOutput("dag_code"))))),
      nav_panel(L("Bradford Hill", "ブラッドフォード・ヒル"), value = "bh",
        layout_sidebar(sidebar = sidebar(width = 330,
            sel("bh_claim", L("Causal claim", "因果的な主張"), setNames(names(bh_claims), Lc(vapply(bh_claims, `[[`, "", "en"), vapply(bh_claims, `[[`, "", "ja")))),
            P("Rate how well the evidence meets each viewpoint (0 = no evidence, 3 = strong). Starting values are the instructor's provisional ratings, there to be argued with.",
              "それぞれの観点を証拠がどれくらい満たしているかを評定しよう（0 = 証拠なし、3 = 強い）。初期値は教員の暫定的な評定で、議論のためのものである。", cls = "small-note"),
            uiOutput("bh_sliders")),
          layout_columns(col_widths = c(6, 6),
            card(plotlyOutput("bh_radar", height = "400px"), uiOutput("bh_summary")),
            card(card_header(L("The nine viewpoints (Hill, 1965)", "9つの観点（Hill, 1965）")), uiOutput("bh_table"))),
          PB("Hill called these 'viewpoints', not criteria, and wrote that none of them is a sine qua non. Which of the nine can a cross-sectional survey of Japanese university students ever provide?",
             "Hill はこれらを基準ではなく「観点」と呼び、どれも必要不可欠ではないと書いた。日本の大学生を対象にした横断調査で、9つのうちどれを提供できるだろうか。"))),
      dm_ui(),
      rm_ui(),
      tc_ui(),
      nav_panel(L("CLPM vs within-person", "CLPM と個人内"), value = "clpm",
        layout_sidebar(sidebar = sidebar(width = 320,
            sliderInput("cl_n", L("Students", "学生数"), 100, 1500, 400, step = 50),
            sliderInput("cl_t", L("Waves", "測定回数"), 3, 8, 4, step = 1),
            sliderInput("cl_trait", L("Share of variance that is stable trait", "安定した特性の分散の割合"), 0, .8, .5, step = .05),
            sliderInput("cl_rb", L("Trait correlation, FLCA × S-SE (between people)", "特性の相関 FLCA × S-SE（個人間）"), -.9, .9, -.6, step = .05),
            sliderInput("cl_xy", L("True within-person effect: FLCA(t−1) → S-SE(t)", "真の個人内効果：FLCA(t−1) → S-SE(t)"), -.4, .4, 0, step = .05),
            sliderInput("cl_yx", L("True within-person effect: S-SE(t−1) → FLCA(t)", "真の個人内効果：S-SE(t−1) → FLCA(t)"), -.4, .4, 0, step = .05),
            sliderInput("cl_ar", L("Within-person stability (autoregression)", "個人内の安定性（自己回帰）"), 0, .8, .3, step = .05),
            actionButton("cl_new", L("New sample", "新しい標本"), class = "btn-sm")),
          layout_columns(col_widths = c(6, 6),
            card(card_header(L("Cross-lagged estimates vs the truth", "交差遅延の推定値と真値")), plotlyOutput("cl_est", height = "320px"), uiOutput("cl_text")),
            card(card_header(L("Six students over time", "6人の学生の推移")), plotlyOutput("cl_spag", height = "320px"))),
          card(card_header(L("Fit the real RI-CLPM in R", "R で本物の RI-CLPM を当てはめる")), uiOutput("cl_code")))),
      nav_panel(L("Granger causality", "グレンジャー因果"), value = "granger",
        layout_sidebar(sidebar = sidebar(width = 320,
            sliderInput("gr_T", L("Days in one learner's diary", "1人の学習者の日誌の日数"), 30, 300, 90, step = 10),
            sliderInput("gr_xy", L("Anxiety yesterday → practice today", "昨日の不安 → 今日の練習"), -.6, .6, -.3, step = .05),
            sliderInput("gr_yx", L("Practice yesterday → anxiety today", "昨日の練習 → 今日の不安"), -.6, .6, 0, step = .05),
            sliderInput("gr_z", L("Hidden driver (exam weeks) strength", "隠れた要因（試験週）の強さ"), 0, 1.5, 0, step = .1),
            radioButtons("gr_p", L("Lags tested", "検定する遅れ"), c(1, 2, 3), 2, inline = TRUE),
            actionButton("gr_new", L("New diary", "新しい日誌"), class = "btn-sm")),
          card(plotlyOutput("gr_plot", height = "300px")),
          layout_columns(col_widths = c(6, 6),
            card(card_header(L("Does one series help predict the other?", "一方の系列は他方の予測に役立つか")), tableOutput("gr_tab"), uiOutput("gr_text")),
            card(card_header(L("What Granger causality is, and is not", "グレンジャー因果とは何か、何でないか")),
              P("X 'Granger-causes' Y if past values of X improve the prediction of Y beyond Y's own past (Granger, 1969). It is a statement about predictive precedence in time, not about intervention. A hidden driver that hits X before Y (exam weeks raise anxiety today and cut practice tomorrow) produces Granger causality with no causal link at all: try the slider.",
                "X が Y を「グレンジャー因果する」とは、Y 自身の過去に加えて X の過去を使うと Y の予測がよくなることである（Granger, 1969）。これは時間的な予測の先行性についての主張であり、介入についての主張ではない。X に Y より先に影響する隠れた要因（試験週は今日の不安を上げ、明日の練習を減らす）があれば、因果関係がなくてもグレンジャー因果が生じる。スライダーで試してみよう。"),
              P("This is P-technique territory in Cattell's Data Box (tab 3): one person, many occasions.", "これはキャッテルのデータボックス（タブ3）の P 技法の領域である：1人、多数の機会。", cls = "small-note"))))),
      nav_panel(L("Monty Hall", "モンティ・ホール"), value = "monty",
        layout_columns(col_widths = c(5, 7),
          card(card_header(L("Play", "遊ぶ")), uiOutput("mh_game"), uiOutput("mh_tally")),
          card(card_header(L("Simulate many games", "何回も試行する")),
            layout_columns(col_widths = c(4, 4, 4),
              sliderInput("mh_n", L("Games", "回数"), 50, 5000, 1000, step = 50),
              sliderInput("mh_doors", L("Doors", "ドアの数"), 3, 10, 3, step = 1),
              radioButtons("mh_var", L("Host", "司会者"), choiceNames = list(L("knows (classic)", "知っている（通常）"), L("opens at random (“Monty Fall”)", "ランダムに開ける（モンティ・フォール）")), choiceValues = c("knows", "random"))),
            plotlyOutput("mh_plot", height = "300px"), uiOutput("mh_text"))),
        card(card_header(L("Why switching wins, and what it has to do with DAGs", "なぜ乗り換えると勝つのか、DAG と何の関係があるのか")),
          layout_columns(col_widths = c(6, 6),
            P("Your first pick is right with probability 1/3, and nothing the host does changes that. Because the host knows where the car is and must open a goat door, the remaining 2/3 collapses onto the one closed door you did not pick. With n doors, switching wins (n − 1)/n of the time.",
              "最初の選択が当たる確率は 1/3 で、司会者が何をしてもそれは変わらない。司会者は車の場所を知っていて、ヤギのドアを開けなければならないので、残りの 2/3 はあなたが選ばなかった閉じたドア1つに集まる。ドアが n 枚なら、乗り換えると (n − 1)/n の確率で勝つ。"),
            P("In DAG terms, the door the host opens is a collider: Your pick → Host's door ← Car location. Your pick and the car's location are independent, but once you condition on the host's door they become dependent, which is exactly the collider bias in the DAG lab. If the host opens a door at random and happens to show a goat ('Monty Fall'), the arrow from the car disappears and switching no longer helps: same observation, different data-generating process (Pearl & Mackenzie, 2018).",
              "DAG で言えば、司会者が開けるドアは合流点である：あなたの選択 → 司会者のドア ← 車の位置。あなたの選択と車の位置は独立だが、司会者のドアを条件づけると従属になる。これは DAG 実験室の合流点バイアスそのものである。司会者がランダムにドアを開けてたまたまヤギが出た場合（モンティ・フォール）、車からの矢印は消え、乗り換えても得にならない。観察は同じでも、データ生成過程が違うのである（Pearl & Mackenzie, 2018）。"))))
    ))
}

# ---- Server ---------------------------------------------------------------------
causal_server <- function(input, output, session, tt, lg) {
  # ======================= DAG lab =======================
  sc <- reactive(dag_sc[[input$dag_sc %||% "flca"]])
  nm <- function(s, v) { i <- match(v, s$nodes$id); tt(s$nodes$en[i], s$nodes$ja[i]) }
  output$dag_story <- renderUI({ s <- sc(); div(class = "prompt", P(s$story_en, s$story_ja)) })
  output$dag_adj_ui <- renderUI({
    s <- sc(); others <- setdiff(s$nodes$id, c(s$X, s$Y))
    cb("dag_adj", L(sprintf("Adjust for (X = %s, Y = %s)", s$X, s$Y), sprintf("統制する変数（X = %s、Y = %s）", s$X, s$Y)),
       others, s$nodes$en[match(others, s$nodes$id)], s$nodes$ja[match(others, s$nodes$id)], selected = character(0))
  })
  Z <- reactive({ s <- sc(); intersect(input$dag_adj %||% character(0), s$nodes$id) })
  ev <- reactive({ s <- sc(); dag_eval(s$edges, s$X, s$Y, Z()) })
  dseed <- reactiveVal(1); observeEvent(input$dag_new, dseed(dseed() + 1))
  dsim <- reactive({ s <- sc(); dag_sim(input$dag_n %||% 1000, s$nodes$id, s$edges, dseed()) })

  output$dag_plot <- renderPlotly({
    s <- sc(); N <- s$nodes; E <- s$edges; z <- Z(); e <- ev()
    open_edges <- unique(unlist(lapply(e, function(p) if (p$open && p$type != "causal") lapply(seq_len(length(p$path) - 1), function(i) paste(sort(p$path[i:(i + 1)]), collapse = "|")))))
    col <- ifelse(N$id == s$X, pal$blue, ifelse(N$id == s$Y, pal$red, ifelse(N$id %in% z, "#1d2230", "#8b93a5")))
    ann <- lapply(seq_len(nrow(E)), function(i) { a <- N[N$id == E$from[i], ]; b <- N[N$id == E$to[i], ]
      key <- paste(sort(c(E$from[i], E$to[i])), collapse = "|"); isopen <- key %in% open_edges
      list(x = b$x, y = b$y, ax = a$x, ay = a$y, xref = "x", yref = "y", axref = "x", ayref = "y", showarrow = TRUE, arrowhead = 3, arrowsize = 1.3,
           arrowwidth = if (isopen) 3.5 else 2, arrowcolor = if (isopen) pal$gold else "#7b7f8a", standoff = 30, startstandoff = 30, text = "") })
    lab <- vapply(seq_len(nrow(N)), function(i) tt(N$en[i], N$ja[i], "<br>"), "")
    eb <- vapply(seq_len(nrow(E)), function(i) { a <- N[N$id == E$from[i], ]; b <- N[N$id == E$to[i], ]; c((a$x + b$x) / 2, (a$y + b$y) / 2, E$b[i]) }, numeric(3))
    plot_ly() |>
      add_markers(x = N$x, y = N$y, marker = list(size = 52, color = col, symbol = ifelse(N$id %in% z, "square", "circle"), line = list(color = "#fff", width = 2)),
                  text = N$id, hoverinfo = "none", showlegend = FALSE) |>
      add_text(x = N$x, y = N$y, text = N$id, textfont = list(color = "#fff", size = 11), hoverinfo = "none", showlegend = FALSE) |>
      add_text(x = N$x, y = N$y - .28, text = lab, textfont = list(size = 10, color = "#454b5a"), hoverinfo = "none", showlegend = FALSE) |>
      add_text(x = eb[1, ], y = eb[2, ] + .08, text = sprintf("%+.2f", eb[3, ]), textfont = list(size = 10, color = "#7b7f8a", family = "IBM Plex Mono"), hoverinfo = "none", showlegend = FALSE) |>
      layout(annotations = ann, xaxis = list(visible = FALSE, range = c(-1.7, 1.7)), yaxis = list(visible = FALSE, range = c(-1.6, 1.35)), margin = list(l = 0, r = 0, t = 0, b = 0)) |> pl_clean()
  })
  output$dag_paths <- renderUI({
    e <- ev()
    tagList(lapply(e, function(p) {
      cls <- if (p$type == "causal") (if (p$open) "path-causal" else "path-blocked") else if (p$open) "path-bad" else "path-blocked"
      tlab <- switch(p$type, causal = L("causal", "因果的"), backdoor = L("back-door", "バックドア"), noncausal = L("non-causal", "非因果的"))
      div(class = paste("path-row", cls), span(class = "path-str", p$str), span(class = "path-type", tlab, " · ", if (p$open) L("open", "開いている") else L("blocked", "ふさがっている")),
          if (length(p$why)) div(class = "small-note", paste(p$why, collapse = "; ")))
    }), P("Gold arrows in the graph mark open non-causal paths: these bias the estimate.", "グラフの金色の矢印は、開いている非因果的な経路を示す。これが推定値を偏らせる。", cls = "small-note"))
  })
  output$dag_verdict <- renderUI({
    s <- sc(); v <- dag_valid(s$edges, s$X, s$Y, Z()); m <- dag_minimal(s$edges, s$nodes$id, s$X, s$Y)
    ms <- if (is.null(m)) "—" else if (!length(m)) "{ }" else paste0("{", paste(m, collapse = ", "), "}")
    if (v$ok) div(class = "verdict good", L(sprintf("Valid adjustment set: the coefficient on %s estimates its total causal effect. Minimal set: %s.", s$X, ms),
                                            sprintf("妥当な統制変数の組：%s の係数は総因果効果を推定する。最小の組：%s。", s$X, ms)))
    else div(class = "verdict bad", tagList(
      if (v$bad_open) L("A non-causal path is still open: confounding or collider bias. ", "非因果的な経路がまだ開いている：交絡または合流点バイアス。") else NULL,
      if (length(v$desc)) L(sprintf("You adjusted for %s, which %s causes (overcontrol or collider bias). ", paste(v$desc, collapse = ", "), s$X),
                            sprintf("%s が引き起こす %s を統制している（過剰統制または合流点バイアス）。", s$X, paste(v$desc, collapse = ", "))) else NULL,
      L(sprintf("Try the minimal set %s.", ms), sprintf("最小の組 %s を試そう。", ms))))
  })
  output$dag_est <- renderPlotly({
    s <- sc(); d <- dsim(); truth <- dag_total(s$edges, s$X, s$Y)
    m <- dag_minimal(s$edges, s$nodes$id, s$X, s$Y) %||% character(0)
    allz <- setdiff(s$nodes$id, c(s$X, s$Y))
    sets <- list(none = character(0), yours = Z(), minimal = m, all = allz)
    lab <- c(tt("No adjustment", "統制なし"), tt("Your set", "あなたの組"), tt("Minimal valid set", "最小の妥当な組"), tt("Adjust for everything", "すべて統制"))
    est <- vapply(sets, function(z) { f <- stats::reformulate(c(s$X, z), s$Y); stats::coef(stats::lm(f, data = d))[s$X] }, 0)
    ci <- vapply(sets, function(z) { f <- stats::reformulate(c(s$X, z), s$Y); stats::confint(stats::lm(f, data = d))[s$X, ] }, numeric(2))
    ok <- vapply(sets, function(z) dag_valid(s$edges, s$X, s$Y, z)$ok, TRUE)
    lab <- paste0(lab, "<br><span style='font-size:10px'>{", vapply(sets, paste, "", collapse = ", "), "}</span>")
    plot_ly(x = est, y = factor(lab, levels = rev(lab)), type = "scatter", mode = "markers", marker = list(size = 13, color = ifelse(ok, pal$green, pal$red)),
            error_x = list(type = "data", symmetric = FALSE, array = ci[2, ] - est, arrayminus = est - ci[1, ], color = "#454b5a"), hoverinfo = "x", showlegend = FALSE) |>
      layout(shapes = list(list(type = "line", x0 = truth, x1 = truth, yref = "paper", y0 = 0, y1 = 1, line = list(color = pal$blue, dash = "dash", width = 2))),
             xaxis = list(title = tt(sprintf("coefficient on %s (true total effect = %.2f, dashed)", s$X, truth), sprintf("%s の係数（真の総効果 = %.2f、破線）", s$X, truth))),
             yaxis = list(title = "", categoryorder = "array", categoryarray = rev(lab)), margin = list(l = 10, r = 10, t = 10)) |> pl_clean()
  })
  output$dag_code <- renderUI({
    s <- sc(); E <- s$edges
    dg_txt <- paste0("dag {\n", paste0("  ", s$X, " [exposure]\n  ", s$Y, " [outcome]\n"), paste0("  ", E$from, " -> ", E$to, collapse = "\n"), "\n}")
    tagList(div(class = "mini-label", "dagitty (R or dagitty.net)"),
      code_box("library(dagitty)", sprintf("g <- dagitty('%s')", gsub("\n", " ", dg_txt)),
               "adjustmentSets(g, effect = \"total\")", "impliedConditionalIndependencies(g)   # testable with your data"),
      div(class = "mini-label", L("then estimate", "それから推定")),
      code_box(sprintf("lm(%s ~ %s, data = d)", s$Y, paste(c(s$X, Z()), collapse = " + "))),
      P("A DAG is an assumption, not a finding: its testable implications (conditional independencies) are how you check it against data (Rohrer, 2018).",
        "DAG は発見ではなく仮定である。検証可能な含意（条件つき独立性）を使ってデータと照らし合わせる（Rohrer, 2018）。", cls = "small-note"))
  })

  # ======================= Bradford Hill =======================
  output$bh_sliders <- renderUI({
    r <- bh_claims[[input$bh_claim %||% "bully"]]$r
    tagList(lapply(seq_len(nrow(bh_crit)), function(i) sliderInput(paste0("bh_", bh_crit$key[i]), L(bh_crit$en[i], bh_crit$ja[i]), 0, 3, r[i], step = 1, ticks = FALSE)))
  })
  bh_vals <- reactive(vapply(bh_crit$key, function(k) as.numeric(input[[paste0("bh_", k)]] %||% NA), 0))
  output$bh_radar <- renderPlotly({
    v <- bh_vals(); req(all(is.finite(v)))
    lab <- vapply(seq_len(nrow(bh_crit)), function(i) tt(bh_crit$en[i], bh_crit$ja[i], "<br>"), "")
    plot_ly(type = "scatterpolar", mode = "lines+markers", r = c(v, v[1]), theta = c(lab, lab[1]), fill = "toself", fillcolor = "rgba(18,135,122,.22)",
            line = list(color = pal$blue, width = 2), marker = list(size = 7, color = ifelse(c(v, v[1]) == 0, pal$red, pal$blue)), hoverinfo = "r+theta") |>
      layout(polar = list(radialaxis = list(range = c(0, 3), dtick = 1, tickfont = list(size = 9)), angularaxis = list(tickfont = list(size = 10))),
             showlegend = FALSE, margin = list(l = 95, r = 95, t = 30, b = 30)) |> pl_clean()
  })
  output$bh_summary <- renderUI({
    v <- bh_vals(); req(all(is.finite(v)))
    tagList(
      div(class = "stat-row",
        div(class = "stat", div(class = "stat-v", sprintf("%d / 27", sum(v))), div(class = "stat-l", L("total (not a probability)", "合計（確率ではない）"))),
        div(class = "stat", div(class = paste("stat-v", if (v[4] == 0) "bad"), c("0", "1", "2", "3")[v[4] + 1]), div(class = "stat-l", L("temporality", "時間性")))),
      if (v[4] == 0) div(class = "verdict bad", L("Without evidence that the cause comes first, the causal claim cannot stand.", "原因が先に起こるという証拠がなければ、因果的な主張は成り立たない。")) else NULL,
      if (v[8] == 0) P("No experimental evidence: the strongest remaining design is often a longitudinal or natural-experiment study (see CLPM and the DAG lab).",
                       "実験的な証拠がない。残る最も強いデザインは、縦断研究や自然実験であることが多い（CLPM と DAG 実験室を参照）。", cls = "small-note") else NULL,
      P("Summing the scores is only for discussion. Hill (1965) warned against using the viewpoints as a checklist; modern epidemiology treats only temporality as necessary (Rothman & Greenland, 2005).",
        "点数の合計は議論のためだけのものである。Hill (1965) は観点をチェックリストとして使うことを戒めた。現代の疫学では、必須とされるのは時間性だけである（Rothman & Greenland, 2005）。", cls = "small-note"))
  })
  output$bh_table <- renderUI({
    v <- bh_vals()
    div(class = "table-scroll", tags$table(class = "table table-sm bh-table",
      tags$thead(tags$tr(tags$th(L("Viewpoint", "観点")), tags$th(L("What it asks", "問うこと")), tags$th(L("Evidence that speaks to it", "それに答える証拠")))),
      tags$tbody(lapply(seq_len(nrow(bh_crit)), function(i) tags$tr(class = if (is.finite(v[i]) && v[i] == 0) "bh-zero" else NULL,
        tags$td(tags$b(L(bh_crit$en[i], bh_crit$ja[i]))), tags$td(L(bh_crit$def_en[i], bh_crit$def_ja[i])), tags$td(L(bh_crit$design_en[i], bh_crit$design_ja[i])))))))
  })

  # ======================= CLPM =======================
  cseed <- reactiveVal(1); observeEvent(input$cl_new, cseed(cseed() + 1))
  cl_dat <- reactive({
    set.seed(cseed()); N <- input$cl_n %||% 400; Tt <- input$cl_t %||% 4
    tr <- input$cl_trait %||% .5; rb <- input$cl_rb %||% -.6; ar <- input$cl_ar %||% .3; cxy <- input$cl_xy %||% 0; cyx <- input$cl_yx %||% 0
    z1 <- rnorm(N); z2 <- rnorm(N); Bx <- sqrt(tr) * z1; By <- sqrt(tr) * (rb * z1 + sqrt(1 - rb^2) * z2)
    wx <- wy <- matrix(0, N, Tt); s <- sqrt(1 - tr)
    wx[, 1] <- rnorm(N, 0, s); wy[, 1] <- rnorm(N, 0, s)
    for (t in 2:Tt) {
      wx[, t] <- ar * wx[, t - 1] + cyx * wy[, t - 1] + rnorm(N, 0, s * sqrt(max(.05, 1 - ar^2 - cyx^2)))
      wy[, t] <- ar * wy[, t - 1] + cxy * wx[, t - 1] + rnorm(N, 0, s * sqrt(max(.05, 1 - ar^2 - cxy^2)))
    }
    list(x = 3 + .7 * (Bx + wx), y = 3.7 + .9 * (By + wy), N = N, Tt = Tt)
  })
  cl_fit <- reactive({
    d <- cl_dat(); Tt <- d$Tt
    long <- function(X, Y) do.call(rbind, lapply(2:Tt, function(t) data.frame(x = X[, t], y = Y[, t], xl = X[, t - 1], yl = Y[, t - 1])))
    sx <- sd(d$x); sy <- sd(d$y)
    zx <- d$x / sx; zy <- d$y / sy
    L1 <- long(zx, zy)
    cx <- zx - rowMeans(zx); cy <- zy - rowMeans(zy); L2 <- long(cx, cy)
    co <- function(L) c(xy = unname(stats::coef(stats::lm(y ~ yl + xl, L))["xl"]), yx = unname(stats::coef(stats::lm(x ~ xl + yl, L))["yl"]))
    se <- function(L) c(xy = summary(stats::lm(y ~ yl + xl, L))$coefficients["xl", 2], yx = summary(stats::lm(x ~ xl + yl, L))$coefficients["yl", 2])
    list(clpm = co(L1), clpm_se = se(L1), within = co(L2), within_se = se(L2), rB = stats::cor(rowMeans(d$x), rowMeans(d$y)))
  })
  output$cl_est <- renderPlotly({
    f <- cl_fit(); tx <- c(input$cl_xy %||% 0, input$cl_yx %||% 0)
    lab <- c(tt("FLCA → S-SE", "FLCA → S-SE"), tt("S-SE → FLCA", "S-SE → FLCA"))
    plot_ly() |>
      add_bars(x = lab, y = f$clpm, name = "CLPM", marker = list(color = pal$red), error_y = list(array = 1.96 * f$clpm_se, color = "#454b5a")) |>
      add_bars(x = lab, y = f$within, name = tt("Within-person (RI-CLPM logic)", "個人内（RI-CLPM の考え方）"), marker = list(color = pal$blue), error_y = list(array = 1.96 * f$within_se, color = "#454b5a")) |>
      add_markers(x = lab, y = tx, name = tt("True within-person effect", "真の個人内効果"), marker = list(symbol = "line-ew-open", size = 40, color = "#1d2230", line = list(width = 3))) |>
      layout(barmode = "group", yaxis = list(title = tt("standardized cross-lagged coefficient", "標準化交差遅延係数"), zeroline = TRUE), legend = list(orientation = "h", y = -.2)) |> pl_clean()
  })
  output$cl_text <- renderUI({
    f <- cl_fit()
    tagList(P(sprintf("Between-person correlation of person means: r = %.2f. When stable traits are correlated, the CLPM mixes between-person differences into its cross-lagged paths and can 'find' effects that do not exist within anyone (Hamaker, Kuiper & Grasman, 2015). Set both true effects to 0, raise the trait share, and watch the red bars move away from zero.", f$rB),
                sprintf("個人平均の個人間相関：r = %.2f。安定した特性が相関していると、CLPM は個人間の違いを交差遅延の経路に混ぜてしまい、誰の中にも存在しない効果を「見つけて」しまうことがある（Hamaker, Kuiper & Grasman, 2015）。2つの真の効果を 0 にし、特性の割合を上げて、赤い棒が 0 から離れていくのを見よう。", f$rB)),
      P("The blue bars use person-mean centring, which removes the stable traits as the RI-CLPM's random intercepts do. With few waves it carries a small bias (Nickell bias), so fit the real RI-CLPM with the lavaan code below.",
        "青い棒は個人平均で中心化しており、RI-CLPM のランダム切片と同じように安定した特性を取り除いている。測定回数が少ないと小さなバイアス（ニッケル・バイアス）が残るので、下の lavaan のコードで本物の RI-CLPM を当てはめよう。", cls = "small-note"))
  })
  output$cl_spag <- renderPlotly({
    d <- cl_dat(); p <- plot_ly(); cols <- c(pal$blue, pal$red, pal$green, pal$gold, pal$purple, pal$teal)
    for (i in 1:6) {
      p <- p |> add_lines(x = seq_len(d$Tt), y = d$x[i, ], line = list(color = cols[i], width = 2), name = sprintf("#%d FLCA", i), legendgroup = i, showlegend = FALSE) |>
        add_lines(x = seq_len(d$Tt), y = d$y[i, ], line = list(color = cols[i], width = 2, dash = "dot"), name = sprintf("#%d S-SE", i), legendgroup = i, showlegend = FALSE)
    }
    p |> layout(xaxis = list(title = tt("wave", "測定回"), dtick = 1), yaxis = list(title = tt("score (solid = FLCA, dotted = S-SE)", "得点（実線 = FLCA、点線 = S-SE）"))) |> pl_clean()
  })
  output$cl_code <- renderUI({
    Tt <- input$cl_t %||% 4; w <- seq_len(Tt)
    tagList(code_box(c("library(lavaan)   # RI-CLPM (Hamaker et al., 2015; Mulder & Hamaker, 2021)",
      "riclpm <- '",
      sprintf("  RIx =~ %s", paste(sprintf("1*x%d", w), collapse = " + ")),
      sprintf("  RIy =~ %s", paste(sprintf("1*y%d", w), collapse = " + ")),
      paste0(sprintf("  wx%d =~ 1*x%d; wy%d =~ 1*y%d", w, w, w, w), collapse = "\n"),
      paste0(sprintf("  wx%d ~ wx%d + wy%d; wy%d ~ wy%d + wx%d", w[-1], w[-length(w)], w[-length(w)], w[-1], w[-length(w)], w[-length(w)]), collapse = "\n"),
      "  wx1 ~~ wy1", paste0(sprintf("  wx%d ~~ wy%d", w[-1], w[-1]), collapse = "\n"),
      "  RIx ~~ RIx; RIy ~~ RIy; RIx ~~ RIy",
      paste0(sprintf("  x%d ~~ 0*x%d; y%d ~~ 0*y%d", w, w, w, w), collapse = "\n"),
      "'", "fit <- lavaan(riclpm, data = d, meanstructure = TRUE, int.ov.free = TRUE, auto.var = TRUE, auto.fix.first = FALSE)",
      "summary(fit, standardized = TRUE)")),
      P("Variables x1…xT and y1…yT are FLCA and S-SE at each wave (wide format). Remove the RI lines to get the traditional CLPM and compare the two fits.",
        "x1…xT と y1…yT は各測定回の FLCA と S-SE（ワイド形式）。RI の行を消すと従来の CLPM になるので、2つの当てはめを比べよう。", cls = "small-note"))
  })

  # ======================= Granger =======================
  gseed <- reactiveVal(1); observeEvent(input$gr_new, gseed(gseed() + 1))
  gr_dat <- reactive({
    set.seed(gseed()); Tn <- (input$gr_T %||% 90) + 20
    a <- .5; c0 <- .5; d <- input$gr_xy %||% -.3; b <- input$gr_yx %||% 0; zs <- input$gr_z %||% 0
    z <- as.numeric(stats::filter(rnorm(Tn), .7, method = "recursive"))   # exam-week stress, persistent
    x <- y <- numeric(Tn)
    for (t in 3:Tn) {
      x[t] <- a * x[t - 1] + b * y[t - 1] + zs * z[t] + rnorm(1)
      y[t] <- c0 * y[t - 1] + d * x[t - 1] - zs * z[t - 1] + rnorm(1)
    }
    keep <- 21:Tn
    data.frame(day = seq_along(keep), anx = 3 + .4 * x[keep], prac = pmax(0, 30 + 8 * y[keep]))
  })
  gr_test <- function(to, from, d, p) {
    n <- nrow(d); lag <- function(v, k) c(rep(NA, k), v[seq_len(n - k)])
    Y <- d[[to]]; Xs <- d[[from]]
    D <- data.frame(Y = Y); for (k in seq_len(p)) { D[[paste0("y", k)]] <- lag(Y, k); D[[paste0("x", k)]] <- lag(Xs, k) }
    D <- D[stats::complete.cases(D), ]
    r <- stats::lm(stats::reformulate(paste0("y", seq_len(p)), "Y"), D); u <- stats::lm(stats::reformulate(c(paste0("y", seq_len(p)), paste0("x", seq_len(p))), "Y"), D)
    a <- stats::anova(r, u); c(F = a$F[2], df1 = a$Df[2], df2 = a$Res.Df[2], p = a$`Pr(>F)`[2])
  }
  output$gr_plot <- renderPlotly({
    d <- gr_dat()
    plot_ly(d, x = ~day) |>
      add_lines(y = ~anx, name = tt("Anxiety (1–5)", "不安（1〜5）"), line = list(color = pal$red, width = 2)) |>
      add_lines(y = ~prac, name = tt("Speaking practice (min)", "スピーキング練習（分）"), yaxis = "y2", line = list(color = pal$blue, width = 2)) |>
      layout(yaxis = list(title = tt("anxiety", "不安")), yaxis2 = list(overlaying = "y", side = "right", title = tt("minutes", "分"), showgrid = FALSE),
             xaxis = list(title = tt("day", "日")), legend = list(orientation = "h", y = -.2), margin = list(r = 50)) |> pl_clean()
  })
  output$gr_tab <- renderTable({
    d <- gr_dat(); p <- as.integer(input$gr_p %||% 2)
    a <- gr_test("prac", "anx", d, p); b <- gr_test("anx", "prac", d, p)
    data.frame(check.names = FALSE, h = c(tt("anxiety → practice", "不安 → 練習"), tt("practice → anxiety", "練習 → 不安")),
               F = sprintf("F(%d, %d) = %.2f", c(a["df1"], b["df1"]), c(a["df2"], b["df2"]), c(a["F"], b["F"])),
               p = vapply(c(a["p"], b["p"]), function(v) if (v < .001) "< .001" else sprintf("%.3f", v), "")) |>
      setNames(c(tt("Does the past of … help predict …?", "…の過去は…の予測に役立つか"), "F", "p"))
  }, align = "lrr")
  output$gr_text <- renderUI({
    zs <- input$gr_z %||% 0; tx <- c(input$gr_xy %||% 0, input$gr_yx %||% 0)
    P(sprintf("True lagged effects in this simulation: anxiety → practice = %.2f, practice → anxiety = %.2f; hidden driver strength = %.1f.", tx[1], tx[2], zs),
      sprintf("このシミュレーションの真の遅延効果：不安 → 練習 = %.2f、練習 → 不安 = %.2f；隠れた要因の強さ = %.1f。", tx[1], tx[2], zs), cls = "small-note")
  })

  # ======================= Monty Hall =======================
  mh <- reactiveValues(stage = "pick", car = sample(3, 1), pick = NA, open = NA, final = NA, stay = c(0, 0), sw = c(0, 0))
  observeEvent(input$mh_click, {
    k <- as.integer(input$mh_click$door)
    if (mh$stage == "pick") {
      mh$pick <- k; cand <- setdiff(1:3, c(k, mh$car)); mh$open <- if (length(cand) == 1) cand else sample(cand, 1); mh$stage <- "decide"
    } else if (mh$stage == "decide" && k != mh$open) {
      mh$final <- k; win <- k == mh$car
      if (k == mh$pick) mh$stay <- mh$stay + c(win, 1) else mh$sw <- mh$sw + c(win, 1)
      mh$stage <- "done"
    }
  })
  observeEvent(input$mh_again, { mh$car <- sample(3, 1); mh$pick <- NA; mh$open <- NA; mh$final <- NA; mh$stage <- "pick" })
  output$mh_game <- renderUI({
    st <- mh$stage
    doors <- lapply(1:3, function(k) {
      face <- if (st == "done" || (!is.na(mh$open) && k == mh$open)) (if (k == mh$car) "🚗" else "🐐") else "🚪"
      cls <- paste("mh-door", if (!is.na(mh$pick) && k == mh$pick) "picked", if (!is.na(mh$final) && k == mh$final) "final", if (!is.na(mh$open) && k == mh$open) "opened")
      tags$button(class = cls, onclick = sprintf("Shiny.setInputValue('mh_click', {door: %d, t: Date.now()}, {priority: 'event'})", k),
                  div(class = "mh-face", face), div(class = "mh-num", k))
    })
    msg <- switch(st,
      pick = L("Pick a door.", "ドアを選ぼう。"),
      decide = L(sprintf("The host opens door %d: a goat. Stay with door %d, or switch?", mh$open, mh$pick), sprintf("司会者がドア %d を開けた：ヤギ。ドア %d のままにする？それとも乗り換える？", mh$open, mh$pick)),
      done = if (mh$final == mh$car) L(sprintf("Car! You %s.", if (mh$final == mh$pick) "stayed" else "switched"), sprintf("車だ！ あなたは%s。", if (mh$final == mh$pick) "そのままにした" else "乗り換えた"))
             else L(sprintf("Goat. You %s.", if (mh$final == mh$pick) "stayed" else "switched"), sprintf("ヤギ。あなたは%s。", if (mh$final == mh$pick) "そのままにした" else "乗り換えた")))
    tagList(div(class = "mh-doors", doors), p(class = "mh-msg", msg),
            if (st == "done") actionButton("mh_again", L("Play again", "もう一度"), class = "btn-sm btn-primary") else NULL)
  })
  output$mh_tally <- renderUI({
    f <- function(v) if (v[2] == 0) "—" else sprintf("%d / %d (%.0f%%)", v[1], v[2], 100 * v[1] / v[2])
    div(class = "stat-row",
      div(class = "stat", div(class = "stat-v", f(mh$stay)), div(class = "stat-l", L("your wins when staying", "そのままにしたときの勝ち"))),
      div(class = "stat", div(class = "stat-v", f(mh$sw)), div(class = "stat-l", L("your wins when switching", "乗り換えたときの勝ち"))))
  })
  mh_sim <- reactive({
    n <- input$mh_n %||% 1000; D <- input$mh_doors %||% 3; v <- input$mh_var %||% "knows"
    set.seed(11); car <- sample(D, n, TRUE); pick <- sample(D, n, TRUE)
    if (v == "knows") { stay <- car == pick; sw <- car != pick; keep <- rep(TRUE, n) }
    else {   # host opens D-2 random doors among the others; keep games where only goats were shown
      shown_car <- vapply(seq_len(n), function(i) { others <- setdiff(seq_len(D), pick[i]); opened <- if (D > 2) sample(others, D - 2) else integer(0); car[i] %in% opened }, TRUE)
      keep <- !shown_car; stay <- car == pick
      sw <- vapply(seq_len(n), function(i) { others <- setdiff(seq_len(D), pick[i]); !stay[i] }, TRUE)   # the one remaining closed door holds the car iff not the pick
    }
    stay <- stay[keep]; sw <- sw[keep]; k <- seq_along(stay)
    list(k = k, stay = cumsum(stay) / k, sw = cumsum(sw) / k, D = D, v = v, n = length(k))
  })
  output$mh_plot <- renderPlotly({
    s <- mh_sim(); th <- if (s$v == "knows") c(1 / s$D, (s$D - 1) / s$D) else c(.5, .5)
    plot_ly() |> add_lines(x = s$k, y = s$sw, name = tt("switch", "乗り換え"), line = list(color = pal$blue, width = 2.5)) |>
      add_lines(x = s$k, y = s$stay, name = tt("stay", "そのまま"), line = list(color = pal$red, width = 2.5)) |>
      add_lines(x = range(s$k), y = rep(th[2], 2), line = list(color = pal$blue, dash = "dot"), showlegend = FALSE) |>
      add_lines(x = range(s$k), y = rep(th[1], 2), line = list(color = pal$red, dash = "dot"), showlegend = FALSE) |>
      layout(yaxis = list(range = c(0, 1), title = tt("running share of wins", "勝ちの累積割合"), tickformat = ".0%"),
             xaxis = list(title = tt("games", "回"), type = "log"), legend = list(orientation = "h", y = -.2)) |> pl_clean()
  })
  output$mh_text <- renderUI({
    s <- mh_sim()
    if (s$v == "knows") P(sprintf("With %d doors: stay wins %.1f%%, switch wins %.1f%% (theory %.1f%% vs %.1f%%).", s$D, 100 * tail(s$stay, 1), 100 * tail(s$sw, 1), 100 / s$D, 100 * (s$D - 1) / s$D),
                          sprintf("ドア %d 枚：そのままの勝ち %.1f%%、乗り換えの勝ち %.1f%%（理論値 %.1f%% と %.1f%%）。", s$D, 100 * tail(s$stay, 1), 100 * tail(s$sw, 1), 100 / s$D, 100 * (s$D - 1) / s$D), cls = "small-note")
    else P(sprintf("Random host, keeping only the %d games where no car was revealed: stay %.1f%%, switch %.1f%%. Both converge on 50%%.", s$n, 100 * tail(s$stay, 1), 100 * tail(s$sw, 1)),
           sprintf("ランダムな司会者で、車が見えなかった %d 回だけを残すと：そのまま %.1f%%、乗り換え %.1f%%。どちらも 50%% に近づく。", s$n, 100 * tail(s$stay, 1), 100 * tail(s$sw, 1)), cls = "small-note")
  })
}
