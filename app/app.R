# =============================================================================
#  Psychometric Planetarium  心理測定プラネタリウム
#  Companion app for "Basic / Advanced Study in Academic Ability and
#  Competency Design" (WNB23504 / WNB24054), Hiroshima University
#  Russell S. Kabir — Kabir Lab
#
#  Packages: shiny, bslib, plotly, MASS (all available for shinylive/webR).
#  Files in R/ are sourced automatically by Shiny; www/ holds the language
#  switch (lang.js) and styles. Bilingual helpers L(), P(), LI(), Lc() are in R/i18n.R.
# =============================================================================

library(shiny)
library(bslib)
library(plotly)

theme <- bs_theme(version = 5, primary = "#12877a", bg = "#fbf8f3", fg = "#1d2230",
                  base_font = font_collection("IBM Plex Sans", "Noto Sans JP", "system-ui", "sans-serif"),
                  heading_font = font_collection("Newsreader", "Georgia", "serif"))

# --------------------------------------------------------------------------- UI
ui <- page_navbar(
  title = tags$span(class = "brand", tags$span(class = "brand-mark", "✦"), " Psychometric Planetarium",
                    tags$span(class = "brand-jp", "心理測定プラネタリウム")),
  id = "nav",
  window_title = "Psychometric Planetarium | 心理測定プラネタリウム",
  theme = theme, fillable = FALSE,
  header = tags$head(
    tags$script(HTML("(function(){var l='both';try{l=localStorage.getItem('pp-lang')||'both';}catch(e){}document.documentElement.classList.add('lang-'+l);})();")),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Newsreader:ital,opsz,wght@0,6..72,400;0,6..72,500;0,6..72,600;1,6..72,400&family=IBM+Plex+Sans:wght@400;500;600&family=IBM+Plex+Mono:wght@400;500&family=Noto+Sans+JP:wght@400;500;600&display=swap"),
    tags$link(rel = "stylesheet", href = "style.css"),
    tags$script(src = "lang.js")),

  # ---- 0 Start -----------------------------------------------------------
  nav_panel(L("Start", "はじめに"), value = "t0",
    div(class = "home",
      div(class = "kicker", L("Academic Ability & Competency Design · Hiroshima University", "学力・コンピテンシーデザイン · 広島大学")),
      h1(span(class = "en", "Measurement, in ", tags$em("three"), " dimensions"), span(class = "ja", lang = "ja", "測定を、", tags$em("三次元"), "で")),
      P("Turn a correlation matrix, a national index or a test score around in your hands. Each tab is a model you can rotate, break and rebuild, from Cattell's data box to a validity-threat checklist.",
        "相関行列、全国的な指標、テストの得点を手に取って回してみよう。各タブは回転させ、壊し、組み立て直せるモデルです。キャッテルのデータボックスから妥当性脅威のチェックリストまで。", cls = "lede"),
      div(class = "cards", home_cards()),
    layout_columns(col_widths = c(7, 5),
      card(card_header(L("How this app fits the two courses", "授業との対応")),
        P("This app links three things: the indices that describe Japanese education (access, equality, progress), the difference between educational (edumetric) and psychometric measurement, and the 3D models psychometricians use to think about constructs, items, persons and occasions.",
          "このアプリは三つのことをつなぎます。日本の教育を表す指標（アクセス、平等、進歩）、教育測定（エデュメトリック）と心理測定（サイコメトリック）の違い、そして心理測定の研究者が構成概念・項目・人・機会について考えるために使う 3D モデルです。"),
        tags$table(class = "table table-sm",
          tags$thead(tags$tr(tags$th(L("Tab", "タブ")), tags$th("Basic (WNB23504)"), tags$th("Advanced (WNB24054)"))),
          tags$tbody(
            tags$tr(tags$td(L("1 Japan indicators", "1 日本の指標")), tags$td(L("L3–6 history & current issues; shadow education", "第3〜6回 歴史と現在の課題、シャドーエデュケーション")), tags$td(L("L3–6 Yamanaka & Suzuki; Ryff et al.; open data", "第3〜6回 山中・鈴木、Ryff ら、オープンデータ"))),
            tags$tr(tags$td(L("2 Educational vs psychometric", "2 教育測定と心理測定")), tags$td(L("L7–10 can-do lists, self-efficacy", "第7〜10回 Can-Do リスト、自己効力感")), tags$td(L("L1–2 competency-based education (Gervais)", "第1〜2回 コンピテンシー基盤型教育（Gervais）"))),
            tags$tr(tags$td(L("3 Cattell Data Box", "3 キャッテルのデータボックス")), tags$td(L("L14 social ecologies of motivation", "第14回 動機づけの社会的生態")), tags$td(L("L5–6 big data challenge", "第5〜6回 ビッグデータ・チャレンジ"))),
            tags$tr(tags$td(L("4 Factor space · 5 IRT", "4 因子空間・5 IRT")), tags$td(L("L13 psychological literacy", "第13回 心理学リテラシー")), tags$td(L("L11–12 design your own items", "第11〜12回 項目を作る"))),
            tags$tr(tags$td(L("6 Construct span", "6 構成概念の幅")), tags$td(L("L11–12 intercultural competence, SEL", "第11〜12回 異文化間能力、SEL")), tags$td(L("L7–10 self-views; Bloom", "第7〜10回 自己観、ブルーム"))),
            tags$tr(tags$td(L("7 Nomological net · MTMM · MDS", "7 法則定立ネットワーク・MTMM・MDS")), tags$td(L("L11–12 Guo et al. multi-informant", "第11〜12回 Guo らの多評定者")), tags$td(L("L7–8 creativity; L13–14 innovation", "第7〜8回 創造性、第13〜14回 イノベーション"))),
            tags$tr(tags$td(L("8 Seaworthy? · 9 Validation", "8 耐航性チェック・9 妥当化")), tags$td(L("L15 presentations", "第15回 発表")), tags$td(L("L15 presentations; makeup questions", "第15回 発表、補講課題"))),
            tags$tr(tags$td(L("10 Psycholinguistics lab", "10 心理言語学ラボ")), tags$td(L("L3–4 reading wars", "第3〜4回 リーディング論争")), tags$td(L("L5–6 Hartshorne et al. (2018) GJT data", "第5〜6回 Hartshorne ら（2018）の文法性判断データ"))),
            tags$tr(tags$td(L("11 Reviewer's desiderata", "11 査読チェック")), tags$td(L("L15 presentations: write-up", "第15回 発表：執筆")), tags$td(L("Final report (40%): methods & results write-up", "最終レポート（40%）：方法と結果の執筆")))
          ))),
      card(card_header(L("Three driving questions", "三つの問い")),
        PB("1. How are 'academic ability' and 'assessment' defined in your context? (Week 2 slides)", "1. あなたの文脈では「学力」と「評価」はどのように定義されていますか？（第2週スライド）"),
        PB("2. Is a national index (bullying counts, advancement rates, hensachi) measuring the construct people use it for, and how would you know?", "2. 全国的な指標（いじめ件数、進学率、偏差値）は、人々がそれを使って示そうとしている構成概念を測っているでしょうか。どうすればそれがわかりますか？"),
        PB("3. For your own study: which validity evidence matters most, and what is the span of your construct?", "3. 自分の研究について：どの妥当性の証拠が最も重要ですか？ また、あなたの構成概念の幅はどのくらいですか？"),
        hr(),
        P("Use the EN / EN+日 / 日本語 switch at the top right. Every 3D plot can be rotated (drag), zoomed (scroll) and reset (double-click). Models simulate data in your browser; nothing leaves the page.",
          "右上の EN / EN+日 / 日本語 で表示言語を切り替えられます。3D の図はドラッグで回転、スクロールで拡大縮小、ダブルクリックで元に戻ります。データはブラウザ内でシミュレーションされ、外部には送信されません。", cls = "small-note"),
        P("Transferred ideas: Revelle's Personality Project (data box, factor space, psych workflows) and Seaboat's validity-threat checklist, anchored in Boateng et al. (2018) and Isaacs (2025).",
          "取り入れたアイデア：Revelle の Personality Project（データボックス、因子空間、psych パッケージ）と Seaboat の妥当性脅威チェックリスト。Boateng ら（2018）と Isaacs（2025）を土台にしています。", cls = "small-note")))
    )
  ),

  # ---- 1 Japan indicators ------------------------------------------------
  nav_panel(L("1 Japan indicators", "1 日本の指標"), value = "t1",
    navset_card_tab(
      nav_panel(L("Indicator explorer", "指標エクスプローラー"),
        layout_sidebar(
          sidebar = sidebar(width = 310,
            sel("ind", L("Indicator", "指標"),
              choices = setNames(names(indicators), c(
                Lc("No formal education (access)", "正規の教育なし（アクセス）"),
                Lc("Post-secondary attainment (progress)", "中等後教育の修了（進歩）"),
                Lc("Advancement by gender & pathway (equality)", "男女別・進路別進学率（平等）"),
                Lc("Higher-education enrollment (access)", "高等教育進学率（アクセス）"),
                Lc("Universities by founding body (access/cost)", "設置者別大学数（アクセス・費用）"),
                Lc("NEET share (wellbeing/transition)", "NEET の割合（ウェルビーイング・移行）"),
                Lc("Recognized bullying cases (wellbeing)", "いじめ認知件数（ウェルビーイング）"),
                Lc("Bullying by grade, 2019 (wellbeing)", "学年別いじめ、2019 年（ウェルビーイング）"),
                Lc("Hikikomori triggers (wellbeing)", "ひきこもりのきっかけ（ウェルビーイング）")))),
            PB("Ask of every index: what construct is this taken to indicate, and what else moves the number?", "どの指標にも問う：これはどの構成概念を示すとされているか、そして他に何がこの数値を動かすのか。"),
            P("Sugimoto (2010/2020): 98% progress to high school; 47.4% to four-year universities; ronin ≈ 5%; three-quarters of 771 universities are private; ≈17% of HS graduates take the employment path; parents cover 62% of tuition and living costs (JASSO).",
              "杉本（2010/2020）：高校進学率 98%、4 年制大学進学率 47.4%、浪人は約 5%、771 大学の 4 分の 3 が私立、高卒の約 17% が就職、学費と生活費の 62% を保護者が負担（JASSO）。", cls = "small-note")),
          layout_columns(col_widths = c(7, 5),
            card(plotlyOutput("ind_plot", height = "430px")),
            card(uiOutput("ind_lens"))))),
      nav_panel(L("3D pathways", "3D 進路"),
        layout_sidebar(
          sidebar = sidebar(width = 290,
            rb("path_view", L("Show", "表示"), c("both", "gap"),
               c("Both genders (ribbons)", "Gender gap surface (Women − Men)"), c("男女両方（リボン）", "男女差の曲面（女性 − 男性）")),
            PB("Sugimoto's 'two paths': women's junior-college route (23.0% → 5.8%) was replaced by university entry. A single university 'gender gap' index hides this substitution: construct underrepresentation at the level of an index.",
               "杉本の「二つの進路」：女子の短大進学（23.0% → 5.8%）は大学進学に置き換わった。大学の「男女差」という一つの指標ではこの置き換わりが見えない。これは指標レベルでの構成概念の過少代表である。"),
            P("Source: MEXT School Basic Survey in NWEC (2024), printed values.", "出典：文部科学省「学校基本調査」（国立女性教育会館 2024 所収）、図中の数値。", cls = "small-note")),
          plotlyOutput("path3d", height = "560px"))),
      nav_panel(L("Indicator quality cube", "指標の質キューブ"),
        layout_sidebar(
          sidebar = sidebar(width = 310,
            sel("q_ind", L("Rate an indicator", "指標を評定する"), setNames(ind_quality$key, Lc(ind_quality$label, ind_quality$label_ja))),
            sliderInput("q_clar", L("Construct clarity", "構成概念の明確さ"), 1, 5, 3, step = 1),
            sliderInput("q_comp", L("Comparability (time / groups)", "比較可能性（時点・集団）"), 1, 5, 3, step = 1),
            sliderInput("q_act", L("Actionability for schools", "学校にとっての行動可能性"), 1, 5, 3, step = 1),
            P("Starting values are the instructor's provisional ratings, meant to be argued with. Re-rate and discuss: which corner of the cube should a national index sit in?",
              "初期値は教員による暫定的な評定で、議論のたたき台です。評定し直して話し合いましょう：全国的な指標はキューブのどの角にあるべきでしょうか？", cls = "small-note")),
          plotlyOutput("qcube", height = "560px"))),
      cos_ui(),
      nav_panel(L("Reform timeline", "改革の年表"),
        layout_columns(col_widths = c(7, 5),
          card(card_header(L("Reforms and measurement events (Yamanaka & Suzuki, 2020; Sugimoto)", "改革と測定に関わる出来事（山中・鈴木 2020、杉本）")), plotlyOutput("timeline", height = "420px")),
          card(card_header(L("Four competing educational orientations (Sugimoto, Table 5.4)", "競合する四つの教育志向（杉本、表 5.4）")),
            tags$table(class = "table table-bordered table-sm text-center",
              tags$tr(tags$th(""), tags$th(L("Curtail state control", "国家統制を縮小")), tags$th(L("Preserve state control", "国家統制を維持"))),
              tags$tr(tags$th(L("Incentive-based variety", "誘因に基づく多様性")), tags$td(L("(A) Market-oriented neoliberals", "(A) 市場志向の新自由主義")), tags$td(L("(B) Regulatory pluralists", "(B) 規制的多元主義"))),
              tags$tr(tags$th(L("Structural equality", "構造的平等")), tags$td(L("(C) Anti-government democrats", "(C) 反政府的民主主義")), tags$td(L("(D) Developmental conservatives", "(D) 発展的保守主義")))),
            PB("Each orientation implies a different criterion for 'good' measurement: (A) ranking and choice (norm-referenced), (B) standards (criterion-referenced), (C) equity gaps, (D) national cohesion. Which one does the National Assessment of Academic Ability (2007–) serve?",
               "それぞれの志向は「良い」測定の基準を異にする：(A) 順位と選択（集団準拠）、(B) 基準（目標準拠）、(C) 公平性の格差、(D) 国民的なまとまり。全国学力・学習状況調査（2007〜）はどれに資するだろうか？"))))
    )
  ),

  # ---- 2 Educational vs psychometric -------------------------------------
  nav_panel(L("2 Edu vs Psych", "2 教育測定と心理測定"), value = "t2",
    navset_card_tab(
      nav_panel(L("Two dimensions of tests (Carver)", "テストの二つの次元（Carver）"),
        layout_sidebar(
          sidebar = sidebar(width = 310,
            sliderInput("ep_n", L("Students", "学習者数"), 30, 400, 120, step = 10),
            sliderInput("ep_gain", L("Strength of instruction (θ shift on taught content)", "指導の強さ（指導内容での θ の移動）"), 0, 2, 1, step = .1),
            sliderInput("ep_k", L("Items kept in final test", "最終テストに残す項目数"), 6, 20, 10, step = 1),
            rb("ep_rule", L("Keep items that are best at…", "どんな項目を残すか"), c("psy", "edu"),
               c("Ranking students (psychometric: item–total r at pretest)", "Detecting learning (edumetric: post − pre p)"),
               c("学習者の順位づけ（心理測定：事前の項目−合計相関）", "学習の検出（教育測定：事後 p − 事前 p）")),
            actionButton("ep_seed", L("New class", "新しいクラス"), icon = icon("shuffle"))),
          layout_columns(col_widths = c(7, 5),
            card(plotlyOutput("ep3d", height = "470px")),
            card(tableOutput("ep_tab"), uiOutput("ep_text"))))),
      nav_panel(L("Hensachi: norm vs criterion", "偏差値：集団準拠と目標準拠"),
        layout_sidebar(
          sidebar = sidebar(width = 310,
            numericInput("hs_raw", L("Raw score (out of 100)", "素点（100 点満点）"), 68, 0, 100),
            h6(L("Norm group A (e.g., national mock exam)", "基準集団 A（例：全国模試）")),
            sliderInput("hs_mA", L("Mean", "平均"), 30, 80, 55), sliderInput("hs_sA", "SD", 5, 25, 15),
            h6(L("Norm group B (e.g., elite juku mock exam)", "基準集団 B（例：難関塾の模試）")),
            sliderInput("hs_mB", L("Mean", "平均"), 30, 80, 70), sliderInput("hs_sB", "SD", 5, 25, 10),
            sliderInput("hs_cut", L("Criterion (can-do) cut score", "到達基準（Can-Do）の合格点"), 30, 90, 60)),
          layout_columns(col_widths = c(7, 5),
            card(plotlyOutput("hs_plot", height = "420px")),
            card(uiOutput("hs_text"))))),
      nav_panel(L("Compare the approaches", "二つのアプローチの比較"),
        layout_columns(col_widths = c(6, 6),
          card(card_header(L("Psychometric", "心理測定的")),
            tags$ul(
              LI("Goal: a generalizable theory of an unobservable construct (Isaacs, 2025).", "目的：観察できない構成概念について一般化可能な理論をつくる（Isaacs, 2025）。"),
              LI("Scores are interpreted between persons (norm-referenced; e.g., hensachi, percentile).", "得点は人と人との間で解釈される（集団準拠：偏差値、パーセンタイルなど）。"),
              LI("Good items discriminate among people; p ≈ .4–.6 (Boateng et al., 2018).", "良い項目は人を弁別する。正答率 p ≈ .4〜.6（Boateng ら, 2018）。"),
              LI("Evidence: factor structure, reliability, convergent/discriminant validity, invariance.", "証拠：因子構造、信頼性、収束的・弁別的妥当性、測定不変性。"),
              LI("Typical uses: selection, admission, research instruments (FLCA, self-efficacy).", "典型的な利用：選抜、入試、研究用尺度（FLCA、自己効力感）。")),
            P("Data Box: R-technique (variables × persons).", "データボックス：R 技法（変数 × 人）。", cls = "small-note")),
          card(card_header(L("Educational (edumetric)", "教育測定的（エデュメトリック）")),
            tags$ul(
              LI("Goal: evidence of learning against intended outcomes and curriculum.", "目的：意図された学習成果やカリキュラムに照らした学習の証拠を得る。"),
              LI("Scores are interpreted within persons over time (criterion-referenced; can-do statements).", "得点は個人内で時間を追って解釈される（目標準拠：Can-Do 記述文）。"),
              LI("Good items are instructionally sensitive, even if everyone gets them right after teaching.", "良い項目は指導に敏感である。指導後に全員が正答してもかまわない。"),
              LI("Evidence: alignment of outcomes, tasks and assessment; content validity; washback.", "証拠：目標・課題・評価の整合性、内容的妥当性、波及効果。"),
              LI("Typical uses: formative feedback, assessment for/as learning, course evaluation.", "典型的な利用：形成的フィードバック、学習のための／学習としての評価、授業評価。")),
            P("Data Box: P- and T-techniques (variables or persons × occasions).", "データボックス：P 技法・T 技法（変数または人 × 機会）。", cls = "small-note")),
          card(card_header(L("Isaacs (2025) Figure 1, paraphrased", "Isaacs（2025）図 1 の要約")),
            P("Classroom assessment = formative (for/as learning, low stakes) + summative (of learning, medium–high stakes). External assessment = standardized, often high stakes, shaped by psychometrics and educational measurement. Validity belongs to interpretations and uses of scores, not to the test itself (Messick; AERA/APA/NCME, 2014).",
              "教室での評価＝形成的評価（学習のため・学習としての評価、低い重大性）＋総括的評価（学習の評価、中〜高い重大性）。外部評価＝標準化された、しばしば重大な結果を伴う評価で、心理測定と教育測定の影響を受ける。妥当性はテストそのものではなく、得点の解釈と利用に属する（Messick; AERA/APA/NCME, 2014）。")),
          card(card_header(L("Discussion (makeup assignment, item c)", "ディスカッション（補講課題 (c)）")),
            PB("How does educational assessment compare or contrast with psychometric assessment? Use the Carver simulation: when you keep items for ranking, what happens to the pre–post effect size? When you keep items for learning, what happens to α?",
               "教育評価と心理測定的評価はどのように似ていて、どう違うか。Carver のシミュレーションを使おう：順位づけのために項目を残すと事前・事後の効果量はどうなるか。学習を検出するために残すと α はどうなるか。"))))
    )
  ),

  # ---- 3 Cattell Data Box ------------------------------------------------
  nav_panel(L("3 Data Box", "3 データボックス"), value = "t3",
    navset_card_tab(
    td_ui(),
    nav_panel(L("Six techniques", "六つの技法"),
    layout_sidebar(
      sidebar = sidebar(width = 330,
        rb("db_tech", L("Correlational technique (Cattell)", "相関の技法（キャッテル）"), c("R", "Q", "P", "O", "S", "T"),
           c("R: variables across persons (one occasion)", "Q: persons across variables (one occasion)", "P: variables across occasions (one person)",
             "O: occasions across variables (one person)", "S: persons across occasions (one variable)", "T: occasions across persons (one variable)"),
           c("R：人を通じた変数間の相関（1 時点）", "Q：変数を通じた人と人の相関（1 時点）", "P：機会を通じた変数間の相関（1 人）",
             "O：変数を通じた機会間の相関（1 人）", "S：機会を通じた人と人の相関（1 変数）", "T：人を通じた機会間の相関（1 変数）")),
        sliderInput("db_np", L("Persons (learners)", "人（学習者）"), 8, 60, 30, step = 2),
        sliderInput("db_no", L("Occasions (weekly sessions)", "機会（毎週の授業）"), 4, 30, 12, step = 1),
        uiOutput("db_fix"),
        sliderInput("db_trait", L("Trait (stable, between-person) strength", "特性（安定した個人差）の強さ"), 0, 2, 1, step = .1),
        sliderInput("db_state", L("State (week-to-week) strength", "状態（週ごとの変動）の強さ"), 0, 2, .8, step = .1),
        sliderInput("db_growth", L("Learning growth across occasions", "機会を通じた学習による伸び"), 0, 3, 1, step = .1),
        checkboxInput("db_std", L("Standardize each variable first (matters for Q)", "先に各変数を標準化する（Q 技法で重要）"), TRUE),
        actionButton("db_seed", L("Resample", "再サンプリング"), icon = icon("shuffle"))),
      layout_columns(col_widths = c(6, 6),
        card(card_header(L("The data box: persons × variables × occasions", "データボックス：人 × 変数 × 機会")), plotlyOutput("db_cube", height = "460px")),
        card(card_header(uiOutput("db_title", inline = TRUE)), plotlyOutput("db_heat", height = "460px"))),
      card(uiOutput("db_text"))
    )),
    bx_ui()
    )
  ),

  # ---- 3b Matrix lab (app/R/matrix.R) ------------------------------------
  mx_ui(),

  # ---- 4 Factor space ----------------------------------------------------
  nav_panel(L("4 Factor space", "4 因子空間"), value = "t4",
    layout_sidebar(
      sidebar = sidebar(width = 310,
        sliderInput("fa_k", L("True factors", "真の因子数"), 2, 3, 3, step = 1),
        sliderInput("fa_ipf", L("Items per factor", "因子あたりの項目数"), 3, 8, 4, step = 1),
        sliderInput("fa_lam", L("Primary loading", "主負荷量"), .3, .9, .7, step = .05),
        sliderInput("fa_cross", L("Cross-loading (item 1 of each factor)", "交差負荷（各因子の項目 1）"), 0, .5, 0, step = .05),
        sliderInput("fa_phi", L("Factor correlation", "因子間相関"), 0, .8, .3, step = .05),
        sliderInput("fa_n", L("Sample size", "サンプルサイズ"), 80, 1500, 300, step = 20),
        sliderInput("fa_nf", L("Factors to extract", "抽出する因子数"), 1, 3, 3, step = 1),
        sel("fa_rot", L("Rotation", "回転"), c(setNames("varimax", Lc("varimax (orthogonal)", "バリマックス（直交）")),
                                               setNames("promax", Lc("promax (oblique)", "プロマックス（斜交）")),
                                               setNames("none", Lc("none", "なし")))),
        actionButton("fa_seed", L("Resample", "再サンプリング"), icon = icon("shuffle"))),
      layout_columns(col_widths = c(7, 5),
        card(card_header(L("Items as vectors in factor space (unit sphere = communality 1)", "因子空間のベクトルとしての項目（単位球＝共通性 1）")), plotlyOutput("fa3d", height = "480px")),
        card(card_header(L("Scree vs. parallel analysis", "スクリープロットと平行分析")), plotlyOutput("fa_scree", height = "250px"), tableOutput("fa_rel"))),
      layout_columns(col_widths = c(6, 6),
        card(card_header(L("Estimated loadings", "推定された因子負荷量")), tableOutput("fa_load")),
        card(card_header(L("Try it in R (psych / lavaan)", "R で試す（psych / lavaan）")),
          code_box("library(psych)",
                   "fa.parallel(mydata)            # how many factors? / 因子数は？",
                   "f3 <- fa(mydata, nfactors = 3, rotate = 'oblimin')",
                   "fa.diagram(f3)                 # Revelle's path diagram",
                   "omega(mydata, nfactors = 3)    # omega_h, omega_t",
                   "",
                   "library(lavaan)",
                   "m <- 'F1 =~ i1+i2+i3+i4 ; F2 =~ i5+i6+i7+i8'",
                   "fit <- cfa(m, data = mydata, std.lv = TRUE)",
                   "fitMeasures(fit, c('cfi','tli','rmsea','srmr'))"),
          P("Boateng et al. (2018), Step 6: keep loadings ≥ .40, treat < .30 as inadequate, and delete cross-loading items.",
            "Boateng ら（2018）ステップ 6：負荷量 .40 以上の項目を残し、.30 未満は不十分とみなし、交差負荷のある項目は削除する。", cls = "small-note"))),
      card(review_box("efa"))
    )
  ),

  # ---- 5 IRT ------------------------------------------------------------
  nav_panel(L("5 IRT", "5 項目反応理論"), value = "t5",
    navset_card_tab(
      bl_ui(),
      nav_panel(L("Multidimensional item surface", "多次元の項目反応曲面"),
        layout_sidebar(
          sidebar = sidebar(width = 310,
            rb("irt_model", L("Model", "モデル"), c("comp", "nonc"),
               c("Compensatory (a1θ1 + a2θ2 + d)", "Non-compensatory (both skills needed)"),
               c("補償型（a1θ1 + a2θ2 + d）", "非補償型（両方の技能が必要）")),
            textInput("irt_l1", L("θ1 label", "θ1 のラベル"), "Vocabulary"), textInput("irt_l2", L("θ2 label", "θ2 のラベル"), "Grammar"),
            sliderInput("irt_a1", L("a1 (discrimination on θ1)", "a1（θ1 の識別力）"), 0, 3, 1.5, step = .1),
            sliderInput("irt_a2", L("a2 (discrimination on θ2)", "a2（θ2 の識別力）"), 0, 3, .8, step = .1),
            sliderInput("irt_b", L("Difficulty (b)", "困難度（b）"), -2.5, 2.5, 0, step = .1),
            sliderInput("irt_p1", L("Learner θ1", "学習者の θ1"), -3, 3, 1, step = .1),
            sliderInput("irt_p2", L("Learner θ2", "学習者の θ2"), -3, 3, -1, step = .1)),
          layout_columns(col_widths = c(8, 4),
            card(plotlyOutput("irt3d", height = "500px")),
            card(uiOutput("irt_text"))), card(review_box("irt")))),
      nav_panel(L("Item & test information", "項目情報量とテスト情報量"),
        layout_sidebar(
          sidebar = sidebar(width = 310,
            sliderInput("ii_n", L("Number of items", "項目数"), 3, 30, 10),
            sliderInput("ii_bspread", L("Spread of difficulties (SD of b)", "困難度のばらつき（b の SD）"), 0, 2, 1, step = .1),
            sliderInput("ii_bmean", L("Mean difficulty", "平均困難度"), -2, 2, 0, step = .1),
            sliderInput("ii_a", L("Mean discrimination", "平均識別力"), .3, 2.5, 1.2, step = .1),
            sliderInput("ii_c", L("Guessing c (3PL)", "当て推量 c（3PL）"), 0, .35, 0, step = .05),
            P("Suzuki, Nakata & DeKeyser (2019): desirable difficulty during practice. For measurement, information peaks where item difficulty matches the learner.",
              "Suzuki・中田・DeKeyser（2019）：練習における望ましい困難。測定では、項目の困難度が学習者の能力に合うところで情報量が最大になる。", cls = "small-note")),
          layout_columns(col_widths = c(6, 6),
            card(card_header(L("Item characteristic curves", "項目特性曲線")), plotlyOutput("ii_icc", height = "380px")),
            card(card_header(L("Test information & standard error", "テスト情報量と標準誤差")), plotlyOutput("ii_info", height = "380px"))))),
      nav_panel(L("DIF across language versions", "言語版間の DIF"),
        layout_sidebar(
          sidebar = sidebar(width = 310,
            sliderInput("dif_u", L("Uniform DIF (JP version shift in b)", "均一 DIF（日本語版の b のずれ）"), -1.5, 1.5, .6, step = .1),
            sliderInput("dif_nu", L("Non-uniform DIF (JP a ÷ EN a)", "不均一 DIF（日本語版 a ÷ 英語版 a）"), .3, 2, 1, step = .1),
            PB("Steinberg & Sciarini Ch. 9 (language, thought, culture): when a scale is translated, an item can mean something different. Equal ability then gives unequal endorsement, which is construct-irrelevant variance (Isaacs). Test for it with measurement invariance before comparing groups.",
               "Steinberg & Sciarini 第 9 章（言語・思考・文化）：尺度を翻訳すると、項目の意味が変わることがある。同じ能力でも反応が異なれば、それは構成概念と無関係な分散である（Isaacs）。集団を比較する前に測定不変性で検証しよう。")),
          card(plotlyOutput("dif_plot", height = "430px"),
               code_box("lavaan::cfa(model, data, group = 'language',",
                        "            group.equal = c('loadings','intercepts'))  # scalar invariance / スカラー不変性",
                        "difR::difLogistic(items, group = lang, focal.name = 'JP')"))))
    )
  ),

  # ---- 6 Construct span -------------------------------------------------
  nav_panel(L("6 Construct span", "6 構成概念の幅"), value = "t6",
    layout_sidebar(
      sidebar = sidebar(width = 330,
        textAreaInput("cs_facets", L("Facets of the construct domain (one per line)", "構成概念の領域の側面（1 行に 1 つ）"),
          "Pronunciation\nFluency\nGrammatical accuracy\nLexical range\nInteractional competence\nPragmatics", rows = 6),
        sliderInput("cs_rho", L("Correlation between facets", "側面間の相関"), 0, .9, .4, step = .05),
        sliderInput("cs_lam", L("Item loading on its facet", "項目の側面への負荷量"), .3, .95, .7, step = .05),
        rb("cs_surface", L("Surface", "表示する曲面"), c("alpha", "broad", "narrow", "both"),
           c("Reliability (α)", "Validity vs. BROAD criterion (whole domain)", "Validity vs. NARROW criterion (facet 1)", "α and broad validity together"),
           c("信頼性（α）", "広い基準（領域全体）に対する妥当性", "狭い基準（側面 1）に対する妥当性", "α と広い基準の妥当性を重ねる")),
        sliderInput("cs_N", L("Fixed test length for the 2D view", "2D 図でのテストの長さ（固定）"), 4, 40, 12, step = 1)),
      layout_columns(col_widths = c(7, 5),
        card(card_header(L("Span × depth surface", "幅 × 深さの曲面")), plotlyOutput("cs3d", height = "480px")),
        card(card_header(L("Same test length, different span", "同じ長さで幅を変える")), plotlyOutput("cs2d", height = "300px"), uiOutput("cs_text")))
    )
  ),

  # ---- 7 Nomological network & MTMM -------------------------------------
  nav_panel(L("7 Nomological net", "7 法則定立ネットワーク"), value = "t7",
    navset_card_tab(
      nav_panel(L("Nomological network", "法則定立ネットワーク"),
        layout_sidebar(
          sidebar = sidebar(width = 340,
            sel("nn_preset", L("Target measure", "対象の測定"), c(
              setNames("flca", Lc("Foreign language classroom anxiety (FLCA short form)", "外国語教室不安（FLCA 短縮版）")),
              setNames("gjt", Lc("Grammaticality judgment test (GJT)", "文法性判断テスト（GJT）")),
              setNames("aut", Lc("Creativity: Alternate Uses Task (AUT)", "創造性：代替用途課題（AUT）")))),
            sliderInput("nn_n", L("Sample size (for confidence intervals)", "サンプルサイズ（信頼区間用）"), 30, 1000, 150, step = 10),
            uiOutput("nn_sliders"),
            actionButton("nn_reset", L("Reset observed = expected", "観測値＝予測値に戻す"))),
          layout_columns(col_widths = c(7, 5),
            card(card_header(L("Closer = stronger observed relation; green = positive, red = negative; grey = theory",
                               "近いほど観測された関係が強い。緑＝正、赤＝負、灰色＝理論上の位置")), plotlyOutput("nn3d", height = "500px")),
            card(uiOutput("nn_text"))),
          card(div(style = "overflow-x:auto", tableOutput("nn_tab"))))),
      nav_panel(L("MTMM matrix", "MTMM 行列"),
        layout_sidebar(
          sidebar = sidebar(width = 310,
            sliderInput("mt_trait", L("Trait loading", "特性の負荷量"), 0, .95, .7, step = .05),
            sliderInput("mt_method", L("Method loading (shared method variance)", "方法の負荷量（共有された方法分散）"), 0, .8, .35, step = .05),
            sliderInput("mt_phi", L("Correlation between traits", "特性間の相関"), -.5, .9, .3, step = .05),
            P("Traits: Speaking anxiety, Self-efficacy, Willingness to communicate. Methods: Self-report, Teacher rating, Observed behaviour (cf. Guo et al., 2022: multi-informant).",
              "特性：スピーキング不安、自己効力感、コミュニケーションへの積極性。方法：自己報告、教員評定、行動観察（Guo ら, 2022 の多評定者を参照）。", cls = "small-note")),
          layout_columns(col_widths = c(7, 5),
            card(plotlyOutput("mt_heat", height = "500px")),
            card(uiOutput("mt_text"))), card(review_box("mtmm")))),
      mds_ui(),
      dialect_ui()
    )
  ),

  # ---- 8 Seaworthy -------------------------------------------------------
  nav_panel(L("8 Seaworthy?", "8 耐航性チェック"), sw_ui(), value = "t8"),

  # ---- 9 Validation workbench --------------------------------------------
  nav_panel(L("9 Validation", "9 妥当化"), value = "t9",
    navset_card_tab(
      nav_panel(L("Validity argument builder", "妥当性の論証ビルダー"),
        layout_columns(col_widths = c(4, 4, 4),
          card(card_header(L("Your study", "あなたの研究")),
            textInput("vw_name", L("Name", "氏名"), ""),
            textInput("vw_construct", L("Construct", "構成概念"), "", placeholder = Lc("e.g., L2 speaking self-efficacy", "例：L2 スピーキング自己効力感")),
            textInput("vw_instr", L("Instrument / task", "測定具・課題"), "", placeholder = Lc("e.g., 12-item can-do self-rating", "例：12 項目の Can-Do 自己評定")),
            textAreaInput("vw_use", L("Intended interpretation & use (Kane)", "意図された解釈と利用（Kane）"), "", rows = 3,
                          placeholder = Lc("e.g., Track change across a 15-week course to evaluate the program", "例：15 週の授業を通じた変化を追い、プログラムを評価する")),
            rb("vw_stakes", L("Stakes", "重大性"), c("Low", "Medium", "High"), c("Low", "Medium", "High"), c("低", "中", "高"), inline = TRUE),
            rb("vw_frame", L("Primary frame", "主な枠組み"), c("edu", "psy"),
               c("Educational (criterion, change)", "Psychometric (trait, ranking)"), c("教育測定（目標準拠、変化）", "心理測定（特性、順位づけ）"))),
          card(card_header(L("Boateng et al. (2018): 3 phases, 9 steps", "Boateng ら（2018）：3 段階・9 ステップ")),
            cb("vw_steps", NULL, paste0("s", 1:9),
              c("1 Domain identification & item generation (pool ≥ 2× final length)",
                "2 Content validity (5–7 experts; CVR/CVI/kappa; target-population judges)",
                "3 Pre-testing (cognitive interviews, 5–15 people, 2–3 rounds)",
                "4 Survey administration & sample size (≥ 10/item or 200–300)",
                "5 Item reduction (difficulty, discrimination, item–total r ≥ .30)",
                "6 Factor extraction (parallel analysis; loadings ≥ .40)",
                "7 Tests of dimensionality (CFA, bifactor, invariance)",
                "8 Tests of reliability (α/ω, test–retest)",
                "9 Tests of validity (criterion, construct)"),
              c("1 領域の特定と項目作成（最終版の 2 倍以上の項目プール）",
                "2 内容的妥当性（専門家 5〜7 名、CVR/CVI/κ、対象者による判断）",
                "3 予備テスト（認知面接、5〜15 名、2〜3 ラウンド）",
                "4 調査の実施とサンプルサイズ（1 項目 10 名以上、または 200〜300 名）",
                "5 項目の削減（困難度、識別力、項目−合計相関 .30 以上）",
                "6 因子の抽出（平行分析、負荷量 .40 以上）",
                "7 次元性の検証（CFA、双因子モデル、不変性）",
                "8 信頼性の検証（α/ω、再検査）",
                "9 妥当性の検証（基準関連、構成概念）"))),
          card(card_header(L("Evidence you have (Isaacs, 2025; Messick)", "手元にある証拠（Isaacs, 2025; Messick）")),
            cb("vw_ev", NULL, c("content", "conv", "disc", "known", "concurrent", "predictive", "civ", "cu", "conseq", "inv", "face"),
              c("Content validity (blueprint / specification)", "Construct: convergent", "Construct: discriminant", "Construct: known groups",
                "Criterion: concurrent", "Criterion: predictive", "Checked construct-irrelevant variance", "Checked construct underrepresentation",
                "Consequential (washback, fairness)", "Measurement invariance (groups / languages)", "Face validity (stakeholder view; not psychometric)"),
              c("内容的妥当性（設計図・仕様書）", "構成概念：収束的", "構成概念：弁別的", "構成概念：既知集団",
                "基準関連：併存的", "基準関連：予測的", "構成概念と無関係な分散を確認", "構成概念の過少代表を確認",
                "結果的妥当性（波及効果、公平性）", "測定不変性（集団・言語）", "表面的妥当性（関係者の見方、心理測定的ではない）")))),
        layout_columns(col_widths = c(5, 7),
          card(card_header(L("Evidence profile", "証拠のプロフィール")), plotlyOutput("vw_polar", height = "380px")),
          card(card_header(L("Draft validity argument & gaps", "妥当性の論証の草稿と不足点")), uiOutput("vw_report"),
               downloadButton("vw_dl", L("Download draft (Markdown) with makeup-assignment answers", "草稿をダウンロード（Markdown、補講課題の回答つき）"))))),
      nav_panel(L("Makeup-assignment questions", "補講課題"),
        layout_columns(col_widths = c(6, 6),
          card(card_header(L("Version 1 (Srivastava video)", "バージョン 1（Srivastava の動画）")),
            tags$a(href = "https://youtu.be/d09XHBFf9DU", target = "_blank", L("Watch: Construct Validity (Srivastava)", "視聴：構成概念妥当性（Srivastava）")),
            textAreaInput("q1a", L("(a) What are the types of construct validity?", "(a) 構成概念妥当性にはどのような種類がありますか？"), rows = 3, width = "100%"),
            textAreaInput("q1b", L("(b) Which form(s) of psychometric validity is/are most important for your study?", "(b) あなたの研究にとって最も重要な心理測定的妥当性はどれですか？"), rows = 3, width = "100%"),
            textAreaInput("q1c", L("(c) How does educational assessment compare or contrast with psychometric assessment?", "(c) 教育評価と心理測定的評価は、どのように似ていて、どう違いますか？"), rows = 3, width = "100%"),
            textAreaInput("q1d", L("(d) In what ways do these concepts apply to your research project?", "(d) これらの概念は、あなたの研究プロジェクトにどのように当てはまりますか？"), rows = 3, width = "100%")),
          card(card_header(L("Version 2 (Strand video)", "バージョン 2（Strand の動画）")),
            tags$a(href = "https://youtu.be/vURHy46cSWg", target = "_blank", L("Watch: Construct Validation (Strand)", "視聴：構成概念の妥当化（Strand）")),
            textAreaInput("q2a", L("(a) What are the differences between statistical reliability and validity as they relate to construct span?", "(a) 構成概念の幅との関係で、統計的な信頼性と妥当性にはどのような違いがありますか？"), rows = 3, width = "100%"),
            textAreaInput("q2b", L("(b) Which form(s) of psychometric validity is/are most important for your pilot study?", "(b) あなたの予備調査にとって最も重要な心理測定的妥当性はどれですか？"), rows = 3, width = "100%"),
            textAreaInput("q2c", L("(c) How does educational assessment compare or contrast with psychometric assessment?", "(c) 教育評価と心理測定的評価は、どのように似ていて、どう違いますか？"), rows = 3, width = "100%"),
            textAreaInput("q2d", L("(d) In what ways do these concepts apply to your research project?", "(d) これらの概念は、あなたの研究プロジェクトにどのように当てはまりますか？"), rows = 3, width = "100%"),
            P("Hint for (a): open tab 6 Construct span and compare the α surface with the broad-validity surface.", "(a) のヒント：タブ 6「構成概念の幅」を開き、α の曲面と広い基準の妥当性の曲面を比べよう。", cls = "small-note")))),
      nav_panel(L("Which validity is it?", "どの妥当性？"),
        card(uiOutput("quiz_ui"), actionButton("quiz_check", L("Check answers", "答え合わせ"), class = "btn-primary"), uiOutput("quiz_fb"))),
      youden_ui(),
      mi_ui(),
      nz_ui(),
      gh_ui()
    )
  ),

  # ---- 10 Psycholinguistics lab ------------------------------------------
  nav_panel(L("10 Psycholinguistics", "10 心理言語学"), value = "t10",
    navset_card_tab(
      nav_panel(L("Chapters → constructs", "章 → 構成概念"),
        layout_sidebar(
          sidebar = sidebar(width = 330,
            uiOutput("pl_ch_ui"),
            P("Each chapter is treated as a source of constructs to measure: what is the construct, how would you observe it, and what threatens the inference?",
              "各章を、測定すべき構成概念の源として扱います。構成概念は何か、どう観察するか、推論を脅かすものは何か。", cls = "small-note")),
          card(uiOutput("pl_card")))),
      nav_panel(L("Critical period surface (3D)", "臨界期の曲面（3D）"),
        layout_sidebar(
          sidebar = sidebar(width = 310,
            sliderInput("cp_c", L("Age at which learning ability declines (critical period end)", "学習能力が低下し始める年齢（臨界期の終わり）"), 8, 30, 17.4, step = .2),
            sliderInput("cp_w", L("Sharpness of decline (years)", "低下の急さ（年）"), .5, 6, 2, step = .5),
            sliderInput("cp_r", L("Learning rate in childhood (per year)", "子ども期の学習速度（年あたり）"), .05, .6, .25, step = .01),
            sliderInput("cp_floor", L("Adult learning rate (fraction of child rate)", "成人の学習速度（子どもの何割か）"), 0, .8, .2, step = .05),
            sliderInput("cp_thr", L("'Native-like' GJT threshold", "「母語話者並み」の GJT 基準"), .80, .99, .95, step = .01),
            P("A stylised version of the model fitted by Hartshorne, Tenenbaum & Pinker (2018) to grammaticality judgments from about 670,000 English speakers. Ch. 4 and 6 of Steinberg & Sciarini discuss the same critical-age question.",
              "Hartshorne・Tenenbaum・Pinker（2018）が約 67 万人の英語話者の文法性判断に当てはめたモデルを単純化したもの。Steinberg & Sciarini の第 4 章と第 6 章も同じ臨界期の問題を扱っている。", cls = "small-note")),
          layout_columns(col_widths = c(8, 4),
            card(plotlyOutput("cp3d", height = "520px")),
            card(uiOutput("cp_text"))))))
  ),

  dz_ui(),
  mlm_ui(),
  causal_ui(),
  concepts_ui(),

  # ---- Readings ------------------------------------------------------------
  nav_panel(L("Readings", "文献"), value = "read",
    layout_columns(col_widths = c(6, 6),
      card(card_header(L("Basic Study (WNB23504), 2026 syllabus", "学力・コンピテンシーデザイン基礎研究（WNB23504）2026 年度シラバス")),
           render_readings(subset(readings, section == "Basic (WNB23504)")),
           P("Some items on the Momiji syllabus have short citations only (e.g., Davies 2013; Norris 2019; Cranney et al. 2022; Terasawa 2021; Catalano et al. 2012). Add their full references there and they can be linked here too.",
             "もみじのシラバスには短い引用だけの文献があります（例：Davies 2013、Norris 2019、Cranney ら 2022、寺沢 2021、Catalano ら 2012）。完全な書誌情報を追加すれば、ここにもリンクできます。", cls = "small-note")),
      card(card_header(L("Advanced Study (WNB24054), 2026 syllabus / AACD reading list", "学力・コンピテンシーデザイン発展研究（WNB24054）2026 年度シラバス・文献リスト")),
           render_readings(subset(readings, section == "Advanced (WNB24054)")))),
    card(card_header(L("Theory construction and cross-cultural measurement", "理論構築と文化間の測定")),
      P("Suggested order: Yarkoni → Fried → Borsboom et al. and Robinaugh et al. → Wang et al. and Eldar et al. → the invariance debate (Leitgöb; Kusano et al. vs Fischer et al.).",
        "推奨する順序：Yarkoni → Fried → Borsboom ら・Robinaugh ら → Wang ら・Eldar ら → 不変性の論争（Leitgöb；Kusano ら対 Fischer ら）。", cls = "small-note"),
      render_readings(subset(readings, section == "Theory & cross-cultural measurement"))),
    layout_columns(col_widths = c(7, 5),
      card(card_header(L("Measurement core for this app", "このアプリの測定論の中核文献")), render_readings(subset(readings, section == "Measurement core"))),
      card(card_header(L("Videos, tools, data sources", "動画・ツール・データ源")),
        tags$ul(lapply(seq_len(nrow(media)), function(i) tags$li(tags$a(href = media$url[i], target = "_blank", media$label[i])))),
        p(class = "small-note", L("Syllabi: ", "シラバス："),
          tags$a(href = "https://momiji.hiroshima-u.ac.jp/syllabusHtml_en/2026_E50201_WNB23504_en.html", target = "_blank", "WNB23504 (EN)"), " · ",
          tags$a(href = "https://momiji.hiroshima-u.ac.jp/syllabusHtml/2026_E50201_WNB23504.html", target = "_blank", "WNB23504 (日本語)"), " · ",
          tags$a(href = "https://momiji.hiroshima-u.ac.jp/syllabusHtml_en/2026_E50201_WNB24054_en.html", target = "_blank", "WNB24054 (EN)"), " · ",
          tags$a(href = "https://momiji.hiroshima-u.ac.jp/syllabusHtml/2026_E50201_WNB24054.html", target = "_blank", "WNB24054 (日本語)"))))
  ),
  nav_spacer(),
  lang_switch
)

# ----------------------------------------------------------------------- SERVER
server <- function(input, output, session) {
  tt <- make_tt(input)
  lg <- reactive(input$lang %||% "both")

  # =================== 1 Japan indicators ===================
  output$ind_plot <- renderPlotly({
    k <- input$ind %||% "noformal"
    ttl <- tt(indicators[[k]]$title, indicators[[k]]$ja$title, "<br>")
    p <- switch(k,
      noformal = plot_ly(jp_noformal, x = ~year, y = ~value, type = "scatter", mode = "lines+markers", line = list(color = pal$blue)) |>
                 layout(yaxis = list(title = tt("% adults 15–64", "15〜64 歳の成人の %"))),
      postsec = plot_ly(jp_postsec, x = ~year, y = ~value, type = "scatter", mode = "lines+markers",
                        line = list(color = pal$blue, dash = "dot"), marker = list(size = 10)) |>
                layout(yaxis = list(title = tt("% adults 25+", "25 歳以上の成人の %")),
                       annotations = list(list(x = 1995, y = 25, showarrow = FALSE,
                         text = tt("No observations between 1980 and 2020:<br>the line is an interpolation", "1980〜2020 年の観測値はない：<br>線は補間にすぎない")))),
      advance = {
        d <- jp_advance; d$pw <- if (lg() == "ja") jp_pathways_ja[match(d$pathway, jp_pathways)] else d$pathway
        d$g <- if (lg() == "ja") ifelse(d$gender == "Men", "男性", "女性") else d$gender
        plot_ly(d, x = ~year, y = ~value, color = ~paste(g, "–", pw), linetype = ~g, type = "scatter", mode = "lines+markers") |>
          layout(yaxis = list(title = tt("% of HS graduates", "高校卒業者の %")), legend = list(font = list(size = 10)))
      },
      he_enroll = plot_ly(jp_he_enroll, x = ~year) |>
                add_lines(y = ~univ_jc, name = tt("Universities + junior colleges", "大学＋短大"), line = list(color = pal$red)) |>
                add_lines(y = ~all_he, name = tt("All HE incl. specialized training", "専門学校を含む高等教育全体"), line = list(color = pal$teal), connectgaps = FALSE) |>
                layout(yaxis = list(title = tt("% of cohort", "同年齢人口の %"))),
      univ_count = plot_ly(jp_univ_count, x = ~factor(year), y = ~National, type = "bar", name = tt("National", "国立"), marker = list(color = pal$teal)) |>
                add_trace(y = ~Public, name = tt("Public", "公立"), marker = list(color = pal$red)) |>
                add_trace(y = ~Private, name = tt("Private", "私立"), marker = list(color = pal$gold)) |>
                layout(barmode = "stack", xaxis = list(title = ""), yaxis = list(title = tt("Universities", "大学数"))),
      neet = plot_ly(jp_neet, x = ~year, y = ~value, type = "scatter", mode = "lines+markers", line = list(color = pal$purple)) |>
                layout(yaxis = list(title = tt("% young people", "若者の %"), range = c(0, 5))),
      bully = plot_ly(jp_bully, x = ~year, y = ~value, type = "scatter", mode = "lines+markers", line = list(color = pal$red, width = 3)) |>
                layout(yaxis = list(title = tt("Recognized cases (1,000s)", "認知件数（千件）")),
                       shapes = list(list(type = "line", x0 = 2013.5, x1 = 2013.5, y0 = 0, y1 = 650, line = list(dash = "dot", color = pal$grey))),
                       annotations = list(list(x = 2013.6, y = 600, xanchor = "left", showarrow = FALSE,
                         text = tt("Post-2013 Act: detection and reporting push", "2013 年法以降：発見と報告の推進")))),
      bully_grade = plot_ly(jp_bully_grade, x = ~factor(grade, levels = grade), y = ~value, type = "bar", marker = list(color = pal$teal)) |>
                layout(xaxis = list(title = ""), yaxis = list(title = tt("Recognized cases (1,000s)", "認知件数（千件）"))),
      hiki = {
        lab <- if (lg() == "ja") jp_hiki$trigger_ja else if (lg() == "en") jp_hiki$trigger else paste0(jp_hiki$trigger, " / ", jp_hiki$trigger_ja)
        plot_ly(y = factor(lab, levels = rev(lab)), x = jp_hiki$value, type = "bar", orientation = "h", marker = list(color = pal$teal)) |>
          layout(yaxis = list(title = ""), xaxis = list(title = tt("People endorsing (multiple responses)", "回答者数（複数回答）")))
      }
    )
    xt <- if (k %in% c("univ_count", "bully_grade", "hiki")) NULL else list(title = tt("Year", "年"))
    p |> layout(title = list(text = ttl, font = list(size = 12)), margin = list(t = 60), xaxis = xt) |> pl_clean()
  })
  output$ind_lens <- renderUI(lens_card(indicators[[input$ind %||% "noformal"]]))

  output$path3d <- renderPlotly({
    d <- jp_advance; d$pi <- match(d$pathway, jp_pathways)
    tick <- switch(lg(), en = c("Junior coll.", "Senmon", "Graduate", "University"), ja = jp_pathways_ja,
                   c("Junior coll. 短大", "Senmon 専門", "Graduate 大学院", "University 大学"))
    if ((input$path_view %||% "both") == "both") {
      p <- plot_ly()
      for (g in c("Men", "Women")) for (pw in jp_pathways) {
        s <- d[d$gender == g & d$pathway == pw, ]
        gl <- tt(g, if (g == "Men") "男性" else "女性")
        p <- add_trace(p, data = s, x = ~year, y = ~pi + ifelse(g == "Men", -.12, .12), z = ~value,
                       type = "scatter3d", mode = "lines+markers",
                       line = list(width = 6, color = if (g == "Men") pal$grey else pal$blue),
                       marker = list(size = 3, color = if (g == "Men") pal$grey else pal$blue),
                       name = gl, legendgroup = g, showlegend = pw == jp_pathways[1],
                       text = ~paste0(gl, " · ", tick[pi], " · ", year, ": ", value, "%"), hoverinfo = "text")
      }
      ztitle <- tt("Advancement rate (%)", "進学率（%）")
    } else {
      w <- d[d$gender == "Women", ]; m <- d[d$gender == "Men", ]
      gap <- merge(w, m, by = c("year", "pathway", "pi"))
      zm <- t(sapply(seq_along(jp_pathways), function(i) gap$value.x[gap$pi == i] - gap$value.y[gap$pi == i]))
      p <- plot_ly(x = jp_adv_years, y = seq_along(jp_pathways), z = zm, type = "surface",
                   colorscale = list(c(0, pal$grey), c(.5, "#FFFFFF"), c(1, pal$blue)), cmin = -25, cmax = 25,
                   colorbar = list(title = tt("W − M", "女 − 男")))
      ztitle <- tt("Women − Men (points)", "女性 − 男性（ポイント）")
    }
    p |> layout(scene = scene3d(tt("Fiscal year", "年度"), "", ztitle,
                                yaxis = list(title = tt("Pathway", "進路"), tickvals = 1:4, ticktext = tick))) |> pl_clean()
  })

  qv <- reactiveVal(ind_quality)
  observeEvent(input$q_ind, {
    q <- qv(); i <- match(input$q_ind, q$key)
    updateSliderInput(session, "q_clar", value = q$clarity[i])
    updateSliderInput(session, "q_comp", value = q$comparability[i])
    updateSliderInput(session, "q_act", value = q$actionability[i])
  })
  observeEvent(list(input$q_clar, input$q_comp, input$q_act), {
    q <- qv(); i <- match(input$q_ind, q$key); if (is.na(i)) return()
    q$clarity[i] <- input$q_clar; q$comparability[i] <- input$q_comp; q$actionability[i] <- input$q_act
    qv(q)
  }, ignoreInit = TRUE)
  output$qcube <- renderPlotly({
    q <- qv(); selk <- q$key == (input$q_ind %||% "noformal")
    q$lab <- switch(lg(), en = q$label, ja = q$label_ja, paste0(q$label, "<br>", q$label_ja))
    q$dom <- if (lg() == "ja") unname(dom_ja[q$domain]) else q$domain
    cols <- setNames(c(pal$teal, pal$gold, pal$blue, pal$red), if (lg() == "ja") unname(dom_ja[c("Access", "Equality", "Progress", "Wellbeing")]) else c("Access", "Equality", "Progress", "Wellbeing"))
    ax <- function(t) list(range = c(.5, 5.5), title = t)
    plot_ly(q, x = ~clarity, y = ~comparability, z = ~actionability, type = "scatter3d", mode = "markers+text",
            text = ~lab, textposition = "top center", color = ~dom, colors = cols,
            marker = list(size = ifelse(selk, 11, 6), line = list(width = ifelse(selk, 3, 0), color = "#000")), hoverinfo = "text") |>
      layout(scene = scene3d("", "", "", xaxis = ax(tt("Construct clarity", "構成概念の明確さ")),
                             yaxis = ax(tt("Comparability", "比較可能性")), zaxis = ax(tt("Actionability", "行動可能性")))) |> pl_clean()
  })

  output$timeline <- renderPlotly({
    tl <- jp_timeline
    tl$ln <- switch(lg(), en = tl$lane, ja = tl$lane_ja, paste(tl$lane, tl$lane_ja))
    tl$ev <- switch(lg(), en = tl$event, ja = tl$event_ja, paste0(tl$event, "<br>", tl$event_ja))
    plot_ly(tl, x = ~year, y = ~ln, type = "scatter", mode = "markers", text = ~paste0(year, ": ", ev),
            hoverinfo = "text", marker = list(size = 13, color = pal$blue)) |>
      layout(xaxis = list(title = "", range = c(1940, 2026)), yaxis = list(title = "")) |> pl_clean()
  })

  # =================== 2 Edu vs Psych ===================
  ep_data <- reactive({
    set.seed(100 + input$ep_seed)
    n <- input$ep_n; J <- 20
    a <- runif(J, .4, 2.2); b <- runif(J, -2, 2); s <- c(runif(J / 2, 0, .3), runif(J / 2, .6, 1.6))
    th <- rnorm(n)
    pre  <- sapply(1:J, function(j) rbinom(n, 1, logistic(a[j] * (th - b[j]))))
    post <- sapply(1:J, function(j) rbinom(n, 1, logistic(a[j] * (th + input$ep_gain * s[j] - b[j]))))
    tot <- rowSums(pre)
    ritc <- sapply(1:J, function(j) suppressWarnings(cor(pre[, j], tot - pre[, j]))); ritc[is.na(ritc)] <- 0
    list(pre = pre, post = post, ritc = ritc, ppdi = colMeans(post) - colMeans(pre), ppost = colMeans(post), s = s)
  })
  ep_keep <- reactive({
    d <- ep_data(); crit <- if (input$ep_rule == "psy") d$ritc else d$ppdi
    order(crit, decreasing = TRUE)[1:input$ep_k]
  })
  output$ep3d <- renderPlotly({
    d <- ep_data(); keep <- ep_keep()
    kl <- c(tt("Kept", "残す"), tt("Dropped", "除く"))
    df <- data.frame(item = paste0("i", 1:20), x = d$ritc, y = d$ppdi, z = d$ppost,
                     kept = ifelse(1:20 %in% keep, kl[1], kl[2]),
                     taught = ifelse(d$s > .5, tt("Taught content", "指導した内容"), tt("Untaught content", "指導していない内容")))
    plot_ly(df, x = ~x, y = ~y, z = ~z, type = "scatter3d", mode = "markers+text", text = ~item,
            color = ~kept, colors = setNames(c(pal$green, "#BBBBBB"), kl), symbol = ~taught,
            symbols = c("circle", "diamond"), marker = list(size = 6)) |>
      layout(scene = scene3d(tt("Discrimination at pretest (item–rest r)", "事前テストの識別力"),
                             tt("Instructional sensitivity (p post − p pre)", "指導への敏感さ（事後 p − 事前 p）"),
                             tt("p correct after teaching", "指導後の正答率"))) |> pl_clean()
  })
  ep_stats <- reactive({
    d <- ep_data(); keep <- ep_keep()
    pre <- rowSums(d$pre[, keep]); post <- rowSums(d$post[, keep])
    Rk <- suppressWarnings(cor(d$pre[, keep] + 0)); Rk[is.na(Rk)] <- 0; diag(Rk) <- 1
    c(alpha = alpha_from_R(Rk), d = (mean(post) - mean(pre)) / sqrt((var(pre) + var(post)) / 2),
      rank = cor(pre, post, method = "spearman"), ntaught = sum(d$s[keep] > .5))
  })
  output$ep_tab <- renderTable({
    s <- ep_stats()
    df <- data.frame(c(tt("α at pretest (ranking reliability)", "事前の α（順位づけの信頼性）"), tt("Pre→post effect size d", "事前→事後の効果量 d"),
                       tt("Rank stability (Spearman pre–post)", "順位の安定性（事前・事後のスピアマン）"), tt("Kept items that tap taught content", "指導内容を測る残存項目")),
                     c(sprintf("%.2f", s["alpha"]), sprintf("%.2f", s["d"]), sprintf("%.2f", s["rank"]), sprintf("%d / %d", s["ntaught"], input$ep_k)))
    names(df) <- c(tt("Statistic", "統計量"), tt("Value", "値")); df
  })
  output$ep_text <- renderUI(tagList(
    P("Switch the selection rule. Keeping items for ranking usually raises α but drops many taught-content items, so the test becomes less sensitive to instruction. Keeping items for learning gives a larger d but can lower α, because after teaching nearly everyone answers them correctly.",
      "選択ルールを切り替えてみよう。順位づけのために項目を残すと、ふつう α は上がるが、指導内容を測る項目の多くが落ち、テストは指導に鈍くなる。学習の検出のために残すと d は大きくなるが、指導後はほぼ全員が正答するため α が下がることがある。"),
    P("Carver (1974): psychometric and edumetric are two dimensions of a test, not one scale of quality. Cox & Vargas's pre–post difference index is the edumetric item statistic.",
      "Carver（1974）：心理測定と教育測定は、テストの質を測る一本の物差しではなく、テストの二つの次元である。Cox & Vargas の事前・事後差指数は教育測定のための項目統計量である。", cls = "small-note")))

  hens <- reactive(c(A = 50 + 10 * (input$hs_raw - input$hs_mA) / input$hs_sA, B = 50 + 10 * (input$hs_raw - input$hs_mB) / input$hs_sB))
  output$hs_plot <- renderPlotly({
    x <- seq(0, 100, .5); h <- hens()
    plot_ly() |>
      add_lines(x = x, y = dnorm(x, input$hs_mA, input$hs_sA), name = tt("Norm group A", "基準集団 A"), line = list(color = pal$blue)) |>
      add_lines(x = x, y = dnorm(x, input$hs_mB, input$hs_sB), name = tt("Norm group B", "基準集団 B"), line = list(color = pal$gold)) |>
      layout(xaxis = list(title = tt("Raw score", "素点")), yaxis = list(title = tt("Density", "密度")),
             shapes = list(
               list(type = "line", x0 = input$hs_raw, x1 = input$hs_raw, y0 = 0, y1 = 1, yref = "paper", line = list(color = pal$ink, width = 3)),
               list(type = "rect", x0 = input$hs_cut, x1 = 100, y0 = 0, y1 = 1, yref = "paper", fillcolor = "rgba(46,139,87,.08)", line = list(width = 0))),
             annotations = list(
               list(x = input$hs_raw, y = 1, yref = "paper", showarrow = FALSE, yanchor = "bottom",
                    text = sprintf("%s A = %.1f | B = %.1f", tt("Hensachi", "偏差値"), h["A"], h["B"])),
               list(x = (input$hs_cut + 100) / 2, y = .9, yref = "paper", showarrow = FALSE, font = list(color = pal$green),
                    text = tt("Can-do criterion met", "Can-Do 基準を達成")))) |> pl_clean()
  })
  output$hs_text <- renderUI({
    h <- hens(); met <- input$hs_raw >= input$hs_cut
    tagList(h5(L("Same answers, two meanings", "同じ解答、二つの意味")),
      P(sprintf("Raw score %d gives hensachi %.1f in group A but %.1f in group B.", input$hs_raw, h["A"], h["B"]),
        sprintf("素点 %d 点は、集団 A では偏差値 %.1f、集団 B では %.1f になる。", input$hs_raw, h["A"], h["B"])),
      P("Hensachi = 50 + 10 × (x − mean) / SD. It is a norm-referenced score: it tells you where a student ranks among the people who happened to sit that particular mock exam (Sugimoto: hensachi supplied by commercial outlets).",
        "偏差値 = 50 + 10 × (x − 平均) / SD。偏差値は集団準拠の得点であり、その模試をたまたま受けた人たちの中での位置を示す（杉本：偏差値は商業的な業者が提供している）。"),
      P(paste0("The criterion judgement is ", if (met) "MET" else "NOT met", " in both groups, because a criterion-referenced (edumetric) score does not depend on who else took the test."),
        paste0("到達基準の判定はどちらの集団でも「", if (met) "達成" else "未達成", "」である。目標準拠（教育測定的）の得点は、ほかに誰が受験したかに左右されないからである。")),
      PB("Which inference do universities make when they rank by hensachi, and which validity evidence would support it (predictive? consequential?)",
         "大学が偏差値で順位づけするとき、どのような推論をしているのか。それを支えるのはどの妥当性の証拠か（予測的？ 結果的？）"))
  })

  # =================== 3 Data Box ===================
  db_vars <- c("Vocabulary", "Grammar (GJT)", "Reading speed", "Speaking anxiety", "Fear of neg. eval.", "Willingness to communicate")
  db_vars_ja <- c("語彙", "文法（GJT）", "読解速度", "スピーキング不安", "否定的評価への恐れ", "コミュニケーションへの積極性")
  db_short <- reactive(switch(lg(), ja = c("語彙", "文法", "読解", "不安", "評価懸念", "積極性"), c("Vocab", "GJT", "Read", "Anx", "FNE", "WTC")))
  output$db_fix <- renderUI({
    t <- input$db_tech %||% "R"
    if (t %in% c("R", "Q")) sliderInput("db_o", L("Fixed occasion", "固定する機会"), 1, input$db_no, 1, step = 1)
    else if (t %in% c("P", "O")) sliderInput("db_p", L("Fixed person", "固定する人"), 1, input$db_np, 1, step = 1)
    else sel("db_v", L("Fixed variable", "固定する変数"), setNames(1:6, Lc(db_vars, db_vars_ja)))
  })
  db_data <- reactive({
    set.seed(7 + input$db_seed)
    P_ <- input$db_np; O <- input$db_no
    Tt <- rnorm(P_); A <- -.4 * Tt + sqrt(1 - .16) * rnorm(P_); slope <- 1 + .5 * rnorm(P_)
    Y <- array(NA, c(P_, 6, O))
    for (o in 1:O) {
      g <- input$db_growth * (o - 1) / max(1, O - 1) * slope; S <- rnorm(P_)
      prof <- input$db_trait * Tt + g; anx <- input$db_trait * A + input$db_state * S
      Y[, 1, o] <- prof + rnorm(P_, 0, .6); Y[, 2, o] <- prof + rnorm(P_, 0, .6)
      Y[, 3, o] <- prof - .3 * input$db_state * S + rnorm(P_, 0, .8)
      Y[, 4, o] <- anx + rnorm(P_, 0, .6); Y[, 5, o] <- anx + rnorm(P_, 0, .6)
      Y[, 6, o] <- -.6 * anx + .3 * prof + rnorm(P_, 0, .7)
    }
    Y
  })
  db_slice <- reactive({
    Y <- db_data(); t <- input$db_tech %||% "R"
    if (isTRUE(input$db_std)) for (v in 1:6) Y[, v, ] <- (Y[, v, ] - mean(Y[, v, ])) / sd(Y[, v, ])
    o <- min(req(if (t %in% c("R", "Q")) input$db_o else 1), dim(Y)[3])
    p <- min(req(if (t %in% c("P", "O")) input$db_p else 1), dim(Y)[1])
    v <- as.integer(req(if (t %in% c("S", "T")) input$db_v else 1))
    vl <- db_short(); pl <- paste0(if (lg() == "ja") "人" else "P", 1:dim(Y)[1]); wl <- paste0(if (lg() == "ja") "週" else "W", 1:dim(Y)[3])
    switch(t,
      R = list(M = Y[, , o], lab = vl, what = c("variables", "変数"), rows = c("persons", "人"), fix = c("o", o)),
      Q = list(M = t(Y[, , o]), lab = pl, what = c("persons", "人"), rows = c("variables", "変数"), fix = c("o", o)),
      P = list(M = t(Y[p, , ]), lab = vl, what = c("variables", "変数"), rows = c("occasions", "機会"), fix = c("p", p)),
      O = list(M = Y[p, , ], lab = wl, what = c("occasions", "機会"), rows = c("variables", "変数"), fix = c("p", p)),
      S = list(M = t(Y[, v, ]), lab = pl, what = c("persons", "人"), rows = c("occasions", "機会"), fix = c("v", v)),
      T = list(M = Y[, v, ], lab = wl, what = c("occasions", "機会"), rows = c("persons", "人"), fix = c("v", v)))
  })
  output$db_title <- renderUI({
    s <- db_slice(); k <- ncol(s$M)
    L(sprintf("%s-technique: correlate %s across %s (%d × %d)", input$db_tech, s$what[1], s$rows[1], k, k),
      sprintf("%s 技法：%sを通じた%s間の相関（%d × %d）", input$db_tech, s$rows[2], s$what[2], k, k))
  })
  output$db_cube <- renderPlotly({
    Y <- db_data(); P_ <- dim(Y)[1]; O <- dim(Y)[3]
    g <- expand.grid(p = 1:P_, v = 1:6, o = 1:O)
    s <- db_slice(); f <- s$fix; idx <- as.integer(f[2])
    selg <- switch(f[1], o = g$o == idx, p = g$p == idx, v = g$v == idx)
    g$val <- Y[cbind(g$p, g$v, g$o)]
    vn <- if (lg() == "ja") db_vars_ja else db_vars
    plot_ly() |>
      add_trace(data = g[!selg, ], x = ~p, y = ~v, z = ~o, type = "scatter3d", mode = "markers",
                marker = list(size = 2, color = "#B0B7BF", opacity = .25), hoverinfo = "none") |>
      add_trace(data = g[selg, ], x = ~p, y = ~v, z = ~o, type = "scatter3d", mode = "markers",
                marker = list(size = 4.5, color = ~val, colorscale = div_scale, showscale = FALSE),
                text = ~sprintf("%s %d · %s · %s %d<br>%.2f", tt("Person", "人"), p, vn[v], tt("week", "週"), o, val), hoverinfo = "text") |>
      layout(showlegend = FALSE,
             scene = list(xaxis = list(title = tt("Persons", "人")), yaxis = list(title = "", tickvals = 1:6, ticktext = db_short()),
                          zaxis = list(title = tt("Occasions", "機会")), camera = list(eye = list(x = 1.7, y = -1.5, z = .9)))) |> pl_clean()
  })
  output$db_heat <- renderPlotly({
    s <- db_slice(); R <- suppressWarnings(cor(s$M)); dimnames(R) <- list(s$lab, s$lab)
    plot_ly(x = s$lab, y = s$lab, z = R, type = "heatmap", colorscale = div_scale, zmin = -1, zmax = 1,
            hovertemplate = "%{y} × %{x}: r = %{z:.2f}<extra></extra>") |>
      layout(yaxis = list(autorange = "reversed"), xaxis = list(tickangle = -40)) |> pl_clean()
  })
  db_txt <- list(
    R = c("R-technique is ordinary psychometrics: individual differences in a cross-section. Factor analysis of this matrix gives TRAIT structure (proficiency vs. anxiety cluster). Raise 'State' strength and watch the anxiety cluster blur.",
          "R 技法は通常の心理測定であり、横断面での個人差を扱う。この行列を因子分析すると「特性」の構造（熟達度と不安のまとまり）が得られる。「状態」の強さを上げると、不安のまとまりがぼやけていく。"),
    Q = c("Q-technique groups people into TYPES (learner profiles). Untick 'standardize' and Q correlations are dominated by the variables' scale means, a classic Q-technique artefact.",
          "Q 技法は人を「タイプ」（学習者のプロフィール）に分ける。「標準化」のチェックを外すと、Q 相関は変数の尺度平均に支配される。これは Q 技法の古典的な人工物である。"),
    P = c("P-technique is the idiographic, within-person view (one learner over weeks). With few occasions it is unstable; add occasions. Growth makes proficiency variables correlate within a person even if they would not across persons. This is the edumetric, learning view.",
          "P 技法は個性記述的な個人内の見方（1 人の学習者を数週間にわたって追う）である。機会が少ないと不安定なので、機会を増やそう。伸びがあると、人を通じては相関しない熟達度の変数でも、個人内では相関する。これは教育測定的な、学習の見方である。"),
    O = c("O-technique asks which weeks resembled each other for this learner (e.g., exam weeks), which is useful for formative assessment and learning diaries.",
          "O 技法は、この学習者にとってどの週が互いに似ていたか（例：試験の週）を問う。形成的評価や学習日誌に役立つ。"),
    S = c("S-technique correlates people over time on one variable: who changes together (e.g., peers in the same class).",
          "S 技法は、一つの変数について人と人の時間的変化の相関をとる。誰が一緒に変化するか（例：同じクラスの仲間）。"),
    T = c("T-technique correlates occasions across persons: the test–retest STABILITY of one variable. Trait-like variables give high off-diagonal values; state-dominated ones decay. This is reliability seen from the data box.",
          "T 技法は人を通じて機会と機会の相関をとる。一つの変数の再検査「安定性」である。特性的な変数では非対角の値が高く、状態に支配された変数では低下する。データボックスから見た信頼性である。"))
  output$db_text <- renderUI({
    x <- db_txt[[input$db_tech %||% "R"]]
    tagList(P(x[1], x[2]),
      P("Cattell's covariation chart (data box): any 2D face of persons × variables × occasions can be correlated in two directions, which gives six techniques. Revelle's Psychometric Theory opens with this framework (with Coombs' theory of data). Compare Skinner et al. (2023), motivation 'in the wild'.",
        "キャッテルの共変動図（データボックス）：人 × 変数 × 機会のどの 2 次元の面も二つの方向で相関をとることができ、六つの技法が得られる。Revelle の Psychometric Theory はこの枠組み（Coombs のデータ理論とともに）から始まる。Skinner ら（2023）の「野生の」動機づけと比べてみよう。", cls = "small-note"))
  })

  # =================== 4 Factor space ===================
  fa_res <- reactive({
    set.seed(11 + input$fa_seed)
    k <- input$fa_k; ipf <- input$fa_ipf; p <- k * ipf
    Lm <- matrix(0, p, k)
    for (f in 1:k) { rows <- ((f - 1) * ipf + 1):(f * ipf); Lm[rows, f] <- input$fa_lam; Lm[rows[1], f %% k + 1] <- input$fa_cross }
    Phi <- matrix(input$fa_phi, k, k); diag(Phi) <- 1
    Sig <- Lm %*% Phi %*% t(Lm); diag(Sig) <- 1
    X <- MASS::mvrnorm(input$fa_n, rep(0, p), Sig); colnames(X) <- paste0("i", 1:p)
    fit <- tryCatch(factanal(X, factors = min(input$fa_nf, 3), rotation = input$fa_rot %||% "varimax"), error = function(e) NULL)
    ev <- eigen(cor(X), only.values = TRUE)$values
    rnd <- rowMeans(replicate(20, eigen(cor(matrix(rnorm(input$fa_n * p), ncol = p)), only.values = TRUE)$values))
    list(X = X, fit = fit, true = rep(1:k, each = ipf), ev = ev, rnd = rnd, k = k)
  })
  output$fa3d <- renderPlotly({
    r <- fa_res(); validate(need(!is.null(r$fit), tt("This model could not be estimated: try more items per factor or fewer factors.", "このモデルは推定できません。因子あたりの項目を増やすか、因子数を減らしてください。")))
    Lh <- unclass(r$fit$loadings); Lh <- cbind(Lh, matrix(0, nrow(Lh), 3 - ncol(Lh)))
    df <- data.frame(item = rownames(Lh), x = Lh[, 1], y = Lh[, 2], z = Lh[, 3], f = paste(tt("True factor", "真の因子"), r$true))
    seg <- do.call(rbind, lapply(1:nrow(df), function(i) data.frame(x = c(0, df$x[i], NA), y = c(0, df$y[i], NA), z = c(0, df$z[i], NA), f = df$f[i])))
    cols <- c(pal$blue, pal$red, pal$green)
    plot_ly() |>
      add_trace(data = sphere_wire(), x = ~x, y = ~y, z = ~z, type = "scatter3d", mode = "lines", line = list(color = "rgba(29,34,48,.12)", width = 1), hoverinfo = "none", showlegend = FALSE) |>
      add_trace(data = seg, x = ~x, y = ~y, z = ~z, color = ~f, colors = cols, type = "scatter3d", mode = "lines", line = list(width = 5), showlegend = FALSE, hoverinfo = "none") |>
      add_trace(data = df, x = ~x, y = ~y, z = ~z, color = ~f, colors = cols, type = "scatter3d", mode = "markers+text", text = ~item,
                marker = list(size = 4), hovertext = ~sprintf("%s: (%.2f, %.2f, %.2f) h² = %.2f", item, x, y, z, x^2 + y^2 + z^2), hoverinfo = "text") |>
      layout(scene = scene3d("", "", "", aspectmode = "cube", xaxis = list(range = c(-1, 1), title = "F1"),
                             yaxis = list(range = c(-1, 1), title = "F2"), zaxis = list(range = c(-1, 1), title = "F3"))) |> pl_clean()
  })
  output$fa_scree <- renderPlotly({
    r <- fa_res(); n <- length(r$ev)
    plot_ly(x = 1:n) |> add_lines(y = r$ev, name = tt("Observed", "観測"), line = list(color = pal$blue)) |>
      add_markers(y = r$ev, showlegend = FALSE, marker = list(color = pal$blue)) |>
      add_lines(y = r$rnd, name = tt("Random (parallel)", "ランダム（平行分析）"), line = list(color = pal$red, dash = "dash")) |>
      layout(xaxis = list(title = tt("Component", "成分")), yaxis = list(title = tt("Eigenvalue", "固有値")), legend = list(x = .5, y = .95)) |> pl_clean()
  })
  output$fa_rel <- renderTable({
    r <- fa_res()
    out <- do.call(rbind, lapply(1:r$k, function(f) {
      cols <- which(r$true == f)
      L1 <- tryCatch(as.numeric(factanal(r$X[, cols], 1)$loadings), error = function(e) rep(NA, length(cols)))
      data.frame(s = paste(tt("Factor", "因子"), f), a = alpha_from_R(cor(r$X[, cols])), o = omega_total(L1))
    }))
    out <- rbind(out, data.frame(s = tt("All items", "全項目"), a = alpha_from_R(cor(r$X)), o = NA))
    names(out) <- c(tt("Scale", "尺度"), "α", "ω_t"); out
  }, digits = 2, na = "–")
  output$fa_load <- renderTable({
    r <- fa_res(); req(r$fit); Lh <- unclass(r$fit$loadings)
    d <- data.frame(rownames(Lh), r$true, round(Lh, 2), round(1 - r$fit$uniquenesses, 2))
    names(d) <- c(tt("Item", "項目"), tt("True", "真"), paste0("F", seq_len(ncol(Lh))), "h²"); d
  })

  # =================== 5 IRT ===================
  irt_p <- function(t1, t2) {
    a1 <- input$irt_a1; a2 <- input$irt_a2; b <- input$irt_b
    if ((input$irt_model %||% "comp") == "comp") logistic(a1 * t1 + a2 * t2 - b * sqrt(a1^2 + a2^2)) else logistic(a1 * (t1 - b)) * logistic(a2 * (t2 - b))
  }
  output$irt3d <- renderPlotly({
    th <- seq(-3, 3, length.out = 41)
    Z <- outer(th, th, function(y, x) irt_p(x, y))
    plot_ly(x = th, y = th, z = Z, type = "surface", colorscale = "Viridis", cmin = 0, cmax = 1,
            contours = list(z = list(show = TRUE, start = .1, end = .9, size = .1, color = "white", usecolormap = FALSE)),
            colorbar = list(title = tt("P(correct)", "正答確率"))) |>
      add_trace(x = input$irt_p1, y = input$irt_p2, z = irt_p(input$irt_p1, input$irt_p2) + .02, type = "scatter3d", mode = "markers",
                marker = list(size = 7, color = pal$red), name = tt("Learner", "学習者"), inherit = FALSE) |>
      layout(scene = scene3d(paste("θ1:", input$irt_l1), paste("θ2:", input$irt_l2), tt("P(correct)", "正答確率"))) |> pl_clean()
  })
  output$irt_text <- renderUI({
    pp <- irt_p(input$irt_p1, input$irt_p2); ang <- atan2(input$irt_a2, input$irt_a1) * 180 / pi
    tagList(h5(L(sprintf("Learner's P(correct) = %.2f", pp), sprintf("学習者の正答確率 = %.2f", pp))),
      P(sprintf("Item direction: %.0f° from the %s axis (0° = pure %s, 90° = pure %s).", ang, input$irt_l1, input$irt_l1, input$irt_l2),
        sprintf("項目の向き：%s 軸から %.0f°（0° = 純粋な %s、90° = 純粋な %s）。", input$irt_l1, ang, input$irt_l1, input$irt_l2)),
      P("Compensatory: strength in one skill offsets weakness in the other; contour lines are diagonal. Non-compensatory: both are needed; contours bend into an L shape.",
        "補償型：一方の技能の強さが他方の弱さを補う。等高線は斜めになる。非補償型：両方が必要で、等高線は L 字型に曲がる。"),
      PB("Construct span: a reading item with a2 > 0 measures grammar as well as vocabulary. Is that construct-relevant variance or construct-irrelevant variance? That depends on your construct definition.",
         "構成概念の幅：a2 > 0 の読解項目は、語彙だけでなく文法も測っている。それは構成概念に関連する分散か、無関係な分散か。答えは構成概念の定義次第である。"),
      P("Revelle Ch. 8 (IRT); Reckase's MIRT. In R: mirt::mirt(data, 2, itemtype = '2PL')", "Revelle 第 8 章（IRT）、Reckase の MIRT。R では mirt::mirt(data, 2, itemtype = '2PL')", cls = "small-note"))
  })
  ii_items <- reactive({ set.seed(5); n <- input$ii_n
    list(b = input$ii_bmean + input$ii_bspread * qnorm(ppoints(n)), a = pmax(.2, input$ii_a + rnorm(n, 0, .3)), n = n, c = input$ii_c) })
  output$ii_icc <- renderPlotly({
    it <- ii_items(); th <- seq(-4, 4, .05); p <- plot_ly()
    for (j in 1:it$n) p <- add_lines(p, x = th, y = it$c + (1 - it$c) * logistic(1.7 * it$a[j] * (th - it$b[j])), line = list(width = 1.5),
                                     name = sprintf("b=%.1f a=%.1f", it$b[j], it$a[j]), showlegend = FALSE)
    p |> layout(xaxis = list(title = tt("θ (ability)", "θ（能力）")), yaxis = list(title = tt("P(correct)", "正答確率"))) |> pl_clean()
  })
  output$ii_info <- renderPlotly({
    it <- ii_items(); th <- seq(-4, 4, .05); cc <- it$c
    I <- rowSums(sapply(1:it$n, function(j) { P_ <- cc + (1 - cc) * logistic(1.7 * it$a[j] * (th - it$b[j]))
      (1.7 * it$a[j])^2 * ((P_ - cc)^2 / (1 - cc)^2) * ((1 - P_) / P_) }))
    plot_ly(x = th) |> add_lines(y = I, name = tt("Information", "情報量"), line = list(color = pal$blue, width = 3)) |>
      add_lines(y = 1 / sqrt(I), name = tt("SE(θ)", "標準誤差"), yaxis = "y2", line = list(color = pal$red, dash = "dash")) |>
      layout(xaxis = list(title = "θ"), yaxis = list(title = tt("Test information", "テスト情報量")),
             yaxis2 = list(title = "SE", overlaying = "y", side = "right", range = c(0, 2)), legend = list(x = .02, y = .98)) |> pl_clean()
  })
  output$dif_plot <- renderPlotly({
    th <- seq(-4, 4, .05); en <- logistic(1.7 * 1.3 * th); jpv <- logistic(1.7 * 1.3 * input$dif_nu * (th - input$dif_u))
    plot_ly(x = th) |>
      add_lines(y = en, name = tt("English version", "英語版"), line = list(color = pal$blue, width = 3)) |>
      add_lines(y = jpv, name = tt("Japanese version", "日本語版"), line = list(color = pal$red, width = 3)) |>
      add_ribbons(ymin = pmin(en, jpv), ymax = pmax(en, jpv), name = tt("DIF area", "DIF の面積"), fillcolor = "rgba(201,162,39,.3)", line = list(width = 0)) |>
      layout(xaxis = list(title = tt("Same latent anxiety / ability (θ)", "同じ潜在的な不安・能力（θ）")), yaxis = list(title = tt("P(endorse / correct)", "肯定・正答の確率")),
             annotations = list(list(x = 2.5, y = .15, showarrow = FALSE, text = sprintf("%s ≈ %.2f", tt("Unsigned area", "面積（符号なし）"), sum(abs(en - jpv)) * .05)))) |> pl_clean()
  })

  # =================== 6 Construct span ===================
  cs_facets <- reactive({ f <- trimws(strsplit(input$cs_facets %||% "", "\n")[[1]]); f <- f[nzchar(f)]; if (length(f) < 2) c("Facet A", "Facet B") else head(f, 10) })
  cs_calc <- function(m, n, K, rho, lam) {
    N <- m * n; same <- m * n * (n - 1); diff <- N * (N - 1) - same
    VX <- N + same * lam^2 + diff * lam^2 * rho
    VD <- (1 + (K - 1) * rho) / K
    c(alpha = if (N > 1) (N / (N - 1)) * (1 - N / VX) else NA,
      broad = N * lam * VD / sqrt(VX * VD), narrow = lam * (n + (N - n) * rho) / sqrt(VX))
  }
  output$cs3d <- renderPlotly({
    K <- length(cs_facets()); ns <- 1:10; ms <- 1:K
    grid <- function(w) outer(ns, ms, Vectorize(function(n, m) cs_calc(m, n, K, input$cs_rho, input$cs_lam)[w]))
    ttl <- c(alpha = tt("Reliability α", "信頼性 α"), broad = tt("r with whole-domain criterion", "領域全体の基準との r"),
             narrow = tt("r with facet-1 criterion", "側面 1 の基準との r"), both = tt("α (blue) · broad validity (orange)", "α（青）・広い基準の妥当性（橙）"))
    srf <- input$cs_surface %||% "alpha"; p <- plot_ly()
    if (srf %in% c("alpha", "both")) p <- add_surface(p, x = ms, y = ns, z = grid("alpha"), colorscale = list(c(0, "#dbe9f6"), c(1, pal$blue)), showscale = FALSE, opacity = .9)
    if (srf %in% c("broad", "both")) p <- add_surface(p, x = ms, y = ns, z = grid("broad"), colorscale = list(c(0, "#f9e3c9"), c(1, "#D35400")), showscale = FALSE, opacity = .85)
    if (srf == "narrow") p <- add_surface(p, x = ms, y = ns, z = grid("narrow"), colorscale = list(c(0, "#d8f0e0"), c(1, pal$green)), showscale = FALSE)
    p |> layout(scene = scene3d("", tt("Items per facet (depth)", "側面あたりの項目数（深さ）"), "",
                                xaxis = list(title = tt("Facets covered (span)", "扱う側面（幅）"), tickvals = ms, ticktext = substr(cs_facets(), 1, 10)),
                                zaxis = list(range = c(0, 1), title = ttl[[srf]]))) |> pl_clean()
  })
  output$cs2d <- renderPlotly({
    K <- length(cs_facets()); N <- input$cs_N
    res <- t(sapply(1:K, function(m) cs_calc(m, N / m, K, input$cs_rho, input$cs_lam)))
    plot_ly(x = 1:K) |>
      add_lines(y = res[, "alpha"], name = "α", line = list(color = pal$blue, width = 3)) |>
      add_lines(y = res[, "broad"], name = tt("Broad validity", "広い基準の妥当性"), line = list(color = "#D35400", width = 3)) |>
      add_lines(y = res[, "narrow"], name = tt("Narrow validity", "狭い基準の妥当性"), line = list(color = pal$green, dash = "dash")) |>
      layout(xaxis = list(title = tt(sprintf("Facets covered by %d items", N), sprintf("%d 項目で扱う側面の数", N)), dtick = 1),
             yaxis = list(title = "", range = c(0, 1)), legend = list(orientation = "h", y = -.25)) |> pl_clean()
  })
  output$cs_text <- renderUI({
    K <- length(cs_facets()); N <- input$cs_N
    nar <- cs_calc(1, N, K, input$cs_rho, input$cs_lam); wid <- cs_calc(K, N / K, K, input$cs_rho, input$cs_lam)
    tagList(
      P(sprintf("With %d items on ONE facet: α = %.2f, broad validity = %.2f. Spread over all %d facets: α = %.2f, broad validity = %.2f.", N, nar["alpha"], nar["broad"], K, wid["alpha"], wid["broad"]),
        sprintf("%d 項目を一つの側面に集中させると α = %.2f、広い基準の妥当性 = %.2f。%d の側面すべてに分散させると α = %.2f、広い基準の妥当性 = %.2f。", N, nar["alpha"], nar["broad"], K, wid["alpha"], wid["broad"])),
      P("Construct span is how much of the construct's domain the items cover. Narrow span gives high internal consistency (fidelity), while broad span lowers α but captures more of the construct (bandwidth). This is Cronbach & Gleser's bandwidth–fidelity dilemma and Loevinger's attenuation paradox: very high α can signal construct underrepresentation (Isaacs, 2025).",
        "構成概念の幅とは、項目が構成概念の領域をどれだけカバーしているかである。幅が狭いと内的一貫性（忠実度）は高くなり、幅が広いと α は下がるが構成概念をより多く捉える（帯域幅）。これは Cronbach & Gleser の帯域幅−忠実度のジレンマであり、Loevinger の希薄化のパラドックスである。非常に高い α は構成概念の過少代表のサインでありうる（Isaacs, 2025）。"),
      P("Swann et al. (2007) make the same point: match the breadth of the predictor to the breadth of the criterion.",
        "Swann ら（2007）も同じ点を指摘している：予測変数の幅を基準の幅に合わせよ。", cls = "small-note"))
  })

  # =================== 7 Nomological net ===================
  nn_presets <- list(
    flca = data.frame(name = c("Fear of negative evaluation", "Communication apprehension", "L2 speaking self-efficacy", "Willingness to communicate",
                               "Speaking proficiency", "Extraversion", "Social desirability", "Shoe size"),
                      name_ja = c("否定的評価への恐れ", "コミュニケーション不安", "L2 スピーキング自己効力感", "コミュニケーションへの積極性",
                                  "スピーキング熟達度", "外向性", "社会的望ましさ", "靴のサイズ"),
                      role = c("Convergent", "Convergent", "Convergent (−)", "Criterion (concurrent)", "Criterion (predictive)", "Discriminant", "Method (CIV check)", "Discriminant (null)"),
                      role_ja = c("収束的", "収束的", "収束的（負）", "基準（併存的）", "基準（予測的）", "弁別的", "方法（CIV の確認）", "弁別的（無相関）"),
                      exp = c(.60, .60, -.50, -.40, -.30, -.15, 0, 0)),
    gjt = data.frame(name = c("Metalinguistic knowledge", "Oral accuracy", "Vocabulary size", "Years of immersion", "Age of onset",
                              "Working memory", "Speaking anxiety", "Typing speed"),
                     name_ja = c("メタ言語知識", "口頭の正確さ", "語彙サイズ", "イマージョン年数", "学習開始年齢", "ワーキングメモリ", "スピーキング不安", "タイピング速度"),
                     role = c("Convergent", "Convergent", "Convergent", "Known groups / criterion", "Known groups (−)", "Discriminant", "Discriminant", "Method (CIV check)"),
                     role_ja = c("収束的", "収束的", "収束的", "既知集団・基準", "既知集団（負）", "弁別的", "弁別的", "方法（CIV の確認）"),
                     exp = c(.60, .50, .50, .40, -.40, .20, -.10, 0)),
    aut = data.frame(name = c("Other divergent thinking task", "Openness to experience", "Creative achievement", "Fluid intelligence",
                              "Verbal fluency (letters)", "Extraversion", "L2 proficiency (if AUT in L2)", "Response-typing speed"),
                     name_ja = c("他の拡散的思考課題", "経験への開放性", "創造的達成", "流動性知能", "言語流暢性（文字）", "外向性", "L2 熟達度（L2 で AUT を行う場合）", "回答の入力速度"),
                     role = c("Convergent", "Convergent", "Criterion (predictive)", "Related (moderate)", "Method overlap", "Discriminant", "CIV check", "CIV check"),
                     role_ja = c("収束的", "収束的", "基準（予測的）", "関連（中程度）", "方法の重なり", "弁別的", "CIV の確認", "CIV の確認"),
                     exp = c(.50, .40, .30, .30, .40, .10, 0, 0))
  )
  nn_cur <- reactive(nn_presets[[input$nn_preset %||% "flca"]])
  output$nn_sliders <- renderUI({
    d <- nn_cur(); input$nn_reset
    lapply(seq_len(nrow(d)), function(i) sliderInput(paste0("nn_r", i), L(paste0("Observed r: ", d$name[i]), paste0("観測 r：", d$name_ja[i])), -1, 1, d$exp[i], step = .05))
  })
  nn_obs <- reactive({
    d <- nn_cur(); d$obs <- sapply(seq_len(nrow(d)), function(i) input[[paste0("nn_r", i)]] %||% d$exp[i])
    ci <- t(sapply(d$obs, fisher_ci, n = input$nn_n)); d$lo <- ci[, 1]; d$hi <- ci[, 2]
    d$verdict <- mapply(function(e, o, lo, hi) {
      if (abs(e) > .1) { if ((e > 0 && lo > 0) || (e < 0 && hi < 0)) "ok" else if ((e > 0 && hi < 0) || (e < 0 && lo > 0)) "bad" else "weak" }
      else { if (abs(o) < .2 && lo > -.3 && hi < .3) "ok" else if (lo > .1 || hi < -.1) "bad" else "weak" }
    }, d$exp, d$obs, d$lo, d$hi)
    d
  })
  vlab <- function(v) unname(c(ok = tt("Supports", "支持"), bad = tt("Contradicts", "矛盾"), weak = tt("Weak / unclear", "弱い・不明確"))[v])
  output$nn3d <- renderPlotly({
    d <- nn_obs(); n <- nrow(d); dirs <- fib_sphere(n)
    pos_o <- dirs * (1.15 - abs(d$obs)); pos_e <- dirs * (1.15 - abs(d$exp))
    nm <- switch(lg(), en = d$name, ja = d$name_ja, paste0(d$name, "<br>", d$name_ja))
    tgt <- paste(switch(input$nn_preset %||% "flca", flca = "FLCA", gjt = "GJT", aut = "AUT"), tt("(new)", "（新）"))
    p <- plot_ly()
    for (i in 1:n) p <- add_trace(p, x = c(0, pos_o[i, 1]), y = c(0, pos_o[i, 2]), z = c(0, pos_o[i, 3]), type = "scatter3d", mode = "lines",
                                  line = list(width = 2 + 10 * abs(d$obs[i]), color = if (d$obs[i] >= 0) pal$green else pal$red), hoverinfo = "none", showlegend = FALSE)
    cols <- c(ok = pal$green, bad = pal$red, weak = pal$gold)
    p |>
      add_trace(x = pos_e[, 1], y = pos_e[, 2], z = pos_e[, 3], type = "scatter3d", mode = "markers",
                marker = list(size = 9, color = "rgba(150,150,150,.25)", line = list(color = "#999", width = 1)), hoverinfo = "none") |>
      add_trace(x = pos_o[, 1], y = pos_o[, 2], z = pos_o[, 3], type = "scatter3d", mode = "markers+text", text = nm, textfont = list(size = 11),
                marker = list(size = 8, color = unname(cols[d$verdict])),
                hovertext = sprintf("%s<br>%s<br>%s %.2f · %s %.2f [%.2f, %.2f]", nm, tt(d$role, d$role_ja), tt("expected", "予測"), d$exp, tt("observed", "観測"), d$obs, d$lo, d$hi), hoverinfo = "text") |>
      add_trace(x = 0, y = 0, z = 0, type = "scatter3d", mode = "markers+text", text = tgt, marker = list(size = 13, color = pal$ink)) |>
      layout(showlegend = FALSE, margin = list(l = 0, r = 0, t = 0, b = 0),
             scene = list(aspectmode = "cube", camera = list(eye = list(x = 1.25, y = 1.25, z = .7)),
                          xaxis = list(visible = FALSE, range = c(-1.25, 1.25)), yaxis = list(visible = FALSE, range = c(-1.25, 1.25)),
                          zaxis = list(visible = FALSE, range = c(-1.25, 1.25)))) |> pl_clean()
  })
  output$nn_tab <- renderTable({
    d <- nn_obs()
    br <- function(en, ja) tt(en, ja, "<br>")
    vl <- c(ok = br("Supports", "支持"), bad = br("Contradicts", "矛盾"), weak = br("Weak / unclear", "弱い・不明確"))
    out <- data.frame(br(d$name, d$name_ja), br(d$role, d$role_ja), sprintf("%.2f", d$exp), sprintf("%.2f<br>[%.2f, %.2f]", d$obs, d$lo, d$hi), unname(vl[d$verdict]))
    names(out) <- c(br("Construct", "構成概念"), br("Role", "役割"), br("Expected", "予測"), br("Observed [95% CI]", "観測 [95% CI]"), br("Verdict", "判定")); out
  }, sanitize.text.function = function(x) x, class = "table table-sm small")
  output$nn_text <- renderUI({
    d <- nn_obs(); k <- sum(d$verdict == "ok")
    tagList(P(sprintf("%d of %d predicted links supported at n = %d.", k, nrow(d), input$nn_n), sprintf("n = %d で、予測した %d 本のつながりのうち %d 本が支持された。", input$nn_n, nrow(d), k)),
      P("Cronbach & Meehl (1955): a construct's meaning comes from its nomological network, the set of lawful relations to other constructs and observables. Validation tests the whole net: convergent links should be strong, discriminant links near zero, criterion links in the predicted direction (Boateng et al., Step 9).",
        "Cronbach & Meehl（1955）：構成概念の意味は、他の構成概念や観察可能なものとの法則的な関係の集まり、すなわち法則定立ネットワークから生まれる。妥当化はネットワーク全体を検証する。収束的なつながりは強く、弁別的なつながりはゼロに近く、基準とのつながりは予測した方向に出るはずである（Boateng ら、ステップ 9）。"),
      PB("Try it: set 'Social desirability' to .45. The FLCA scale now partly measures impression management, which is construct-irrelevant variance. How would you redesign the items?",
         "やってみよう：「社会的望ましさ」を .45 にする。FLCA 尺度は印象操作の一部も測っていることになり、これは構成概念と無関係な分散である。項目をどう作り直すか？"))
  })

  mt_mat <- reactive({
    tr <- if (lg() == "ja") c("不安", "効力感", "積極性") else c("Anx", "SE", "WTC")
    me <- if (lg() == "ja") c("自己", "教員", "観察") else c("Self", "Teacher", "Observed")
    lab <- as.vector(outer(tr, me, paste, sep = "·"))
    lt <- input$mt_trait; lm <- min(input$mt_method, sqrt(max(0, 1 - lt^2)))
    Phi <- matrix(c(1, -input$mt_phi, -input$mt_phi * .8, -input$mt_phi, 1, input$mt_phi, -input$mt_phi * .8, input$mt_phi, 1), 3)
    R <- matrix(NA, 9, 9); type <- matrix("", 9, 9)
    for (i in 1:9) for (j in 1:9) {
      ti <- (i - 1) %% 3 + 1; mi <- (i - 1) %/% 3 + 1; tj <- (j - 1) %% 3 + 1; mj <- (j - 1) %/% 3 + 1
      R[i, j] <- if (i == j) 1 else lt^2 * Phi[ti, tj] + lm^2 * (mi == mj)
      type[i, j] <- if (i == j) "rel" else if (ti == tj) "val" else if (mi == mj) "htmm" else "hthm"
    }
    list(R = R, type = type, lab = lab)
  })
  output$mt_heat <- renderPlotly({
    m <- mt_mat(); R <- m$R; lab <- m$lab
    tl <- c(rel = tt("reliability", "信頼性"), val = tt("VALIDITY diagonal (same trait, different method)", "妥当性の対角（同じ特性・異なる方法）"),
            htmm = tt("heterotrait–monomethod", "異特性・同方法"), hthm = tt("heterotrait–heteromethod", "異特性・異方法"))
    txt <- matrix(tl[m$type], 9, 9)
    plot_ly(x = lab, y = lab, z = R, type = "heatmap", colorscale = div_scale, zmin = -1, zmax = 1,
            text = txt, hovertemplate = "%{y} × %{x}<br>r = %{z:.2f}<br>%{text}<extra></extra>") |>
      add_annotations(x = rep(lab, each = 9), y = rep(lab, 9), text = sprintf("%.2f", as.vector(t(R))), showarrow = FALSE,
                      font = list(size = 10, color = ifelse(as.vector(t(m$type)) == "val", "#000", "#555"))) |>
      layout(yaxis = list(autorange = "reversed"),
             title = list(text = tt("Validity diagonal = same trait, different methods (hover for cell type)", "妥当性の対角＝同じ特性を異なる方法で測った相関（セルの種類はホバーで表示）"), font = list(size = 12))) |> pl_clean()
  })
  output$mt_text <- renderUI({
    m <- mt_mat(); R <- m$R; ty <- m$type
    val <- mean(R[ty == "val"]); htmm <- max(abs(R[ty == "htmm"])); hthm <- max(abs(R[ty == "hthm"]))
    chk <- function(ok, en, ja) tags$li(class = if (ok) "verdict-ok" else "verdict-bad", if (ok) "✓ " else "✗ ", L(en, ja))
    tagList(h5(L("Campbell & Fiske (1959) checks", "Campbell & Fiske（1959）の基準")),
      tags$ul(chk(val > .2, sprintf("Validity diagonal is substantial (≈ %.2f)", val), sprintf("妥当性の対角が十分に大きい（≈ %.2f）", val)),
              chk(val > htmm, sprintf("Validity > largest same-method, different-trait |r| (%.2f)", htmm), sprintf("妥当性 > 同方法・異特性の最大 |r|（%.2f）", htmm)),
              chk(val > hthm, sprintf("Validity > largest different-method, different-trait |r| (%.2f)", hthm), sprintf("妥当性 > 異方法・異特性の最大 |r|（%.2f）", hthm))),
      P("When the method loading rises, self-reports of anxiety, self-efficacy and WTC start correlating because they are all self-reports. That is method variance masquerading as substance.",
        "方法の負荷量が上がると、不安・自己効力感・積極性の自己報告は、すべて自己報告であるという理由だけで相関し始める。これは方法分散が実質的な関係を装っている状態である。"),
      P("Guo et al. (2022) use multiple informants (self, parent, teacher) for exactly this reason.", "Guo ら（2022）が複数の評定者（本人、保護者、教員）を用いるのはまさにこのためである。", cls = "small-note"))
  })

  mds_server(input, output, session, tt, lg)
  cos_server(input, output, session, tt, lg)
  mlm_server(input, output, session, tt, lg)
  causal_server(input, output, session, tt, lg)
  youden_server(input, output, session, tt, lg)
  bx_server(input, output, session, tt, lg)
  mx_server(input, output, session, tt, lg)
  mb_server(input, output, session, tt, lg)
  td_server(input, output, session, tt, lg)
  bl_server(input, output, session, tt, lg)
  dm_server(input, output, session, tt, lg)
  nz_server(input, output, session, tt, lg)
  rm_server(input, output, session, tt, lg)
  fk_server(input, output, session, tt, lg)
  hy_server(input, output, session, tt, lg)
  sp_server(input, output, session, tt, lg)
  gh_server(input, output, session, tt, lg)
  mi_server(input, output, session, tt, lg)
  tc_server(input, output, session, tt, lg)
  concepts_server(input, output, session, tt, lg)
  dialect_server(input, output, session, tt, lg)
  dz_server(input, output, session, tt, lg)

  # =================== 8 Seaworthy ===================
  sw_server(input, output, session)

  # =================== 9 Validation workbench ===================
  vw_scores <- reactive({
    st <- input$vw_steps; ev <- input$vw_ev
    s <- c(mean(c("s1", "s2") %in% st), mean(c("s3", "s4", "s5", "s6") %in% st), mean(c("s7", "s8") %in% st),
           mean(c("content", "cu") %in% ev), mean(c("conv", "disc", "known", "civ") %in% ev), mean(c("concurrent", "predictive") %in% ev),
           mean("conseq" %in% ev), mean("inv" %in% ev))
    names(s) <- c("item", "scale", "dimrel", "content", "construct", "criterion", "conseq", "fair"); s
  })
  vw_names <- reactive(c(tt("Item development", "項目の開発", "<br>"), tt("Scale development", "尺度の開発", "<br>"), tt("Dimensionality & reliability", "次元性と信頼性", "<br>"),
                         tt("Content", "内容", "<br>"), tt("Construct", "構成概念", "<br>"), tt("Criterion", "基準関連", "<br>"), tt("Consequences", "結果", "<br>"), tt("Fairness", "公平性", "<br>")))
  output$vw_polar <- renderPlotly({
    s <- vw_scores(); nm <- vw_names()
    plot_ly(type = "scatterpolar", mode = "lines+markers", r = c(s, s[1]), theta = c(nm, nm[1]), fill = "toself",
            fillcolor = "rgba(46,94,140,.3)", line = list(color = pal$blue)) |>
      layout(polar = list(radialaxis = list(range = c(0, 1), tickvals = c(0, .5, 1))), showlegend = FALSE) |> pl_clean()
  })
  vw_gaps <- reactive({
    ev <- input$vw_ev; st <- input$vw_steps; g <- list()
    add <- function(en, ja) g[[length(g) + 1]] <<- c(en, ja)
    if ((input$vw_frame %||% "edu") == "edu") {
      if (!"content" %in% ev) add("Educational frame: alignment/content evidence (outcomes ↔ tasks ↔ assessment) is the first priority.", "教育測定の枠組み：整合性・内容の証拠（目標 ↔ 課題 ↔ 評価）が最優先である。")
      if (!"conseq" %in% ev) add("Educational frame: examine washback, i.e., how the assessment changes teaching and learning.", "教育測定の枠組み：波及効果、つまり評価が指導と学習をどう変えるかを検討する。")
      if (!"s8" %in% st) add("For change scores, document test–retest or parallel-form reliability; difference scores amplify error.", "変化得点を使うなら、再検査信頼性や平行テスト信頼性を示す。差得点は誤差を増幅する。")
    } else {
      if (!all(c("conv", "disc") %in% ev)) add("Psychometric frame: test convergent AND discriminant relations (nomological net, MTMM).", "心理測定の枠組み：収束的関係と弁別的関係の両方を検証する（法則定立ネットワーク、MTMM）。")
      if (!"s6" %in% st || !"s7" %in% st) add("Establish dimensionality (EFA, then CFA in an independent sample) before scoring.", "得点化の前に次元性を確立する（EFA、次に独立した標本で CFA）。")
    }
    if (identical(input$vw_stakes, "High") && !"predictive" %in% ev) add("High stakes: predictive evidence is needed for decisions about people.", "重大性が高い：人に関する決定には予測的な証拠が必要である。")
    if (identical(input$vw_stakes, "High") && !"inv" %in% ev) add("High stakes: check invariance/fairness across groups (gender, L1, school type).", "重大性が高い：集団間（性別、L1、学校種）の不変性・公平性を確認する。")
    if (!"civ" %in% ev) add("Name at least one plausible source of construct-irrelevant variance and how you ruled it out.", "構成概念と無関係な分散のもっともらしい源を少なくとも一つ挙げ、どう排除したかを示す。")
    if (!"cu" %in% ev) add("State the construct's span and show the items cover it (tab 6).", "構成概念の幅を述べ、項目がそれをカバーしていることを示す（タブ 6）。")
    if ("face" %in% ev && length(ev) == 1) add("Face validity alone is not psychometric evidence (Isaacs, 2025).", "表面的妥当性だけでは心理測定的な証拠にならない（Isaacs, 2025）。")
    if (!"s2" %in% st) add("Content validity by 5–7 experts (CVI or kappa) is cheap and persuasive for a pilot.", "5〜7 名の専門家による内容的妥当性（CVI や κ）は、予備調査には手軽で説得力がある。")
    g
  })
  ev_lab <- c(content = "内容的妥当性", conv = "収束的", disc = "弁別的", known = "既知集団", concurrent = "併存的", predictive = "予測的",
              civ = "CIV の確認", cu = "過少代表の確認", conseq = "結果的妥当性", inv = "測定不変性", face = "表面的妥当性")
  output$vw_report <- renderUI({
    g <- vw_gaps()
    ins <- or_ph(input$vw_instr, "[instrument]"); con <- or_ph(input$vw_construct, "[construct]"); use <- or_ph(input$vw_use, "[intended use]")
    stk <- input$vw_stakes %||% "Low"; stk_ja <- c(Low = "低", Medium = "中", High = "高")[stk]
    tagList(
      P(sprintf("Claim: Scores from %s can be interpreted as %s, for the purpose: %s (%s stakes).", ins, con, use, tolower(stk)),
        sprintf("主張：%s の得点は %s として解釈でき、%s という目的に用いることができる（重大性：%s）。", ins, con, use, stk_ja)),
      P(paste("Evidence in hand:", if (length(input$vw_ev)) paste(input$vw_ev, collapse = ", ") else "none yet"),
        paste0("手元の証拠：", if (length(input$vw_ev)) paste(ev_lab[input$vw_ev], collapse = "、") else "まだなし")),
      h6(L("Priority gaps", "優先して埋めるべき点")),
      tags$ol(lapply(head(g, 6), function(x) LIo(x[1], x[2]))))
  })
  output$vw_dl <- downloadHandler(
    filename = function() paste0("validity_argument_", gsub("[^A-Za-z0-9]", "_", ifelse(nzchar(input$vw_name %||% ""), input$vw_name, "student")), ".md"),
    content = function(file) {
      l <- lg(); pk <- function(en, ja) if (l == "en") en else if (l == "ja") ja else paste0(en, " / ", ja)
      s <- vw_scores(); g <- vw_gaps()
      sn <- c("Item development", "Scale development", "Dimensionality & reliability", "Content", "Construct", "Criterion", "Consequences", "Fairness")
      sn_ja <- c("項目の開発", "尺度の開発", "次元性と信頼性", "内容", "構成概念", "基準関連", "結果", "公平性")
      lines <- c(paste0("# ", pk("Validity argument draft", "妥当性の論証（草稿）"), " — ", input$vw_name), "",
        paste0("**", pk("Construct", "構成概念"), ":** ", input$vw_construct), paste0("**", pk("Instrument", "測定具"), ":** ", input$vw_instr),
        paste0("**", pk("Interpretation/use", "解釈と利用"), ":** ", input$vw_use), paste0("**", pk("Stakes", "重大性"), ":** ", input$vw_stakes), "",
        paste0("## ", pk("Boateng et al. (2018) steps completed", "完了した Boateng ら（2018）のステップ")), paste0("- ", input$vw_steps), "",
        paste0("## ", pk("Evidence in hand", "手元の証拠")), paste0("- ", input$vw_ev), "",
        paste0("## ", pk("Coverage profile", "カバー率")), paste0("- ", mapply(pk, sn, sn_ja), ": ", round(100 * s), "%"), "",
        paste0("## ", pk("Priority gaps", "優先して埋めるべき点")), paste0(seq_along(g), ". ", vapply(g, function(x) pk(x[1], x[2]), "")), "",
        paste0("## ", pk("Makeup assignment — Version 1", "補講課題 — バージョン 1")), "(a) ", input$q1a, "", "(b) ", input$q1b, "", "(c) ", input$q1c, "", "(d) ", input$q1d, "",
        paste0("## ", pk("Makeup assignment — Version 2", "補講課題 — バージョン 2")), "(a) ", input$q2a, "", "(b) ", input$q2b, "", "(c) ", input$q2c, "", "(d) ", input$q2d)
      writeLines(enc2utf8(lines), file, useBytes = TRUE)
    })

  quiz <- data.frame(
    q = c("Midterm grammaticality-judgment scores correlate r = .62 with a speaking exam taken three months later.",
          "A new kanji test correlates .81 with an established kanji proficiency test taken the same week.",
          "Six experienced teachers rate each item's relevance to the MEXT Course of Study; a content validity index is computed.",
          "A timed online essay test penalizes students who are slow at switching keyboard input modes.",
          "A 'speaking' test checks only whether individual vowels and consonants are pronounced accurately.",
          "After a speaking section was added to an entrance exam, juku began selling conversation courses.",
          "Students say a grammar test 'doesn't look like' a test of writing.",
          "An anxiety scale correlates .55 with fear of negative evaluation and .03 with vocabulary size.",
          "Returnee students score higher on an English self-efficacy scale than non-returnees, as predicted.",
          "Scale scores are nearly identical when the scale is administered four weeks apart."),
    q_ja = c("中間テストの文法性判断の得点が、3 か月後のスピーキング試験と r = .62 で相関する。",
             "新しい漢字テストが、同じ週に受けた既存の漢字能力テストと .81 で相関する。",
             "経験豊富な教員 6 名が、各項目の学習指導要領との関連性を評定し、内容的妥当性指数を算出する。",
             "時間制限のあるオンライン作文テストで、キーボードの入力モードの切り替えが遅い学生が不利になる。",
             "「スピーキング」テストが、個々の母音・子音が正確に発音されているかだけを確認している。",
             "入試にスピーキングが加わった後、塾が英会話コースを売り出した。",
             "学生が、文法テストは作文のテストに「見えない」と言う。",
             "不安尺度が否定的評価への恐れと .55、語彙サイズと .03 で相関する。",
             "予測どおり、帰国子女は帰国子女でない学生よりも英語の自己効力感尺度の得点が高い。",
             "4 週間の間隔をあけて実施しても、尺度得点がほぼ同じである。"),
    a = c("pred", "conc", "content", "civ", "cu", "conseq", "face", "convdisc", "known", "rel"), stringsAsFactors = FALSE)
  quiz_choices <- setNames(c("content", "convdisc", "known", "conc", "pred", "conseq", "civ", "cu", "face", "rel"),
    Lc(c("Content validity", "Construct: convergent & discriminant", "Construct: known groups", "Criterion: concurrent", "Criterion: predictive",
         "Consequential (washback)", "Construct-irrelevant variance", "Construct underrepresentation", "Face validity (not psychometric)", "Reliability, not validity"),
       c("内容的妥当性", "構成概念：収束的・弁別的", "構成概念：既知集団", "基準関連：併存的", "基準関連：予測的",
         "結果的妥当性（波及効果）", "構成概念と無関係な分散", "構成概念の過少代表", "表面的妥当性（心理測定的ではない）", "妥当性ではなく信頼性")))
  output$quiz_ui <- renderUI(tagList(h5(L("Sort each piece of evidence (Isaacs, 2025; Boateng et al., 2018)", "それぞれの証拠を分類しよう（Isaacs, 2025; Boateng ら, 2018）")),
    lapply(seq_len(nrow(quiz)), function(i) sel(paste0("quiz", i), L(paste0(i, ". ", quiz$q[i]), paste0(i, ". ", quiz$q_ja[i])),
                                                c(setNames("", Lc("— choose —", "— 選択 —")), quiz_choices), width = "100%"))))
  observeEvent(input$quiz_check, {
    res <- sapply(seq_len(nrow(quiz)), function(i) identical(input[[paste0("quiz", i)]], quiz$a[i]))
    nm <- names(quiz_choices)
    output$quiz_fb <- renderUI(tagList(h5(L(sprintf("%d / %d correct", sum(res), length(res)), sprintf("%d / %d 問正解", sum(res), length(res)))),
      tags$ul(lapply(which(!res), function(i) { lab <- strsplit(nm[quiz_choices == quiz$a[i]], " ｜ ", fixed = TRUE)[[1]]
        tags$li(class = "verdict-bad", paste0(i, " → "), L(lab[1], lab[2])) }))))
  })

  # =================== 10 Psycholinguistics ===================
  pl <- data.frame(
    ch = c("1 How children learn language", "2 The deaf and language", "3 Reading principles and teaching", "4 Wild & isolated children; critical age",
           "5 Animals and language learning", "6 Children vs. adults in L2 learning", "7 L2 teaching methods", "8 Bilingualism, intelligence, transfer, strategies",
           "9 Language, thought and culture", "10 Where does language knowledge come from?", "11 Natural grammar, mind and performance", "12 Language and the brain"),
    ch_ja = c("1 子どもはどのように言語を学ぶか", "2 ろう者と言語", "3 読みの原理と指導", "4 野生児・孤立児と臨界期", "5 動物と言語学習", "6 第二言語学習における子どもと大人",
              "7 第二言語の教授法", "8 バイリンガリズム・知能・転移・方略", "9 言語・思考・文化", "10 言語知識はどこから来るのか", "11 自然文法・心・言語運用", "12 言語と脳"),
    construct = c("Receptive vs. productive language (comprehension precedes production)", "Language competence independent of speech modality",
                  "Decoding (phonics) vs. whole-word recognition", "Ultimate attainment as a function of age of exposure",
                  "'Language' vs. communication: defining the construct boundary", "Age-of-onset effects; motivation; social situation",
                  "Method effectiveness as an outcome construct", "Bilingual advantage; transfer; strategy use",
                  "Linguistic relativity; meaning equivalence across languages", "Innate vs. learned knowledge (competence)",
                  "Competence vs. performance; grammaticality vs. acceptability", "Neural localization of language functions"),
    construct_ja = c("受容的言語と産出的言語（理解は産出に先行する）", "音声のモダリティから独立した言語能力", "デコーディング（フォニックス）と全体語の認識",
                     "接触開始年齢の関数としての最終到達度", "「言語」とコミュニケーション：構成概念の境界の定義", "学習開始年齢の効果、動機づけ、社会的状況",
                     "成果としての教授法の効果", "バイリンガルの優位性、転移、方略の使用", "言語相対性、言語間の意味の等価性", "生得的知識と学習された知識（言語能力）",
                     "言語能力と言語運用、文法性と容認性", "言語機能の脳内局在"),
    indicators = c("Picture-pointing comprehension vs. elicited production; vocabulary checklists", "Sign-language proficiency rubrics; written-language comprehension",
                   "Pseudo-word reading (decoding) vs. sight-word lists; oral reading fluency", "Grammaticality judgment accuracy; age of onset; years of exposure",
                   "Comprehension of novel combinations; productivity of signs", "GJT, accent ratings, proficiency tests by age group; motivation scales (FLCA, WTC)",
                   "Pre/post proficiency gains; can-do self-ratings", "IQ subtests, executive-function tasks, L1/L2 vocabulary; strategy inventories",
                   "Translated scales; colour-naming or categorization tasks", "Poverty-of-stimulus tests; acquisition order data",
                   "Acceptability judgments; reaction times; corpus frequencies", "Aphasia batteries; lesion data; imaging"),
    indicators_ja = c("絵指し理解課題と誘出産出課題、語彙チェックリスト", "手話熟達度のルーブリック、書き言葉の理解", "疑似語の音読（デコーディング）と視覚語リスト、音読の流暢さ",
                      "文法性判断の正確さ、学習開始年齢、接触年数", "新しい組み合わせの理解、サインの生産性", "年齢群ごとの GJT・訛りの評定・熟達度テスト、動機づけ尺度（FLCA、WTC）",
                      "事前・事後の熟達度の伸び、Can-Do 自己評定", "IQ 下位検査、実行機能課題、L1/L2 語彙、方略質問紙", "翻訳した尺度、色名呼称や分類課題",
                      "刺激の貧困のテスト、習得順序のデータ", "容認性判断、反応時間、コーパス頻度", "失語症検査、損傷データ、脳画像"),
    frame = c("Both: psychometric (ability) and edumetric (growth)", "Psychometric (construct boundary)", "Edumetric (instructional sensitivity)",
              "Psychometric (between-person, cross-sectional)", "Construct definition", "Psychometric + educational", "Edumetric (program evaluation)",
              "Psychometric (criterion contamination risk)", "Psychometric (measurement invariance)", "Theory, not measurement", "Psychometric (task validity)", "Biological criterion"),
    frame_ja = c("両方：心理測定（能力）と教育測定（伸び）", "心理測定（構成概念の境界）", "教育測定（指導への敏感さ）", "心理測定（個人間・横断的）", "構成概念の定義",
                 "心理測定＋教育測定", "教育測定（プログラム評価）", "心理測定（基準汚染のリスク）", "心理測定（測定不変性）", "測定ではなく理論", "心理測定（課題の妥当性）", "生物学的な基準"),
    databox = c("P-technique: one child over months", "R-technique across learners", "T-technique: stability of decoding across weeks",
                "R-technique on a huge cross-section (Hartshorne et al.)", "–", "R and S techniques", "P/T techniques (change)",
                "R-technique (beware SES confound)", "Multi-group R-technique", "–", "R-technique on items × persons", "R-technique (patients × tests)"),
    databox_ja = c("P 技法：1 人の子どもを数か月追う", "学習者を通じた R 技法", "T 技法：数週間にわたるデコーディングの安定性", "巨大な横断データでの R 技法（Hartshorne ら）",
                   "–", "R 技法と S 技法", "P/T 技法（変化）", "R 技法（SES の交絡に注意）", "多母集団の R 技法", "–", "項目 × 人の R 技法", "R 技法（患者 × 検査）"),
    threat = c("Production tasks underrepresent what children understand (CU).", "Speech-based tests confound modality with language (CIV).",
               "A whole-word test given after phonics instruction measures the instruction, not reading (alignment).",
               "Cross-sectional age differences confound cohort, exposure and input quality.", "Generous scoring by trainers (rater bias).",
               "'Children are better' depends on the outcome: rate vs. ultimate attainment (construct definition).", "Teaching to the test: gains are method-specific (washback).",
               "Early bilingual-deficit studies tested children in their weaker language (CIV, invariance).", "Translated items shift meaning (DIF; tab 5).",
               "Untestable constructs give a weak nomological net.", "Grammaticality judgments mix grammar with plausibility (CIV).", "Small, selected patient samples (generalization)."),
    threat_ja = c("産出課題は子どもが理解していることを過少に表す（CU）。", "音声に基づくテストはモダリティと言語を混同する（CIV）。",
                  "フォニックス指導の後に全体語のテストを行うと、読みではなく指導を測ることになる（整合性）。", "横断的な年齢差は、コーホート・接触量・インプットの質を混同する。",
                  "訓練者による甘い採点（評定者バイアス）。", "「子どものほうが優れている」かは成果の定義による：速度か最終到達度か（構成概念の定義）。",
                  "テストのための指導：伸びは教授法に特有のものになる（波及効果）。", "初期のバイリンガル欠陥説の研究は、子どもの弱いほうの言語でテストしていた（CIV、不変性）。",
                  "翻訳した項目は意味がずれる（DIF、タブ 5）。", "検証できない構成概念からは弱い法則定立ネットワークしか得られない。",
                  "文法性判断は文法ともっともらしさを混ぜてしまう（CIV）。", "少数の選ばれた患者標本（一般化）。"),
    tab = c("4 / 3", "6", "2", "10 (3D)", "7", "10 (3D)", "2", "7 (MTMM)", "5 (DIF)", "7", "5", "8 / 9"),
    stringsAsFactors = FALSE)
  output$pl_ch_ui <- renderUI(sel("pl_ch", L("Steinberg & Sciarini (2006) chapter", "Steinberg & Sciarini（2006）の章"), setNames(seq_len(nrow(pl)), Lc(pl$ch, pl$ch_ja)), selected = 6))
  output$pl_card <- renderUI({
    r <- pl[as.integer(req(input$pl_ch)), ]
    tagList(h4(L(paste("Chapter", r$ch), paste0("第", r$ch_ja))),
      tags$dl(tags$dt(L("Construct to measure", "測定する構成概念")), tags$dd(L(r$construct, r$construct_ja)),
              tags$dt(L("Observable indicators", "観察可能な指標")), tags$dd(L(r$indicators, r$indicators_ja)),
              tags$dt(L("Educational or psychometric?", "教育測定か心理測定か")), tags$dd(L(r$frame, r$frame_ja)),
              tags$dt(L("Data Box slice", "データボックスの面")), tags$dd(L(r$databox, r$databox_ja)),
              tags$dt(L("Main validity threat", "主な妥当性への脅威")), tags$dd(L(r$threat, r$threat_ja)),
              tags$dt(L("Explore in app (tab)", "アプリで探る（タブ）")), tags$dd(r$tab)),
      PB("For your project: rewrite this row for YOUR construct. Which cell is hardest to fill in?", "自分のプロジェクトについて：この行をあなたの構成概念で書き直そう。どの欄を埋めるのが最も難しいか？"))
  })
  cp_grid <- reactive({
    rate <- function(age) input$cp_r * (input$cp_floor + (1 - input$cp_floor) / (1 + exp((age - input$cp_c) / input$cp_w)))
    aoa <- 0:30; yrs <- 0:30; dt <- .25
    Z <- sapply(aoa, function(a0) { P_ <- 0; out <- numeric(length(yrs)); t <- 0
      for (k in seq_along(yrs)) { while (t < yrs[k] - 1e-9) { P_ <- P_ + rate(a0 + t) * (1 - P_) * dt; t <- t + dt }; out[k] <- .5 + .5 * P_ }
      out })
    list(aoa = aoa, yrs = yrs, Z = Z)
  })
  output$cp3d <- renderPlotly({
    g <- cp_grid()
    plot_ly(x = g$aoa, y = g$yrs, z = g$Z, type = "surface", colorscale = "Viridis", cmin = .5, cmax = 1, colorbar = list(title = tt("GJT acc.", "GJT 正答率"))) |>
      add_surface(x = g$aoa, y = g$yrs, z = matrix(input$cp_thr, length(g$yrs), length(g$aoa)), opacity = .35,
                  colorscale = list(c(0, "#C0392B"), c(1, "#C0392B")), showscale = FALSE, inherit = FALSE) |>
      layout(scene = scene3d(tt("Age of first exposure (years)", "最初に接した年齢（歳）"), tt("Years of exposure", "接触年数"), "",
                             zaxis = list(range = c(.5, 1), title = tt("GJT accuracy", "GJT 正答率")))) |> pl_clean()
  })
  output$cp_text <- renderUI({
    g <- cp_grid(); reach <- sapply(seq_along(g$aoa), function(j) any(g$Z[, j] >= input$cp_thr))
    last <- if (any(reach)) max(g$aoa[reach]) else NA
    tagList(h5(L("Reading the surface", "曲面の読み方")),
      if (is.na(last)) P("Under these settings no starting age reaches the native-like threshold within 30 years.", "この設定では、どの開始年齢でも 30 年以内に母語話者並みの基準に届かない。")
      else P(sprintf("Learners who start by about age %d can reach the native-like threshold (%.2f) within 30 years; later starters plateau below the red plane.", last, input$cp_thr),
             sprintf("おおむね %d 歳までに始めた学習者は 30 年以内に母語話者並みの基準（%.2f）に届く。それより遅く始めた学習者は赤い面の下で頭打ちになる。", last, input$cp_thr)),
      P("Hartshorne et al. separated the rate of learning from the age of exposure by sampling people with many combinations of the two. That is a Data Box design choice: a huge R-technique cross-section standing in for P-technique growth.",
        "Hartshorne らは、学習速度と接触年齢のさまざまな組み合わせをもつ人々を集めることで、両者を分離した。これはデータボックス上の設計の選択であり、巨大な R 技法の横断データで P 技法の成長を代用している。"),
      PB("Validity questions: Is GJT accuracy a valid index of 'native-likeness' (construct span)? Does the internet sample threaten generalization? Would the same items work for Japanese L1 learners (invariance)?",
         "妥当性の問い：GJT の正答率は「母語話者らしさ」の妥当な指標か（構成概念の幅）。インターネット標本は一般化を脅かすか。同じ項目は日本語を L1 とする学習者にも機能するか（不変性）。"))
  })
}

shinyApp(ui, server)
