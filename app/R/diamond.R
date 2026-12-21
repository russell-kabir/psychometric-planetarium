# =============================================================================
#  Tab 13 sub-tab — Experimental tradeoffs (Diamond, 1986)   実験の種類とトレードオフ
#  Diamond's Table 1.1 (Community Ecology, ch. 1): laboratory experiments (LE),
#  field experiments (FE), natural trajectory experiments (NTE) and natural
#  snapshot experiments (NSE), rated on eight axes. Clickable table, a profile
#  plot, ecology and (language) education examples for every type and axis,
#  and a "which type is this study?" exercise. Base R + plotly.
# =============================================================================

dm_types <- c("LE", "FE", "NTE", "NSE")
dm_axes <- data.frame(
  key = paste0("a", 1:8),
  en = c("Regulation of independent variables", "Site matching", "Ability to follow trajectory", "Maximum temporal scale",
         "Maximum spatial scale", "Scope (range of manipulations)", "Realism", "Generality"),
  ja = c("独立変数の統制", "サイトの対応づけ", "軌跡を追跡できるか", "最大の時間スケール", "最大の空間スケール", "範囲（可能な操作の幅）", "現実性", "一般性"),
  LE = c("Highest", "Highest", "Yes", "Lowest", "Lowest", "Lowest", "None/low", "None"),
  FE = c("Medium/low", "Medium", "Yes", "Lowest", "Low", "Medium/low", "High", "Low"),
  NTE = c("None", "Medium/low", "Yes", "Highest", "Highest", "Medium/high", "Highest", "High"),
  NSE = c("None", "Lowest", "No", "Highest", "Highest", "Highest", "Highest", "Low"),
  ex_en = c("Can the researcher set the treatment and hold everything else fixed? In a lab you choose exactly which feedback a learner gets and for how long; in a school you negotiate with teachers; with a pandemic or a policy change you choose nothing.",
            "How alike are the treated and comparison sites? Two booths in one lab are near-identical; two classes in one school differ in teacher and timetable; two prefectures differ in almost everything.",
            "Can you watch the change unfold, or only see its result? A snapshot shows that study-abroad returnees are more confident, not how they got there.",
            "How long a process can be studied? A lab session lasts an hour; a classroom intervention a term; a curriculum reform plays out over a decade of cohorts.",
            "How large a unit can be studied? One learner at a computer, one class, or a whole school system.",
            "How many kinds of 'treatment' are available? You cannot ethically or practically assign students to move abroad, lose a parent's job or attend a school that closed in 2020, but such events happen naturally.",
            "Does the setting resemble the real phenomenon? A 20-minute vocabulary task in a booth is far from a year of English classes in a Japanese junior high school.",
            "How far do the conclusions extend to other places, people and times? Diamond rates natural trajectory experiments highest, because a process observed in many natural settings is not tied to one lab or site."),
  ex_ja = c("研究者が処遇を設定し、それ以外を一定に保てるか。実験室ではどのフィードバックをどれだけ与えるかを正確に決められる。学校では教員と交渉する。パンデミックや政策変更では何も選べない。",
            "処遇を受けたサイトと比較サイトはどれだけ似ているか。同じ実験室の二つのブースはほぼ同一だが、同じ学校の二つのクラスは教員も時間割も違い、二つの県はほぼすべてが違う。",
            "変化が展開する様子を見られるか、それとも結果だけか。スナップショットでは、留学経験者の方が自信があることはわかっても、そこに至る過程はわからない。",
            "どれくらい長い過程を研究できるか。実験室のセッションは 1 時間、授業での介入は 1 学期、カリキュラム改革は 10 年分のコホートにわたって展開する。",
            "どれくらい大きな単位を研究できるか。コンピュータの前の学習者 1 人、1 クラス、あるいは学校制度全体。",
            "どれくらい多様な「処遇」が使えるか。学生を海外に移住させたり、親を失業させたり、2020 年に休校になった学校に通わせたりすることは、倫理的にも実際にも割り当てられないが、そうした出来事は自然に起こる。",
            "その場面は現実の現象に似ているか。ブースでの 20 分間の語彙課題は、日本の中学校での 1 年間の英語の授業とは大きく異なる。",
            "結論が他の場所、人、時代にどこまで及ぶか。Diamond は自然軌跡実験を最も高く評価している。多くの自然な場面で観察された過程は、一つの実験室やサイトに縛られないからである。"),
  stringsAsFactors = FALSE)

dm_lv <- c("None" = 0, "None/low" = .5, "Lowest" = 1, "Low" = 2, "Medium/low" = 2.5, "Medium" = 3, "Medium/high" = 3.5, "High" = 4, "Highest" = 5, "No" = 0, "Yes" = 5)
dm_lv_ja <- c("None" = "なし", "None/low" = "なし〜低", "Lowest" = "最低", "Low" = "低", "Medium/low" = "中〜低", "Medium" = "中", "Medium/high" = "中〜高",
              "High" = "高", "Highest" = "最高", "No" = "不可", "Yes" = "可")
dm_col <- c(LE = "#7b5ea7", FE = "#12877a", NTE = "#e0a526", NSE = "#c2412d")

dm_info <- list(
  LE = list(en = "Laboratory experiment", ja = "実験室実験",
    def_en = "The researcher produces the perturbation, in the laboratory.", def_ja = "研究者が実験室で操作（撹乱）を加える。",
    eco_en = "Park's flour beetles: two Tribolium species competing in jars of flour, with temperature and humidity set by the experimenter.",
    eco_ja = "Park のコクヌストモドキ：2 種の Tribolium を小麦粉の瓶の中で競争させ、温度と湿度は実験者が設定する。",
    ed_en = c("MacIntyre & Gardner (1994) raised learners' anxiety with a video camera during a computerized vocabulary task and measured the effect at input, processing and output.",
              "Learners read a text with or without glosses in one eye-tracking session, randomly assigned.",
              "An online experiment (e.g., Gorilla or PsychoPy) randomizes the type of pronunciation feedback across participants."),
    ed_ja = c("MacIntyre & Gardner（1994）は、コンピュータでの語彙課題中にビデオカメラで学習者の不安を高め、インプット・処理・アウトプットの各段階への影響を測定した。",
              "学習者を無作為に割り当て、1 回のアイトラッキングのセッションで、注釈つきまたは注釈なしのテキストを読ませる。",
              "オンライン実験（例：Gorilla、PsychoPy）で、発音フィードバックの種類を参加者間で無作為化する。"),
    cost_en = "You buy control and matching with realism and generality: a short session, an artificial task, usually volunteer university students.",
    cost_ja = "統制と対応づけと引き換えに、現実性と一般性を手放す：短いセッション、人工的な課題、多くは志願した大学生。"),
  FE = list(en = "Field experiment", ja = "フィールド実験",
    def_en = "The researcher produces the perturbation, but in the natural setting. Note: in Diamond's scheme a field experiment is manipulative, not observational; the observational types are the two natural experiments.",
    def_ja = "研究者が操作を加えるが、自然な場面で行う。注：Diamond の分類では、フィールド実験は観察ではなく操作を伴う。観察型は二つの自然実験の方である。",
    eco_en = "Removing one barnacle species from patches of rocky shore and watching whether the other spreads (Connell's classic competition experiments).",
    eco_ja = "岩礁の区画から 1 種のフジツボを取り除き、もう 1 種が広がるかを観察する（Connell の古典的な競争実験）。",
    ed_en = c("Tennessee's Project STAR (1985–89) randomly assigned children to small or regular classes in real schools.",
              "Intact first-year English sections receive explicit or implicit corrective feedback for a term, then compare speaking gains (often quasi-experimental, because classes are not randomized student by student).",
              "Some sections watch weekly signposting videos for 8 weeks while others continue as usual; essays are scored blind at the end."),
    ed_ja = c("テネシー州の STAR プロジェクト（1985〜89 年）は、実際の学校で子どもを少人数学級と通常学級に無作為に割り当てた。",
              "1 年生の英語の既存クラスに、1 学期間、明示的または暗示的な訂正フィードバックを与え、スピーキングの伸びを比べる（学生単位で無作為化されないため、準実験であることが多い）。",
              "一部のクラスは 8 週間毎週サイン・ポスティングの動画を見て、他のクラスは通常どおり授業を続け、最後にエッセイを盲検で採点する。"),
    cost_en = "Realism rises, but control falls (teachers, timetables, absences), matching is only medium, and the study rarely lasts longer than a term or covers more than a few schools.",
    cost_ja = "現実性は上がるが、統制は下がり（教員、時間割、欠席）、対応づけは中程度で、研究が 1 学期より長く続いたり数校を超えたりすることはまれである。"),
  NTE = list(en = "Natural trajectory experiment", ja = "自然軌跡実験",
    def_en = "Nature (or history, or policy) produces the perturbation, and the researcher follows the system before and after it.",
    def_ja = "自然（あるいは歴史や政策）が撹乱を生み、研究者はその前後の系を追跡する。",
    eco_en = "Following the recolonization of an island after a volcanic eruption, or a community before and after an introduced species arrives.",
    eco_ja = "火山噴火後の島への再定着や、外来種の到来前後の群集を追跡する。",
    ed_en = c("A course that measured speaking anxiety every year continues measuring through the 2020 shift to emergency remote teaching, then back.",
              "Cohorts of elementary pupils measured before and after English became a formal subject in grades 5–6 in 2020 (see tab 1, Course of Study timeline).",
              "The same students surveyed before, during and after a study-abroad term (but students choose to go, so selection must be modelled)."),
    ed_ja = c("毎年スピーキング不安を測定していた授業が、2020 年の緊急遠隔授業への移行とその後の対面への復帰を通して測定を続ける。",
              "2020 年に小学 5・6 年生の英語が教科になる前後の児童のコホートを測定する（タブ 1「学習指導要領の年表」を参照）。",
              "同じ学生を留学の前・中・後に調査する（ただし学生は自分で行くかを選ぶので、選択を考慮したモデルが必要）。"),
    cost_en = "Huge scale and full realism, but no control over who was exposed or what else changed at the same time, and you need baseline data collected before anyone knew the event was coming.",
    cost_ja = "規模は大きく完全に現実的だが、誰が曝露されたか、同時に何が変わったかは統制できない。しかも、出来事が起こると誰も知らないうちに集めたベースラインのデータが必要である。"),
  NSE = list(en = "Natural snapshot experiment", ja = "自然スナップショット実験",
    def_en = "Nature produced the differences long ago; the researcher compares, at one time, places or groups that differ in the factor of interest.",
    def_ja = "違いはずっと以前に自然が生んだものであり、研究者は関心のある要因が異なる場所や集団を、ある一時点で比較する。",
    eco_en = "Comparing mountains or islands that have a competitor with those that lack it (e.g., chipmunk species on different mountain ranges).",
    eco_ja = "競争相手がいる山や島と、いない山や島を比較する（例：異なる山脈のシマリスの種）。",
    ed_en = c("One December survey compares the English self-efficacy of students who have and have not studied abroad.",
              "Prefectures are compared on national English achievement scores according to how many ALTs they employ.",
              "IB or Super Science High Schools are compared with regular high schools at a single time point."),
    ed_ja = c("12 月の 1 回の調査で、留学経験のある学生とない学生の英語の自己効力感を比べる。",
              "ALT の配置数に応じて、県ごとの全国学力調査の英語の得点を比べる。",
              "IB 校やスーパーサイエンスハイスクールを、ある一時点で通常の高校と比べる。"),
    cost_en = "Fast and wide in scope, but the worst matching (selection and confounding everywhere; see the DAG lab) and no trajectory: you see the end state, not the process.",
    cost_ja = "速く、範囲も広いが、対応づけは最悪（選択と交絡がいたるところにある。DAG 実験室を参照）で、軌跡もない：見えるのは最終状態であり、過程ではない。"))

dm_quiz <- data.frame(
  en = c("120 university students in a computer lab are randomly assigned to recasts or metalinguistic feedback during a 30-minute task.",
         "Six first-year English sections: three get weekly signposting videos for 8 weeks, three continue as usual; essays are scored at the end.",
         "Anxiety data from the same course before 2020 (face to face) and in 2020 (online) are compared, and one cohort is followed through the switch.",
         "A single December survey compares the self-efficacy of students who have and have not been abroad.",
         "Elementary pupils' attitudes to English are measured every year from 2018 to 2022, spanning the 2020 Course of Study change.",
         "Prefectures' English scores on the national achievement test are compared by how many ALTs each prefecture employs.",
         "Participants in a sound booth rate the comprehensibility of accented and unaccented recordings presented in random order.",
         "A school board randomly assigns some schools to start English in grade 3 and others in grade 5, and compares them three years later."),
  ja = c("コンピュータ室で 120 人の大学生を、30 分の課題中にリキャストまたはメタ言語的フィードバックに無作為に割り当てる。",
         "1 年生の英語 6 クラスのうち、3 クラスは 8 週間毎週サイン・ポスティングの動画を見て、3 クラスは通常どおり。最後にエッセイを採点する。",
         "同じ授業の 2020 年以前（対面）と 2020 年（オンライン）の不安のデータを比べ、一つのコホートを移行の前後で追跡する。",
         "12 月の 1 回の調査で、留学経験のある学生とない学生の自己効力感を比べる。",
         "2018 年から 2022 年まで毎年、児童の英語に対する態度を測定し、2020 年の学習指導要領の変更をまたぐ。",
         "全国学力調査の英語の県別得点を、各県の ALT の配置数によって比べる。",
         "防音室の参加者が、ランダムな順序で提示された訛りのある録音とない録音の理解しやすさを評定する。",
         "教育委員会が、一部の学校を 3 年生から、他の学校を 5 年生から英語を始めるよう無作為に割り当て、3 年後に比べる。"),
  ans = c("LE", "FE", "NTE", "NSE", "NTE", "NSE", "LE", "FE"),
  why_en = c("The researcher sets the treatment and the setting: a laboratory experiment. Ask how much one 30-minute task says about a semester of classes (realism, generality).",
             "The researcher manipulates, but inside real classes: a field experiment, quasi-experimental if whole classes rather than students are assigned. Watch the teacher effect (site matching).",
             "Nobody chose the pandemic; the researcher follows a trajectory through it: a natural trajectory experiment. Other things changed in 2020 too (history threat).",
             "Groups that differ naturally, compared once: a natural snapshot experiment. Students who chose to go abroad were probably more confident beforehand (selection).",
             "A policy perturbation followed over time with yearly measurements: a natural trajectory experiment, and an interrupted time series.",
             "Natural variation across large units at one time: a natural snapshot experiment. Wealthier prefectures may hire more ALTs (confounding).",
             "A controlled stimulus in a controlled setting: a laboratory experiment.",
             "Manipulated by the researchers in real schools at a large scale: a field experiment. Such randomization is rare, which is why natural experiments are so valuable in education."),
  why_ja = c("研究者が処遇も場面も設定している：実験室実験。30 分の課題 1 回が 1 学期の授業についてどれだけ語れるかを問おう（現実性、一般性）。",
             "研究者が操作するが、実際の授業の中で行う：フィールド実験。学生ではなくクラス単位で割り当てるなら準実験。教員の効果に注意（サイトの対応づけ）。",
             "パンデミックは誰も選んでいない。研究者はそれを通して軌跡を追う：自然軌跡実験。2020 年には他の物事も変わった（歴史の脅威）。",
             "自然に異なる集団を 1 回比べる：自然スナップショット実験。留学を選んだ学生は、もともと自信があった可能性が高い（選択）。",
             "政策による撹乱を毎年の測定で追跡する：自然軌跡実験であり、中断時系列でもある。",
             "大きな単位間の自然な違いを一時点で比べる：自然スナップショット実験。豊かな県ほど ALT を多く雇っているかもしれない（交絡）。",
             "統制された場面での統制された刺激：実験室実験。",
             "研究者が実際の学校で大規模に操作する：フィールド実験。このような無作為化はまれであり、だからこそ教育では自然実験が非常に貴重である。"),
  stringsAsFactors = FALSE)

dm_ui <- function() {
  nav_panel(L("Experimental tradeoffs (Diamond)", "実験のトレードオフ（Diamond）"), value = "diamond",
    P("Diamond (1986) compared four ways of finding causes in ecology. No type wins on every axis: each buys some strengths with others. Click a column to see a type with examples from education, a row to see what an axis means in a classroom.",
      "Diamond（1986）は、生態学で原因を突き止める四つの方法を比較した。すべての軸で勝る方法はなく、どれもある長所を別の長所と引き換えに得ている。列をクリックすると教育からの例とともにその種類が、行をクリックするとその軸が教室で何を意味するかが表示される。", cls = "small-note"),
    layout_columns(col_widths = c(7, 5),
      card(card_header(L("Table 1.1: strengths and weaknesses of four types of experiment (Diamond, 1986)", "表 1.1：四種類の実験の長所と短所（Diamond, 1986）")), uiOutput("dm_table"),
           P("LE = laboratory, FE = field, NTE = natural trajectory, NSE = natural snapshot experiment. Shading follows the rating from None (light) to Highest (dark).",
             "LE = 実験室実験、FE = フィールド実験、NTE = 自然軌跡実験、NSE = 自然スナップショット実験。濃淡は評定（なし＝淡い〜最高＝濃い）に対応する。", cls = "small-note")),
      card(card_header(L("Profiles (ordinal ratings drawn as a radar)", "プロファイル（順序的な評定をレーダーで表示）")),
           checkboxGroupInput("dm_show", NULL, dm_types, selected = dm_types, inline = TRUE),
           plotlyOutput("dm_radar", height = "380px", fill = FALSE))),
    layout_columns(col_widths = c(7, 5),
      card(card_header(uiOutput("dm_type_head", inline = TRUE)), uiOutput("dm_type")),
      card(card_header(uiOutput("dm_axis_head", inline = TRUE)), uiOutput("dm_axis"), plotlyOutput("dm_axis_bar", height = "200px", fill = FALSE))),
    card(card_header(L("Which type is this study?", "この研究はどの種類か？")),
      layout_columns(col_widths = c(7, 5),
        div(sel("dm_q", L("Study", "研究"), setNames(seq_len(nrow(dm_quiz)), paste0("Q", seq_len(nrow(dm_quiz))))), uiOutput("dm_q_text")),
        div(rb("dm_guess", L("Your answer", "あなたの答え"), dm_types, c("LE laboratory", "FE field", "NTE natural trajectory", "NSE natural snapshot"),
               c("LE 実験室", "FE フィールド", "NTE 自然軌跡", "NSE 自然スナップショット"), inline = TRUE),
            actionButton("dm_check", L("Check", "確認"), class = "btn-sm btn-primary"), uiOutput("dm_feedback")))),
    PB("Many strong programmes combine types: a lab experiment to isolate a mechanism, a field experiment to test it in classes, and natural experiments to see whether it holds at the scale of a school system. Which combination would suit your own research question?",
       "強い研究プログラムの多くは種類を組み合わせる：実験室実験でメカニズムを切り出し、フィールド実験で授業の中で検証し、自然実験で学校制度の規模でも成り立つかを確かめる。あなた自身の研究課題には、どの組み合わせが合うだろうか。"))
}

dm_server <- function(input, output, session, tt, lg) {
  ty <- reactiveVal("FE"); ax <- reactiveVal("a1")
  observeEvent(input$dm_type_click, ty(input$dm_type_click))
  observeEvent(input$dm_axis_click, ax(input$dm_axis_click))
  lvl <- function(x) if (lg() == "ja") unname(dm_lv_ja[x]) else if (lg() == "both") paste0(x, " · ", dm_lv_ja[x]) else x

  output$dm_table <- renderUI({
    t0 <- ty(); a0 <- ax()
    shade <- function(v) { s <- dm_lv[[v]] / 5; sprintf("background: rgba(18,135,122,%.2f); color: %s;", .08 + .62 * s, if (s > .6) "#fff" else "inherit") }
    tags$table(class = "dm-table",
      tags$thead(tags$tr(tags$th(L("Axis", "軸")),
        lapply(dm_types, function(t) tags$th(class = paste("dm-col", if (t == t0) "on"), onclick = sprintf("Shiny.setInputValue('dm_type_click','%s',{priority:'event'})", t),
                                             span(t), div(class = "dm-sub", L(dm_info[[t]]$en, dm_info[[t]]$ja)))))),
      tags$tbody(lapply(seq_len(nrow(dm_axes)), function(i) { r <- dm_axes[i, ]
        tags$tr(class = if (r$key == a0) "on",
          tags$th(class = "dm-row", onclick = sprintf("Shiny.setInputValue('dm_axis_click','%s',{priority:'event'})", r$key), paste0(i, ". "), L(r$en, r$ja)),
          lapply(dm_types, function(t) tags$td(class = if (t == t0) "on-col", style = shade(r[[t]]), lvl(r[[t]])))) })))
  })
  output$dm_radar <- renderPlotly({
    sh <- input$dm_show %||% dm_types
    th <- if (lg() == "ja") c("1 独立変数の統制", "2 対応づけ", "3 軌跡", "4 時間", "5 空間", "6 範囲", "7 現実性", "8 一般性") else c("1 Control of IVs", "2 Site matching", "3 Trajectory", "4 Time scale", "5 Spatial scale", "6 Scope", "7 Realism", "8 Generality")
    th <- c(th, th[1]); p <- plot_ly(type = "scatterpolar", mode = "lines+markers")
    for (t in sh) { v <- unname(dm_lv[dm_axes[[t]]]); p <- add_trace(p, r = c(v, v[1]), theta = th, name = t, fill = "toself", opacity = .55,
                                                                    line = list(color = dm_col[[t]], width = if (t == ty()) 4 else 2), marker = list(color = dm_col[[t]]),
                                                                    text = c(dm_axes[[t]], dm_axes[[t]][1]), hovertemplate = paste0(t, " · %{theta}: %{text}<extra></extra>")) }
    p |> layout(polar = list(radialaxis = list(range = c(0, 5), showticklabels = FALSE)),
                legend = list(orientation = "h", y = -.12), margin = list(t = 20, l = 60, r = 60)) |> pl_clean()
  })
  output$dm_type_head <- renderUI({ d <- dm_info[[ty()]]; L(paste0(ty(), ": ", d$en), paste0(ty(), "：", d$ja)) })
  output$dm_type <- renderUI({
    d <- dm_info[[ty()]]
    tagList(
      P(d$def_en, d$def_ja),
      div(class = "mini-label", L("In ecology", "生態学では")), P(d$eco_en, d$eco_ja, cls = "small-note"),
      div(class = "mini-label", L("In (language) education", "（言語）教育では")),
      tags$ul(lapply(seq_along(d$ed_en), function(i) LI(d$ed_en[i], d$ed_ja[i]))),
      div(class = "mini-label", L("The price", "代償")), P(d$cost_en, d$cost_ja))
  })
  output$dm_axis_head <- renderUI({ r <- dm_axes[dm_axes$key == ax(), ]; L(paste0(sub("a", "", r$key), ". ", r$en), paste0(sub("a", "", r$key), ". ", r$ja)) })
  output$dm_axis <- renderUI({ r <- dm_axes[dm_axes$key == ax(), ]; P(r$ex_en, r$ex_ja) })
  output$dm_axis_bar <- renderPlotly({
    r <- dm_axes[dm_axes$key == ax(), ]; v <- unname(dm_lv[unlist(r[dm_types])]); labs <- unlist(r[dm_types])
    plot_ly(x = dm_types, y = v, type = "bar", marker = list(color = unname(dm_col[dm_types])), text = labs, textposition = "outside", hoverinfo = "none") |>
      layout(xaxis = list(type = "category", categoryorder = "array", categoryarray = dm_types, title = ""), yaxis = list(range = c(0, 6.2), visible = FALSE), margin = list(t = 10)) |> pl_clean()
  })
  qi <- reactive(as.integer(input$dm_q %||% 1))
  output$dm_q_text <- renderUI({ q <- dm_quiz[qi(), ]; P(q$en, q$ja) })
  fb <- reactiveVal(NULL)
  observeEvent(input$dm_q, fb(NULL))
  observeEvent(input$dm_check, fb(list(i = qi(), g = input$dm_guess %||% "LE")))
  output$dm_feedback <- renderUI({
    f <- fb(); if (is.null(f) || f$i != qi()) return(NULL)
    q <- dm_quiz[f$i, ]; ok <- f$g == q$ans
    div(class = paste("dm-fb", if (ok) "ok" else "no"),
        P(if (ok) paste("Yes:", q$ans) else paste0("Not quite: ", q$ans, "."), if (ok) paste0("正解：", q$ans) else paste0("惜しい：", q$ans, "。")),
        P(q$why_en, q$why_ja, cls = "small-note"))
  })
}
