# =============================================================================
#  Seaworthy? 耐航性チェック — a bilingual validity-threat checklist
#  Threat items C1–E6 are from Seaboat (Schiavone, Vazire & Quinn; MIT License,
#  https://github.com/schiavone1/seaboat), organised around the four validities
#  of Shadish, Cook & Campbell (2002). Japanese translations and the "A"
#  (assessment use) items are Kabir Lab additions based on Isaacs (2025),
#  Messick (1995) and Boateng et al. (2018).
# =============================================================================

sw_cats <- data.frame(
  key = c("cv", "sv", "iv", "ev", "av"),
  en  = c("Construct validity", "Statistical conclusion validity", "Internal validity", "External validity", "Assessment use (educational)"),
  ja  = c("構成概念妥当性", "統計的結論の妥当性", "内的妥当性", "外的妥当性", "評価の解釈と利用（教育測定）"),
  short_en = c("Construct", "Statistical", "Internal", "External", "Assessment use"),
  short_ja = c("構成概念", "統計的結論", "内的", "外的", "評価の利用"),
  icon = c("thumbs-up", "calculator", "link", "globe", "school"),
  stringsAsFactors = FALSE
)

sw_items <- rbind(
  data.frame(cat = "cv", code = paste0("C", 1:5),
    en = c("Construct(s) were poorly defined (e.g., inconsistent and/or unclear definitions).",
           "Insufficient information provided about how the constructs were operationalized.",
           "Reliability of measures is not considered or issues with reliability are overlooked.",
           "Measures or manipulations (or how they were administered) likely introduced error (e.g., demand characteristics, social desirability, inattentive responding).",
           "Insufficient evidence of, or attention to, the validity of measures or manipulations."),
    ja = c("構成概念の定義が不十分である（例：定義が一貫していない、あいまいである）。",
           "構成概念をどのように操作的に定義したかについての情報が不十分である。",
           "測定の信頼性が検討されていない、または信頼性の問題が見過ごされている。",
           "測定や操作（またはその実施方法）が誤差を生んだ可能性が高い（例：要求特性、社会的望ましさ、不注意な回答）。",
           "測定や操作の妥当性についての証拠や配慮が不十分である。")),
  data.frame(cat = "sv", code = paste0("S", 1:13),
    en = c("Insufficient information provided about the analyses to evaluate (or reproduce) the results.",
           "Low statistical power or precision to detect the effect of interest (e.g., small sample size/number of observations).",
           "Unknown or unclear stopping rules for data collection.",
           "Data exclusions were not sufficiently justified, outliers were treated inconsistently between similar studies, an unusually large number of observations were excluded, or it was otherwise unknown how exclusions impacted the results.",
           "Insufficient safeguards against flexible analysis decisions (e.g., dropping items or measures, transforming variables, haphazard inclusion of control variables). Safeguards could include detailed preregistrations, direct replications, or robustness checks. Reporting results as exploratory with no confirmatory statistics or interpretations could also mitigate these concerns.",
           "Poor match between substantive hypothesis and statistical test.",
           "Overinterpreted statistically ambiguous results (e.g., “marginally significant”, “trending towards significance”) or statistically unlikely results (e.g., a series of statistically significant results across studies, with none or few of the p-values below .01. True effects should produce heavily-skewed distributions of p-values, with most p-values below .01.)",
           "Treated dependent observations (e.g., data clustered within persons, groups, countries) as independent; did not account for interdependence.",
           "Overinterpreted statistically ambiguous or uncertain results as significant/meaningful (e.g., “marginally significant”, “trending towards significance”).",
           "Interpreted results as evidence of “no difference” or “no effect” based only on non-significant p-values without directly testing for evidence of absence (e.g., using equivalence testing or Bayesian statistics).",
           "Failed to directly test or estimate the effect of interest (e.g., reporting that two effects differ because one is statistically significant and the other is not, rather than testing the interaction directly).",
           "Interpreted results as support for a hypothesis even though the pattern of results was not as predicted (e.g., hypothesized an interaction where cell A1 would be lower than cells A2, B1, and B2, but the pattern of results does not look like that).",
           "HARKing (Hypothesizing After the Results are Known): The results were presented as “predicted”, without documentation of a priori predictions (e.g., preregistration) and there is reason to doubt this (e.g., theory is vague, result focuses on subgroup analysis)."),
    ja = c("結果を評価（または再現）するための分析の情報が不十分である。",
           "関心のある効果を検出するための検定力や精度が低い（例：サンプルサイズや観測数が小さい）。",
           "データ収集の停止ルールが不明、またはあいまいである。",
           "データ除外の正当化が不十分である（類似した研究間で外れ値の扱いが一貫していない、除外された観測が異常に多い、除外が結果に与えた影響が不明である、など）。",
           "分析上の柔軟な意思決定（例：項目や尺度の削除、変数の変換、統制変数の場当たり的な投入）への歯止めが不十分である。歯止めには詳細な事前登録、直接的追試、頑健性チェックなどがある。確証的な統計や解釈を伴わない探索的結果として報告することでも、この懸念は軽減されうる。",
           "実質的な仮説と統計的検定の対応が悪い。",
           "統計的にあいまいな結果（例：「有意傾向」「有意に近い」）や、統計的に起こりにくい結果（例：複数の研究で有意な結果が続くのに、.01 未満の p 値がほとんどない。真の効果があれば p 値の分布は大きく歪み、多くが .01 未満になるはずである）を過大に解釈している。",
           "従属した観測（例：個人・集団・国の中にクラスター化したデータ）を独立として扱い、相互依存性を考慮していない。",
           "統計的にあいまい、または不確かな結果を、有意・意味があるものとして過大に解釈している（例：「有意傾向」「有意に近づいている」）。",
           "有意でない p 値だけを根拠に「差がない」「効果がない」と解釈し、効果がないことの証拠を直接検証していない（例：同等性検定やベイズ統計を用いていない）。",
           "関心のある効果を直接検定・推定していない（例：一方の効果が有意で他方が有意でないことから「二つの効果は異なる」と報告し、交互作用を直接検定していない）。",
           "結果のパターンが予測どおりでないのに、仮説を支持すると解釈している（例：セル A1 が A2・B1・B2 より低くなる交互作用を仮定したが、結果はそうなっていない）。",
           "HARKing（結果を知った後で仮説を立てること）：事前の予測を記録したもの（例：事前登録）がないまま結果が「予測どおり」と示されており、それを疑う理由がある（例：理論があいまい、結果が下位集団の分析に依っている）。")),
  data.frame(cat = "iv", code = paste0("I", 1:8),
    en = c("There are likely confounding variables (i.e., variables that might cause both the presumed predictor and the outcome) that were not accounted for.",
           "Selective or differential attrition: Missing data were likely related to the measures or manipulations.",
           "Findings about change over time were reported without a control or comparison group, for which alternative explanations (e.g., maturation, history, testing effects, regression to the mean) are likely.",
           "The outcome could have caused the predictor (i.e., reverse causality).",
           "The comparison groups may have differed in unintended ways (e.g., concerns about whether participants were randomly assigned to experimental conditions, groups were poorly matched).",
           "Researchers and/or participants were aware of which condition participants were in.",
           "Did not rule out order effects in within-person designs.",
           "The procedures for the control and experimental groups were not well-matched (i.e., differed in ways other than levels of the IV)."),
    ja = c("考慮されていない交絡変数（予測変数と結果の両方の原因になりうる変数）が存在する可能性が高い。",
           "選択的・差異的な脱落：欠測が測定や操作と関連していた可能性が高い。",
           "統制群や比較群なしに時間的変化の知見が報告されており、別の説明（例：成熟、歴史、テスト効果、平均への回帰）が考えられる。",
           "結果変数が予測変数の原因であった可能性がある（逆の因果）。",
           "比較群が意図しない点で異なっていた可能性がある（例：実験条件への無作為割り当てに疑問がある、群のマッチングが不十分である）。",
           "研究者や参加者が、参加者がどの条件にいるかを知っていた。",
           "参加者内計画で順序効果を排除していない。",
           "統制群と実験群の手続きが十分に対応していない（独立変数の水準以外の点でも異なっていた）。")),
  data.frame(cat = "ev", code = paste0("E", 1:6),
    en = c("The authors did not make it clear to what range of people, settings, measures, etc. they believe their findings do and do not generalize.",
           "Important sample characteristics were not reported (or measured).",
           "Claimed—or strongly implied—that their results generalize to populations that the sample did not adequately represent.",
           "The sample recruited did not match the population of interest (e.g., sampled only college students when the research question was about psychiatric populations).",
           "Claimed—or strongly implied—that effects generalize beyond the specific measures, manipulations, or settings sampled when the design does not allow for such generalization.",
           "Claimed implications for real-world phenomena far beyond what was studied."),
    ja = c("どのような人・場面・測定などに知見が一般化できる（できない）と考えているかを、著者が明確にしていない。",
           "重要な標本特性が報告（または測定）されていない。",
           "標本が十分に代表していない母集団にまで結果が一般化できると主張している（または強く示唆している）。",
           "募集した標本が関心のある母集団と一致していない（例：研究課題が精神科の患者集団についてなのに、大学生だけを標本とした）。",
           "研究計画がそのような一般化を許さないのに、扱った特定の測定・操作・場面を越えて効果が一般化すると主張（または強く示唆）している。",
           "研究した範囲をはるかに越えて、現実世界の現象への示唆を主張している。")),
  data.frame(cat = "av", code = paste0("A", 1:8),
    en = c("The intended interpretation and use of the scores (e.g., ranking, placement, measuring learning) is not stated.",
           "Construct underrepresentation: the tasks or items sample only part of the construct or curriculum (e.g., a ‘speaking’ test that checks only individual sounds).",
           "Construct-irrelevant variance: scores depend on something other than the target ability (e.g., typing or Japanese-input skill, test-wiseness, heavy reading load in a maths test).",
           "Intended learning outcomes, teaching activities and assessment tasks are not aligned.",
           "Norm- vs. criterion-referenced mismatch: a norm-referenced score (e.g., hensachi, percentile) is used to claim learning or mastery, or a mastery score is used to rank people.",
           "A scale is used in a new language, population or context (e.g., a translated questionnaire) without evidence of measurement invariance.",
           "Rater-scored performances (essays, speaking) lack a rubric, rater training, or evidence of inter-rater agreement.",
           "Consequences (washback, fairness, stakes for learners) are not considered, or high-stakes decisions rest on weak evidence."),
    ja = c("得点の意図された解釈と利用（例：順位づけ、クラス分け、学習の測定）が明記されていない。",
           "構成概念の過少代表：課題や項目が構成概念やカリキュラムの一部しか扱っていない（例：個々の音だけを確認する「スピーキング」テスト）。",
           "構成概念と無関係な分散：得点が目標とする能力以外の要因に左右される（例：タイピングや日本語入力の技能、テスト慣れ、数学テストでの重い読解負荷）。",
           "学習目標・指導活動・評価課題が整合していない。",
           "集団準拠と目標準拠の取り違え：集団準拠の得点（例：偏差値、パーセンタイル）で学習や習得を主張している、または習得度の得点で人を順位づけしている。",
           "測定不変性の証拠がないまま、尺度を新しい言語・集団・文脈で用いている（例：翻訳した質問紙）。",
           "評定者が採点するパフォーマンス（作文、スピーキング）に、ルーブリック、評定者訓練、評定者間一致の証拠がない。",
           "結果（波及効果、公平性、学習者にとっての重大さ）が考慮されていない。または、重大な決定が弱い証拠に基づいている。")),
  stringsAsFactors = FALSE
)

sw_about <- list(
  cv = c("Did the study actually measure or manipulate the constructs the authors wanted to study? Construct validity covers both the conceptual match between a construct and its operationalization and the quality of the measures. If the match is poor, construct validity is poor however good the measures are.",
         "研究は、著者が研究したかった構成概念を本当に測定・操作したのか。構成概念妥当性には、構成概念とその操作的定義の概念的な一致と、測定そのものの質の両方が含まれる。一致が悪ければ、測定がどれほど良くても構成概念妥当性は低い。"),
  sv = c("Are the statistical inferences valid, setting aside measurement and theory? Frequentist statistics (p-values, confidence intervals) control error rates only when decisions about data collection and analysis are made in advance. Flexibility in collecting and analysing data is therefore a serious threat, and preregistration is the clearest protection against it.",
         "測定や理論の問題をいったん脇に置いたとき、統計的推論は妥当か。頻度論的統計（p 値、信頼区間）が誤り率を制御できるのは、データ収集と分析の決定が事前に行われた場合に限られる。したがって、データ収集や分析の柔軟性は深刻な脅威であり、事前登録がそれに対する最も明確な防御である。"),
  iv = c("Are the claims about causal relationships warranted by the design? Compare the causal claims (sometimes only implied, e.g., 'X boosts Y') with what the design can support.",
         "因果関係についての主張は、研究計画によって正当化されるか。因果的な主張（「X が Y を高める」のように暗に示されるだけのこともある）と、計画が支えられる範囲とを比べる。"),
  ev = c("Are the generalizations warranted: to other people, times, settings (lab to classroom), stimuli, measures, and ways of testing the same question? Few studies can justify broad generalization, yet many claim it implicitly.",
         "一般化は正当か。ほかの人、時期、場面（実験室から教室へ）、刺激、測定、同じ問いを検証する別の方法への一般化である。広い一般化を正当化できる研究は少ないが、暗黙のうちにそれを主張する研究は多い。"),
  av = c("For tests and assessments in education: are the interpretations and uses of the scores supported (Messick, 1995; AERA/APA/NCME, 2014)? This adds the educational-measurement view (alignment, norm vs. criterion, washback) to the four validities, following Isaacs (2025).",
         "教育のテストや評価について：得点の解釈と利用は支持されているか（Messick, 1995; AERA/APA/NCME, 2014）。Isaacs (2025) に基づき、四つの妥当性に教育測定の観点（整合性、集団準拠と目標準拠、波及効果）を加えたもの。")
)

# ---- UI -----------------------------------------------------------------------
sw_threat_panel <- function(k) {
  cat <- sw_cats[sw_cats$key == k, ]; it <- sw_items[sw_items$cat == k, ]
  nav_panel(title = tagList(icon(cat$icon), L(cat$short_en, cat$short_ja)),
    h5(L(paste0("Potential threats to ", tolower(cat$en), ":"), paste0(cat$ja, "への潜在的な脅威："))),
    P(sw_about[[k]][1], sw_about[[k]][2], cls = "small-note"),
    div(class = "threat-list",
      checkboxGroupInput(paste0("sw_", k), NULL, width = "100%",
        choiceNames = lapply(seq_len(nrow(it)), function(i) tagList(span(class = "threat-code", it$code[i]), L(it$en[i], it$ja[i]))),
        choiceValues = it$code)),
    textAreaInput(paste0("sw_", k, "_com"), L("Notes or additional concerns", "メモ・その他の懸念"), width = "100%", rows = 3,
                  placeholder = Lc("Additional threats include...", "その他の脅威として…"))
  )
}

sw_rating <- function(k) {
  cat <- sw_cats[sw_cats$key == k, ]
  div(class = "rating-row", radioButtons(paste0("sw_r_", k), L(cat$en, cat$ja), choices = as.character(1:7), selected = character(0), inline = TRUE))
}

sw_ui <- function() {
  navset_card_tab(
    nav_panel(L("Start here", "はじめに"),
      layout_columns(col_widths = c(6, 6),
        card(card_header(L("About Seaworthy?", "「耐航性チェック」について")),
          P("This checklist helps you evaluate a piece of empirical research (a published paper, a classmate's proposal, or your own pilot study) by looking for threats to validity. Tick the threats you think apply while you read; the app builds a report you can download.",
            "このチェックリストは、実証研究（公刊論文、仲間の研究計画、自分の予備調査）を、妥当性への脅威という観点から評価するためのものです。読みながら当てはまると思う脅威にチェックを入れると、ダウンロードできるレポートが作成されます。"),
          P("Seaboat: “a vessel considered with reference to her power of resisting a storm” (Webster, 1913). Each threat is a hole in the hull.",
            "Seaboat（航洋船）：「嵐に耐える力という観点から見た船」（Webster, 1913）。一つひとつの脅威は、船体に空いた穴です。", cls = "small-note")),
        card(card_header(L("How to use", "使い方")),
          tags$ol(
            LIo("Read 'About the validities' if the four validities are new to you.", "四つの妥当性が初めての人は「妥当性について」を読む。"),
            LIo("Identify threats: tick items in each tab and add notes.", "脅威を特定する：各タブで項目にチェックを入れ、メモを加える。"),
            LIo("Rate each validity from 1 (very low) to 7 (very high) and look at the hull.", "各妥当性を 1（非常に低い）〜 7（非常に高い）で評定し、船体を確認する。"),
            LIo("Download the report in English, Japanese or both (follows the switch at the top right).", "レポートを英語・日本語・両方でダウンロードする（右上の切り替えに従う）。"))),
        card(card_header(L("Some things to remember", "覚えておきたいこと")),
          P("The lists are not exhaustive. If you see a threat that is not listed, type it in the notes.", "リストは網羅的ではありません。載っていない脅威に気づいたら、メモに書き込んでください。"),
          P("You decide. A listed threat is not always a problem; select it only if it is a cause for concern in this study.", "判断するのはあなたです。リストにある脅威が常に問題とは限りません。この研究で懸念がある場合にだけ選んでください。"),
          P("The 'Assessment use' tab adds educational-measurement threats (Isaacs, 2025) for studies that use tests, can-do lists or rubrics.", "「評価の利用」タブには、テスト・Can-Do リスト・ルーブリックを使う研究のための教育測定上の脅威（Isaacs, 2025）を加えています。")),
        card(card_header(L("What are you reviewing?", "何を評価しますか？")),
          textInput("sw_title", L("Report title", "レポートのタイトル"), placeholder = Lc("Review of Article X", "論文Xの評価")),
          textInput("sw_author", L("Your name (optional)", "氏名（任意）"), placeholder = Lc("Leave blank to stay anonymous", "匿名の場合は空欄")))
      )),
    nav_panel(L("Identify threats", "脅威を特定する"),
      navset_tab(!!!lapply(sw_cats$key, sw_threat_panel),
        nav_panel(title = tagList(icon("clipboard"), L("Other", "その他")),
          textAreaInput("sw_other", L("Other potential threats to validity", "妥当性へのその他の潜在的な脅威"), width = "100%", rows = 4,
                        placeholder = Lc("Additional threats to validity include...", "妥当性へのその他の脅威として…"))))),
    nav_panel(L("Ratings & hull", "評定と船体"),
      layout_columns(col_widths = c(5, 7),
        card(card_header(L("Rate the study on each validity", "各妥当性について研究を評定する")),
          P("1 = very low, 7 = very high. Weigh strengths as well as weaknesses: a rating need not match the number of threats ticked.",
            "1 = 非常に低い、7 = 非常に高い。弱点だけでなく強みも考慮してください。評定はチェックした脅威の数と一致しなくてもかまいません。", cls = "small-note"),
          lapply(sw_cats$key, sw_rating),
          actionButton("sw_reset", L("Reset ratings", "評定をリセット"), class = "btn-sm btn-outline-secondary")),
        card(card_header(L("Is it seaworthy?", "航海に耐えられるか？")),
          div(class = "hull-wrap", uiOutput("sw_hull")),
          div(class = "sw-summary", uiOutput("sw_summary"))))),
    nav_panel(L("Finish & download", "まとめとダウンロード"),
      layout_columns(col_widths = c(7, 5),
        card(card_header(L("Additional comments", "追加のコメント")),
          textAreaInput("sw_comments", NULL, width = "100%", rows = 8,
                        placeholder = Lc("Open-ended review, suggestions for the authors...", "自由記述の評価、著者への提案など…"))),
        card(card_header(L("Download your report", "レポートをダウンロード")),
          P("The report uses the language chosen at the top right (EN, EN+日, 日本語). Nothing is saved on a server.",
            "レポートは右上で選んだ言語（EN、EN+日、日本語）で作成されます。サーバーには何も保存されません。"),
          radioButtons("sw_fmt", L("Format", "形式"), choiceNames = list("HTML (print to PDF)", "Markdown (.md)"), choiceValues = c("html", "md"), inline = TRUE),
          downloadButton("sw_dl", L("Download", "ダウンロード"))))),
    nav_panel(L("About the validities", "妥当性について"),
      card(
        P("The threats are organized around the 'four validities' of Shadish, Cook and Campbell (2002), as in Seaboat, plus a fifth set for educational assessment.",
          "脅威は、Seaboat と同様に Shadish, Cook & Campbell (2002) の「四つの妥当性」に沿って整理し、教育評価のための五つ目のまとまりを加えています。"),
        lapply(sw_cats$key, function(k) { cat <- sw_cats[sw_cats$key == k, ]
          tagList(h5(icon(cat$icon), " ", L(cat$en, cat$ja)), P(sw_about[[k]][1], sw_about[[k]][2])) }),
        hr(),
        div(class = "credit",
          P("Credits. Threat items C1–E6 come from Seaboat by Sarah R. Schiavone, Simine Vazire and Kimberly Quinn (developed through a reactive-Delphi process with more than 50 experts; MIT License). Japanese translations and items A1–A8 were added by the Kabir Lab.",
            "クレジット：脅威項目 C1〜E6 は Sarah R. Schiavone、Simine Vazire、Kimberly Quinn による Seaboat（50 名以上の専門家によるリアクティブ・デルファイ法で作成、MIT ライセンス）に基づきます。日本語訳と項目 A1〜A8 は Kabir Lab が追加しました。"),
          tags$ul(
            tags$li(tags$a(href = "https://www.seaboat.io/", target = "_blank", "seaboat.io"), " · ", tags$a(href = "https://github.com/schiavone1/seaboat", target = "_blank", "github.com/schiavone1/seaboat")),
            tags$li("Shadish, W. R., Cook, T. D., & Campbell, D. T. (2002). Experimental and quasi-experimental designs for generalized causal inference. Houghton Mifflin."),
            tags$li("Vazire, S., Schiavone, S. R., & Bottesini, J. G. (2022). Credibility beyond replicability: Improving the four validities in psychological science. Current Directions in Psychological Science, 31(2), 162–168. ",
                    tags$a(href = "https://doi.org/10.1177/09637214211067779", target = "_blank", "doi:10.1177/09637214211067779")),
            tags$li("Isaacs, T. (2025). The ABCs of psychometric validity. University of Sydney Journal of TESOL. ",
                    tags$a(href = "https://doi.org/10.5281/zenodo.17590719", target = "_blank", "doi:10.5281/zenodo.17590719"))))))
  )
}

# ---- Server ---------------------------------------------------------------------
sw_server <- function(input, output, session) {
  sw_sel <- reactive(lapply(setNames(sw_cats$key, sw_cats$key), function(k) input[[paste0("sw_", k)]] %||% character(0)))
  com <- reactive(lapply(setNames(sw_cats$key, sw_cats$key), function(k) trimws(input[[paste0("sw_", k, "_com")]] %||% "")))
  rat <- reactive(sapply(sw_cats$key, function(k) { v <- input[[paste0("sw_r_", k)]]; if (is.null(v) || !nzchar(v)) NA_integer_ else as.integer(v) }))

  observeEvent(input$sw_reset, {
    for (k in sw_cats$key) updateRadioButtons(session, paste0("sw_r_", k), selected = character(0))
  })

  output$sw_hull <- renderUI({
    s <- sw_sel(); r <- rat(); cm <- com()
    W <- 640; H <- 330; x0 <- 70; x1 <- 570; plankH <- 34; top <- 70
    col_for <- function(v) if (is.na(v)) "#d9d3c7" else grDevices::rgb(grDevices::colorRamp(c("#c2412d", "#e3a127", "#1f8a52"))((v - 1) / 6), maxColorValue = 255)
    planks <- vapply(seq_len(nrow(sw_cats)), function(i) {
      k <- sw_cats$key[i]; y <- top + (i - 1) * plankH
      inset <- (i - 1) * 16                                   # hull narrows toward the keel
      n <- length(s[[k]]) + (nzchar(cm[[k]]) * 1)
      set.seed(i * 31 + n)
      holes <- if (n > 0) paste(vapply(seq_len(n), function(h) {
        cx <- x0 + inset + 40 + (h - .5) * (x1 - x0 - 2 * inset - 80) / max(n, 1); cy <- y + plankH / 2 + stats::runif(1, -5, 5)
        sprintf('<ellipse cx="%.0f" cy="%.0f" rx="7" ry="5" fill="#1d2230" stroke="#fff" stroke-width="1.2"/>', cx, cy)
      }, ""), collapse = "") else ""
      sprintf(paste0('<polygon points="%.0f,%.0f %.0f,%.0f %.0f,%.0f %.0f,%.0f" fill="%s" stroke="#1d2230" stroke-width="1.5"/>%s',
                     '<text x="%.0f" y="%.0f" font-size="12" fill="#1d2230"><tspan class="en">%s</tspan><tspan class="ja" dx="4">%s</tspan></text>',
                     '<text x="%.0f" y="%.0f" font-size="12" text-anchor="end" fill="#1d2230">%s</text>'),
              x0 + inset, y, x1 - inset, y, x1 - inset - 16, y + plankH, x0 + inset + 16, y + plankH, col_for(r[i]), holes,
              x0 + inset + 22, y + 21, htmltools::htmlEscape(sw_cats$short_en[i]), htmltools::htmlEscape(sw_cats$short_ja[i]),
              x1 - inset - 20, y + 21, if (is.na(r[i])) "–" else paste0(r[i], "/7"))
    }, "")
    planks <- paste(planks, collapse = "")
    wl <- top + 2.6 * plankH
    nthreats <- sum(lengths(s))
    svg <- paste0('<svg viewBox="0 0 ', W, ' ', H, '" xmlns="http://www.w3.org/2000/svg" role="img">',
      '<line x1="320" y1="10" x2="320" y2="', top, '" stroke="#1d2230" stroke-width="3"/>',
      '<polygon points="322,14 322,62 400,62" fill="#fbf8f3" stroke="#1d2230"/>',
      planks,
      '<path d="M0 ', wl, ' Q 40 ', wl - 8, ' 80 ', wl, ' T 160 ', wl, ' T 240 ', wl, ' T 320 ', wl, ' T 400 ', wl, ' T 480 ', wl, ' T 560 ', wl, ' T 640 ', wl,
      ' V ', H, ' H 0 Z" fill="rgba(18,135,122,.16)"/>',
      '<text x="20" y="', H - 12, '" font-size="12" fill="#1d2230"><tspan class="en">', nthreats, ' threat(s) ticked · colour = your rating (red 1 → green 7)</tspan>',
      '<tspan class="ja" dx="6">チェックした脅威 ', nthreats, ' 件・色 = 評定（赤 1 → 緑 7）</tspan></text></svg>')
    HTML(svg)
  })

  output$sw_summary <- renderUI({
    s <- sw_sel(); cm <- com(); oth <- trimws(input$sw_other %||% "")
    blocks <- lapply(seq_len(nrow(sw_cats)), function(i) {
      k <- sw_cats$key[i]; codes <- s[[k]]
      if (!length(codes) && !nzchar(cm[[k]])) return(NULL)
      it <- sw_items[sw_items$code %in% codes, ]
      tagList(h6(L(sw_cats$en[i], sw_cats$ja[i])),
        tags$ul(lapply(seq_len(nrow(it)), function(j) tags$li(tags$b(it$code[j]), " ", L(it$en[j], it$ja[j]))),
                if (nzchar(cm[[k]])) tags$li(tags$em(cm[[k]]))))
    })
    blocks <- Filter(Negate(is.null), blocks)
    if (nzchar(oth)) blocks <- c(blocks, list(tagList(h6(L("Other", "その他")), p(oth))))
    if (!length(blocks)) return(P("None so far. Tick threats on the 'Identify threats' tab.", "まだありません。「脅威を特定する」タブで脅威にチェックを入れてください。", cls = "small-note"))
    tagList(blocks)
  })

  sw_report <- function(lang, fmt) {
    pick <- function(en, ja) if (lang == "en") en else if (lang == "ja") ja else paste0(en, " / ", ja)
    pick_item <- function(en, ja) if (lang == "en") en else if (lang == "ja") ja else paste0(en, "\n    ", ja)
    s <- sw_sel(); cm <- com(); r <- rat()
    title <- trimws(input$sw_title %||% ""); if (!nzchar(title)) title <- pick("Untitled review", "無題の評価")
    author <- trimws(input$sw_author %||% ""); if (!nzchar(author)) author <- pick("Anonymous", "匿名")
    md <- c(paste0("# ", title), paste0("*", pick("Review of validity threats", "妥当性への脅威の評価"), "* · ", author, " · ", format(Sys.Date())), "")
    for (i in seq_len(nrow(sw_cats))) {
      k <- sw_cats$key[i]; it <- sw_items[sw_items$code %in% s[[k]], ]
      md <- c(md, paste0("## ", pick(sw_cats$en[i], sw_cats$ja[i])),
              paste0("**", pick("Overall rating (1–7)", "総合評定（1〜7）"), ":** ", if (is.na(r[i])) pick("Not rated", "未評定") else r[i]), "",
              paste0("**", pick("Potential threats identified", "特定された潜在的な脅威"), ":**"),
              if (nrow(it)) paste0("- **", it$code, "** ", mapply(pick_item, it$en, it$ja)) else paste0("- ", pick("None identified", "なし")),
              "", paste0("**", pick("Notes", "メモ"), ":** ", if (nzchar(cm[[k]])) cm[[k]] else pick("None", "なし")), "")
    }
    oth <- trimws(input$sw_other %||% ""); comm <- trimws(input$sw_comments %||% "")
    md <- c(md, paste0("## ", pick("Other threats", "その他の脅威")), if (nzchar(oth)) oth else pick("None", "なし"), "",
            paste0("## ", pick("Additional comments", "追加のコメント")), if (nzchar(comm)) comm else pick("None", "なし"), "",
            "---", pick("Made with Seaworthy? in Psychometric Planetarium (Kabir Lab, Hiroshima University). Threat items C1–E6: Seaboat (Schiavone, Vazire & Quinn; seaboat.io, MIT License).",
                        "心理測定プラネタリウム「耐航性チェック」（広島大学 Kabir Lab）で作成。脅威項目 C1〜E6：Seaboat（Schiavone, Vazire & Quinn; seaboat.io, MIT ライセンス）。"))
    if (fmt == "md") return(md)
    esc <- htmltools::htmlEscape
    body <- vapply(md, function(l) {
      l2 <- esc(l); l2 <- gsub("\\*\\*(.+?)\\*\\*", "<b>\\1</b>", l2); l2 <- gsub("\\*(.+?)\\*", "<i>\\1</i>", l2)
      if (startsWith(l, "# ")) sprintf("<h1>%s</h1>", substring(l2, 3)) else if (startsWith(l, "## ")) sprintf("<h2>%s</h2>", substring(l2, 4))
      else if (startsWith(l, "- ")) sprintf("<li>%s</li>", gsub("\n", "<br>", substring(l2, 3))) else if (l == "---") "<hr>" else if (nzchar(l)) sprintf("<p>%s</p>", l2) else ""
    }, "")
    body <- gsub("((?:<li>.*?</li>\\s*)+)", "<ul>\\1</ul>", paste(body, collapse = "\n"), perl = TRUE)
    paste0('<!DOCTYPE html><html><head><meta charset="utf-8"><title>', esc(title), '</title>',
      '<style>body{font-family:"Helvetica Neue",Arial,"Hiragino Sans","Meiryo",sans-serif;max-width:760px;margin:2rem auto;line-height:1.55;color:#1d2230}h2{border-bottom:1px solid #d5dde5;padding-bottom:.2rem;margin-top:1.6rem}li{margin-bottom:.35rem}</style></head><body>',
      body, '</body></html>')
  }
  output$sw_dl <- downloadHandler(
    filename = function() paste0("seaworthy_report.", if (identical(input$sw_fmt, "md")) "md" else "html"),
    content = function(file) writeLines(enc2utf8(sw_report(input$lang %||% "both", input$sw_fmt %||% "html")), file, useBytes = TRUE)
  )
}
