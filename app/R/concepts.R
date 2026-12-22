# =============================================================================
#  Tab 14 — Concepts & glossary  概念と用語集
#  Variable types (Stevens), levels of analysis with Bronfenbrenner's ecological
#  systems, well-being (Ryff; Keyes' flourishing and dual continua; MIDUS/MIDJA),
#  and a searchable bilingual glossary that links back to the app's tabs.
# =============================================================================

# ---- Variable types --------------------------------------------------------------
vt_levels <- data.frame(key = c("nominal", "ordinal", "interval", "ratio"),
  en = c("Nominal", "Ordinal", "Interval", "Ratio"), ja = c("名義尺度", "順序尺度", "間隔尺度", "比率尺度"),
  info_en = c("Categories with no order. Allowed: counting, mode, χ², agreement (κ).",
              "Ordered categories; distances unknown. Allowed: median, percentiles, rank correlations, ordinal (cumulative-logit) models.",
              "Equal distances, arbitrary zero. Allowed: mean, SD, Pearson r, regression; ratios are meaningless.",
              "Equal distances and a true zero. Everything above, plus meaningful ratios and the coefficient of variation."),
  info_ja = c("順序のないカテゴリー。可能な操作：度数、最頻値、χ²、一致度（κ）。",
              "順序のあるカテゴリーで、間隔は不明。可能な操作：中央値、パーセンタイル、順位相関、順序（累積ロジット）モデル。",
              "間隔が等しく、ゼロは任意。可能な操作：平均、SD、ピアソンの r、回帰。比は意味をもたない。",
              "間隔が等しく、真のゼロがある。上記すべてに加え、比や変動係数が意味をもつ。"), stringsAsFactors = FALSE)
vt_ex <- data.frame(
  en = c("Learner's first language (L1)", "CEFR level (A1–C2)", "Eiken grade", "TOEIC Listening & Reading score", "Reaction time in a lexical decision task (ms)",
         "Errors per 100 words in an essay", "A single Likert item (1–5)", "FLCA scale mean (15 Likert items)", "Hensachi (deviation value)", "IRT ability estimate θ",
         "Percentile rank on a national test", "Type of high school (public/private/kōsen)", "Number of years studying English", "Temperature of the classroom (°C)"),
  ja = c("学習者の第一言語（L1）", "CEFR レベル（A1〜C2）", "英検の級", "TOEIC L&R スコア", "語彙判断課題の反応時間（ミリ秒）", "作文100語あたりの誤り数",
         "リッカート項目1つ（1〜5）", "FLCA 尺度平均（リッカート15項目）", "偏差値", "IRT の能力推定値 θ", "全国テストのパーセンタイル順位",
         "高校の種類（公立・私立・高専）", "英語の学習年数", "教室の温度（℃）"),
  level = c("nominal", "ordinal", "ordinal", "interval", "ratio", "ratio", "ordinal", "interval", "interval", "interval", "ordinal", "nominal", "ratio", "interval"),
  why_en = c("Categories only: Japanese, Chinese, Vietnamese have no order.",
             "Ordered levels, but the step from A1 to A2 need not equal the step from B2 to C1.",
             "Ordered grades (5 → 1) with unequal steps; Pre-1 and Pre-2 make the spacing even less regular.",
             "Scaled scores are treated as interval; 0 is not 'no ability', so 900 is not 'twice as good' as 450.",
             "Time has a true zero, so 600 ms really is twice 300 ms (though often log-transformed for analysis).",
             "A rate of counts with a true zero; skewed, so count models (Poisson, negative binomial) often fit better.",
             "A single item is ordinal: the distance from 'agree' to 'strongly agree' is unknown.",
             "Strictly ordinal items, but means of many items are usually treated as interval. This is a working assumption, not a fact (Velleman & Wilkinson, 1993).",
             "A linear rescaling (T-score: 50 + 10z) of a test score; interval at best, and only within the population it was normed on.",
             "Interval if the IRT model fits; the origin and unit are fixed by convention (mean 0, SD 1).",
             "Percentiles are ranks: the gap from 50th to 60th is much smaller in raw score than from 90th to 99th.",
             "Categories with no inherent order.", "Counts of years have a true zero (strictly a discrete ratio variable).",
             "Celsius has an arbitrary zero: 20 °C is not twice as hot as 10 °C. Kelvin would be ratio."),
  why_ja = c("カテゴリーだけ：日本語、中国語、ベトナム語に順序はない。",
             "順序のあるレベルだが、A1→A2 の差が B2→C1 の差と等しいとは限らない。",
             "順序のある級（5級→1級）で間隔は不等。準1級・準2級があるため間隔はさらに不規則。",
             "換算スコアは間隔尺度として扱われる。0 は「能力ゼロ」ではないので、900点は450点の「2倍よい」わけではない。",
             "時間には真のゼロがあるので、600ミリ秒は本当に300ミリ秒の2倍（ただし分析では対数変換することが多い）。",
             "真のゼロをもつ度数の率。分布が歪むので、計数モデル（ポアソン、負の二項）が合うことが多い。",
             "項目1つは順序尺度：「そう思う」から「とてもそう思う」までの距離はわからない。",
             "項目は厳密には順序尺度だが、多数の項目の平均は通常、間隔尺度として扱われる。これは事実ではなく作業仮説である（Velleman & Wilkinson, 1993）。",
             "テスト得点の線形変換（T 得点：50 + 10z）。せいぜい間隔尺度で、それも基準となった母集団の中だけ。",
             "IRT モデルが適合すれば間隔尺度。原点と単位は慣習で決まる（平均0、SD 1）。",
             "パーセンタイルは順位：50位から60位の差は、素点では90位から99位の差よりずっと小さい。",
             "本来の順序のないカテゴリー。", "年数には真のゼロがある（厳密には離散的な比率変数）。",
             "摂氏のゼロは任意：20℃は10℃の2倍暑いわけではない。ケルビンなら比率尺度。"), stringsAsFactors = FALSE)

# ---- Bronfenbrenner & levels -----------------------------------------------------
bf_sys <- data.frame(key = c("micro", "meso", "exo", "macro", "chrono"), r = c(1, 2, 3, 4, 4.85),
  en = c("Microsystem", "Mesosystem", "Exosystem", "Macrosystem", "Chronosystem"), ja = c("マイクロシステム", "メゾシステム", "エクソシステム", "マクロシステム", "クロノシステム"),
  def_en = c("Settings the learner is in directly: the English classroom, family, juku, club, the ALT.",
             "Links between microsystems: home–school contact, teacher–ALT team teaching, juku content shaping class participation.",
             "Settings the learner is not in but that affect them: a parent's workplace, the prefectural board of education, the university entrance-exam committee.",
             "Cultural blueprint: exam culture and hensachi, ideas of effort and ability, independence vs. interdependence, the Course of Study.",
             "Time: the learner's developmental stage and historical change, such as COVID-era cohorts, the 2020 elementary English reform, CoS revisions."),
  def_ja = c("学習者が直接いる場：英語の教室、家族、塾、部活動、ALT。",
             "マイクロシステム同士のつながり：家庭と学校の連絡、教員と ALT のティーム・ティーチング、塾の内容が授業参加に与える影響。",
             "学習者はいないが影響を受ける場：保護者の職場、都道府県教育委員会、大学の入試委員会。",
             "文化的な設計図：受験文化と偏差値、努力と能力の考え方、相互独立と相互協調、学習指導要領。",
             "時間：学習者の発達段階と歴史的変化（コロナ禍のコホート、2020年の小学校英語改革、学習指導要領の改訂など）。"),
  meas_en = c("Individual and classroom measures; observation; experience sampling. Unit: student or class.",
              "Dyadic or cross-setting data; agreement between informants (parent vs. teacher report).",
              "Usually measured at a higher level (school, prefecture) and entered as level-2 or level-3 predictors (tab 12).",
              "Country- or culture-level comparison; requires measurement invariance before comparing means (MIDUS vs. MIDJA).",
              "Longitudinal designs, cohort comparisons, interrupted time series; the CoS timeline (tab 1)."),
  meas_ja = c("個人やクラスの測定、観察、経験サンプリング。単位：生徒またはクラス。",
              "ダイアドや場面をまたぐデータ。情報提供者間の一致（保護者と教員の報告）。",
              "通常は上位レベル（学校、都道府県）で測定し、レベル2・3の予測変数として投入する（タブ12）。",
              "国・文化レベルの比較。平均を比べる前に測定の不変性が必要（MIDUS と MIDJA）。",
              "縦断デザイン、コホート比較、中断時系列。学習指導要領の年表（タブ1）。"),
  tab = c("t12", "t7", "t12", "t1", "t1"), stringsAsFactors = FALSE)
lv_rows <- data.frame(
  en = c("Occasion (within person)", "Person", "Dyad (teacher–student, ALT–JTE)", "Class", "School", "Prefecture / municipality", "Nation / culture"),
  ja = c("機会（個人内）", "個人", "ダイアド（教員と生徒、ALT と JTE）", "クラス", "学校", "都道府県・市町村", "国・文化"),
  ex_en = c("Today's anxiety, this lesson's willingness to communicate", "FLCA, S-SE, TOEIC score", "Rapport, feedback exchanges", "Teacher English use, class size, class mean anxiety",
            "Hensachi band, school SES, number of ALTs", "Per-pupil spending, NEET rate, entrance-exam policy", "Exam culture, PISA averages, independence/interdependence"),
  ex_ja = c("今日の不安、この授業でのコミュニケーション意欲", "FLCA、S-SE、TOEIC スコア", "ラポール、フィードバックのやり取り", "教員の英語使用、学級規模、クラス平均の不安",
            "偏差値帯、学校の SES、ALT の数", "生徒1人あたりの支出、ニート率、入試方針", "受験文化、PISA の平均、相互独立・相互協調"),
  tool = c("P-technique, Granger, within-person models (tabs 3, 13)", "R-technique, factor analysis, IRT (tabs 3–5)", "Actor–partner models", "Multilevel models (tab 12)",
           "Three-level models (tab 12)", "Ecological indicators (tab 1)", "Invariance testing, multigroup CFA"),
  stringsAsFactors = FALSE)

# ---- Well-being: Ryff and Keyes ---------------------------------------------------
wb_dims <- data.frame(
  key = c("happy", "interest", "satisfied", "accept", "actual", "contrib", "coher", "integ", "selfacc", "mastery", "relations", "growth", "autonomy", "purpose"),
  grp = c(rep("emo", 3), rep("soc", 5), rep("psy", 6)),
  en = c("Happy", "Interested in life", "Satisfied with life", "Social acceptance", "Social actualization", "Social contribution", "Social coherence", "Social integration",
         "Self-acceptance", "Environmental mastery", "Positive relations with others", "Personal growth", "Autonomy", "Purpose in life"),
  ja = c("幸福", "人生への関心", "人生への満足", "社会的受容", "社会的実現", "社会的貢献", "社会的一貫性", "社会的統合",
         "自己受容", "環境制御力", "他者との積極的関係", "人格的成長", "自律性", "人生における目的"), stringsAsFactors = FALSE)
wb_grp <- list(emo = c("Emotional (hedonic) well-being", "情緒的（ヘドニック）ウェルビーイング"),
               soc = c("Social well-being (Keyes, 1998)", "社会的ウェルビーイング（Keyes, 1998）"),
               psy = c("Psychological well-being (Ryff, 1989)", "心理的ウェルビーイング（Ryff, 1989）"))
wb_freq <- c("never", "once or twice", "about once a week", "2 or 3 times a week", "almost every day", "every day")
wb_freq_ja <- c("まったくない", "1〜2回", "週1回くらい", "週2〜3回", "ほぼ毎日", "毎日")

# ---- Glossary ------------------------------------------------------------------------
gl <- function(term, term_ja, dom, def_en, def_ja, why_en, why_ja, tabs = character(0), links = list())
  list(term = term, term_ja = term_ja, dom = dom, def_en = def_en, def_ja = def_ja, why_en = why_en, why_ja = why_ja, tabs = tabs, links = links)
SEP <- function(slug, title) c(paste("SEP:", title), paste0("https://plato.stanford.edu/entries/", slug, "/"))
DOI <- function(doi, title) c(title, paste0("https://doi.org/", doi))
gloss <- list(
  gl("Research programme (Lakatos)", "研究プログラム（ラカトシュ）", "phil",
     "A theory is judged as part of a series: a 'hard core' protected by a 'belt' of auxiliary hypotheses. A programme is progressive if its changes predict new facts that are then confirmed, and degenerating if it only patches anomalies after the fact.",
     "理論は系列の一部として評価される：補助仮説の「防御帯」に守られた「堅い核」。変更が新しい事実を予測し、それが確かめられるなら前進的、異常を後から繕うだけなら退行的なプログラムである。",
     "Meehl (1990) used Lakatos to argue that psychology should judge theories by risky, specific predictions, not by significant p-values. A construct's nomological network is its protective belt.",
     "Meehl (1990) はラカトシュを用いて、心理学は有意な p 値ではなく、危険で具体的な予測によって理論を評価すべきだと論じた。構成概念の法則定立ネットワークはその防御帯にあたる。",
     c("t7", "t9"), list(SEP("lakatos", "Imre Lakatos"), DOI("10.1207/s15327965pli0102_1", "Meehl (1990), Appraising and amending theories"))),
  gl("Episteme (Foucault)", "エピステーメー（フーコー）", "phil",
     "The underlying order that makes certain kinds of knowledge thinkable in a period (The Order of Things, 1966): what counts as an object of knowledge, and how things can be classified and compared.",
     "ある時代に特定の種類の知識を考えうるものにしている基底の秩序（『言葉と物』1966年）：何が知識の対象とみなされ、物事がどのように分類・比較されうるか。",
     "Ask what made 'ability' as a single rankable quantity (hensachi, gakuryoku) thinkable in Japanese schooling, and what it leaves out. Measurement categories are historical, not only technical.",
     "能力を1つの順位づけ可能な量（偏差値、学力）として考えることを、日本の学校教育で何が可能にしたのか、そしてそれが何を取りこぼすのかを問おう。測定のカテゴリーは技術的であるだけでなく歴史的でもある。",
     c("t1", "t2"), list(SEP("foucault", "Michel Foucault"))),
  gl("Kuhn cycle (paradigms)", "クーンのサイクル（パラダイム）", "phil",
     "Normal science works within a paradigm; anomalies accumulate; a crisis follows; a revolution installs a new paradigm, which becomes the new normal science (Kuhn, 1962). Rival paradigms can be partly incommensurable.",
     "通常科学はパラダイムの中で営まれる。異常が蓄積し、危機が訪れ、革命が新しいパラダイムをもたらし、それが新たな通常科学になる（Kuhn, 1962）。対立するパラダイムは部分的に通約不可能でありうる。",
     "Grammar–translation → communicative language teaching, or classical test theory → IRT, can be read as paradigm shifts. Ask what the old paradigm could not see.",
     "文法訳読法からコミュニカティブ・アプローチへ、古典的テスト理論から IRT への変化は、パラダイム転換として読める。古いパラダイムには何が見えなかったのかを問おう。",
     c("t1", "t5"), list(SEP("thomas-kuhn", "Thomas Kuhn"))),
  gl("Theory of Forms (Plato)", "イデア論（プラトン）", "phil",
     "Particular things are imperfect copies of perfect, unchanging Forms (Ideas) that are known by reason, not by the senses.",
     "個々の事物は、感覚ではなく理性によって知られる、完全で不変のイデア（形相）の不完全な写しである。",
     "Classical test theory's 'true score' is sometimes called a Platonic true score: a perfect quantity that every observed score only approximates. Is a latent trait a Form, a summary, or a cause?",
     "古典的テスト理論の「真の得点」は、プラトン的真の得点と呼ばれることがある。すべての観測得点が近似するだけの完全な量である。潜在特性はイデアなのか、要約なのか、原因なのか。",
     c("t4", "t5"), list(SEP("plato-metaphysics", "Plato's middle period metaphysics and epistemology"))),
  gl("Allegory of the cave (Plato)", "洞窟の比喩（プラトン）", "phil",
     "Prisoners who see only shadows on a wall take them for reality; the philosopher who leaves the cave sees the objects and the sun that cast them (Republic, Book VII).",
     "壁の影しか見ていない囚人は、それを現実と思い込む。洞窟を出た哲学者は、影を作っていた物と太陽を見る（『国家』第7巻）。",
     "Indicators are shadows of constructs: a test score is the shadow, the construct the object. Validation is the work of reasoning from shadows to what casts them, and admitting when we cannot.",
     "指標は構成概念の影である：テスト得点は影で、構成概念は物である。妥当化とは影からそれを投げかけるものへと推論する作業であり、それができないときには認めることでもある。",
     c("t6", "t9"), list(SEP("plato-metaphysics", "Plato's metaphysics (the Sun, Line and Cave)"))),
  gl("Socratic definition (the 'What is F?' question)", "ソクラテス的定義（「F とは何か」の問い）", "phil",
     "Socrates asks for the property that all and only instances of F share (e.g., what is courage?), then tests each proposed definition against counterexamples (elenchus). The goal: necessary and sufficient conditions.",
     "ソクラテスは、F のすべての事例、そして F の事例だけが共有する性質を問い（例：勇気とは何か）、提案された定義を反例で吟味する（エレンコス）。目標は必要十分条件である。",
     "Writing an operational definition is a Socratic exercise. Try it on 'communicative competence' or 'academic ability' and collect the counterexamples.",
     "操作的定義を書くことはソクラテス的な作業である。「コミュニケーション能力」や「学力」で試し、反例を集めよう。",
     c("t6"), list(SEP("socrates", "Socrates"))),
  gl("Family resemblance (Wittgenstein)", "家族的類似（ウィトゲンシュタイン）", "phil",
     "Some concepts (Wittgenstein's example: 'game') have no single feature shared by all members, only overlapping and criss-crossing similarities, like the resemblances in a family (Philosophical Investigations, §§66–67).",
     "ある種の概念（ウィトゲンシュタインの例は「ゲーム」）には、全員が共有する単一の特徴はなく、家族の似かたのように重なり交差する類似があるだけである（『哲学探究』第66〜67節）。",
     "The answer to the Socratic question may be 'there is no common essence'. Broad constructs (well-being, motivation, 'English ability') may be family-resemblance concepts, which matters for construct span and for whether indicators should be reflective or formative.",
     "ソクラテスの問いへの答えは「共通の本質はない」かもしれない。広い構成概念（ウェルビーイング、動機づけ、「英語力」）は家族的類似の概念かもしれず、それは構成概念の幅や、指標を反映的とするか形成的とするかに関わる。",
     c("t6", "t7"), list(SEP("wittgenstein", "Ludwig Wittgenstein"), SEP("concepts", "Concepts"))),
  gl("Ecological systems theory (Bronfenbrenner)", "生態学的システム理論（ブロンフェンブレンナー）", "phil",
     "Development happens in nested systems: micro-, meso-, exo-, macro- and chronosystem (Bronfenbrenner, 1977, 1979).",
     "発達は入れ子になったシステムの中で起こる：マイクロ、メゾ、エクソ、マクロ、クロノシステム（Bronfenbrenner, 1977, 1979）。",
     "Each system is a level of analysis with its own variables and its own fallacies. See 'Levels of analysis' in this tab.",
     "それぞれのシステムは、固有の変数と固有の誤謬をもつ分析のレベルである。このタブの「分析のレベル」を参照。",
     c("t14", "t12"), list(DOI("10.1037/0003-066X.32.7.513", "Bronfenbrenner (1977), Toward an experimental ecology of human development"))),
  gl("Psychological well-being (Ryff)", "心理的ウェルビーイング（リフ）", "wb",
     "Six dimensions of eudaimonic well-being: self-acceptance, positive relations with others, autonomy, environmental mastery, purpose in life and personal growth (Ryff, 1989).",
     "エウダイモニックなウェルビーイングの6次元：自己受容、他者との積極的関係、自律性、環境制御力、人生における目的、人格的成長（Ryff, 1989）。",
     "A theory-driven construct with a clear span. Whether the six dimensions hold the same meaning in Japan (MIDJA) is a measurement-invariance question.",
     "幅の明確な、理論にもとづく構成概念。6次元が日本（MIDJA）でも同じ意味をもつかは、測定の不変性の問題である。",
     c("t14", "t6"), list(DOI("10.1037/0022-3514.57.6.1069", "Ryff (1989), Happiness is everything, or is it?"))),
  gl("Flourishing (Keyes)", "フラーリッシング（キーズ）", "wb",
     "Positive mental health as a syndrome of high emotional, psychological and social well-being. Mental health and mental illness are separate, correlated dimensions (the dual-continua model) (Keyes, 2002, 2005).",
     "情緒的・心理的・社会的ウェルビーイングが高い症候群としてのポジティブなメンタルヘルス。メンタルヘルスと精神疾患は、相関するが別々の次元である（二重連続体モデル）（Keyes, 2002, 2005）。",
     "Keyes' diagnosis turns continuous scores into categories with a decision rule, a clear case of an operational definition. Try it in the well-being section.",
     "キーズの診断は、決定規則によって連続的な得点をカテゴリーに変える。操作的定義の明快な例である。ウェルビーイングのセクションで試そう。",
     c("t14"), list(DOI("10.2307/3090197", "Keyes (2002), The mental health continuum"), DOI("10.1037/0022-006X.73.3.539", "Keyes (2005), Mental illness and/or mental health?"))),
  gl("Levels (scales) of measurement", "測定の水準（尺度水準）", "meth",
     "Nominal, ordinal, interval and ratio scales, defined by which transformations leave the meaning unchanged (Stevens, 1946).",
     "名義・順序・間隔・比率尺度。意味を変えずに許される変換によって定義される（Stevens, 1946）。",
     "The level decides which statistics are meaningful. The Likert-means debate is a live example (Velleman & Wilkinson, 1993; Liddell & Kruschke, 2018).",
     "水準によって、どの統計量が意味をもつかが決まる。リッカート尺度の平均をめぐる論争は現在進行形の例である（Velleman & Wilkinson, 1993; Liddell & Kruschke, 2018）。",
     c("t14", "t2"), list(DOI("10.1126/science.103.2684.677", "Stevens (1946), On the theory of scales of measurement"), DOI("10.1016/j.jesp.2018.08.009", "Liddell & Kruschke (2018), Analyzing ordinal data with metric models"))),
  gl("Operational definition", "操作的定義", "meth",
     "Defining a concept by the procedure used to measure it (Bridgman, 1927). In psychology: the concrete measure that stands in for a construct.",
     "概念を、それを測定する手続きによって定義すること（Bridgman, 1927）。心理学では、構成概念の代わりとなる具体的な測定。",
     "Necessary but never sufficient: if the construct just is the score, nothing is left to validate. Cronbach & Meehl (1955) introduced construct validity partly against strict operationism.",
     "必要だが決して十分ではない。構成概念が得点そのものなら、妥当化すべきものは何も残らない。Cronbach & Meehl (1955) は、厳格な操作主義への反論として構成概念妥当性を導入した面がある。",
     c("t6", "t9")),
  gl("Construct validity: types and aspects", "構成概念妥当性：種類と側面", "meth",
     "Traditionally content, criterion (concurrent, predictive) and construct validity. Messick (1995) unified them as aspects of construct validity: content, substantive, structural, generalizability, external and consequential.",
     "伝統的には内容的・基準関連（併存的・予測的）・構成概念妥当性。Messick (1995) はこれらを構成概念妥当性の側面として統合した：内容的、本質的、構造的、一般化可能性、外的、結果的。",
     "Validity belongs to interpretations and uses of scores, not to tests. The Seaworthy? checklist (tab 8) and the validation tab (tab 9) put this into practice.",
     "妥当性はテストではなく、得点の解釈と使用に属する。Seaworthy? チェックリスト（タブ8）と妥当化タブ（タブ9）でこれを実践する。",
     c("t8", "t9"), list(DOI("10.1037/0003-066X.50.9.741", "Messick (1995), Validity of psychological assessment"))),
  gl("Construct validation as a process", "過程としての構成概念妥当化", "meth",
     "Validation is an ongoing programme of theory testing, not a single coefficient: define the construct, build the nomological network, derive predictions, test, revise (Cronbach & Meehl, 1955; Boateng et al., 2018).",
     "妥当化は1つの係数ではなく、理論を検証する継続的なプログラムである：構成概念を定義し、法則定立ネットワークを作り、予測を導き、検証し、修正する（Cronbach & Meehl, 1955; Boateng et al., 2018）。",
     "This is a Lakatosian research programme applied to a measure: progressive if new predictions keep succeeding.",
     "これは測定に適用されたラカトシュ的研究プログラムである。新しい予測が成功し続ければ前進的である。",
     c("t9"), list(DOI("10.1037/h0040957", "Cronbach & Meehl (1955), Construct validity in psychological tests"))),
  gl("Messick", "メシック", "meth",
     "Samuel Messick (1931–1998): validity as an integrated evaluative judgment of the adequacy of inferences and actions based on scores, including their social consequences.",
     "サミュエル・メシック（1931〜1998）：妥当性を、得点にもとづく推論と行為の適切さについての統合的な評価判断とみなし、その社会的帰結も含めた。",
     "Consequential validity asks what a test does to learners and schools, as with washback from entrance exams.",
     "結果的妥当性は、入試の波及効果のように、テストが学習者や学校に何をもたらすかを問う。",
     c("t9", "t1"), list(DOI("10.1037/0003-066X.50.9.741", "Messick (1995)"))),
  gl("Meehl", "ミール", "meth",
     "Paul Meehl (1920–2003): co-author of construct validity and the nomological network; critic of significance testing in 'soft' psychology (1978) and advocate of Lakatosian theory appraisal (1990).",
     "ポール・ミール（1920〜2003）：構成概念妥当性と法則定立ネットワークの共著者。「ソフトな」心理学における有意性検定の批判者（1978）であり、ラカトシュ的な理論評価の提唱者（1990）。",
     "Ask of any study: what result would have embarrassed the theory?", "どの研究についても問おう：どんな結果なら理論にとって不都合だったのか。",
     c("t7", "t9"), list(DOI("10.1037/h0040957", "Cronbach & Meehl (1955)"), DOI("10.1207/s15327965pli0102_1", "Meehl (1990)"))),
  gl("Cronbach", "クロンバック", "meth",
     "Lee Cronbach (1916–2001): coefficient alpha (1951), construct validity (with Meehl, 1955), generalizability theory, and 'The two disciplines of scientific psychology' (1957): correlational vs. experimental.",
     "リー・クロンバック（1916〜2001）：α 係数（1951）、構成概念妥当性（ミールと共著、1955）、一般化可能性理論、「科学的心理学の2つの学問分野」（1957）：相関的と実験的。",
     "The two disciplines map onto R-technique vs. experiments and onto the Data Box (tab 3).", "2つの学問分野は、R 技法と実験、そしてデータボックス（タブ3）に対応する。",
     c("t3", "t4")),
  gl("Campbell & Fiske (MTMM)", "キャンベルとフィスク（MTMM）", "meth",
     "The multitrait–multimethod matrix (1959): convergent validity (same trait, different methods) should exceed discriminant correlations (different traits), and method variance should be visible and small.",
     "多特性多方法行列（1959）：収束的妥当性（同じ特性・異なる方法）は弁別的な相関（異なる特性）を上回るべきで、方法の分散は見えて、かつ小さいべきである。",
     "Try it in tab 7, then map it with MDS.", "タブ7で試し、MDS で地図にしよう。",
     c("t7"), list(DOI("10.1037/h0046016", "Campbell & Fiske (1959), Convergent and discriminant validation"))),
  gl("Construct span", "構成概念の幅", "meth",
     "How broad or narrow a construct is (bandwidth vs. fidelity): a narrow construct is measured precisely but predicts little; a broad one predicts more but less precisely.",
     "構成概念がどれくらい広いか狭いか（帯域幅と忠実度）。狭い構成概念は精度よく測れるが予測できることが少なく、広い構成概念は多くを予測するが精度は下がる。",
     "FLCA (anxiety in class) vs. 'language anxiety' vs. 'anxiety': choose the span that matches the inference.", "FLCA（授業中の不安）、「言語不安」、「不安」：推論に合った幅を選ぼう。",
     c("t6")),
  gl("Nomological network", "法則定立ネットワーク", "meth",
     "The web of lawful relations linking a construct to other constructs and to observables; a construct's meaning comes partly from its place in the network (Cronbach & Meehl, 1955).",
     "構成概念をほかの構成概念や観測可能なものと結ぶ、法則的な関係の網。構成概念の意味は、ネットワーク内の位置から部分的に生まれる（Cronbach & Meehl, 1955）。",
     "Draw one for FLCA and S-SE: which links are predictions, and which are definitions?", "FLCA と S-SE について描いてみよう：どのつながりが予測で、どれが定義か。",
     c("t7")),
  gl("Directed acyclic graph (DAG)", "有向非巡回グラフ（DAG）", "meth",
     "A graph of causal assumptions: arrows for direct effects, no cycles. The back-door criterion tells you which variables to adjust for; colliders must not be adjusted for (Pearl, 2009; Rohrer, 2018).",
     "因果の仮定のグラフ：矢印は直接効果を表し、循環はない。バックドア基準はどの変数を統制すべきかを教え、合流点は統制してはならない（Pearl, 2009; Rohrer, 2018）。",
     "Controls are causal claims. 'Controlling for everything' can create bias.", "統制変数の選択は因果的な主張である。「すべてを統制する」ことがバイアスを生むこともある。",
     c("t13"), list(DOI("10.1177/2515245917745629", "Rohrer (2018), Thinking clearly about correlations and causation"))),
  gl("Confounder, mediator, collider", "交絡変数・媒介変数・合流点", "meth",
     "Confounder: causes both X and Y (adjust). Mediator: lies on the path X → M → Y (do not adjust for the total effect). Collider: caused by two variables on a path (adjusting opens a spurious path; Elwert & Winship, 2014).",
     "交絡変数：X と Y の両方の原因（統制する）。媒介変数：X → M → Y の経路上にある（総効果を見るなら統制しない）。合流点：経路上の2つの変数の結果（統制すると見せかけの経路が開く；Elwert & Winship, 2014）。",
     "Sampling only admitted students, volunteers or completers conditions on a collider.", "合格者・志願者・修了者だけを抽出することは、合流点を条件づけることになる。",
     c("t13"), list(DOI("10.1146/annurev-soc-071913-043455", "Elwert & Winship (2014), Endogenous selection bias"))),
  gl("Cross-lagged panel model (CLPM) and RI-CLPM", "交差遅延パネルモデル（CLPM）と RI-CLPM", "meth",
     "The CLPM regresses each variable on both variables at the previous wave. The random-intercept CLPM adds stable person-level traits so that cross-lagged paths describe within-person change (Hamaker, Kuiper & Grasman, 2015).",
     "CLPM は、各変数を前の測定回の2変数に回帰させる。ランダム切片 CLPM は安定した個人レベルの特性を加え、交差遅延の経路が個人内の変化を表すようにする（Hamaker, Kuiper & Grasman, 2015）。",
     "Most 'which comes first, anxiety or self-efficacy?' questions are within-person questions; the plain CLPM answers a between-person mixture.",
     "「不安と自己効力感、どちらが先か」という問いの多くは個人内の問いだが、通常の CLPM は個人間との混合に答えてしまう。",
     c("t13", "t3"), list(DOI("10.1037/a0038889", "Hamaker et al. (2015), A critique of the cross-lagged panel model"), DOI("10.1080/10705511.2020.1784738", "Mulder & Hamaker (2021), Three extensions of the RI-CLPM"))),
  gl("Bradford Hill viewpoints", "ブラッドフォード・ヒルの観点", "meth",
     "Nine considerations for judging whether an association is causal: strength, consistency, specificity, temporality, biological gradient, plausibility, coherence, experiment, analogy (Hill, 1965).",
     "関連が因果的かを判断するための9つの考慮点：強さ、一貫性、特異性、時間性、量反応関係、もっともらしさ、整合性、実験、類推（Hill, 1965）。",
     "Viewpoints, not a checklist; temporality is the one usually treated as necessary (Rothman & Greenland, 2005; Fedak et al., 2015).",
     "チェックリストではなく観点である。通常、必須とされるのは時間性である（Rothman & Greenland, 2005; Fedak et al., 2015）。",
     c("t13"), list(DOI("10.1177/003591576505800503", "Hill (1965), The environment and disease"), DOI("10.1186/s12982-015-0037-4", "Fedak et al. (2015), Applying the Bradford Hill criteria in the 21st century"))),
  gl("Granger causality", "グレンジャー因果性", "meth",
     "X Granger-causes Y if the past of X improves prediction of Y beyond Y's own past (Granger, 1969).",
     "X の過去が、Y 自身の過去に加えて Y の予測をよくするとき、X は Y をグレンジャー因果するという（Granger, 1969）。",
     "Predictive precedence, not causation: a hidden driver can produce it. Useful for diary and intensive longitudinal data.",
     "因果ではなく予測の先行性である。隠れた要因でも生じうる。日誌法や集中的縦断データで役立つ。",
     c("t13"), list(DOI("10.2307/1912791", "Granger (1969), Investigating causal relations by econometric models"))),
  gl("Youden's J and the ROC curve", "ユーデンの J と ROC 曲線", "meth",
     "The ROC curve plots sensitivity against 1 − specificity at every cut-off; the AUC is the probability that a random positive scores beyond a random negative. Youden's J = sensitivity + specificity − 1 is the vertical distance from the chance line; the cut-off that maximizes it is a common 'optimal' threshold (Youden, 1950).",
     "ROC 曲線は、すべてのカットオフで感度を 1 − 特異度に対してプロットしたもの。AUC は、無作為に選んだ陽性者が無作為に選んだ陰性者より極端な得点をとる確率である。ユーデンの J = 感度 + 特異度 − 1 はチャンス線からの縦の距離で、それを最大にするカットオフがよく「最適」な閾値とされる（Youden, 1950）。",
     "A cut-off turns a score into a decision, so it is a validity question about use: it needs a trustworthy criterion, it ignores costs and prevalence unless you weight it, and it is optimistic in the sample that chose it.",
     "カットオフは得点を判断に変えるので、使用についての妥当性の問題である。信頼できる基準が必要で、重みづけしない限りコストと有病率を無視し、それを選んだ標本では楽観的になる。",
     c("t9", "t2"), list(DOI("10.1002/bimj.200410135", "Fluss, Faraggi & Reiser (2005), Estimation of the Youden index"), DOI("10.1093/aje/kwj063", "Perkins & Schisterman (2006), The inconsistency of 'optimal' cutpoints"))),
  gl("Monty Hall problem", "モンティ・ホール問題", "meth",
     "Pick one of three doors; the host, who knows where the car is, opens a goat door and offers a switch. Switching wins 2/3 of the time.",
     "3つのドアから1つを選ぶ。車の場所を知っている司会者がヤギのドアを開け、乗り換えを勧める。乗り換えると 2/3 の確率で勝つ。",
     "Conditional probability depends on the data-generating process; the host's door is a collider.", "条件付き確率はデータ生成過程に依存する。司会者のドアは合流点である。",
     c("t13")),
  gl("Socioeconomic status (SES)", "社会経済的地位（SES）", "meth",
     "Usually education, income and occupation, alone or combined into an index (e.g., the OECD's ESCS in PISA). In Japan, the SSM survey has tracked stratification and mobility every ten years since 1955.",
     "通常は学歴・収入・職業で、単独で、または指標に合成して用いる（例：PISA で使われる OECD の ESCS）。日本では SSM 調査が1955年から10年ごとに階層と移動を追っている。",
     "SES is a composite construct with its own validity questions, and a classic confounder of educational effects (see the juku DAG). Measuring it in schools raises ethical and response-rate issues.",
     "SES は独自の妥当性の問題をもつ合成的な構成概念であり、教育効果の典型的な交絡変数である（塾の DAG を参照）。学校で測定する場合は、倫理や回収率の問題も生じる。",
     c("t1", "t13")),
  gl("Phenomena vs data", "現象とデータ", "theory",
     "Data are particular observations; phenomena are the stable, replicable patterns behind them (Bogen & Woodward, 1988; Haig, 2005). Theories explain phenomena, not datasets.",
     "データは個々の観察であり、現象はその背後にある安定した再現可能なパターンである（Bogen & Woodward, 1988；Haig, 2005）。理論が説明するのは現象であり、データセットではない。",
     "Step 1 of theory construction methodology: a robust phenomenon (e.g., speaking anxiety falls over an 8-week course in many cohorts) must be established before anyone theorizes about it.",
     "理論構築方法論のステップ 1：頑健な現象（例：多くのコホートで 8 週間の授業を通じてスピーキング不安が下がる）を確立してから理論化する。",
     c("t13"), list(DOI("10.1177/1745691620969647", "Borsboom et al. (2021), Theory construction methodology"))),
  gl("Statistical model vs theoretical model", "統計モデルと理論モデル", "theory",
     "A statistical (data) model summarizes data; a theoretical model says what produces them. Many different theories imply the same statistical model, so a well-fitting factor or network model does not show that a construct exists or how it works (Fried, 2020).",
     "統計（データ）モデルはデータを要約し、理論モデルはデータを生み出すものを述べる。多くの異なる理論が同じ統計モデルを含意するため、よく適合する因子モデルやネットワークモデルは、構成概念の存在やその働きを示さない（Fried, 2020）。",
     "The common factor model in tabs 3 and 4 is a data model. Ask what theory of the construct would make it hold, and which rival theory would make the same prediction.",
     "タブ 3 と 4 の共通因子モデルはデータモデルである。どんな構成概念の理論ならそれが成り立つか、どんな対立理論が同じ予測をするかを問おう。",
     c("t4", "t3", "t13"), list(DOI("10.1080/1047840X.2020.1853461", "Fried (2020), Lack of theory building and testing"))),
  gl("Absent, latent and weak theories", "不在の理論・潜在的な理論・弱い理論", "theory",
     "Fried's (2020) three failures: theories are absent (statistical models stand in for them), latent (implied but never written down), or weak (so vague that they fit any data).",
     "Fried（2020）の三つの失敗：理論が不在（統計モデルが代わりを務める）、潜在的（暗に含意されるが書き下されない）、弱い（あいまいすぎてどんなデータにも合う）。",
     "A useful checklist for a thesis introduction: is my theory written down, and could any result contradict it?",
     "卒業論文の序論に役立つチェックリスト：自分の理論は書き下されているか。それに反する結果はありうるか。",
     c("t13", "t11"), list(DOI("10.1080/1047840X.2020.1854011", "Fried (2020), Theories and models"))),
  gl("Generalizability crisis (verbal–statistical mismatch)", "一般化可能性の危機（言語的仮説と統計的仮説のずれ）", "theory",
     "Yarkoni (2022): verbal hypotheses claim far more than the statistical models used to test them. A claim about 'feedback' tested with one set of sentences, one teacher and one task generalizes only if those are modelled as random samples (Clark's 1973 language-as-fixed-effect fallacy).",
     "Yarkoni（2022）：言語的な仮説は、それを検定する統計モデルよりはるかに多くを主張している。「フィードバック」についての主張が一組の文、一人の教員、一つの課題で検定された場合、それらを無作為標本としてモデル化しなければ一般化できない（Clark, 1973 の「言語を固定効果とみなす誤謬」）。",
     "Language studies are especially exposed: items, texts and raters are samples too. Crossed random effects (tab 12) are the statistical fix; humbler conclusions are the verbal fix.",
     "言語研究は特にこの影響を受けやすい：項目、テキスト、評定者も標本である。交差ランダム効果（タブ 12）が統計的な対策であり、控えめな結論が言語的な対策である。",
     c("t12", "t9"), list(DOI("10.1017/S0140525X20001685", "Yarkoni (2022), The generalizability crisis"))),
  gl("Theory construction methodology (TCM)", "理論構築方法論（TCM）", "theory",
     "Borsboom et al. (2021): (1) identify phenomena, (2) build a prototheory, (3) formalize it as equations, a causal graph or a simulation, (4) check whether it reproduces the phenomena, (5) evaluate its adequacy, parsimony and plausibility.",
     "Borsboom ら（2021）：(1) 現象を特定する、(2) 原理論を作る、(3) 方程式・因果グラフ・シミュレーションとして形式化する、(4) 現象を再現するか確かめる、(5) 妥当性・簡潔さ・もっともらしさを評価する。",
     "The theory-construction sub-tab (tab 13) runs steps 2–5 on a cross-cultural life-satisfaction difference.",
     "理論構築のサブタブ（タブ 13）では、文化間の生活満足度の差についてステップ 2〜5 を実行する。",
     c("t13"), list(DOI("10.1177/1745691620969647", "Borsboom et al. (2021)"), DOI("10.1177/1745691620974697", "Robinaugh et al. (2021), Invisible hands and fine calipers"))),
  gl("Formal theory and theory-implied data", "形式理論と理論が含意するデータ", "theory",
     "A theory written as mathematics or code can be run to produce the data it implies, which are then compared with real data (Robinaugh et al., 2021; Haslbeck et al., 2022). Wang and colleagues formalized a theory of suicide as a dynamical system of differential equations in this way.",
     "数学やコードとして書かれた理論は、実行して含意するデータを生み出し、実際のデータと比べることができる（Robinaugh et al., 2021；Haslbeck et al., 2022）。Wang らはこの方法で、自殺の理論を微分方程式の力学系として形式化した。",
     "Every simulation in this app is a tiny formal theory: the Data Box, regression to the mean, the carnival bell.",
     "このアプリのシミュレーションはどれも小さな形式理論である：データボックス、平均への回帰、縁日の鐘。",
     c("t13", "t3"), list(DOI("10.1037/met0000303", "Haslbeck et al. (2022), From data models to formal theories"), DOI("10.31234/osf.io/b29cs", "Wang et al. (preprint), Suicide as a complex dynamical system"))),
  gl("Constructs as mechanisms (mood as momentum)", "メカニズムとしての構成概念（勢いとしての気分）", "theory",
     "Eldar et al. (2016) define mood by its job in a learning system: it tracks whether recent outcomes beat expectations and biases how new outcomes are perceived. VanderWeele (2022) likewise argues that what causes outcomes is usually multidimensional, not a single latent factor.",
     "Eldar ら（2016）は気分を学習システムにおける役割で定義する：最近の結果が期待を上回ったかを追跡し、新しい結果の受け止め方を偏らせる。VanderWeele（2022）も同様に、結果を引き起こすのはふつう単一の潜在因子ではなく多次元的なものだと論じる。",
     "Compare with the reflective common factor: what would a 'momentum' model of speaking self-efficacy across an 8-week course predict that a factor model cannot?",
     "反映的な共通因子と比べよう：8 週間の授業におけるスピーキング自己効力感の「勢い」モデルは、因子モデルにはできないどんな予測をするだろうか。",
     c("t4", "t13"), list(DOI("10.1016/j.tics.2015.07.010", "Eldar et al. (2016), Mood as representation of momentum"), DOI("10.1097/EDE.0000000000001434", "VanderWeele (2022), Constructed measures and causal inference"))),
  gl("Ergodicity", "エルゴード性", "theory",
     "A process is ergodic when between-person statistics (across people at one time) equal within-person statistics (across time in one person). Psychological processes rarely are, so group-level findings need not describe any individual (Molenaar, 2004).",
     "個人間の統計量（ある時点での人々の間）が個人内の統計量（一人の時間を通じた）と等しいとき、過程はエルゴード的である。心理的過程がそうであることはまれなので、集団レベルの知見はどの個人も記述しないことがある（Molenaar, 2004）。",
     "See step 6 of the Data Box step-through: the same items give opposite correlations between and within people.",
     "データボックスのステップ解説のステップ 6 を参照：同じ項目が、個人間と個人内で逆の相関を示す。",
     c("t3", "t12"), list(DOI("10.1207/s15366359mea0204_1", "Molenaar (2004), A manifesto on psychology as idiographic science"))),
  gl("Measurement invariance (configural, metric, scalar, strict)", "測定不変性（配置・計量・スカラー・厳密）", "theory",
     "Nested multi-group CFA models: same structure; equal loadings; equal intercepts or thresholds; equal residuals. Each level licenses a further comparison: relations, latent means, observed scores (Pendergast et al., 2017). Partial, approximate (Bayesian) and alignment methods relax exact equality (Leitgöb et al., 2023).",
     "入れ子になった多母集団 CFA モデル：同じ構造；等しい負荷量；等しい切片または閾値；等しい残差。各水準がさらなる比較を許す：関係、潜在平均、観測得点（Pendergast et al., 2017）。部分不変、近似（ベイズ）不変、アラインメント法は厳密な等値性を緩める（Leitgöb et al., 2023）。",
     "The invariance-steps sub-tab (tab 9) shows each level as item lines becoming parallel, then identical. DIF in tab 5 is the IRT view of the same question.",
     "不変性のステップのサブタブ（タブ 9）では、各水準を項目の直線が平行になり、さらに一致していく様子として示す。タブ 5 の DIF は同じ問いの IRT 版である。",
     c("t9", "t5"), list(c("Pendergast et al. (2017), A non-technical primer (Google Scholar)", "https://scholar.google.com/scholar?q=Measurement+equivalence+non-technical+primer+categorical+multi-group+confirmatory+factor+analysis+school+psychology"), DOI("10.1016/j.ssresearch.2022.102805", "Leitgöb et al. (2023), Measurement invariance in the social sciences"))),
  gl("Construct, method and item bias", "構成概念・方法・項目のバイアス", "theory",
     "The cross-cultural taxonomy of systematic error: construct bias (the construct differs), method bias (samples, administration, response styles), item bias (one item works differently). Invariance tests detect some of these, not all (Fischer & Poortinga, 2018; Boer et al., 2018).",
     "体系的な誤差の文化間分類：構成概念バイアス（構成概念が異なる）、方法バイアス（標本、実施方法、回答スタイル）、項目バイアス（ある項目が異なって働く）。不変性の検定はこれらの一部を検出するが、すべてではない（Fischer & Poortinga, 2018；Boer et al., 2018）。",
     "Translation of a scale into Japanese can introduce all three. Back-translation fixes words, not constructs.",
     "尺度の日本語への翻訳は三つすべてを生みうる。逆翻訳が直すのは言葉であり、構成概念ではない。",
     c("t9", "t6"), list(DOI("10.1177/0022022117738086", "Fischer & Poortinga (2018)"), DOI("10.1177/0022022117749042", "Boer, Hanke & He (2018)"))),
  gl("Invariance vs nomological validity (the debate)", "不変性と法則定立的妥当性（論争）", "theory",
     "Kusano, Napier & Jost argue that invariance came from fairness in individual selection and that a scale's network of external relations can justify group comparisons without it. Fischer et al. (2023) reply that systematic bias can also produce expected nomological relations, so those relations cannot rule it out.",
     "Kusano・Napier・Jost は、不変性は個人選抜の公平性から生まれたものであり、尺度の外的関係のネットワークがあれば不変性なしに集団比較を正当化できると論じる。Fischer ら（2023）は、体系的なバイアスも期待どおりの法則定立的関係を生みうるので、それでバイアスを排除することはできないと反論する。",
     "Read them as a pair. The theory-construction sub-tab shows a case each side would recognise: a reference-group shift passes every invariance test and still gives the wrong mean.",
     "二つを組で読もう。理論構築のサブタブは、双方が認めるであろう事例を示す：参照集団のずれはすべての不変性の検定を通過しながら、誤った平均を与える。",
     c("t9", "t7", "t13"), list(DOI("10.1177/01461672251341402", "Kusano, Napier & Jost, The mismeasure of culture"), DOI("10.1177/00491241221091756", "Fischer et al. (2023), Evidence of validity does not rule out systematic bias"))),
  gl("Reference-group effect", "参照集団効果", "theory",
     "People rate themselves against those around them, so groups with different local standards can give similar Likert scores despite real differences (Heine et al., 2002). Kusano & Jami (2025) tested the premise against an external criterion (subjective SES vs GDP) and found less distortion than assumed.",
     "人は周囲の人々と比べて自分を評価するため、地元の基準が異なる集団は、実際に違いがあっても似たリッカート得点を示しうる（Heine et al., 2002）。Kusano & Jami（2025）は外的基準（主観的 SES と GDP）でこの前提を検証し、想定されたほどの歪みはないことを見出した。",
     "A uniform shift of the response standard is invisible to invariance tests (tab 13, theory construction). Anchoring vignettes or behavioural criteria are the usual remedies.",
     "回答基準の一様なずれは不変性の検定には見えない（タブ 13 の理論構築）。アンカリング・ビネットや行動的基準が通常の対策である。",
     c("t13", "t9"), list(DOI("10.1037/0022-3514.82.6.903", "Heine et al. (2002), The reference-group effect"), DOI("10.1177/10693971251333559", "Kusano & Jami (2025)"))),
  gl("Patchwork concepts", "パッチワーク概念", "theory",
     "Haueis (2024): many scientific concepts are legitimately polysemous, a patchwork of uses tied to particular scales, techniques and domains, held together by relations between the patches rather than one definition.",
     "Haueis（2024）：多くの科学的概念は正当に多義的であり、特定のスケール・技法・領域に結びついた使い方のパッチワークで、一つの定義ではなくパッチ間の関係によってまとまっている。",
     "'Anxiety' as a trait questionnaire score, a physiological response and a classroom behaviour may be patches of one concept. Compare Wittgenstein's family resemblance.",
     "特性質問紙の得点、生理的反応、教室での行動としての「不安」は、一つの概念のパッチかもしれない。ウィトゲンシュタインの家族的類似と比べよう。",
     c("t6", "t14"), list(DOI("10.1086/716179", "Haueis, A generalized patchwork approach"))),
  gl("Decolonizing psychological science", "心理科学の脱植民地化", "theory",
     "Adams et al. (2015): mainstream psychology universalizes patterns from a narrow slice of humanity and exports its categories as neutral. Decolonizing means locating knowledge in its context and taking local perspectives as sources of theory, not just as samples.",
     "Adams ら（2015）：主流の心理学は人類のごく一部のパターンを普遍化し、そのカテゴリーを中立的なものとして輸出している。脱植民地化とは、知識をその文脈に位置づけ、地域の視点を標本としてだけでなく理論の源として扱うことである。",
     "Ask who defined the construct, in which language, and for whom, before asking whether it is invariant.",
     "不変かどうかを問う前に、誰が、どの言語で、誰のためにその構成概念を定義したのかを問おう。",
     c("t6", "t2"), list(DOI("10.5964/jspp.v3i1.564", "Adams et al. (2015)"))),
  gl("Levels of analysis", "分析のレベル", "meth",
     "The unit a claim is about: occasion, person, dyad, class, school, region, nation. Inferring across levels invites the ecological fallacy (group to individual; Robinson, 1950) or the atomistic fallacy (individual to group).",
     "主張が対象とする単位：機会、個人、ダイアド、クラス、学校、地域、国。レベルをまたいだ推論は、生態学的誤謬（集団から個人へ；Robinson, 1950）や原子論的誤謬（個人から集団へ）を招く。",
     "Match the level of the data to the level of the question. Multilevel models (tab 12) separate within- and between-group effects.",
     "データのレベルを問いのレベルに合わせよう。多層モデル（タブ12）は集団内と集団間の効果を分ける。",
     c("t14", "t12", "t3"), list(DOI("10.2307/2087176", "Robinson (1950), Ecological correlations and the behavior of individuals"))),
  gl("MIDUS / MIDJA", "MIDUS／MIDJA", "wb",
     "Midlife in the United States (MIDUS; from 1995) and its Japanese counterpart, Midlife in Japan (MIDJA; Tokyo, 2008, N = 1,027, ages 30–79; follow-up 2012, N = 657), with parallel measures of well-being, health and psychosocial factors.",
     "米国の中年期研究（MIDUS；1995年〜）と日本版の MIDJA（東京、2008年、N = 1,027、30〜79歳；2012年の追跡、N = 657）。ウェルビーイング・健康・心理社会的要因を並行して測定している。",
     "A ready-made test bed for cross-cultural measurement invariance of Ryff's scales and for culture-specific nomological networks (Kitayama et al., 2010).",
     "リフの尺度の文化間の測定不変性や、文化固有の法則定立ネットワークを検討するための既成の実験場（Kitayama et al., 2010）。",
     c("t14", "t7"), list(c("MIDUS (University of Wisconsin–Madison)", "https://midus.wisc.edu/"), c("ICPSR 30822: MIDJA 2008", "https://www.icpsr.umich.edu/web/ICPSR/studies/30822"),
                         DOI("10.3389/fpsyg.2010.00163", "Kitayama et al. (2010), Independence and interdependence predict health and wellbeing"))))
gl_dom <- list(phil = c("Philosophy of science & mind", "科学哲学・心の哲学"), meth = c("Methods & measurement", "方法と測定"), theory = c("Theory & cross-group measurement", "理論と集団間の測定"), wb = c("Well-being", "ウェルビーイング"))
tab_name <- c(t1 = "1 Japan indicators", t2 = "2 Edu vs Psych", t3 = "3 Data Box", t3b = "3b Matrix lab", t4 = "4 Factor space", t5 = "5 IRT", t6 = "6 Construct span", t7 = "7 Nomological net",
              t8 = "8 Seaworthy?", t9 = "9 Validation (incl. Youden's J)", t10 = "10 Psycholinguistics", t11 = "11 Desiderata", t12 = "12 Multilevel", t13 = "13 Causal", t14 = "14 Concepts")

# ---- UI -------------------------------------------------------------------------------
concepts_ui <- function() {
  nav_panel(L("14 Concepts", "14 概念"), value = "t14",
    navset_card_tab(id = "concepts_sub",
      nav_panel(L("Glossary", "用語集"), value = "gloss",
        layout_columns(col_widths = c(4, 4, 4),
          textInput("gl_q", NULL, placeholder = Lc("Search terms…", "用語を検索…")),
          cb("gl_dom", NULL, names(gl_dom), vapply(gl_dom, `[`, "", 1), vapply(gl_dom, `[`, "", 2), selected = names(gl_dom), inline = TRUE),
          uiOutput("gl_count")),
        uiOutput("gl_cards")),
      nav_panel(L("Variable types", "変数の種類"), value = "vtypes",
        layout_columns(col_widths = c(5, 7),
          card(card_header(L("Which scale is it?", "どの尺度か")),
            sel("vt_ex", L("Variable", "変数"), setNames(seq_len(nrow(vt_ex)), Lc(vt_ex$en, vt_ex$ja))),
            rb("vt_guess", L("Your answer", "あなたの答え"), vt_levels$key, vt_levels$en, vt_levels$ja, selected = character(0), inline = TRUE),
            actionButton("vt_check", L("Check", "確かめる"), class = "btn-sm btn-primary"),
            uiOutput("vt_feedback"), uiOutput("vt_score")),
          card(card_header(L("Stevens' four levels", "スティーヴンスの4つの水準")), uiOutput("vt_table"))),
        layout_columns(col_widths = c(7, 5),
          card(card_header(L("Why the mean of an ordinal item is fragile", "順序尺度の項目の平均はなぜ脆いのか")), plotlyOutput("vt_plot", height = "320px")),
          card(sliderInput("vt_k", L("Spacing of the 5 response categories (1 = equal)", "5つの回答カテゴリーの間隔（1 = 等間隔）"), .3, 3, 1, step = .05),
            uiOutput("vt_ord_text"),
            P("Any increasing recoding respects the order of an ordinal scale, but it can reverse which class has the higher mean. Medians and ordinal models do not have this problem (Liddell & Kruschke, 2018).",
              "単調増加する再コーディングはどれも順序尺度の順序を保つが、どちらのクラスの平均が高いかを逆転させうる。中央値や順序モデルにはこの問題はない（Liddell & Kruschke, 2018）。", cls = "small-note")))),
      nav_panel(L("Levels of analysis", "分析のレベル"), value = "levels",
        layout_columns(col_widths = c(6, 6),
          card(card_header(L("Bronfenbrenner's ecological systems (click a ring)", "ブロンフェンブレンナーの生態学的システム（輪をクリック）")), plotlyOutput("bf_plot", height = "440px")),
          card(uiOutput("bf_info"))),
        card(card_header(L("Levels of analysis in Japanese EFL research", "日本の EFL 研究における分析のレベル")), uiOutput("lv_table")),
        PB("A prefecture with more ALTs has higher average speaking scores. Does that tell you that a student taught by an ALT speaks better? Name the fallacy, then name the design that could answer the student-level question.",
           "ALT の多い都道府県ほど、スピーキングの平均点が高い。これは、ALT に教わった生徒のほうが話すのが上手だということを意味するだろうか。誤謬の名前を挙げ、生徒レベルの問いに答えられるデザインを挙げよう。")),
      nav_panel(L("Well-being & flourishing", "ウェルビーイングとフラーリッシング"), value = "wb",
        layout_columns(col_widths = c(4, 8),
          card(card_header(L("In the past month, how often did you feel…", "この1か月、どれくらいの頻度で…")),
            P("Fourteen facets of well-being from Keyes' model (named here, not the questionnaire wording). 0 = never … 5 = every day.",
              "キーズのモデルにおけるウェルビーイングの14の側面（質問紙の文言ではなく名称）。0 = まったくない … 5 = 毎日。", cls = "small-note"),
            uiOutput("wb_sliders"),
            sliderInput("wb_ill", L("Symptoms of mental illness (0–10)", "精神疾患の症状（0〜10）"), 0, 10, 2, step = 1)),
          card(layout_columns(col_widths = c(6, 6), uiOutput("wb_diag"), plotlyOutput("wb_dual", height = "300px")),
            plotlyOutput("wb_bars", height = "300px"),
            uiOutput("wb_text"))),
        card(card_header("MIDUS × MIDJA"), uiOutput("wb_midja")))
    ))
}

# ---- Server ---------------------------------------------------------------------------
concepts_server <- function(input, output, session, tt, lg) {
  # ======================= Glossary =======================
  gl_hits <- reactive({
    q <- tolower(trimws(input$gl_q %||% "")); doms <- input$gl_dom %||% names(gl_dom)
    Filter(function(g) g$dom %in% doms && (!nzchar(q) || grepl(q, tolower(paste(g$term, g$term_ja, g$def_en, g$def_ja, g$why_en, g$why_ja)), fixed = TRUE)), gloss)
  })
  output$gl_count <- renderUI(p(class = "small-note", L(sprintf("%d of %d terms", length(gl_hits()), length(gloss)), sprintf("%d / %d 語", length(gl_hits()), length(gloss)))))
  output$gl_cards <- renderUI({
    h <- gl_hits(); if (!length(h)) return(P("No terms match.", "該当する用語はありません。", cls = "small-note"))
    div(class = "gl-grid", lapply(h, function(g) div(class = paste("gl-card", paste0("gl-", g$dom)),
      div(class = "gl-dom", L(gl_dom[[g$dom]][1], gl_dom[[g$dom]][2])),
      h5(L(g$term, g$term_ja)),
      P(g$def_en, g$def_ja),
      div(class = "gl-why", div(class = "mini-label", L("Why it matters for measurement", "測定にとってなぜ重要か")), P(g$why_en, g$why_ja)),
      if (length(g$tabs)) div(class = "gl-tabs", lapply(g$tabs, function(t) tags$a(class = "gl-tab", href = "#", onclick = sprintf("PP.go('%s'); return false;", t), tab_name[[t]]))),
      if (length(g$links)) div(class = "gl-links", lapply(g$links, function(l) tags$a(href = l[2], target = "_blank", rel = "noopener", l[1])))
    )))
  })

  # ======================= Variable types =======================
  vt_score <- reactiveVal(c(0, 0))
  vt_res <- eventReactive(input$vt_check, { i <- as.integer(input$vt_ex); g <- input$vt_guess; req(g)
    ok <- g == vt_ex$level[i]; vt_score(vt_score() + c(ok, 1)); list(i = i, ok = ok, g = g) })
  observeEvent(input$vt_ex, updateRadioButtons(session, "vt_guess", selected = character(0)), ignoreInit = TRUE)
  output$vt_feedback <- renderUI({
    r <- vt_res(); i <- r$i; lv <- vt_levels[vt_levels$key == vt_ex$level[i], ]
    if (!identical(as.integer(input$vt_ex), i)) return(NULL)
    div(class = paste("verdict", if (r$ok) "good" else "bad"),
      if (r$ok) L("Right: ", "正解：") else L(sprintf("Not quite: it is usually treated as %s. ", tolower(lv$en)), sprintf("惜しい：ふつうは%sとして扱われる。", lv$ja)),
      L(vt_ex$why_en[i], vt_ex$why_ja[i]))
  })
  output$vt_score <- renderUI({ s <- vt_score(); if (s[2] == 0) return(NULL); p(class = "small-note", L(sprintf("Score: %d / %d", s[1], s[2]), sprintf("得点：%d / %d", s[1], s[2]))) })
  output$vt_table <- renderUI(tags$table(class = "table table-sm",
    tags$tbody(lapply(seq_len(nrow(vt_levels)), function(i) tags$tr(tags$td(tags$b(L(vt_levels$en[i], vt_levels$ja[i]))), tags$td(L(vt_levels$info_en[i], vt_levels$info_ja[i])))))))
  ord <- reactive({
    k <- input$vt_k %||% 1; sc <- 1 + 4 * ((0:4) / 4)^k
    A <- c(0, .05, .30, .60, .05); B <- c(.22, .10, .08, .20, .40)
    list(sc = sc, A = A, B = B, mA = sum(A * sc), mB = sum(B * sc))
  })
  output$vt_plot <- renderPlotly({
    o <- ord(); ks <- seq(.3, 3, .05)
    mm <- t(vapply(ks, function(k) { s <- 1 + 4 * ((0:4) / 4)^k; c(sum(o$A * s), sum(o$B * s)) }, numeric(2)))
    plot_ly() |> add_lines(x = ks, y = mm[, 1], name = tt("Class A: mostly 'agree'", "クラス A：主に「そう思う」"), line = list(color = pal$blue, width = 3)) |>
      add_lines(x = ks, y = mm[, 2], name = tt("Class B: polarized", "クラス B：二極化"), line = list(color = pal$red, width = 3)) |>
      add_markers(x = rep(input$vt_k %||% 1, 2), y = c(o$mA, o$mB), marker = list(size = 11, color = c(pal$blue, pal$red)), showlegend = FALSE) |>
      layout(xaxis = list(title = tt("spacing exponent (1 = scores 1,2,3,4,5)", "間隔の指数（1 = 得点 1,2,3,4,5）")), yaxis = list(title = tt("class mean", "クラス平均")),
             legend = list(orientation = "h", y = -.2)) |> pl_clean()
  })
  output$vt_ord_text <- renderUI({
    o <- ord(); win <- if (o$mA > o$mB) tt("Class A", "クラス A") else tt("Class B", "クラス B")
    tagList(div(class = "eq", HTML(sprintf("scores: %s<br>mean A = %.2f · mean B = %.2f", paste(sprintf("%.2f", o$sc), collapse = ", "), o$mA, o$mB))),
      P(sprintf("%s has the higher mean at this spacing. Both classes have median 4.", win), sprintf("この間隔では%sの平均のほうが高い。どちらのクラスも中央値は4である。", win), cls = "small-note"))
  })

  # ======================= Levels / Bronfenbrenner =======================
  bf_sel <- reactiveVal("micro")
  observeEvent(event_data("plotly_click", source = "bf"), { e <- event_data("plotly_click", source = "bf"); if (!is.null(e$customdata)) bf_sel(e$customdata) })
  output$bf_plot <- renderPlotly({
    th <- seq(0, 2 * pi, length.out = 200); s <- bf_sel()
    fills <- c(micro = "#12877a", meso = "#4fa79b", exo = "#9fcfc6", macro = "#e6f2ef")
    p <- plot_ly(source = "bf")
    for (k in c("macro", "exo", "meso", "micro")) { r <- bf_sys$r[bf_sys$key == k]
      p <- add_polygons(p, x = r * cos(th), y = r * sin(th), fillcolor = fills[[k]], line = list(color = if (k == s) "#1d2230" else "#ffffff", width = if (k == s) 3 else 1.5),
                        hoverinfo = "none", showlegend = FALSE, opacity = 1) }
    ang <- seq(-.35, 2 * pi - .35, length.out = 60)
    arc <- ang[1:48]
    p <- add_paths(p, x = 4.6 * cos(arc), y = 4.6 * sin(arc), line = list(color = if (s == "chrono") "#1d2230" else pal$red, width = if (s == "chrono") 5 else 3, dash = "dot"), hoverinfo = "none", showlegend = FALSE)
    pos <- data.frame(key = bf_sys$key, x = c(0, 0, 0, 0, 3.9), y = c(.25, 1.5, 2.5, 3.5, -3.9))
    lab <- vapply(seq_len(nrow(bf_sys)), function(i) tt(bf_sys$en[i], bf_sys$ja[i], "<br>"), "")
    p |> add_markers(x = pos$x, y = pos$y, customdata = pos$key, marker = list(size = 34, color = "rgba(255,255,255,0.01)"), hoverinfo = "text", text = lab, showlegend = FALSE) |>
      add_text(x = pos$x, y = pos$y, text = lab, textfont = list(size = 11, color = ifelse(pos$key %in% c("micro", "meso"), "#ffffff", "#1d2230")), hoverinfo = "none", showlegend = FALSE) |>
      add_text(x = 0, y = -.55, text = tt("learner", "学習者"), textfont = list(size = 10, color = "#ffffff"), hoverinfo = "none", showlegend = FALSE) |>
      layout(annotations = list(list(x = 4.6 * cos(arc[48]), y = 4.6 * sin(arc[48]), ax = 4.6 * cos(arc[45]), ay = 4.6 * sin(arc[45]), xref = "x", yref = "y", axref = "x", ayref = "y",
                                     showarrow = TRUE, arrowhead = 3, arrowsize = 1.4, arrowcolor = if (s == "chrono") "#1d2230" else pal$red, text = "")),
             xaxis = list(visible = FALSE, range = c(-5.3, 5.3), scaleanchor = "y"), yaxis = list(visible = FALSE, range = c(-5.3, 5.3)), margin = list(l = 0, r = 0, t = 0, b = 0)) |>
      pl_clean() |> event_register("plotly_click")
  })
  output$bf_info <- renderUI({
    b <- bf_sys[bf_sys$key == bf_sel(), ]
    tagList(div(class = "kicker", L("Bronfenbrenner (1977, 1979)", "ブロンフェンブレンナー（1977, 1979）")), h3(L(b$en, b$ja)),
      P(b$def_en, b$def_ja),
      div(class = "cos-meas", div(class = "mini-label", L("How to measure it", "どう測るか")), P(b$meas_en, b$meas_ja)),
      tags$a(class = "gl-tab", href = "#", onclick = sprintf("PP.go('%s'); return false;", b$tab), paste("→", tab_name[[b$tab]])))
  })
  output$lv_table <- renderUI(div(class = "table-scroll", tags$table(class = "table table-sm",
    tags$thead(tags$tr(tags$th(L("Level", "レベル")), tags$th(L("Example variables", "変数の例")), tags$th(L("Tools in this app", "このアプリの道具")))),
    tags$tbody(lapply(seq_len(nrow(lv_rows)), function(i) tags$tr(tags$td(tags$b(L(lv_rows$en[i], lv_rows$ja[i]))), tags$td(L(lv_rows$ex_en[i], lv_rows$ex_ja[i])), tags$td(lv_rows$tool[i])))))))

  # ======================= Well-being =======================
  wb_init <- c(4, 4, 3, 3, 2, 3, 2, 3, 3, 4, 4, 4, 3, 4)
  output$wb_sliders <- renderUI(tagList(lapply(names(wb_grp), function(g) { d <- wb_dims[wb_dims$grp == g, ]
    div(class = "dz-sec", h6(L(wb_grp[[g]][1], wb_grp[[g]][2])),
      lapply(seq_len(nrow(d)), function(i) sliderInput(paste0("wb_", d$key[i]), L(d$en[i], d$ja[i]), 0, 5, wb_init[match(d$key[i], wb_dims$key)], step = 1, ticks = FALSE))) })))
  wb_v <- reactive(setNames(vapply(wb_dims$key, function(k) as.numeric(input[[paste0("wb_", k)]] %||% NA), 0), wb_dims$key))
  wb_class <- reactive({
    v <- wb_v(); req(all(is.finite(v)))
    hed <- v[wb_dims$grp == "emo"]; pos <- v[wb_dims$grp != "emo"]
    flour <- sum(hed >= 4) >= 1 && sum(pos >= 4) >= 6; lang <- sum(hed <= 1) >= 1 && sum(pos <= 1) >= 6
    list(cls = if (flour) "flourishing" else if (lang) "languishing" else "moderate", hed_hi = sum(hed >= 4), pos_hi = sum(pos >= 4), hed_lo = sum(hed <= 1), pos_lo = sum(pos <= 1), mean = mean(v))
  })
  output$wb_diag <- renderUI({
    w <- wb_class()
    lab <- switch(w$cls, flourishing = c("Flourishing", "フラーリッシング"), languishing = c("Languishing", "ラングィッシング"), moderate = c("Moderately mentally healthy", "中程度のメンタルヘルス"))
    tagList(div(class = paste("wb-badge", paste0("wb-", w$cls)), L(lab[1], lab[2])),
      P(sprintf("High (almost every day or every day) on %d of 3 hedonic signs and %d of 11 positive-functioning signs; low (never or once or twice) on %d and %d.", w$hed_hi, w$pos_hi, w$hed_lo, w$pos_lo),
        sprintf("ヘドニックな3つのサインのうち %d、ポジティブな機能の11のサインのうち %d が高い（ほぼ毎日・毎日）。低い（まったくない・1〜2回）のはそれぞれ %d と %d。", w$hed_hi, w$pos_hi, w$hed_lo, w$pos_lo), cls = "small-note"),
      P("Rule: flourishing = at least 1 of 3 hedonic and at least 6 of 11 positive-functioning signs 'every day' or 'almost every day'; languishing is the mirror image at the low end (Keyes, 2002).",
        "規則：フラーリッシング = ヘドニックな3つのうち1つ以上、ポジティブな機能の11のうち6つ以上が「毎日」または「ほぼ毎日」。ラングィッシングはその逆で、低い側（Keyes, 2002）。", cls = "small-note"))
  })
  output$wb_dual <- renderPlotly({
    w <- wb_class(); ill <- input$wb_ill %||% 2
    q <- list(list(x = 3.75, y = 1.2, t = tt("complete<br>mental health", "完全な<br>メンタルヘルス", "<br>")), list(x = 3.75, y = 9, t = tt("struggling<br>but flourishing", "苦しみながらも<br>フラーリッシング", "<br>")),
              list(x = 1.25, y = 1.2, t = tt("languishing,<br>no illness", "ラングィッシング<br>（病気なし）", "<br>")), list(x = 1.25, y = 9, t = tt("floundering", "もがいている", "<br>")))
    plot_ly() |> add_markers(x = w$mean, y = ill, marker = list(size = 18, color = pal$red, line = list(color = "#fff", width = 2)), hoverinfo = "none", showlegend = FALSE) |>
      layout(xaxis = list(range = c(0, 5), title = list(text = tt("positive mental health (0–5)", "ポジティブなメンタルヘルス"), font = list(size = 11)), zeroline = FALSE),
             yaxis = list(range = c(0, 10), title = list(text = tt("illness symptoms", "精神疾患の症状"), font = list(size = 11)), zeroline = FALSE),
             shapes = list(list(type = "line", x0 = 2.5, x1 = 2.5, y0 = 0, y1 = 10, line = list(color = "#e6dfd3")), list(type = "line", x0 = 0, x1 = 5, y0 = 5, y1 = 5, line = list(color = "#e6dfd3"))),
             annotations = lapply(q, function(a) list(x = a$x, y = a$y, text = a$t, showarrow = FALSE, font = list(size = 10, color = "#7b7f8a"))),
             margin = list(l = 45, r = 10, t = 10, b = 45)) |> pl_clean()
  })
  output$wb_bars <- renderPlotly({
    v <- wb_v(); req(all(is.finite(v)))
    lab <- vapply(seq_len(nrow(wb_dims)), function(i) tt(wb_dims$en[i], wb_dims$ja[i]), "")
    col <- ifelse(v >= 4, pal$blue, ifelse(v <= 1, pal$red, "#c9c3b6"))
    plot_ly(x = v, y = factor(lab, levels = rev(lab)), type = "bar", orientation = "h", marker = list(color = col), hoverinfo = "x+y") |>
      layout(xaxis = list(range = c(0, 5), dtick = 1, title = ""), yaxis = list(title = ""), margin = list(l = 10, r = 10, t = 10)) |> pl_clean()
  })
  output$wb_text <- renderUI(P("The dual-continua model (Keyes, 2005): the absence of illness is not the presence of health. Ryff's six dimensions (bottom six bars) are the psychological well-being facet; Keyes added social well-being.",
    "二重連続体モデル（Keyes, 2005）：病気がないことは健康があることではない。リフの6次元（下の6本）は心理的ウェルビーイングの側面で、キーズはそこに社会的ウェルビーイングを加えた。", cls = "small-note"))
  output$wb_midja <- renderUI(layout_columns(col_widths = c(6, 6),
    tagList(P("MIDUS (Midlife in the United States) began in 1995. Its Japanese counterpart MIDJA surveyed a probability sample of 1,027 adults aged 30–79 in the Tokyo area in 2008, with a 2012 follow-up of 657, using parallel measures of well-being, health and psychosocial factors.",
              "MIDUS（米国の中年期研究）は1995年に始まった。日本版の MIDJA は2008年に東京都市圏の30〜79歳の成人1,027人の確率標本を調査し、2012年には657人を追跡した。ウェルビーイング、健康、心理社会的要因を並行して測定している。"),
            P("Kitayama et al. (2010) found that personal control was the strongest predictor of well-being and health in the U.S., whereas the absence of relational strain was in Japan: the same outcome, different nomological networks. Karasawa et al. (2011) compared age profiles of Ryff's dimensions across the two countries.",
              "Kitayama et al. (2010) は、米国では個人的コントロールが、日本では対人関係の緊張がないことが、ウェルビーイングと健康の最も強い予測因子であることを見出した。同じ結果変数でも、法則定立ネットワークが異なる。Karasawa et al. (2011) は、リフの次元の年齢による違いを両国で比較した。")),
    tagList(PB("Before comparing American and Japanese means on Ryff's scales, what must you show? (Hint: configural, metric, scalar invariance.) Which of the six dimensions would you expect to behave differently in an interdependent culture, and why?",
               "リフの尺度で米国と日本の平均を比べる前に、何を示さなければならないか（ヒント：配置・測定単位・スカラー不変性）。相互協調的な文化で異なるふるまいをすると予想される次元はどれか、それはなぜか。"),
            tags$ul(class = "xref-list",
              tags$li(tags$a(href = "https://midus.wisc.edu/", target = "_blank", "MIDUS (University of Wisconsin–Madison)")),
              tags$li(tags$a(href = "https://www.icpsr.umich.edu/web/ICPSR/studies/30822", target = "_blank", "ICPSR 30822: MIDJA, 2008")),
              tags$li(tags$a(href = "https://www.icpsr.umich.edu/web/ICPSR/studies/36427", target = "_blank", "ICPSR 36427: MIDJA 2, 2012")),
              tags$li(tags$a(href = "https://doi.org/10.3389/fpsyg.2010.00163", target = "_blank", "Kitayama et al. (2010), Frontiers in Psychology")),
              tags$li(tags$a(href = "https://doi.org/10.2190/AG.73.1.d", target = "_blank", "Karasawa et al. (2011), Int. J. Aging & Human Development")),
              tags$li(L("On your reading list: Ryff et al. (2015), Culture, inequality, and health (Readings tab)", "授業の文献：Ryff et al. (2015), Culture, inequality, and health（文献タブ）"))))))
}
