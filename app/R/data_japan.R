# ---------------------------------------------------------------------------
# Japan education indicators, consolidated June 2025
# Values were read from published charts, as shown on the author's slides (OWID, MEXT via nippon.com,
# NWEC "Gender Statistics of Japan at a Glance 2024", Edogawa City survey).
# Where a value was read off a line chart (not printed on it) it is approximate.
# ---------------------------------------------------------------------------

jp_noformal <- data.frame(
  year  = c(1870,1875,1880,1885,1890,1895,1900,1905,1910,1915,1920,1925,1930,
            1935,1940,1945,1950,1955,1960,1965,1970,1980,1990,2000,2010,2020),
  value = c(80,77,73,67,55.5,51.5,43.5,35,29,24,18,15.3,11.5,8.4,5.6,3.4,3.4,
            2,0.9,0.6,0.3,0.2,0.2,0.2,0.2,0.2)
)

jp_postsec <- data.frame(year = c(1970, 1980, 2020), value = c(9.5, 14.3, 41.5))

jp_neet <- data.frame(
  year  = c(2009,2010,2012,2013,2014,2015,2016,2017,2018,2019),
  value = c(4.4,4.3,4.25,3.95,3.7,3.65,3.5,3.3,2.95,3.1)
)

# MEXT School Basic Survey, advancement rate at time of high-school graduation
# (printed values on the NWEC 2024 chart)
jp_adv_years <- c(1990,1995,2000,2005,2010,2015,2020,2023)
jp_advance <- rbind(
  data.frame(year = jp_adv_years, gender = "Men",   pathway = "University",
             value = c(21.7,26.9,39.5,42.4,49.1,51.0,48.9,54.5)),
  data.frame(year = jp_adv_years, gender = "Women", pathway = "University",
             value = c(13.3,19.2,28.6,33.4,42.5,46.6,47.3,51.7)),
  data.frame(year = jp_adv_years, gender = "Men",   pathway = "Junior college",
             value = c(1.4,1.8,1.8,1.6,1.1,1.0,0.8,0.8)),
  data.frame(year = jp_adv_years, gender = "Women", pathway = "Junior college",
             value = c(23.0,25.0,17.6,13.1,10.6,9.5,7.4,5.8)),
  data.frame(year = jp_adv_years, gender = "Men",   pathway = "Specialized training (senmon)",
             value = c(14.8,15.9,15.0,16.0,12.8,13.1,13.5,12.7)),
  data.frame(year = jp_adv_years, gender = "Women", pathway = "Specialized training (senmon)",
             value = c(16.5,17.3,19.2,21.6,19.0,20.1,20.3,20.0)),
  data.frame(year = jp_adv_years, gender = "Men",   pathway = "Graduate school",
             value = c(7.7,11.0,12.8,14.8,17.4,15.0,14.2,15.2)),
  data.frame(year = jp_adv_years, gender = "Women", pathway = "Graduate school",
             value = c(3.1,6.1,6.3,7.2,7.1,6.2,5.6,6.6))
)
jp_pathways <- c("Junior college", "Specialized training (senmon)",
                 "Graduate school", "University")

# nippon.com Fig. 2 (approximate reads except printed labels)
jp_he_enroll <- data.frame(
  year = c(1955,1960,1964,1966,1970,1976,1980,1985,1990,1995,2000,2005,2009,2014),
  univ_jc = c(10.1,10.3,19.9,16.5,23.6,38.6,37.4,35.6,36.3,45.2,49.1,51.5,56.2,56.7),
  all_he  = c(NA,NA,NA,NA,NA,NA,NA,NA,NA,64,70.5,76,79.8,80.0)
)

# nippon.com Fig. 3 (printed values)
jp_univ_count <- data.frame(
  year     = c(1955,1960,1965,1970,1975,1980,1985,1990,1995,2000,2005,2010,2013,2014),
  National = c(72,72,73,75,81,93,95,96,98,99,87,86,86,86),
  Public   = c(34,33,35,33,34,34,34,39,52,72,86,95,90,92),
  Private  = c(122,140,209,274,305,319,331,372,415,478,553,597,606,603)
)

# MEXT recognized bullying cases (認知件数), thousands
jp_bully <- data.frame(year = 2013:2019,
                       value = c(185.8,188.1,225.1,323.1,414.4,543.9,612.5))
jp_bully_grade <- data.frame(
  grade = c("ES1","ES2","ES3","ES4","ES5","ES6","JHS1","JHS2","JHS3","HS1","HS2","HS3"),
  value = c(88,96,92,83,71,55,55,34,17,10,6.5,3.5)
)

# Edogawa City survey (via nippon.com 2022), approximate bar reads
jp_hiki <- data.frame(
  trigger = c("Bullied at school","Failed entrance examination","Did not fit in at school",
              "Unsuccessful job search","Problems with personal relations",
              "Did not fit in at work","Need for nursing care (aging/accident)",
              "Need for long-term medical care"),
  value = c(560,140,750,840,790,1060,400,1540)
)

# Measurement "lens" for each indicator ------------------------------------
indicators <- list(
  noformal = list(
    title = "Share of adults (15–64) with no formal education, 1870–2020",
    source = "Barro & Lee (2015); Lee & Lee (2016), via Our World in Data (slide 3)",
    construct = "Basic educational ACCESS at the population level.",
    unit = "Percentage of adults; pre-2015 values are estimates, later ones projections.",
    frame = "Educational/system indicator (no individual scores, no latent trait).",
    threats = c("Ceiling (floor) effect: at ~0% since about 1970, it no longer separates cohorts, regions or groups, so it has lost its information value for Japan.",
                "Historical values are model-based reconstructions, not direct counts."),
    improve = "Switch to indicators that still vary today: foundational literacy/numeracy (e.g., PIAAC), regional or SES gaps, or attainment conditional on family background."
  ),
  postsec = list(
    title = "Share of adults 25+ with post-secondary or higher education, 1970–2020",
    source = "UNESCO Institute for Statistics (2025), via Our World in Data (slide 5)",
    construct = "Educational ATTAINMENT / PROGRESS of the adult stock.",
    unit = "Percentage of adults 25+ (only three data points in the series).",
    frame = "Educational indicator (stock measure, lags policy by decades).",
    threats = c("Sparse data: three points get drawn as a straight line, hiding the shape of change.",
                "Mixes very different credentials (senmon, junior college, PhD) into one category, which underrepresents the construct of 'progress'."),
    improve = "Break the figure down by credential and cohort, and pair it with flow measures (advancement rates) rather than stock alone."
  ),
  advance = list(
    title = "Advancement rate at high-school graduation by pathway and gender, FY1990–2023",
    source = "MEXT School Basic Survey, in NWEC Gender Statistics of Japan at a Glance 2024 (slide 6)",
    construct = "EQUALITY of access to higher education (gender) and the 'two paths' (Sugimoto).",
    unit = "Enrolments ÷ graduates (different denominators for graduate school).",
    frame = "Educational indicator; the denominators decide what the rate means.",
    threats = c("Definitional: 'at time of graduation' leaves out ronin who enter a year later (~5%, Sugimoto).",
                "The university gap narrows (54.5 vs 51.7) while women's junior-college share collapses (23.0 to 5.8). A single 'gap' number hides that substitution.",
                "Graduate-school rate uses a different denominator (university graduates)."),
    improve = "Report the full pathway distribution (all four lines together) rather than one gap, and add the field-of-study mix (STEM) and later-entry (ronin) rates."
  ),
  he_enroll = list(
    title = "Rate of enrollment in higher education, 1955–2014",
    source = "MEXT via nippon.com, Fig. 2 (slide 8); values partly approximate",
    construct = "Massification of higher education (ACCESS).",
    unit = "Percentage of the age cohort.",
    frame = "Educational indicator.",
    threats = c("Two definitions (with and without senmon) diverge by about 25 points in 2014, and the choice of definition changes the story.",
                "Access is not quality: the expansion was mostly in private institutions (see the university count)."),
    improve = "Always state which institutions count, and pair access rates with completion and outcome indicators."
  ),
  univ_count = list(
    title = "Number of universities by founding body, 1955–2014",
    source = "MEXT via nippon.com, Fig. 3 (slide 9)",
    construct = "Supply-side capacity and COMMERCIALIZATION (Sugimoto: three-quarters private).",
    unit = "Count of institutions.",
    frame = "Educational/system indicator.",
    threats = c("Counts treat a 300-student private college and a 20,000-student national university as equal units.",
                "Mergers of national universities (2000s) look like a 'decline'."),
    improve = "Weight by enrolment, and combine with the tuition burden (JASSO: 62% of costs paid by parents) to index access cost."
  ),
  neet = list(
    title = "Share of young people not in education, employment or training (NEET), 2009–2019",
    source = "ILO via Our World in Data (slide 11)",
    construct = "Youth DISENGAGEMENT / transition failure.",
    unit = "Percentage; 'young people' is defined as 15–24 in some countries and 15–29 in others.",
    frame = "Educational/labour indicator; it carries no psychological construct.",
    threats = c("The age-band definition varies across countries, which is construct-irrelevant variance in international comparison.",
                "Does not capture hikikomori who are formally 'in training' or are older than the age band."),
    improve = "Combine with psychometric measures (e.g., social withdrawal scales) to separate disengagement from labour-market slack."
  ),
  bully = list(
    title = "Recognized bullying cases (認知件数), 2013–2019",
    source = "MEXT via nippon.com (slide 25); 2022: 681,948 cases and 299,048 truant students (Mainichi, slide 24)",
    construct = "Taken to indicate school-climate HARM (a social-emotional outcome).",
    unit = "Count of cases RECOGNIZED by schools, in thousands.",
    frame = "Administrative count; this is NOT a prevalence estimate.",
    threats = c("Construct-irrelevant variance: the count mixes true incidence with each school's detection and reporting effort. The 2013 Act for the Promotion of Measures to Prevent Bullying and MEXT's push to recognize even minor cases make the post-2013 rise partly a measurement effect.",
                "Grade pattern (ES2 highest) may reflect how vigilant teachers are about younger children rather than where harm is greatest.",
                "Rising counts can mean improving schools (better detection), which is a reversed validity inference."),
    improve = "Pair with anonymous self-report victimization scales (psychometric), standardize the definition, and report per 1,000 students."
  ),
  bully_grade = list(
    title = "Recognized bullying cases by grade, 2019",
    source = "MEXT via nippon.com (slide 26)",
    construct = "Developmental distribution of school harm.",
    unit = "Thousands of recognized cases per grade.",
    frame = "Administrative count.",
    threats = c("Not adjusted for cohort size or school type.",
                "Detection is not equal across ages: HS students report less, and staff monitor less."),
    improve = "Use rates and age-appropriate self-report instruments that show measurement invariance across age."
  ),
  hiki = list(
    title = "Triggers for becoming a social recluse (hikikomori), Edogawa City",
    source = "Edogawa municipal survey via nippon.com (2022, slide 30)",
    construct = "Self-attributed causes of social withdrawal.",
    unit = "Number of people endorsing each trigger (multiple responses allowed).",
    frame = "Survey self-report: closer to psychometrics, but single-item.",
    threats = c("Single-item, retrospective self-attribution with memory and attribution biases.",
                "Response sample excludes the most withdrawn, which threatens coverage."),
    improve = "Use multi-item validated scales (e.g., a hikikomori questionnaire) and check convergent validity with behavioural indicators."
  )
)

# Default ratings for the indicator quality cube (1–5): editable by students
ind_quality <- data.frame(
  key = names(indicators),
  label = c("No formal education","Post-secondary 25+","Advancement by gender",
            "HE enrollment","University count","NEET","Bullying (recognized)",
            "Bullying by grade","Hikikomori triggers"),
  clarity       = c(5,3,4,3,2,3,2,2,2),
  comparability = c(2,3,4,2,3,2,1,2,1),
  actionability = c(1,2,3,2,2,3,3,4,3),
  domain = c("Access","Progress","Equality","Access","Access","Wellbeing",
             "Wellbeing","Wellbeing","Wellbeing"),
  stringsAsFactors = FALSE
)

jp_timeline <- data.frame(
  year = c(1947,1949,1984,1992,2002,2007,2008,2013,2013,2017,2020),
  event = c("Fundamental Law of Education; 6-3-3-4 system (postwar)",
            "Employment Stabilization Law → school-based recruitment (Sugimoto)",
            "Ad Hoc Council on Education established (Yamanaka & Suzuki)",
            "Revised standards: 'new perspective on academic ability' (1992–94)",
            "Five-day week; Period of Integrated Study; yutori (~30% content cut)",
            "National Assessment of Academic Ability (全国学力・学習状況調査) begins",
            "Standards revised (implemented 2011–13): review of yutori, +10% class hours",
            "Act for the Promotion of Measures to Prevent Bullying",
            "Council for the Implementation of Education Rebuilding",
            "New standards announced: knowledge/skills, thinking/judgment/expression, attitudes",
            "New standards implemented (2020–22); active, deep learning"),
  lane = c("System","Labour","Reform","Curriculum","Curriculum","Assessment",
           "Curriculum","Wellbeing","Reform","Curriculum","Curriculum"),
  stringsAsFactors = FALSE
)

# ---- Japanese versions of the measurement lens --------------------------------
ja_lens <- list(
  noformal = list(
    title = "正規の教育を受けていない成人（15〜64 歳）の割合、1870〜2020 年",
    construct = "人口レベルでの基礎的な教育への「アクセス」。",
    unit = "成人に占める割合。2015 年以前は推計値、それ以降は予測値。",
    frame = "教育・制度指標（個人得点も潜在特性もない）。",
    threats = c("天井（床）効果：1970 年頃からほぼ 0% のため、コーホート・地域・集団を区別できず、日本については情報価値を失っている。",
                "過去の値は直接の集計ではなく、モデルによる再構成である。"),
    improve = "現在もばらつく指標に切り替える：基礎的な読み書き・計算能力（例：PIAAC）、地域や SES による格差、家庭背景を条件とした到達度など。"),
  postsec = list(
    title = "中等後教育以上を修了した 25 歳以上の成人の割合、1970〜2020 年",
    construct = "成人人口の教育的「到達・進歩」。",
    unit = "25 歳以上の成人に占める割合（データ点は 3 つだけ）。",
    frame = "教育指標（ストック指標で、政策の影響が数十年遅れて現れる）。",
    threats = c("データが少ない：3 点を直線で結ぶと、変化の形が隠れる。",
                "専門学校・短大・博士など性質の大きく異なる学歴を一つにまとめており、「進歩」という構成概念を過少代表している。"),
    improve = "学歴の種類とコーホートごとに分解し、ストックだけでなくフロー指標（進学率）と組み合わせる。"),
  advance = list(
    title = "高校卒業時の進路別・男女別進学率、1990〜2023 年度",
    construct = "高等教育へのアクセスの「平等」（ジェンダー）と「二つの進路」（杉本）。",
    unit = "入学者数 ÷ 卒業者数（大学院は分母が異なる）。",
    frame = "教育指標。分母の取り方が率の意味を決める。",
    threats = c("定義：「卒業時点」の率は、1 年後に入学する浪人（約 5%、杉本）を含まない。",
                "大学の男女差は縮まった（54.5 対 51.7）が、女子の短大進学率は 23.0 から 5.8 に激減した。差を一つの数値で示すと、この置き換わりが見えなくなる。",
                "大学院進学率は分母が異なる（大学卒業者）。"),
    improve = "差を一つの数値で示すのではなく、四つの進路の分布をまとめて報告し、専攻分野の構成（STEM）や後年の入学（浪人）の率も加える。"),
  he_enroll = list(
    title = "高等教育への進学率、1955〜2014 年",
    construct = "高等教育の大衆化（アクセス）。",
    unit = "同年齢人口に占める割合。",
    frame = "教育指標。",
    threats = c("二つの定義（専門学校を含むか否か）で 2014 年には約 25 ポイントの差があり、どちらを選ぶかで解釈が変わる。",
                "アクセスは質ではない：拡大の大部分は私立大学によるものである（大学数を参照）。"),
    improve = "どの機関を含めるのかを常に明記し、アクセスの率を修了率や成果の指標と組み合わせる。"),
  univ_count = list(
    title = "設置者別の大学数、1955〜2014 年",
    construct = "供給側の収容力と「商業化」（杉本：4 分の 3 が私立）。",
    unit = "機関数。",
    frame = "教育・制度指標。",
    threats = c("学生 300 人の私立大学と 2 万人の国立大学を同じ 1 単位として数えている。",
                "国立大学の統合（2000 年代）が「減少」に見える。"),
    improve = "在籍者数で重みづけし、学費負担（JASSO：費用の 62% を保護者が負担）と組み合わせてアクセスのコストを指標化する。"),
  neet = list(
    title = "教育・雇用・職業訓練のいずれにも就いていない若者（NEET）の割合、2009〜2019 年",
    construct = "若者の「離脱」・移行の失敗。",
    unit = "割合。「若者」の定義は国によって 15〜24 歳または 15〜29 歳。",
    frame = "教育・労働指標。心理学的な構成概念は含まない。",
    threats = c("年齢幅の定義が国によって異なり、国際比較において構成概念と無関係な分散となる。",
                "形式上「訓練中」のひきこもりや、年齢幅を超えたひきこもりを捉えられない。"),
    improve = "心理測定的な指標（例：社会的ひきこもり尺度）と組み合わせ、離脱と労働市場の不況とを区別する。"),
  bully = list(
    title = "いじめの認知件数、2013〜2019 年",
    construct = "学校風土における「被害」（社会情動的な成果）を示すものとされている。",
    unit = "学校が「認知」した件数（千件）。",
    frame = "行政上の件数であり、有病率（発生率）の推定値ではない。",
    threats = c("構成概念と無関係な分散：件数には真の発生に加え、各学校の発見・報告の努力が混ざっている。2013 年のいじめ防止対策推進法と、軽微なものも認知するよう求めた文部科学省の方針により、2013 年以降の増加の一部は測定上の効果である。",
                "学年のパターン（小 2 が最多）は、害の大きさよりも、低学年に対する教員の見守りの度合いを反映している可能性がある。",
                "件数の増加は学校の改善（発見力の向上）を意味しうる。妥当性の推論が逆転する例である。"),
    improve = "匿名の自己報告による被害尺度（心理測定的）と組み合わせ、定義を統一し、児童生徒 1,000 人当たりで報告する。"),
  bully_grade = list(
    title = "学年別いじめ認知件数、2019 年",
    construct = "学校での被害の発達的な分布。",
    unit = "学年ごとの認知件数（千件）。",
    frame = "行政上の件数。",
    threats = c("学年の人数や学校種で調整されていない。",
                "発見の度合いが年齢で異なる：高校生は報告が少なく、教職員の見守りも少ない。"),
    improve = "率を用い、年齢間で測定不変性が確認された年齢に合った自己報告尺度を用いる。"),
  hiki = list(
    title = "ひきこもりになったきっかけ（江戸川区調査）",
    construct = "社会的ひきこもりの原因についての自己帰属。",
    unit = "各きっかけを挙げた人数（複数回答）。",
    frame = "自己報告の調査。心理測定に近いが、単一項目である。",
    threats = c("単一項目・回顧的な自己帰属であり、記憶や帰属のバイアスを受ける。",
                "回答者には、最もひきこもりの強い人が含まれにくく、カバレッジが脅かされる。"),
    improve = "多項目の妥当性が確認された尺度（例：ひきこもり質問紙）を用い、行動指標との収束的妥当性を確認する。")
)
for (k in names(indicators)) indicators[[k]]$ja <- ja_lens[[k]]

ind_quality$label_ja <- c("正規の教育なし", "中等後教育（25 歳以上）", "男女別進学率", "高等教育進学率", "大学数",
                          "NEET", "いじめ（認知件数）", "学年別いじめ", "ひきこもりのきっかけ")
dom_ja <- c(Access = "アクセス", Equality = "平等", Progress = "進歩", Wellbeing = "ウェルビーイング")
jp_pathways_ja <- c("短期大学", "専門学校", "大学院", "大学")
jp_hiki$trigger_ja <- c("学校でのいじめ", "入試の失敗", "学校になじめなかった", "就職活動がうまくいかなかった",
                        "人間関係の問題", "職場になじめなかった", "介護が必要（加齢・事故）", "長期療養が必要な病気")
jp_timeline$event_ja <- c("教育基本法・6-3-3-4 制（戦後）", "職業安定法 → 学校を通じた採用（杉本）", "臨時教育審議会の設置（山中・鈴木）",
                          "学習指導要領改訂：「新しい学力観」（1992〜94 年）", "学校週 5 日制・総合的な学習の時間・ゆとり（内容約 3 割削減）",
                          "全国学力・学習状況調査の開始", "学習指導要領改訂（2011〜13 年実施）：ゆとりの見直し・授業時数約 1 割増",
                          "いじめ防止対策推進法", "教育再生実行会議", "新学習指導要領の告示：知識・技能、思考力・判断力・表現力、学びに向かう力",
                          "新学習指導要領の実施（2020〜22 年）：主体的・対話的で深い学び")
jp_timeline$lane_ja <- c(System = "制度", Labour = "労働", Reform = "改革", Curriculum = "教育課程", Assessment = "評価", Wellbeing = "ウェルビーイング")[jp_timeline$lane]
