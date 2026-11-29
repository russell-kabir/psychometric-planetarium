# =============================================================================
#  MEXT Course of Study for Foreign Languages — click-through timeline
#  学習指導要領（外国語）クリック式年表
#  Facts are drawn from MEXT documents and published histories (sources listed per
#  stop). Alignment ratings (0–3) are the instructor's PROVISIONAL judgments,
#  offered as discussion starters, not findings.
# =============================================================================

cos_dims <- data.frame(
  key = c("cefr", "cefrcv", "gc1", "gc2", "gc3", "gc4", "agency", "gced"),
  en = c("CEFR: action-oriented can-do levels", "CEFR Companion Volume: mediation & plurilingualism",
         "OECD GC1: examine local, global & intercultural issues", "OECD GC2: understand & appreciate perspectives",
         "OECD GC3: open, appropriate, effective intercultural interaction", "OECD GC4: take action for collective well-being",
         "OECD Learning Compass 2030: student agency", "UNESCO GCED / SDG 4.7: global citizenship values"),
  ja = c("CEFR：行動志向の Can-Do レベル", "CEFR 補遺版：仲介と複言語主義",
         "OECD GC1：地域・世界・異文化の課題を検討する", "OECD GC2：多様な視点を理解し尊重する",
         "OECD GC3：異文化間で開かれた適切で効果的な交流をする", "OECD GC4：集団のウェルビーイングのために行動する",
         "OECD ラーニング・コンパス 2030：生徒のエージェンシー", "UNESCO 地球市民教育 / SDG 4.7：地球市民の価値観"),
  short_en = c("CEFR", "CEFR-CV", "GC1 Issues", "GC2 Perspectives", "GC3 Interaction", "GC4 Action", "Agency", "GCED"),
  short_ja = c("CEFR", "CEFR補遺", "GC1 課題", "GC2 視点", "GC3 交流", "GC4 行動", "エージェンシー", "地球市民"),
  stringsAsFactors = FALSE)

cs <- function(id, year, x, lane, title_en, title_ja, pts_en, pts_ja, meas_en, meas_ja, q_en, q_ja, rate, why_en, why_ja, src, read = character(0))
  list(id = id, year = year, x = x, lane = lane, title_en = title_en, title_ja = title_ja, pts_en = pts_en, pts_ja = pts_ja,
       meas_en = meas_en, meas_ja = meas_ja, q_en = q_en, q_ja = q_ja, rate = rate, why_en = why_en, why_ja = why_ja, src = src, read = read)

cos_stops <- list(
  cs("1947", "1947 / 1951", 1949, "CoS",
     "Tentative drafts (試案): English enters the new lower secondary school", "試案の時代：新制中学校に英語が入る",
     c("Issued as 'tentative drafts', guidance rather than law, and revised in 1951 under the Occupation.",
       "Foreign language is an elective subject in the new 6-3 lower secondary school.",
       "The 1947 guidance made habit formation the goal, gave listening and speaking priority, and recommended accurate imitation (oral, structural approach)."),
     c("「試案」として出され、法的拘束力のない手引きであった。占領下の 1951 年に改訂。",
       "外国語は新制中学校の選択教科。",
       "1947 年の手引きは習慣形成を目標とし、聞く・話すを優先し、正確な模倣を勧めた（口頭・構造主義的アプローチ）。"),
     "Assessment is left to schools and teachers: no national standard, so scores mean different things in different places.",
     "評価は学校と教員に委ねられる：全国的な基準がなく、得点の意味は地域ごとに異なる。",
     "A 'draft' curriculum gives teachers latitude. What is gained and lost for comparability when standards are not binding?",
     "「試案」のカリキュラムは教員に裁量を与える。基準に拘束力がないとき、比較可能性について何が得られ、何が失われるか。",
     c(1, 0, 0, 1, 1, 0, 1, 0),
     "Listening/speaking and experience-based units point toward use, but there is no proficiency scale and no global dimension.",
     "聞く・話すと経験にもとづく単元は使用に向かっているが、熟達度の尺度も地球的な次元もない。",
     list(c("JALT TLT 36.3 (2012): brief history of the guidelines", "https://jalt-publications.org/sites/default/files/pdf-article/36.3_art1.pdf"),
          c("MEXT: Revisions of the Courses of Study (1947, 1951, 1958)", "https://www.mext.go.jp/b_menu/hakusho/html/others/detail/1317440.htm"))),

  cs("1958", "1958 / 1960", 1959, "CoS",
     "The Course of Study becomes legally binding (告示)", "学習指導要領が告示となり法的拘束力をもつ",
     c("After the Occupation, the 1958 revision (1960 for upper secondary) is published as an official notification with legal force.",
       "Emphasis on basic academic ability and a national standard; it also becomes the standard for textbook screening.",
       "English content is specified as sentence patterns and grammar items to be covered."),
     c("占領終了後、1958 年改訂（高校は 1960 年）が法的拘束力をもつ告示として公示される。",
       "基礎学力と全国的な基準を重視。教科書検定の基準にもなる。",
       "英語の内容は、扱うべき文型・文法事項として規定される。"),
     "A binding list of grammar items makes the curriculum a test blueprint: what is listed gets taught and tested (content validity by enumeration).",
     "拘束力のある文法事項の一覧は、カリキュラムをテストの設計図にする。載っているものが教えられ、試験に出る（列挙による内容的妥当性）。",
     "If the curriculum is a list of grammar items, what construct does an English test built from it measure?",
     "カリキュラムが文法事項の一覧であるなら、それにもとづく英語テストはどんな構成概念を測るのか。",
     c(0, 0, 0, 1, 0, 0, 0, 0),
     "Standardization and structural content; little attention to use, interaction or global issues.",
     "標準化と構造的な内容。使用、交流、地球的課題への注目はほとんどない。",
     list(c("MEXT: Revisions of the Courses of Study", "https://www.mext.go.jp/b_menu/hakusho/html/others/detail/1317440.htm"),
          c("OAPEN chapter: 1958 NCS 'announced' with legally binding power", "https://library.oapen.org/bitstream/20.500.12657/22297/1/9781138892514_OAChapter2.pdf"))),

  cs("1969", "1969 / 1970", 1970, "CoS",
     "From language items to language activities", "言語材料から言語活動へ",
     c("Announced 1969 for lower secondary (implemented 1972).",
       "Places more weight on language-learning activities than on the language items themselves.",
       "Grammar–translation still dominates classrooms and entrance exams."),
     c("中学校は 1969 年告示（1972 年実施）。",
       "言語材料そのものより、言語活動に重きを置く。",
       "教室と入試では依然として文法訳読が主流。"),
     "The curriculum's intended construct (activity, use) and the entrance exam's measured construct (translation, grammar) start to diverge, which is a washback problem.",
     "カリキュラムが意図する構成概念（活動・使用）と、入試が測る構成概念（訳読・文法）がずれ始める。これは波及効果の問題である。",
     "When the national curriculum and the university entrance exam disagree, which one does classroom teaching follow, and why?",
     "国のカリキュラムと大学入試が食い違うとき、教室の指導はどちらに従うのか。それはなぜか。",
     c(1, 0, 0, 1, 0, 0, 0, 0),
     "A small step toward use-based goals.", "使用にもとづく目標へのわずかな一歩。",
     list(c("MEXT: dates of the 1968/1969 revisions", "https://www.mext.go.jp/b_menu/hakusho/html/others/detail/1317440.htm"),
          c("Obirin repository: past versions of the COS", "https://obirin.repo.nii.ac.jp/record/1991/files/AA12471054_9_17-31.pdf"))),

  cs("1977", "1977 / 1978", 1978, "CoS",
     "Yutori begins: content cut, three English periods a week", "ゆとりの始まり：内容削減と週 3 時間の英語",
     c("The 1977/1978 revisions select content carefully and shorten class hours so that children can think, judge and act on their own.",
       "Lower secondary English is taught in three periods a week, which teachers widely debated at the time.",
       "Upper secondary curricula become much more flexible, with fewer compulsory credits."),
     c("1977・78 年改訂は、子どもが自ら考え・判断し・行動できるよう、内容を厳選し授業時数を減らした。",
       "中学校英語は週 3 時間となり、当時教員の間で大きな議論になった。",
       "高校の教育課程は大幅に弾力化され、必修単位が減った。"),
     "Opportunity to learn shrinks. If tests keep the same items, lower scores may reflect fewer hours, not weaker learners (a construct-irrelevant explanation).",
     "学習機会が縮小する。テストが同じ項目のままなら、得点の低下は学習者の力の低下ではなく時間数の減少を反映しているかもしれない（構成概念と無関係な説明）。",
     "Can three periods a week realistically reach a communicative goal? What would you measure to find out?",
     "週 3 時間で現実にコミュニケーションの目標に到達できるか。それを確かめるには何を測るか。",
     c(1, 0, 0, 1, 1, 0, 1, 0),
     "Learner-centred intentions (thinking, judging) but very limited time for use.", "学習者中心の意図（考える・判断する）はあるが、使用の時間はきわめて限られる。",
     list(c("MEXT white paper: the 1977/1978 revisions", "https://www.mext.go.jp/b_menu/hakusho/html/hpac200101/hpac200101_2_010.html"),
          c("Kodani (1981): problems of three-hours-a-week JHS English", "https://www.jstage.jst.go.jp/article/casele/11/0/11_KJ00009205983/_article/-char/en"))),

  cs("1987", "1984–1987", 1986, "Policy",
     "Ad Hoc Council on Education and the JET Programme", "臨時教育審議会と JET プログラム",
     c("The Ad Hoc Council on Education (from 1984) criticizes knowledge-cramming and calls for communication.",
       "1987: the JET Programme brings assistant language teachers (ALTs) into public schools on a large scale.",
       "Internationalization (kokusaika) becomes the policy keyword."),
     c("臨時教育審議会（1984 年〜）は詰め込み教育を批判し、コミュニケーションを求める。",
       "1987 年：JET プログラムにより、外国語指導助手（ALT）が公立学校に大規模に配置される。",
       "「国際化」が政策のキーワードになる。"),
     "A new input (ALTs) without a new outcome measure: how would you know whether team-teaching changed proficiency?",
     "新しい投入（ALT）はあるが、新しい成果の指標はない。ティーム・ティーチングが熟達度を変えたかどうかをどう知るか。",
     "What does an ALT's presence change about the construct a speaking test should cover (e.g., interaction with unfamiliar interlocutors)?",
     "ALT の存在は、スピーキングテストが扱うべき構成概念（例：なじみのない相手との交流）について何を変えるか。",
     c(1, 0, 0, 1, 2, 0, 0, 0),
     "Real intercultural interaction enters the classroom; perspectives and action are still mostly absent.",
     "実際の異文化間の交流が教室に入る。視点や行動はまだほとんど扱われない。",
     list(c("Ritsumeikan slides: 1987 introduction of assistant English teachers", "https://ritsumei.repo.nii.ac.jp/record/2510/files/IILCS_21_2YAMAOKA.pdf"),
          c("core.ac.uk: Ad Hoc Council criticized knowledge-cramming", "https://core.ac.uk/download/291809669.pdf"))),

  cs("1989", "1989", 1989, "CoS",
     "'Communication' enters the Course of Study", "学習指導要領に「コミュニケーション」が登場",
     c("The word 'communication' first appears in the Course of Study; developing communicative competence becomes a basic principle.",
       "Upper secondary adds Oral Communication A, B and C (taught from 1994).",
       "A 'new view of academic ability' (新しい学力観) values interest, motivation and attitude."),
     c("学習指導要領に初めて「コミュニケーション」という語が登場し、コミュニケーション能力の育成が基本方針となる。",
       "高校に「オーラル・コミュニケーション A・B・C」が新設される（1994 年から実施）。",
       "「新しい学力観」が関心・意欲・態度を重視する。"),
     "Criterion-referenced evaluation (観点別評価) becomes required in classrooms. Attitude becomes an assessed viewpoint, which raises validity questions about rating 'interest'.",
     "目標準拠の評価（観点別評価）が教室で求められるようになる。態度が評価の観点となり、「関心」を評定することの妥当性が問われる。",
     "Oral Communication classes were often used to review grammar for exams. What does that say about the gap between intended and enacted curriculum?",
     "オーラル・コミュニケーションの授業はしばしば入試の文法の復習に使われた。これは意図されたカリキュラムと実施されたカリキュラムの差について何を語るか。",
     c(2, 0, 0, 2, 2, 0, 1, 0),
     "CLT-style communicative goals, a step toward CEFR-like use, but no proficiency levels or global issues.",
     "CLT 的なコミュニケーションの目標。CEFR 的な使用への一歩だが、熟達度のレベルや地球的課題はない。",
     list(c("ARELE: communicative competence as basic principle (1989)", "https://www.jstage.jst.go.jp/article/arele/7/0/7_KJ00007108215/_article/-char/en"),
          c("MEXT 1994 white paper: Oral/Aural Communication A, B, C", "https://www.mext.go.jp/b_menu/hakusho/html/hpae199401/hpae199401_2_200.html"),
          c("Language Testing in Asia (2017): criterion-referenced measurement required", "https://link.springer.com/10.1186/s40468-017-0052-1")),
     read = "Savignon (2001), CLT for the 21st century"),

  cs("1998", "1998 / 1999", 1999, "CoS",
     "Practical communication; foreign language becomes compulsory in lower secondary", "実践的コミュニケーション能力；中学校で外国語が必修に",
     c("Foreign language becomes compulsory in lower and upper secondary school, with English as the rule in lower secondary (implemented from 2002).",
       "The goal shifts to 'practical communication abilities', focusing more on actual listening and speaking.",
       "The Period for Integrated Study allows elementary schools to run English activities under 'international understanding'.",
       "The yutori content reduction continues, including a lighter vocabulary load."),
     c("中学校・高校で外国語が必修となり、中学校では原則として英語を扱う（2002 年から実施）。",
       "目標は「実践的コミュニケーション能力」へ移り、実際に聞く・話すことをより重視する。",
       "「総合的な学習の時間」により、小学校で「国際理解」の一環として英語活動が可能になる。",
       "ゆとりによる内容削減が続き、語彙の負担も軽くなる。"),
     "'Practical communication' is the target construct, but entrance exams still mostly test reading and grammar: a construct-alignment gap.",
     "目標とする構成概念は「実践的コミュニケーション」だが、入試は依然として主に読解と文法を測る。構成概念の整合性のずれである。",
     "Elementary English 'activities' without grades: is that edumetric freedom or a measurement blind spot?",
     "成績をつけない小学校の英語「活動」は、教育測定的な自由か、それとも測定上の盲点か。",
     c(2, 0, 1, 2, 2, 1, 2, 1),
     "International understanding and integrated study open space for perspectives and some agency.",
     "国際理解と総合的な学習が、視点とある程度のエージェンシーのための余地を開く。",
     list(c("MEXT 1999 white paper: foreign language compulsory", "https://www.mext.go.jp/b_menu/hakusho/html/hpae199901/hpae199901_2_064.html"),
          c("Japan Times (1999): draft stresses practical language classes", "https://www.japantimes.co.jp/news/1999/03/18/national/draft-stresses-shift-to-practical-language-classes"),
          c("Oita University: 1998 revision allowed foreign language activities", "https://www.ed.oita-u.ac.jp/kykenkyu/bulletin/kiyou/otani45-1.pdf"))),

  cs("2003", "2002–2003", 2003, "Policy",
     "Action Plan to Cultivate 'Japanese with English Abilities'", "「英語が使える日本人」の育成のための行動計画",
     c("A 2002 Strategic Plan is followed by a five-year Action Plan (2003–2008).",
       "It sets proficiency benchmarks for graduates using Eiken grades (about Grade 3 for lower secondary).",
       "Measures include more ALTs, teacher training and a listening section in the National Center Test."),
     c("2002 年の戦略構想に続き、5 年間の行動計画（2003〜2008 年）が策定される。",
       "英検の級を用いて卒業時の熟達度の目標を設定する（中学校卒業段階で英検 3 級程度）。",
       "ALT の増員、教員研修、大学入試センター試験へのリスニングの導入などの施策を含む。"),
     "National targets are expressed in a commercial test's grades: criterion-referenced in intent, but tied to one test's construct and population.",
     "国の目標が民間試験の級で示される。意図は目標準拠だが、一つの試験の構成概念と受験者集団に結びついている。",
     "If the benchmark is 'Eiken Grade 3', is the construct English ability or Eiken-taking ability? What evidence would separate them?",
     "目標が「英検 3 級」なら、構成概念は英語力なのか、英検を受ける力なのか。両者を区別する証拠は何か。",
     c(2, 0, 0, 1, 2, 0, 1, 0),
     "Explicit proficiency targets (CEFR-like in spirit), framed instrumentally around 'English abilities' for the economy.",
     "明示的な熟達度の目標（精神は CEFR 的）だが、経済のための「英語力」として道具的に枠づけられている。",
     list(c("MEXT (2012): review of the 2003 Action Plan and its benchmarks", "https://www.mext.go.jp/component/english/__icsFiles/afieldfile/2012/07/09/1319707_1.pdf"),
          c("JALT: The road to the 2003 Action Plan", "https://jalt-publications.org/node/730")),
     read = "Steele & Zhang (2016), teacher training"),

  cs("2008", "2008 / 2009", 2009, "CoS",
     "Elementary Foreign Language Activities; 'English in English' in high school", "小学校外国語活動；高校の「英語の授業は英語で」",
     c("Foreign Language Activities become compulsory in Grades 5–6 (from 2011), without grades.",
       "Lower secondary English rises to four periods a week (from 2012).",
       "Upper secondary (from 2013): English Communication I–III and English Expression I–II; classes are to be conducted in English in principle."),
     c("小学校 5・6 年で外国語活動が必修となる（2011 年から、評定なし）。",
       "中学校英語は週 4 時間に増える（2012 年から）。",
       "高校（2013 年から）：コミュニケーション英語 I〜III・英語表現 I・II。授業は英語で行うことを基本とする。"),
     "'English in English' is a method mandate, not an outcome measure; Kikuchi & Browne (2009) document the ideals-vs-reality gap in classrooms.",
     "「英語の授業は英語で」は方法の規定であって成果の指標ではない。Kikuchi & Browne (2009) は教室における理想と現実の差を記録している。",
     "How would you evaluate whether 'classes in English' improved learning? Which Data Box technique (P or T) fits?",
     "「英語で行う授業」が学習を改善したかをどう評価するか。データボックスのどの技法（P か T か）が合うか。",
     c(2, 0, 1, 2, 2, 1, 1, 1),
     "More exposure and interaction; global issues and action remain peripheral.", "接触と交流は増えるが、地球的課題と行動は周辺にとどまる。",
     list(c("Obirin repository: 2009 COS mandates English in English at high school", "https://obirin.repo.nii.ac.jp/record/1991/files/AA12471054_9_17-31.pdf"),
          c("O'Regan (UCL): monolingual policy, HS 2013 → JHS 2021", "https://discovery.ucl.ac.uk/10079291/13/O%27Regan_MNJOR%20Manuscript%203.0%20with%20author%20details%20final.pdf")),
     read = "Kikuchi & Browne (2009), ideals vs. reality"),

  cs("2013", "2011–2014", 2013, "Policy",
     "Globalization reform plan, CEFR targets and CAN-DO lists", "グローバル化に対応した英語教育改革、CEFR 目標、CAN-DO リスト",
     c("2013: the English Education Reform Plan Corresponding to Globalization sets a blueprint for 2020.",
       "National targets in CEFR terms: 50% of lower secondary graduates at A1 or above and 50% of upper secondary graduates at A2 or above.",
       "Schools are asked to set learning goals as CAN-DO lists; the annual English Education Implementation Survey begins."),
     c("2013 年：「グローバル化に対応した英語教育改革実施計画」が 2020 年に向けた青写真を示す。",
       "国の目標を CEFR で表す：中学校卒業段階で A1 以上 50%、高校卒業段階で A2 以上 50%。",
       "学校に CAN-DO リスト形式での学習到達目標の設定が求められ、毎年の「英語教育実施状況調査」が始まる。"),
     "The survey counts students who hold a certificate AND students whom teachers judge to have equivalent ability: two different measurement methods merged into one percentage.",
     "調査は、資格を取得した生徒と、教員が相当の力があると判断した生徒の両方を数える。二つの異なる測定方法が一つの割合にまとめられている。",
     "A national indicator mixes test scores with teacher judgments. Map it onto tab 1's measurement lens: what are the CIV and CU threats?",
     "全国的な指標が試験の得点と教員の判断を混ぜている。タブ 1 の測定のレンズに当てはめよう：CIV と CU の脅威は何か。",
     c(3, 0, 1, 2, 2, 1, 1, 1),
     "Explicit CEFR alignment and can-do goal setting; global competence is framed as 'global human resources'.",
     "CEFR との明示的な整合と Can-Do による目標設定。グローバル・コンピテンスは「グローバル人材」として枠づけられる。",
     list(c("nippon.com: Chronic reforms and the crisis in English education", "https://www.nippon.com/en/currents/d00412/chronic-reforms-and-the-crisis-in-english-education.html"),
          c("MEXT English Education Survey (FY2022 results, incl. teacher-judged 'equivalent ability')", "https://www.mext.go.jp/content/20230516-mxt_kyoiku01-00029835_1.pdf")),
     read = "Hofmeyr (2023), global human resources; Morita (2017)"),

  cs("2017", "2017 / 2018", 2018, "CoS",
     "Current Course of Study: five skill areas and English from Grade 3", "現行の学習指導要領：五つの領域と 3 年生からの英語",
     c("Elementary (2020): Foreign Language Activities in Grades 3–4; English becomes a graded subject in Grades 5–6 (about 600–700 words).",
       "Lower secondary (2021): about 1,600–1,800 new words added to elementary vocabulary; classes conducted in English in principle.",
       "Upper secondary (2022): English Communication I–III and Logic and Expression I–III.",
       "Five skill areas: listening, reading, speaking [interaction], speaking [production] and writing, mirroring the CEFR's split of spoken interaction and production.",
       "Goals are framed by the three pillars: knowledge and skills; thinking, judgment and expression; and motivation to learn and humanity."),
     c("小学校（2020 年）：3・4 年で外国語活動、5・6 年で英語が評定のある教科になる（約 600〜700 語）。",
       "中学校（2021 年）：小学校の語彙に約 1,600〜1,800 語の新語を加える。授業は英語で行うことを基本とする。",
       "高校（2022 年）：英語コミュニケーション I〜III・論理・表現 I〜III。",
       "五つの領域：聞くこと、読むこと、話すこと［やり取り］、話すこと［発表］、書くこと。CEFR の話すことの「やり取り」と「発表」の区別に対応している。",
       "目標は三つの柱（知識及び技能、思考力・判断力・表現力等、学びに向かう力・人間性等）で整理される。"),
     "Five areas widen construct span: a reading-and-listening exam now underrepresents the curriculum. Spoken interaction needs performance tests and rater reliability (tabs 6, 9, 11).",
     "五つの領域は構成概念の幅を広げる。読解とリスニングだけの試験は、今やカリキュラムを過少代表する。話すこと［やり取り］にはパフォーマンステストと評定者信頼性が必要である（タブ 6・9・11）。",
     "Which OECD global competence dimension does the 2017 CoS cover best, and which is missing? Use the alignment chart, then argue with it.",
     "2017 年の学習指導要領は、OECD のグローバル・コンピテンスのどの次元を最もよく扱い、どれが欠けているか。整合性の図を使い、それに反論してみよう。",
     c(3, 1, 2, 3, 3, 2, 2, 2),
     "Closest yet to CEFR (five areas, can-do) and to GC2–GC3; mediation and taking action remain underdeveloped.",
     "これまでで最も CEFR（五つの領域、Can-Do）と GC2・GC3 に近い。仲介と行動はまだ十分ではない。",
     list(c("MEXT: Elementary Grades 5–6 Foreign Languages (English translation)", "https://www.mext.go.jp/content/20220405-mxt_kyoiku02-000005241_009.pdf"),
          c("MEXT: Junior High Foreign Languages (English translation)", "https://www.mext.go.jp/content/20220607-mxt_kyoiku01-000011246_1.pdf"),
          c("MEXT: Upper Secondary Foreign Languages (English translation)", "https://www.mext.go.jp/content/20230328-mxt_kyoiku02_100014466_001.pdf"),
          c("MEXT: vocabulary (600–700; 1,600–1,800 new words)", "https://www.mext.go.jp/content/1407196_27_1.pdf")),
     read = "Colvin & Edwards (2018); Moeller & Yu (2015); Yamanaka & Suzuki (2020)"),

  cs("2019", "2019–2023", 2021, "Assessment",
     "Four-skills entrance tests postponed; CEFR targets raised", "4 技能の民間試験導入の見送り；CEFR 目標の引き上げ",
     c("Seven private four-skills tests were to be used in university admissions from April 2020.",
       "1 November 2019: the minister postpones them after a televised remark about students competing 'in keeping with their [economic] status', and concerns about cost and access for rural students.",
       "The common test continues to assess only reading and listening.",
       "2023: the Fourth Basic Plan raises the targets to 60% (A1 by lower secondary, A2 by upper secondary) plus 30% at B1 for high school, by 2027."),
     c("2020 年 4 月から、7 種類の民間の 4 技能試験を大学入試に用いる予定だった。",
       "2019 年 11 月 1 日：「身の丈」発言と、受験料や地方の受験機会への懸念を受けて、文部科学大臣が導入を見送る。",
       "共通テストは引き続き読むこと・聞くことのみを測定する。",
       "2023 年：第 4 期教育振興基本計画が、2027 年までに目標を 60%（中学 A1、高校 A2）に引き上げ、高校 B1 30% を加える。"),
     "A textbook case of consequential validity and fairness (Messick): a better-aligned construct (four skills) was blocked by unequal access to the tests.",
     "結果的妥当性と公平性（Messick）の典型例：よりよく整合した構成概念（4 技能）が、試験へのアクセスの不平等によって阻まれた。",
     "Is a valid but inequitable test better or worse than an equitable but construct-underrepresenting one? Defend your answer with Seaworthy? item A8.",
     "妥当だが不公平な試験と、公平だが構成概念を過少代表する試験では、どちらが良いか。Seaworthy? の項目 A8 を使って答えを擁護しよう。",
     c(2, 0, 0, 1, 1, 0, 0, 1),
     "Rhetorically CEFR-aligned, but the high-stakes measure did not change; equity enters the debate.",
     "表向きは CEFR と整合しているが、重大な測定は変わらなかった。公平性が議論に入る。",
     list(c("Japan Times (1 Nov 2019): private English tests delayed", "https://www.japantimes.co.jp/news/2019/11/01/national/private-english-tests-for-university-exams-delayed-gaffe/"),
          c("MEXT white paper: postponement for equal access regardless of economic situation or region", "https://www.mext.go.jp/b_menu/hakusho/html/hpab201801/detail/1420041_00007.htm"),
          c("British Council: 2023 survey, first time both 50% benchmarks met", "https://opportunities-insight.britishcouncil.org/news/news/solid-improvement-english-proficiency-japan"))),

  cs("2025", "2024–", 2026, "CoS",
     "The next revision (deliberations under way)", "次期改訂（審議中）",
     c("25 December 2024: the Minister consults the Central Council for Education on the next curriculum standards.",
       "The Foreign Language Working Group began meeting in September 2025; agenda items include the essential significance of learning foreign languages, stepwise presentation of content across elementary and lower secondary, the high school subjects, and further structuring of content.",
       "The consultation stresses learners who steer their own lives and help create a sustainable society."),
     c("2024 年 12 月 25 日：文部科学大臣が次期の教育課程の基準について中央教育審議会に諮問する。",
       "外国語ワーキンググループは 2025 年 9 月に審議を開始。議題には、外国語を学ぶ本質的意義、小・中学校での指導内容の段階的な示し方、高校の科目の在り方、内容の一層の構造化などがある。",
       "諮問は、自らの人生を舵取りする力と、持続可能な社会の創り手となることを強調している。"),
     "Your turn: what should the next CoS measure, and how? Rate this row yourself before you read the WG papers.",
     "あなたの番：次期学習指導要領は何を、どう測るべきか。WG の資料を読む前に、この行を自分で評定してみよう。",
     "'Steering one's own life' and 'creators of a sustainable society' echo the OECD Learning Compass and GC4. Is the language curriculum the right place to assess them?",
     "「自らの人生を舵取りする力」と「持続可能な社会の創り手」は、OECD ラーニング・コンパスや GC4 と響き合う。それらを評価するのに外国語のカリキュラムはふさわしい場か。",
     rep(NA_real_, 8),
     "Not rated: predict the profile, then compare when the new CoS is published.",
     "未評定：プロフィールを予測し、新しい学習指導要領が公示されたら比べてみよう。",
     list(c("MEXT: consultation of 25 Dec 2024 (summary)", "https://www.mext.go.jp/content/20250327-mxt_kyoiku01-000039494_1.pdf"),
          c("Foreign Language WG (1st meeting, Sept 2025)", "https://www.mext.go.jp/content/20250924-mxt_kyoiku01-000044934_01.pdf"),
          c("Foreign Language WG (6th meeting, Dec 2025)", "https://www.mext.go.jp/b_menu/shingi/chukyo/chukyo3/108/kaisai/mext_00006.html")))
)
names(cos_stops) <- vapply(cos_stops, `[[`, "", "id")

cos_lanes <- data.frame(key = c("CoS", "Policy", "Assessment"),
                        en = c("Course of Study revision", "Policy initiative", "Assessment & targets"),
                        ja = c("学習指導要領の改訂", "政策", "評価と目標"), y = c(3, 2, 1), stringsAsFactors = FALSE)

# Approximate load figures from the Course of Study texts (lower secondary)
cos_load <- data.frame(
  rev = c("1977", "1989", "1998", "2008", "2017"),
  x = c(1978, 1989, 1999, 2009, 2018),
  periods = c(3, 3, 3, 4, 4),
  words = c(975, 1000, 900, 1200, 1700))    # 1977: midpoint of 900–1,050; 2017: midpoint of 1,600–1,800 new words (plus 600–700 in elementary)

cos_ui <- function() {
  nav_panel(L("Course of Study timeline", "学習指導要領の年表"),
    div(class = "cos-wrap",
      div(class = "kicker", L("MEXT Course of Study · Foreign Languages · 1947–", "学習指導要領（外国語）· 1947〜")),
      P("Click a stop (or use Previous / Next) to walk through each revision and the policies around it. Each stop shows what changed, what it means for measurement, a discussion question, and a provisional alignment profile against the global frameworks used in the Advanced course.",
        "点（または前へ・次へ）をクリックして、各改訂とそれを取り巻く政策を順にたどろう。各地点では、何が変わったか、測定にとって何を意味するか、ディスカッションの問い、そして発展研究で扱うグローバルな枠組みとの暫定的な整合性プロフィールを示す。", cls = "small-note"),
      card(plotlyOutput("cos_tl", height = "250px"),
        div(class = "cos-nav",
          actionButton("cos_prev", L("← Previous", "← 前へ"), class = "btn-sm"),
          uiOutput("cos_count", inline = TRUE),
          actionButton("cos_next", L("Next →", "次へ →"), class = "btn-sm btn-primary"))),
      layout_columns(col_widths = c(7, 5),
        card(uiOutput("cos_card")),
        card(card_header(L("Alignment with global frameworks (provisional, 0–3)", "グローバルな枠組みとの整合性（暫定、0〜3）")),
             plotlyOutput("cos_bar", height = "330px"), uiOutput("cos_why"))),
      layout_columns(col_widths = c(7, 5),
        card(card_header(L("The whole history at a glance (click a row)", "全体を一目で（行をクリック）")), plotlyOutput("cos_heat", height = "430px")),
        card(card_header(L("Load over time (lower secondary)", "負担の推移（中学校）")), plotlyOutput("cos_load", height = "260px"),
             P("Standard weekly English periods and new words in lower secondary, from the Course of Study texts (approximate; 1977 = midpoint of 900–1,050; 2017 = midpoint of 1,600–1,800, on top of 600–700 in elementary).",
               "中学校の標準的な週あたりの英語の時間数と新語数（学習指導要領の記述による概数。1977 年は 900〜1,050 の中央値、2017 年は 1,600〜1,800 の中央値で、小学校の 600〜700 語に上乗せ）。", cls = "small-note"))),
      card(card_header(L("The frameworks", "枠組み")), uiOutput("cos_key"))
    ))
}

cos_server <- function(input, output, session, tt, lg) {
  ids <- names(cos_stops)
  cur <- reactiveVal(which(ids == "2017"))
  observeEvent(input$cos_prev, cur(max(1, cur() - 1)))
  observeEvent(input$cos_next, cur(min(length(ids), cur() + 1)))
  observeEvent(event_data("plotly_click", source = "cos_tl"), {
    e <- event_data("plotly_click", source = "cos_tl"); k <- match(e$customdata, ids); if (!is.na(k)) cur(k)
  })
  observeEvent(event_data("plotly_click", source = "cos_heat"), {
    e <- event_data("plotly_click", source = "cos_heat"); k <- match(e$y, heat_labels()); if (!is.na(k)) cur(k)
  })
  st <- reactive(cos_stops[[cur()]])

  output$cos_count <- renderUI(span(class = "cos-count", sprintf("%d / %d", cur(), length(ids))))

  output$cos_tl <- renderPlotly({
    d <- data.frame(id = ids, x = vapply(cos_stops, `[[`, 0, "x"), lane = vapply(cos_stops, `[[`, "", "lane"),
                    year = vapply(cos_stops, `[[`, "", "year"),
                    t = vapply(cos_stops, function(s) tt(s$title_en, s$title_ja, "<br>"), ""), stringsAsFactors = FALSE)
    d$y <- cos_lanes$y[match(d$lane, cos_lanes$key)]
    d$sel <- seq_len(nrow(d)) == cur()
    col <- c(CoS = pal$blue, Policy = pal$gold, Assessment = pal$red)[d$lane]
    plot_ly(source = "cos_tl") |>
      add_segments(x = 1945, xend = 2028, y = 3, yend = 3, line = list(color = "#e6dfd3", width = 2), hoverinfo = "none", showlegend = FALSE) |>
      add_segments(x = 1945, xend = 2028, y = 2, yend = 2, line = list(color = "#e6dfd3", width = 2), hoverinfo = "none", showlegend = FALSE) |>
      add_segments(x = 1945, xend = 2028, y = 1, yend = 1, line = list(color = "#e6dfd3", width = 2), hoverinfo = "none", showlegend = FALSE) |>
      add_markers(data = d, x = ~x, y = ~y, customdata = ~id, text = ~paste0("<b>", year, "</b><br>", t), hoverinfo = "text",
                  marker = list(size = ifelse(d$sel, 22, 13), color = unname(col), line = list(color = ifelse(d$sel, "#1d2230", "#ffffff"), width = ifelse(d$sel, 3, 1.5))),
                  showlegend = FALSE) |>
      add_text(data = d, x = ~x, y = ~y + .38, text = ~year, textfont = list(size = 10, color = "#454b5a"), hoverinfo = "none", showlegend = FALSE) |>
      layout(xaxis = list(title = "", range = c(1944, 2029), dtick = 10, showgrid = FALSE),
             yaxis = list(title = "", range = c(.4, 3.7), tickvals = cos_lanes$y,
                          ticktext = vapply(seq_len(nrow(cos_lanes)), function(i) tt(cos_lanes$en[i], cos_lanes$ja[i], "<br>"), "")),
             margin = list(l = 10, r = 10, t = 10, b = 30)) |> pl_clean() |> event_register("plotly_click")
  })

  output$cos_card <- renderUI({
    s <- st(); lane <- cos_lanes[cos_lanes$key == s$lane, ]
    tagList(
      div(class = "kicker", paste0(s$year, " · "), L(lane$en, lane$ja)),
      h3(L(s$title_en, s$title_ja)),
      tags$ul(Map(LI, s$pts_en, s$pts_ja)),
      div(class = "cos-meas", div(class = "mini-label", L("What it means for measurement", "測定にとっての意味")), P(s$meas_en, s$meas_ja)),
      PB(s$q_en, s$q_ja),
      if (length(s$read)) p(class = "small-note", L("Course reading: ", "授業の文献："), s$read) else NULL,
      div(class = "mini-label", L("Sources", "出典")),
      tags$ul(class = "xref-list", lapply(s$src, function(x) tags$li(tags$a(href = x[2], target = "_blank", x[1])))))
  })

  output$cos_bar <- renderPlotly({
    s <- st(); now <- s$rate; ref <- cos_stops[["2017"]]$rate
    lab <- vapply(seq_len(nrow(cos_dims)), function(i) tt(cos_dims$short_en[i], cos_dims$short_ja[i]), "")
    full <- vapply(seq_len(nrow(cos_dims)), function(i) tt(cos_dims$en[i], cos_dims$ja[i], "<br>"), "")
    f <- factor(lab, levels = rev(lab))
    p <- plot_ly(source = "cos_bar")
    if (s$id != "2017") p <- add_bars(p, y = f, x = ref, orientation = "h", name = tt("2017 CoS (reference)", "2017 年版（参照）"),
                                      marker = list(color = "rgba(18,135,122,.15)", line = list(color = pal$blue, width = 1)), hovertext = full, hoverinfo = "text+x")
    if (all(is.na(now))) {
      p <- p |> layout(annotations = list(list(x = 1.5, y = 3.5, showarrow = FALSE, text = tt("Not rated yet: your prediction?", "未評定：あなたの予測は？"))))
    } else {
      p <- add_bars(p, y = f, x = now, orientation = "h", name = s$year, marker = list(color = pal$blue), hovertext = full, hoverinfo = "text+x")
    }
    p |> layout(barmode = "overlay", xaxis = list(range = c(0, 3.2), dtick = 1, title = ""), yaxis = list(title = ""),
                legend = list(orientation = "h", y = -.12), margin = list(l = 10, r = 10, t = 10)) |> pl_clean()
  })
  output$cos_why <- renderUI({ s <- st(); P(s$why_en, s$why_ja, cls = "small-note") })

  heat_labels <- reactive(vapply(cos_stops, function(s) s$year, ""))
  output$cos_heat <- renderPlotly({
    Z <- t(vapply(cos_stops, `[[`, numeric(8), "rate"))
    yl <- heat_labels(); xl <- vapply(seq_len(nrow(cos_dims)), function(i) tt(sub(" ", "<br>", cos_dims$short_en[i]), cos_dims$short_ja[i], "<br>"), "")
    hl <- matrix(vapply(seq_along(cos_stops), function(i) tt(cos_stops[[i]]$title_en, cos_stops[[i]]$title_ja), ""), nrow(Z), ncol(Z))
    sel <- cur()
    plot_ly(source = "cos_heat", x = xl, y = yl, z = Z, type = "heatmap", zmin = 0, zmax = 3,
            colorscale = list(c(0, "#f3eee5"), c(.34, "#bfe0da"), c(.67, "#4fa79b"), c(1, "#12877a")),
            text = hl, hovertemplate = "%{y} · %{x}<br>%{text}<br>= %{z}<extra></extra>", xgap = 2, ygap = 2,
            colorbar = list(title = "", tickvals = 0:3, len = .6)) |>
      layout(yaxis = list(autorange = "reversed", title = ""), xaxis = list(title = "", side = "top", tickangle = 0, tickfont = list(size = 10)),
             shapes = list(list(type = "rect", xref = "paper", x0 = 0, x1 = 1, y0 = sel - 1.5, y1 = sel - .5,
                                line = list(color = "#1d2230", width = 2.5), fillcolor = "rgba(0,0,0,0)")),
             margin = list(l = 10, r = 10, t = 85, b = 10)) |> pl_clean() |> event_register("plotly_click")
  })

  output$cos_load <- renderPlotly({
    d <- cos_load
    plot_ly(d, x = ~x) |>
      add_bars(y = ~periods, name = tt("Periods / week", "週あたり時間数"), marker = list(color = "rgba(18,135,122,.35)"), width = 3) |>
      add_trace(y = ~words, name = tt("New words (JHS)", "新語数（中学校）"), type = "scatter", mode = "lines+markers", yaxis = "y2",
                line = list(color = pal$red, width = 2.5), marker = list(size = 8, color = pal$red), connectgaps = FALSE) |>
      layout(xaxis = list(title = "", tickvals = d$x, ticktext = d$rev), yaxis = list(title = tt("periods", "時間"), range = c(0, 5)),
             yaxis2 = list(overlaying = "y", side = "right", title = tt("words", "語"), range = c(0, 2000), showgrid = FALSE),
             legend = list(orientation = "h", y = -.2), margin = list(l = 10, r = 55, t = 10)) |> pl_clean()
  })

  output$cos_key <- renderUI({
    tagList(layout_columns(col_widths = c(6, 6),
      tags$dl(
        tags$dt("CEFR (2001) & Companion Volume (2020)"),
        tags$dd(L("Council of Europe. Action-oriented proficiency levels A1–C2 with can-do descriptors; the 2020 Companion Volume expands mediation and plurilingual/pluricultural competence.",
                  "欧州評議会。A1〜C2 の行動志向の熟達度レベルと Can-Do 記述文。2020 年の補遺版は仲介と複言語・複文化能力を拡充した。"),
                tags$br(), tags$a(href = "https://www.coe.int/en/web/common-european-framework-reference-languages", target = "_blank", "coe.int/cefr")),
        tags$dt("OECD PISA 2018 Global Competence"),
        tags$dd(L("Four dimensions: examine issues of local, global and cultural significance; understand and appreciate others' perspectives and worldviews; engage in open, appropriate and effective interactions across cultures; take action for collective well-being and sustainable development (see Colvin & Edwards, 2018).",
                  "四つの次元：地域・世界・文化的に重要な課題を検討する；他者の視点と世界観を理解し尊重する；異文化間で開かれた、適切で効果的な交流をする；集団のウェルビーイングと持続可能な開発のために行動する（Colvin & Edwards, 2018 参照）。"),
                tags$br(), tags$a(href = "https://www.oecd.org/en/topics/sub-issues/global-competence/pisa-2018-global-competence.html", target = "_blank", "oecd.org: global competence"))),
      tags$dl(
        tags$dt("OECD Learning Compass 2030"),
        tags$dd(L("Student agency and transformative competencies (creating new value, reconciling tensions, taking responsibility). The 2024 consultation's 'steering one's own life' echoes it.",
                  "生徒のエージェンシーと変革を起こすコンピテンシー（新たな価値の創造、対立やジレンマの克服、責任ある行動）。2024 年の諮問の「自らの人生を舵取りする力」はこれと響き合う。")),
        tags$dt("UNESCO Global Citizenship Education / SDG 4.7"),
        tags$dd(L("Cognitive, socio-emotional and behavioural learning for global citizenship, human rights and sustainable development. The Basic course opens with UNESCO's (2021) new social contract.",
                  "地球市民、人権、持続可能な開発のための認知的・社会情動的・行動的な学び。基礎研究は UNESCO (2021) の新たな社会契約から始まる。")),
        tags$dt(L("How to use the ratings", "評定の使い方")),
        tags$dd(L("Ratings are the instructor's provisional judgments (0 = absent, 3 = central), meant to be challenged. Try: each student re-rates one row with evidence quoted from the CoS text.",
                  "評定は教員による暫定的な判断（0 = なし、3 = 中心的）で、批判されるためのものです。各学生が学習指導要領の本文を引用しながら一行を評定し直してみよう。")))))
  })
}
