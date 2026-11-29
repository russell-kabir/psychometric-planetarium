# =============================================================================
#  Reviewer's desiderata 査読者のチェックリスト
#  Paraphrased (not quoted) from the chapter "desiderata" tables in
#  Hancock & Mueller (Eds., 2010) The Reviewer's Guide to Quantitative Methods
#  in the Social Sciences (Routledge). Numbers (#) follow each chapter's table so
#  students can find the full explanation; page = the book's printed page.
#  Cross-references: Larson-Hall (2010) A Guide to Doing Statistics in Second
#  Language Research Using R (online R companion; printed pages) and
#  Plonsky (Ed., 2015) Advancing Quantitative Methods in Second Language Research.
#  Sections: I = Introduction, M = Methods, R = Results, D = Discussion.
# =============================================================================

dz <- function(no, sec, en, ja) data.frame(no = no, sec = sec, en = en, ja = ja, stringsAsFactors = FALSE)

desid <- list(
  irt = list(
    en = "Item response theory", ja = "項目反応理論（IRT）", tab = "t5",
    rg = "Ch. 12, de Ayala, pp. 155–172 (table p. 156)",
    items = rbind(
      dz(1, "I", "Define the construct and explain why a latent variable is assumed to underlie responses.", "構成概念を定義し、反応の背後に潜在変数を仮定する理由を説明する。"),
      dz(2, "I", "Justify IRT (a continuous trait) rather than, e.g., latent class analysis (a categorical one).", "連続的な特性を仮定する IRT を選ぶ理由を、カテゴリカルな潜在クラス分析などと比べて正当化する。"),
      dz(3, "I/M", "Name the model (Rasch, 2PL, 3PL, graded response…), justify it, and say what the choice implies.", "モデル（ラッシュ、2PL、3PL、段階反応…）を明示・正当化し、その選択が何を意味するかを述べる。"),
      dz(4, "M", "Describe the response data: sampling, sample size, demographics, testing conditions.", "反応データ（抽出、サンプルサイズ、属性、実施環境）を記述する。"),
      dz(5, "M", "Describe each instrument: length, response format, existing validity evidence.", "各測定具（長さ、回答形式、既存の妥当性の証拠）を記述する。"),
      dz(6, "M", "Specify the software and estimation method.", "ソフトウェアと推定法を明記する。"),
      dz(7, "R/D", "Report estimation problems and how they were resolved.", "推定上の問題と、その解決方法を報告する。"),
      dz(8, "R/D", "Explain how missing responses were handled.", "欠測した反応の扱いを説明する。"),
      dz(9, "M/R/D", "Item-focused studies: report model fit, including dimensionality, fit statistics, invariance and model selection.", "項目に焦点を当てた研究：次元性、適合度統計量、不変性、モデル選択を含むモデル適合を報告する。"),
      dz(10, "R/D", "Report item fit (local independence, functional form, observed vs. predicted curves) and what was done with misfitting items.", "項目適合（局所独立、関数形、観測と予測の曲線）と、適合しない項目の扱いを報告する。"),
      dz(11, "R/D", "Present calibration results: item parameters (or summaries) and the test information function.", "較正の結果（項目パラメータまたはその要約、テスト情報関数）を示す。"),
      dz(12, "R/D", "Person-focused studies: report person fit.", "人に焦点を当てた研究：個人適合を報告する。"),
      dz(13, "R/D", "Report person (θ) estimates together with their standard errors.", "能力（θ）の推定値を標準誤差とともに報告する。"),
      dz(14, "M/R", "Describe in detail any equating or linking between score scales.", "尺度間の等化・リンキングの方法を詳しく記述する。")),
    xref = list(
      c("Larson-Hall §6.6.1, pp. 78–79", "Classical item analysis first: corrected item–total (point-biserial) correlations; she notes test makers often discard items below about .25–.35 (citing Oller, 1979). IRT generalizes this to discrimination parameters.",
        "まず古典的な項目分析：修正済み項目−合計（点双列）相関。Larson-Hall は、テスト作成者が .25〜.35 程度未満の項目をしばしば除外すると述べる（Oller, 1979 を引用）。IRT はこれを識別力パラメータへと一般化する。"),
      c("Plonsky (2015), Knoch & McNamara, Rasch analysis", "A worked L2 example of Rasch measurement, including rater facets (many-facet Rasch), which connects to interrater reliability.",
        "L2 におけるラッシュ測定の実例。評定者の相（多相ラッシュ）を含み、評定者間信頼性とつながる。"),
      c("Reviewer's Guide Ch. 13 (latent class) & Ch. 16 (mixtures)", "Read alongside #2: when is the trait better treated as categorical or as a mixture?",
        "#2 とあわせて読む：特性をカテゴリカルまたは混合として扱うべきなのはどんなときか。")),
    follow = list(
      c("Is the purpose to build an instrument that fits a model (Rasch tradition) or to describe the data with the best-fitting model (2PL/3PL)? The answer changes what counts as 'misfit'.", "目的は、モデルに合う測定具をつくること（ラッシュの伝統）か、最もよく当てはまるモデルでデータを記述すること（2PL/3PL）か。答えによって「不適合」の意味が変わる。"),
      c("Is unidimensionality defensible for a GJT that mixes grammar and vocabulary? Open the MIRT surface in tab 5 and argue from the item direction.", "文法と語彙が混ざった GJT で一次元性は擁護できるか。タブ 5 の MIRT 曲面を開き、項目の向きから論じよう。"),
      c("What is the standard error of θ at the score you use for decisions (e.g., a placement cut)? Read it off the test information curve.", "判定に使う得点（例：クラス分けの境界）での θ の標準誤差はいくつか。テスト情報曲線から読み取ろう。"),
      c("Did you test DIF across L1 groups or language versions before comparing them?", "L1 集団や言語版を比較する前に、DIF を検定したか。"),
      c("With n < 200, which model can you realistically estimate, and how would you report that limitation?", "n < 200 で現実的に推定できるモデルはどれか。その限界をどう報告するか。")),
    code = c("library(mirt)", "fit1 <- mirt(items, 1, itemtype = 'Rasch')", "fit2 <- mirt(items, 1, itemtype = '2PL')",
             "anova(fit1, fit2)            # model selection (#9)", "itemfit(fit2)                # item fit (#10)",
             "plot(fit2, type = 'info')    # test information (#11)", "fscores(fit2, full.scores.SE = TRUE)  # θ with SEs (#13)"),
    starters = list(
      I = c("We conceptualize [construct] as a continuous latent trait because [theory]; IRT was therefore preferred over [alternative].", "[構成概念] は [理論] にもとづき連続的な潜在特性と考えられるため、[代替法] ではなく IRT を用いた。"),
      M = c("Responses from N = [n] [learners] ([sampling]) to the [k]-item [instrument] were calibrated with the [model] in [software] ([estimator]). Missing responses were [handling].", "[抽出方法] による [n] 名の [学習者] の [k] 項目 [測定具] への反応を、[ソフトウェア]（[推定法]）で [モデル] により較正した。欠測反応は [扱い]。"),
      R = c("A unidimensional model fit [adequately] ([fit statistics]); [m] items showed misfit and were [kept/removed] because [reason]. Test information peaked at θ = [value] (SE = [value]).", "一次元モデルの適合は [良好] であった（[適合度]）。[m] 項目が不適合を示し、[理由] により [保持・削除] した。テスト情報量は θ = [値] で最大となった（SE = [値]）。"),
      D = c("Because measurement precision is lower for θ beyond [range], decisions about [group] should be made cautiously.", "θ が [範囲] を超えると測定精度が下がるため、[集団] についての判断は慎重に行うべきである。"))
  ),

  mds = list(
    en = "Multidimensional scaling", ja = "多次元尺度法（MDS）", tab = "t7",
    rg = "Ch. 20, Davison, Ding & Kim, pp. 265–280 (table p. 266)",
    items = rbind(
      dz(1, "I", "Set out the theories and prior findings, including predicted dimensions or configurations.", "理論と先行研究を示し、予測される次元や布置を述べる。"),
      dz(2, "I/M/R", "State the purpose: perceptual dimensions of stimuli, within-person patterns in cross-sectional data, or patterns of change over time.", "目的を述べる：刺激の知覚次元、横断データにおける個人内パターン、時間的変化のパターンのいずれか。"),
      dz(3, "M", "Describe the respondent sample and the population it generalizes to.", "回答者の標本と、一般化先の母集団を記述する。"),
      dz(4, "I/M/R", "Describe the model assumed for the proximity data.", "近接性データについて仮定したモデルを記述する。"),
      dz(5, "R", "Say which fit measures (e.g., stress) were used to compare models and choose dimensionality.", "モデル比較と次元数の決定に用いた適合度（例：ストレス）を述べる。"),
      dz(6, "M/R", "Describe and, if possible, justify the rotation of the reported solution.", "報告する解の回転を記述し、可能なら正当化する。"),
      dz(7, "M", "Perception studies: describe the stimuli and the stimulus population they represent.", "知覚研究：刺激と、それが代表する刺激の母集団を記述する。"),
      dz(8, "M", "Perception studies: describe the judgment task that produced the proximities.", "知覚研究：近接性を生み出した判断課題を記述する。"),
      dz(9, "M/R", "Explain how missing data were handled.", "欠測データの扱いを説明する。"),
      dz(10, "M", "Collect independent measurements of the stimuli (e.g., formants) to confirm or reject dimension labels.", "次元の解釈を確かめる（または否定する）ため、刺激についての独立した測定（例：フォルマント）を集める。"),
      dz(12, "R", "Report the coordinates of the final solution (table or plot) and justify the interpretation.", "最終解の座標（表または図）を報告し、解釈を正当化する。"),
      dz(15, "M/R", "Cross-sectional studies: justify the proximity measure; report descriptives and the proximity matrix itself.", "横断研究：近接性の指標を正当化し、記述統計と近接性行列そのものを報告する。"),
      dz(19, "M/R", "Justify MDS over alternatives and report or discuss parallel results (e.g., Q-factor or cluster analysis).", "代替法ではなく MDS を用いる理由を述べ、関連する方法（Q 因子分析やクラスター分析など）の結果を報告・考察する。"),
      dz(22, "M/R", "Longitudinal studies: justify the measure of association between time points.", "縦断研究：時点間の関連の指標を正当化する。")),
    xref = list(
      c("Larson-Hall §7.1.2, pp. 87–88", "Rotating 3D displays: she recommends turning a 3D plot by hand to find informative views, which is exactly how to read a 3D MDS solution (and why #6, rotation, matters).",
        "3D 表示を回す：Larson-Hall は 3D 図を手で回して有益な見え方を探すことを勧めている。これは 3D の MDS 解の読み方そのものであり、#6（回転）が重要な理由でもある。"),
      c("Plonsky (2015), Staples & Biber, Cluster analysis", "The alternative named in #19: run a cluster analysis on the same matrix and compare groupings with the MDS map.",
        "#19 の代替法：同じ行列でクラスター分析を行い、MDS 地図とまとまりを比べる。"),
      c("Borg & Groenen (2005); Kruskal (1964)", "Stress-1 and the Shepard plot shown in the MDS tab.", "MDS タブに表示されるストレス-1 とシェパード図。")),
    follow = list(
      c("Which of the three MDS purposes is your study (perception, cross-sectional, longitudinal)? Each has its own checklist.", "あなたの研究は MDS の三つの目的（知覚、横断、縦断）のどれか。それぞれに独自のチェックリストがある。"),
      c("Did you choose dimensionality from stress alone, or also from interpretability and replication?", "次元数をストレスだけで決めたか、それとも解釈可能性や再現性も考慮したか。"),
      c("What external measurement would confirm your dimension labels, as F1/F2 confirm vowel height and backness?", "F1/F2 が母音の高さと前後を裏づけるように、次元のラベルを裏づける外部の測定は何か。"),
      c("Would your interpretation survive a rotation of the solution? If not, why should a reader trust it?", "解を回転させても解釈は変わらないか。変わるなら、読者はなぜそれを信頼すべきか。"),
      c("For speech data: did you normalize for speaker (e.g., Lobanov)? Unnormalized vocal-tract differences are construct-irrelevant variance.", "音声データの場合：話者による正規化（例：Lobanov）を行ったか。正規化しない声道の違いは構成概念と無関係な分散である。")),
    code = c("D <- sqrt(2 * (1 - R))                  # proximity measure (#15)", "m <- cmdscale(D, k = 2, eig = TRUE)",
             "nm <- MASS::isoMDS(D, k = 2); nm$stress  # fit (#5)", "MASS::Shepard(as.dist(D), nm$points)",
             "hc <- hclust(as.dist(D)); plot(hc)      # parallel cluster analysis (#19)"),
    starters = list(
      I = c("Prior work suggests [k] dimensions, [dim 1] and [dim 2]; competing accounts predict [alternative configuration].", "先行研究は [次元1] と [次元2] の [k] 次元を示唆し、対立する説明は [別の布置] を予測する。"),
      M = c("Proximities were [similarity judgments / correlations converted to distances] among [n stimuli/variables] from [N] respondents. We fitted [metric/nonmetric] MDS in [software].", "[N] 名の回答者による [n 個の刺激・変数] 間の近接性（[類似度判断 / 距離に変換した相関]）に対して、[ソフトウェア] で [計量・非計量] MDS を当てはめた。"),
      R = c("A [k]-dimensional solution was retained (stress-1 = [value]); dimension 1 separated [..] and correlated r = [value] with [external measure].", "[k] 次元解を採用した（ストレス-1 = [値]）。次元 1 は [..] を分け、[外部指標] と r = [値] で相関した。"),
      D = c("A cluster analysis of the same matrix [agreed / disagreed], suggesting [..]; the configuration should be replicated with [population].", "同じ行列のクラスター分析は [一致した・一致しなかった]。これは [..] を示唆する。この布置は [母集団] で再現されるべきである。"))
  ),

  efa = list(
    en = "Exploratory factor analysis", ja = "探索的因子分析（EFA）", tab = "t4",
    rg = "Ch. 8, Bandalos & Finney, pp. 93–114 (Table 8.1a, p. 94)",
    items = rbind(
      dz("E1", "I", "Synthesize the theory and research behind the construct.", "構成概念の背景にある理論と研究を統合して示す。"),
      dz("E2", "I/M", "Justify an exploratory rather than a confirmatory analysis.", "確認的ではなく探索的な分析を行う理由を示す。"),
      dz("E3", "I/M", "Present and justify the measured variables (number and content), with reliability and validity information.", "測定変数（数と内容）を示し、信頼性・妥当性の情報とともに正当化する。"),
      dz("E4", "M", "Justify the sampling method and sample size.", "抽出方法とサンプルサイズを正当化する。"),
      dz("E5", "M/R", "Screen for outliers, explain missing-data handling, show the correlation matrix or factorability checks and descriptives, and say how to access the data.", "外れ値を確認し、欠測の扱いを説明し、相関行列または因子分析への適合性と記述統計を示し、データの入手方法を述べる。"),
      dz("E6", "M/R", "Report the software name and version.", "ソフトウェアの名称とバージョンを報告する。"),
      dz("E7", "M/R", "Justify the extraction method.", "抽出法を正当化する。"),
      dz("E8", "M/R", "Justify the number of factors and show that several solutions were compared.", "因子数を正当化し、複数の解を比較したことを示す。"),
      dz("E9", "M/R", "State and justify the rotation.", "回転法を明示し、正当化する。"),
      dz("E10", "R", "Justify any dropped variables and re-run the analysis afterwards.", "削除した変数を正当化し、削除後に分析をやり直す。"),
      dz("E11", "R", "Present the final pattern/structure coefficients and factor correlations.", "最終解のパターン・構造係数と因子間相関を示す。"),
      dz("E12", "R", "Report variance accounted for, in total and by factor.", "説明された分散を、全体と因子ごとに報告する。"),
      dz("E13", "R/D", "Interpret the factors appropriately.", "因子を適切に解釈する。"),
      dz("E14", "R", "Evaluate factor-score determinacy.", "因子得点の確定性を評価する。"),
      dz("E15", "R", "Evaluate factor quality with reliability and, ideally, validity evidence.", "信頼性と、可能なら妥当性の証拠で因子の質を評価する。"),
      dz("E16", "D", "Discuss limitations and the need for replication.", "限界と再現の必要性を論じる。")),
    xref = list(
      c("Plonsky (2015), Ch. 9, Loewen & Gonulal, p. 182", "EFA vs. PCA in L2 research: extraction, retention and rotation decisions step by step (E7–E9).", "L2 研究における EFA と PCA：抽出・因子数・回転の判断を段階的に（E7〜E9）。"),
      c("Larson-Hall §3.1.1 (p. 47) & §3.5 (p. 56)", "Normality checks and missing data before factoring (E5). She notes Wilkinson's task force calls listwise and pairwise deletion the worst options.", "因子分析の前の正規性の確認と欠測データ（E5）。Larson-Hall は、Wilkinson らのタスクフォースがリストワイズ・ペアワイズ削除を最悪の方法としていることを紹介している。"),
      c("Boateng et al. (2018), Steps 5–6", "Item reduction and factor extraction thresholds used in tab 9.", "タブ 9 で使っている項目削減と因子抽出の基準。")),
    follow = list(
      c("Items 'written for' a subscale do not know which subscale they belong to. What evidence do you have that they behave as intended?", "下位尺度の「ために書かれた」項目は、自分がどの下位尺度に属するかを知らない。意図どおりにふるまうという証拠は何か。"),
      c("Which retention rule did you use (parallel analysis, MAP, scree), and did they agree? Compare tab 4's scree and parallel lines.", "どの因子数の基準（平行分析、MAP、スクリー）を使い、それらは一致したか。タブ 4 のスクリーと平行分析の線を比べよう。"),
      c("Orthogonal or oblique? If factors correlate at .30, what does a varimax solution misrepresent?", "直交か斜交か。因子が .30 で相関するなら、バリマックス解は何を誤って表すか。"),
      c("Will you confirm the structure with CFA in a new sample, rather than the same one?", "その構造を、同じ標本ではなく新しい標本の CFA で確認するか。")),
    code = c("psych::KMO(dat); psych::cortest.bartlett(dat)   # E5", "psych::fa.parallel(dat)                         # E8",
             "f <- psych::fa(dat, nfactors = 3, fm = 'pa', rotate = 'oblimin')  # E7, E9",
             "print(f$loadings, cutoff = .30); f$Phi          # E11", "psych::omega(dat, nfactors = 3)                 # E15"),
    starters = list(
      I = c("Because the [k] subscales of [instrument] have not been examined together in [population], we used EFA before any confirmatory test.", "[母集団] では [測定具] の [k] 下位尺度がまだ一緒に検討されていないため、確認的検証の前に EFA を行った。"),
      M = c("Data from N = [n] ([sampling]) were screened ([outliers], [missing-data method]); factorability was supported (KMO = [value]). We used [extraction] with [rotation] in [software, version].", "N = [n]（[抽出方法]）のデータを点検した（[外れ値]、[欠測の扱い]）。因子分析への適合性は支持された（KMO = [値]）。[ソフトウェア・バージョン] で [抽出法] と [回転法] を用いた。"),
      R = c("Parallel analysis suggested [k] factors; [k−1]- and [k+1]-factor solutions were also inspected. The retained solution explained [x]% of variance; factor correlations ranged [..].", "平行分析は [k] 因子を示唆した。[k−1] および [k+1] 因子解も検討した。採用した解は分散の [x]% を説明し、因子間相関は [..] の範囲であった。"),
      D = c("This structure is exploratory and should be confirmed with CFA in an independent sample.", "この構造は探索的なものであり、独立した標本での CFA によって確認されるべきである。"))
  ),

  cfa = list(
    en = "Confirmatory factor analysis", ja = "確認的因子分析（CFA）", tab = "t4",
    rg = "Ch. 8, Bandalos & Finney, pp. 93–114 (Table 8.1b, p. 95)",
    items = rbind(
      dz("C1", "I", "Synthesize theory behind the model; ideally specify competing models in advance, with path diagrams.", "モデルの背景にある理論を示し、可能なら競合モデルを事前にパス図で示す。"),
      dz("C2", "I/M", "Justify a confirmatory rather than an exploratory analysis.", "探索的ではなく確認的な分析を行う理由を示す。"),
      dz("C3", "I/M", "Present the measured variables, how each relates to its factor, and their reliability and validity.", "測定変数と、それぞれと因子との関係、信頼性・妥当性を示す。"),
      dz("C4", "M", "Justify the sampling method and sample size.", "抽出方法とサンプルサイズを正当化する。"),
      dz("C5", "M/R", "Screen for outliers and non-normality, explain missing-data handling, give descriptives and data access.", "外れ値と非正規性を確認し、欠測の扱いを説明し、記述統計とデータの入手方法を示す。"),
      dz("C6", "M", "Justify the estimator (e.g., ML, MLR, WLSMV for ordinal items).", "推定法（例：ML、MLR、順序項目なら WLSMV）を正当化する。"),
      dz("C7", "M/R", "Report the software name and version.", "ソフトウェアの名称とバージョンを報告する。"),
      dz("C8", "R", "Report convergence, improper-estimate or identification problems.", "収束、不適解、識別の問題を報告する。"),
      dz("C9", "R", "Present recommended fit indices, including standardized residuals.", "推奨される適合度指標を、標準化残差も含めて示す。"),
      dz("C10", "R", "Compare competing models with χ² difference tests (nested) or information criteria (non-nested).", "競合モデルを χ² 差の検定（入れ子）または情報量規準（非入れ子）で比較する。"),
      dz("C11", "R/D", "Justify post hoc modifications theoretically and statistically; discuss the risk if no cross-validation.", "事後的な修正を理論的・統計的に正当化し、交差妥当化ができない場合はその危険を論じる。"),
      dz("C12", "R/D", "If fit is adequate, give estimates, SEs, variance explained, and the rule for a 'salient' loading.", "適合が十分なら、推定値、標準誤差、説明された分散、「顕著な」負荷量の基準を示す。"),
      dz("C13", "R/D", "Evaluate factor quality with reliability and validity evidence.", "信頼性と妥当性の証拠で因子の質を評価する。"),
      dz("C14", "D", "Discuss limitations, replication and equivalent models.", "限界、再現、同値モデルについて論じる。")),
    xref = list(
      c("Plonsky (2015), Ch. 10, Schoonen, SEM in L2 research", "Model specification, estimation and fit for L2 data; read with C1, C6, C9.", "L2 データにおけるモデルの特定・推定・適合。C1、C6、C9 とあわせて読む。"),
      c("Reviewer's Guide Ch. 29, Lomax (multisample SEM)", "When groups differ (e.g., English vs. Japanese versions), continue to the invariance checklist.", "集団が異なる場合（例：英語版と日本語版）は、不変性のチェックリストに進む。")),
    follow = list(
      c("Which competing models did you specify before seeing the data, and how does each map onto theory?", "データを見る前にどの競合モデルを特定したか。それぞれは理論とどう対応するか。"),
      c("Your items are 5-point Likert: why ML rather than an ordinal estimator (or vice versa)?", "項目は 5 件法：順序尺度用の推定法ではなく ML を使うのはなぜか（またはその逆）。"),
      c("Which modification indices did you act on, and would they replicate in a new sample?", "どの修正指標に従ったか。それは新しい標本でも再現されるか。")),
    code = c("library(lavaan)", "m1 <- 'F =~ i1 + i2 + i3 + i4 + i5 + i6'", "m2 <- 'A =~ i1 + i2 + i3 ; B =~ i4 + i5 + i6'",
             "f2 <- cfa(m2, data = dat, estimator = 'WLSMV', ordered = TRUE)  # C6",
             "fitMeasures(f2, c('cfi','tli','rmsea','srmr'))                  # C9",
             "lavTestLRT(cfa(m1, dat), cfa(m2, dat))                          # C10",
             "residuals(f2, type = 'cor')                                     # C9"),
    starters = list(
      I = c("Two models were specified a priori: a [one-factor] model and a [two-factor] model reflecting [theory] (Figure [x]).", "事前に二つのモデルを特定した：[1 因子] モデルと、[理論] を反映した [2 因子] モデルである（図 [x]）。"),
      M = c("Because items were [ordinal], models were estimated with [estimator] in [software, version]. Fit was judged with CFI, TLI, RMSEA and SRMR, plus standardized residuals.", "項目が [順序尺度] であるため、[ソフトウェア・バージョン] で [推定法] によりモデルを推定した。適合は CFI、TLI、RMSEA、SRMR と標準化残差で判断した。"),
      R = c("The [two-factor] model fit better (Δχ²([df]) = [value], p = [p]; CFI = [..], RMSEA = [..]). Standardized loadings ranged from [..] to [..].", "[2 因子] モデルの適合のほうが良かった（Δχ²([df]) = [値], p = [p]; CFI = [..], RMSEA = [..]）。標準化負荷量は [..] から [..] の範囲であった。"),
      D = c("Equivalent models, such as [alternative], fit these data equally well and cannot be ruled out.", "[別のモデル] などの同値モデルもこのデータに同程度に適合し、排除することはできない。"))
  ),

  mtmm = list(
    en = "Multitrait–multimethod analysis", ja = "多特性多方法（MTMM）分析", tab = "t7",
    rg = "Ch. 22, Widaman, pp. 299–314 (table p. 300)",
    items = rbind(
      dz(1, "I", "Identify and justify the trait constructs.", "特性の構成概念を特定し、正当化する。"),
      dz(2, "I", "Discuss how each method might shape the measurements.", "各方法が測定にどう影響しうるかを論じる。"),
      dz(3, "I", "Explain why separating trait and method variance is informative here.", "ここで特性分散と方法分散を分けることがなぜ有益かを説明する。"),
      dz(4, "I", "Show path diagrams for the alternative (or nesting) models.", "代替モデル（または入れ子の一般モデル）のパス図を示す。"),
      dz(5, "I", "Describe the strategy for comparing competing models.", "競合モデルを比較する方針を記述する。"),
      dz(7, "M", "For each measure, give the number of items, response scale, etc.", "各測定について項目数・回答尺度などを示す。"),
      dz(8, "M", "List indicators per trait and method factor; check each factor is identified.", "特性因子・方法因子ごとの指標を示し、各因子が識別されることを確認する。"),
      dz(12, "R", "Report the full MTMM matrix with means and SDs.", "MTMM 行列全体を平均・SD とともに報告する。"),
      dz(13, "R", "Evaluate a theory-driven subset of models, not every possible model.", "あらゆるモデルではなく、理論にもとづく一部のモデルを評価する。"),
      dz(14, "R", "Use χ² and practical fit indices; justify any fixes to estimation problems.", "χ² と実用的な適合度指標を用い、推定問題への対処を正当化する。"),
      dz(17, "R", "Compute the share of variance due to trait, method and uniqueness.", "特性・方法・独自性による分散の割合を算出する。"),
      dz(18, "D", "Discuss how well each measure represents trait vs. method influence.", "各測定が特性と方法の影響をどの程度表しているかを論じる。"),
      dz(20, "D", "Address the study's limitations.", "研究の限界を述べる。")),
    xref = list(
      c("Larson-Hall §6.6.2, pp. 79–80", "Raters are 'methods' too: her accent-rating example treats ten judges as items of a scale. Rater variance in an MTMM design is method variance.", "評定者も「方法」である：Larson-Hall のなまり評定の例は、10 人の判定者を尺度の項目として扱う。MTMM 計画における評定者の分散は方法分散である。"),
      c("Campbell & Fiske (1959); Guo et al. (2022)", "The heuristic checks in the MTMM tab and a multi-informant SEL application.", "MTMM タブのヒューリスティックな基準と、多評定者による SEL への応用。")),
    follow = list(
      c("Which is larger in your design, trait or method variance? Check the MDS map: does it group by trait or by method?", "あなたの計画では特性分散と方法分散のどちらが大きいか。MDS マップで確認しよう：まとまりは特性ごとか方法ごとか。"),
      c("Correlated-trait–correlated-method or correlated-uniqueness model? What does each assume about methods?", "相関特性・相関方法モデルか、相関独自性モデルか。それぞれは方法について何を仮定しているか。"),
      c("If self-reports correlate mainly because they are self-reports, what does that mean for an anxiety–WTC 'relationship'?", "自己報告どうしが主に自己報告だから相関しているなら、不安と WTC の「関係」にとってそれは何を意味するか。")),
    code = c("library(lavaan)", "ctcm <- 'Anx =~ a_s + a_t + a_o ; SE =~ s_s + s_t + s_o ; WTC =~ w_s + w_t + w_o",
             "         Self =~ a_s + s_s + w_s ; Teach =~ a_t + s_t + w_t ; Obs =~ a_o + s_o + w_o",
             "         Self ~~ 0*Anx + 0*SE + 0*WTC ; Teach ~~ 0*Anx + 0*SE + 0*WTC ; Obs ~~ 0*Anx + 0*SE + 0*WTC'",
             "fit <- cfa(ctcm, data = dat, std.lv = TRUE)   # #14, #17"),
    starters = list(
      I = c("[Traits] were each measured by [methods], allowing trait and method variance to be separated (Campbell & Fiske, 1959).", "[特性] をそれぞれ [方法] で測定し、特性分散と方法分散を分離できるようにした（Campbell & Fiske, 1959）。"),
      M = c("We compared a [CTCM] model with [trait-only] and [method-only] models in [software] using [estimator].", "[ソフトウェア] で [推定法] を用い、[CTCM] モデルを [特性のみ] および [方法のみ] のモデルと比較した。"),
      R = c("On average, trait factors explained [x]% and method factors [y]% of variance; validity-diagonal correlations ranged [..].", "平均して、特性因子は分散の [x]%、方法因子は [y]% を説明した。妥当性の対角の相関は [..] の範囲であった。"),
      D = c("[Method] contributed substantial shared variance, so single-method studies of [trait] likely overstate [relationship].", "[方法] が大きな共有分散をもたらしたため、[特性] についての単一方法の研究は [関係] を過大評価している可能性が高い。"))
  ),

  relval = list(
    en = "Reliability & validity of instruments", ja = "測定具の信頼性と妥当性", tab = "t9",
    rg = "Ch. 25, Knapp & Mueller, pp. 337–342 (table p. 338)",
    items = rbind(
      dz(1, "I/M", "Describe each instrument fully and show it fits the study's purpose and questions.", "各測定具を十分に記述し、研究の目的と問いに合っていることを示す。"),
      dz(2, "M/R", "Choose reliability indices that suit the purpose, from current data and/or prior research.", "目的に合った信頼性の指標を、今回のデータや先行研究から選ぶ。"),
      dz(3, "M/R", "Gather validity evidence that suits the purpose, from current data and/or the literature.", "目的に合った妥当性の証拠を、今回のデータや文献から集める。"),
      dz(4, "D", "Report and interpret that evidence, and frame conclusions in light of it (or its absence).", "その証拠を報告・解釈し、結論をその証拠（またはその欠如）に照らして位置づける。")),
    xref = list(
      c("Larson-Hall §6.6.2, p. 80", "Rules of thumb (α ≈ .70–.80) need context: following Cortina (1994), α rises with the number of items even when items barely correlate, so also inspect the inter-item correlations.", "目安（α ≈ .70〜.80）には文脈が必要：Cortina (1994) にしたがい、項目間の相関が小さくても項目数が多ければ α は上がるので、項目間相関も確認する。"),
      c("Isaacs (2025); Boateng et al. (2018)", "Validity types and the nine development steps used in tabs 8–9.", "タブ 8〜9 で使う妥当性の種類と 9 つの開発ステップ。"),
      c("App tab 6 (Construct span)", "Why the highest α is not automatically the best: bandwidth vs. fidelity.", "最も高い α が自動的に最良とは限らない理由：帯域幅と忠実度。")),
    follow = list(
      c("Is your reliability index matched to your use: internal consistency for a composite, test–retest for change, interrater for ratings?", "信頼性の指標は利用目的に合っているか：合成得点なら内的一貫性、変化なら再検査、評定なら評定者間。"),
      c("Did you compute reliability in YOUR sample, or only cite the original validation study?", "信頼性を「あなたの」標本で算出したか、それとも元の妥当化研究を引用しただけか。"),
      c("Which validity evidence does your intended interpretation actually require (tab 9's argument builder)?", "意図した解釈に実際に必要な妥当性の証拠はどれか（タブ 9 の論証ビルダー）。")),
    code = c("psych::alpha(items)            # α + item–rest r", "psych::omega(items)            # ω_h, ω_t",
             "psych::ICC(ratings)            # interrater", "cor(time1, time2)              # test–retest"),
    starters = list(
      I = c("[Instrument] was chosen because it targets [construct] in [population] and has [prior evidence].", "[測定具] を選んだのは、[母集団] における [構成概念] を対象とし、[先行する証拠] があるためである。"),
      M = c("Reliability was estimated with [index] because scores are used to [purpose]; validity evidence came from [sources].", "得点を [目的] に用いるため、信頼性は [指標] で推定した。妥当性の証拠は [情報源] から得た。"),
      R = c("In this sample, [index] = [value] (95% CI [..]); [validity evidence] supported/qualified the intended interpretation.", "本標本では [指標] = [値]（95% CI [..]）であった。[妥当性の証拠] は意図した解釈を支持した／限定した。"),
      D = c("Given [reliability/validity limits], conclusions about [claim] should be treated as [tentative].", "[信頼性・妥当性の限界] を考えると、[主張] についての結論は [暫定的] とみなすべきである。"))
  ),

  irr = list(
    en = "Interrater reliability & agreement", ja = "評定者間信頼性と一致", tab = "t8",
    rg = "Ch. 11, Hoyt, pp. 141–154 (table p. 142)",
    items = rbind(
      dz(1, "I", "Define the construct, with theory-based expectations for reliability and validity.", "構成概念を定義し、信頼性・妥当性について理論にもとづく予測を示す。"),
      dz(2, "I/M", "Justify ratings as the data source, given the construct and past research.", "構成概念と先行研究に照らして、評定をデータ源とする理由を示す。"),
      dz(3, "M", "Describe how items or rating instructions were developed.", "項目や評定の指示がどのように作られたかを記述する。"),
      dz(5, "M", "Describe rater selection and training.", "評定者の選び方と訓練を記述する。"),
      dz(6, "M", "Explain exactly how the reliability or agreement coefficients were computed.", "信頼性・一致の係数をどのように算出したかを明確に説明する。"),
      dz(7, "M/R", "Make sure the reported coefficient matches the rating design actually used (raters per target; crossed or nested).", "報告する係数が実際の評定計画（対象あたりの評定者数、交差か入れ子か）と一致するようにする。"),
      dz(8, "R/D", "Take the dependability of ratings into account when interpreting results.", "結果の解釈に評定の信頼可能性を反映させる。"),
      dz(9, "R/D", "Recommend rating designs and training for future users of the scale.", "今後の利用者に向けて、評定計画と訓練についての提言を行う。"),
      dz(10, "D", "Treat rater error as one of several error sources in the limitations.", "限界の議論で、評定者による誤差を複数の誤差源の一つとして扱う。")),
    xref = list(
      c("Larson-Hall §6.6.2, pp. 79–80", "Cronbach's α across judges (ten accent judges, α ≈ .89), plus the advice to inspect judge-by-judge correlations rather than trusting α alone.", "判定者間の Cronbach の α（10 人のなまり判定者で α ≈ .89）と、α だけを信じずに判定者ごとの相関を確認せよという助言。"),
      c("Plonsky (2015), Knoch & McNamara (many-facet Rasch)", "Models rater severity directly instead of averaging it away.", "評定者の厳しさを平均で消すのではなく、直接モデル化する。"),
      c("Reviewer's Guide Ch. 9 (G-theory)", "When raters, tasks and occasions all vary, a G-study separates them.", "評定者・課題・機会がすべて変動する場合、G 研究がそれらを分離する。")),
    follow = list(
      c("Consistency or absolute agreement? An ICC can be high while one rater is systematically harsher.", "一貫性か、絶対的な一致か。ある評定者が系統的に厳しくても ICC は高くなりうる。"),
      c("Is the reported coefficient for single ratings or for the average of k raters, and which will your analysis use?", "報告する係数は単一の評定についてか、k 人の評定者の平均についてか。分析で使うのはどちらか。"),
      c("Were raters trained on the same rubric categories as your construct definition?", "評定者は、構成概念の定義と同じルーブリックの区分で訓練されたか。")),
    code = c("psych::ICC(ratings)       # ICC(1), ICC(2), ICC(3) and k-rater versions", "irr::kappa2(two_raters)   # categorical agreement",
             "cor(ratings)              # check rater pairs (Larson-Hall p. 80)"),
    starters = list(
      I = c("[Construct] is observable in [behavior], so trained raters' judgments are an appropriate data source.", "[構成概念] は [行動] に現れるため、訓練を受けた評定者の判断は適切なデータ源である。"),
      M = c("[k] raters ([background]) received [training] and scored [n] [performances] using [rubric]; all raters scored all targets (crossed design).", "[k] 名の評定者（[背景]）が [訓練] を受け、[ルーブリック] を用いて [n] 件の [パフォーマンス] を採点した。全評定者が全対象を採点した（交差計画）。"),
      R = c("Agreement was ICC([type], [single/average]) = [value] (95% CI [..]); rater [x] was systematically [harsher].", "一致度は ICC([種類], [単一・平均]) = [値]（95% CI [..]）であった。評定者 [x] は系統的に [厳しかった]。"),
      D = c("Future use of [scale] should include at least [k] raters and [training] to reach dependable scores.", "今後 [尺度] を用いる際は、信頼できる得点を得るために少なくとも [k] 名の評定者と [訓練] を含めるべきである。"))
  ),

  gt = list(
    en = "Generalizability theory", ja = "一般化可能性理論（G 理論）", tab = "t3",
    rg = "Ch. 9, Hendrickson & Yin, pp. 115–122 (table p. 116)",
    items = rbind(
      dz(1, "I", "Explain why reliability across replications of the measurement procedure is needed.", "測定手続きの反復を通じた信頼性がなぜ必要かを説明する。"),
      dz(2, "M", "Describe the measurement procedure in detail.", "測定手続きを詳しく記述する。"),
      dz(3, "M", "Define the object of measurement, the universes involved and the facets (raters, tasks, occasions…).", "測定対象、関係する全域、相（評定者、課題、機会…）を定義する。"),
      dz(4, "M/R", "Describe each G and D study design (crossed/nested, balanced or not), with diagrams.", "各 G 研究・D 研究の計画（交差・入れ子、釣り合いの有無）を図とともに記述する。"),
      dz(6, "R", "Report summary statistics and variance components for every facet and interaction.", "すべての相と交互作用の記述統計と分散成分を報告する。"),
      dz(8, "R", "Tabulate and discuss G-study variance components.", "G 研究の分散成分を表にまとめ、論じる。"),
      dz(10, "R/D", "Report D-study error variances and generalizability (Eρ²) and dependability (Φ) coefficients.", "D 研究の誤差分散と、一般化可能性係数（Eρ²）・信頼可能性係数（Φ）を報告する。"),
      dz(11, "D", "Discuss practical implications, including the ideal measurement design.", "理想的な測定計画を含め、実践的な示唆を論じる。")),
    xref = list(
      c("Larson-Hall §12.5, pp. 255ff", "Mixed-effects models separate subject variance from residual error with REML. Variance components in G-theory are the same idea applied to facets of measurement.", "混合効果モデルは REML を用いて参加者の分散を残差から分ける。G 理論の分散成分は、同じ考え方を測定の相に適用したものである。"),
      c("App tab 3 (Data Box)", "Persons × occasions × variables is a G-study design: which facet carries the variance?", "人 × 機会 × 変数は G 研究の計画である。どの相が分散を担っているか。")),
    follow = list(
      c("For a speaking test, which facet contributes more error: raters or tasks? What would you change first?", "スピーキングテストでは、評定者と課題のどちらの相がより多くの誤差を生むか。まず何を変えるか。"),
      c("Is your decision relative (ranking, Eρ²) or absolute (pass/fail, Φ)? That is the psychometric vs. edumetric split again.", "あなたの判定は相対的（順位づけ、Eρ²）か、絶対的（合否、Φ）か。これもまた心理測定と教育測定の分かれ目である。")),
    code = c("library(lme4)", "m <- lmer(score ~ 1 + (1|person) + (1|rater) + (1|task) + (1|person:rater) + (1|person:task), data = long)",
             "VarCorr(m)       # G-study variance components (#6, #8)", "# D-study: divide error components by planned n_raters, n_tasks (#10)"),
    starters = list(
      I = c("Scores on [test] are used to [decision]; we therefore estimated how much they generalize across [raters, tasks].", "[テスト] の得点は [判定] に用いられるため、[評定者、課題] を通じて得点がどの程度一般化するかを推定した。"),
      M = c("A fully crossed p × r × t design ([n] persons, [k] raters, [m] tasks) was analyzed in [software].", "完全交差の p × r × t 計画（[n] 名、評定者 [k] 名、課題 [m] 個）を [ソフトウェア] で分析した。"),
      R = c("Persons accounted for [x]% of variance, the person × task interaction [y]%, and raters [z]%. With [k′] raters and [m′] tasks, Φ = [value].", "人は分散の [x]%、人 × 課題の交互作用は [y]%、評定者は [z]% を占めた。評定者 [k′] 名・課題 [m′] 個で Φ = [値] となる。"),
      D = c("Adding tasks improves dependability more than adding raters, so future administrations should [..].", "評定者を増やすよりも課題を増やすほうが信頼可能性が高まるため、今後の実施では [..] すべきである。"))
  ),

  es = list(
    en = "Effect sizes & confidence intervals", ja = "効果量と信頼区間", tab = "t2",
    rg = "Ch. 7, Cumming & Fidler, pp. 79–92 (table p. 80)",
    items = rbind(
      dz(1, "I", "Frame the research questions as estimation ('how much?'), not only significance testing.", "研究課題を有意性検定だけでなく推定（「どのくらいか」）として立てる。"),
      dz(2, "I", "Review prior work in terms of effect sizes, CIs and meta-analysis.", "先行研究を効果量・信頼区間・メタ分析の観点から概観する。"),
      dz(3, "I/M", "Justify the design in terms of how precisely it estimates the target effect.", "目標とする効果をどれだけ精密に推定できるかの観点から計画を正当化する。"),
      dz(4, "M", "Choose and operationalize dependent variables that will give good effect-size estimates.", "良い効果量の推定につながる従属変数を選び、操作的に定義する。"),
      dz(5, "R", "Report point estimates of the effect sizes.", "効果量の点推定値を報告する。"),
      dz(6, "R", "Report the precision of each effect with a confidence interval.", "各効果の精度を信頼区間で報告する。"),
      dz(7, "R/D", "Show results in figures with CIs wherever possible.", "可能な限り、信頼区間つきの図で結果を示す。"),
      dz(8, "D", "Interpret effect sizes substantively.", "効果量を実質的な意味で解釈する。"),
      dz(9, "D", "Interpret the confidence intervals substantively.", "信頼区間を実質的な意味で解釈する。"),
      dz(10, "D", "Discuss findings with meta-analytic thinking.", "メタ分析的な考え方で知見を論じる。")),
    xref = list(
      c("Plonsky (2015), Ch. 3, p. 23 & Ch. 4", "'Back-to-basics' on power, p values, descriptives and effect sizes in L2 research, and a practical guide to bootstrapping CIs.", "L2 研究における検定力・p 値・記述統計・効果量への「基本に立ち返る」アプローチと、ブートストラップによる信頼区間の実践ガイド。"),
      c("Larson-Hall §9.4, p. 174", "Robust comparisons with 20% trimmed means and a percentile bootstrap, following Wilcox. Report the robust effect and its CI.", "Wilcox にしたがった、20% トリム平均とパーセンタイル・ブートストラップによる頑健な比較。頑健な効果とその信頼区間を報告する。"),
      c("App tab 2 (Carver)", "The pre–post d depends on which items you keep: effect sizes inherit measurement decisions.", "事前・事後の d はどの項目を残すかで変わる：効果量は測定上の判断を引き継ぐ。")),
    follow = list(
      c("What effect size would matter for your learners or teachers, and is your CI narrow enough to tell?", "あなたの学習者や教員にとって意味のある効果量はどのくらいか。信頼区間はそれを判断できるほど狭いか。"),
      c("How does your effect compare with the L2 benchmarks in Plonsky & Oswald (2014)?", "あなたの効果は Plonsky & Oswald (2014) の L2 研究の基準と比べてどうか。"),
      c("If the CI includes both trivial and large effects, what can you honestly conclude?", "信頼区間がごく小さい効果と大きな効果の両方を含むなら、正直に結論できることは何か。")),
    code = c("effectsize::cohens_d(post ~ group, data = dat)", "effectsize::hedges_g(post, pre, paired = TRUE)",
             "boot::boot(...)                     # bootstrap CI (Plonsky Ch. 4)", "WRS2::yuen(score ~ group, data = dat)  # trimmed means (Larson-Hall §9.4)"),
    starters = list(
      I = c("We asked how large the effect of [treatment] on [outcome] is; prior studies report d between [..] and [..].", "[処遇] が [成果] に与える効果の大きさを問うた。先行研究は d = [..]〜[..] を報告している。"),
      M = c("With N = [n] per group, the expected 95% CI half-width for d is about [value].", "各群 N = [n] で、d の 95% 信頼区間の半幅は約 [値] と見込まれる。"),
      R = c("The [group] improved more (d = [value], 95% CI [..]; Figure [x]).", "[群] のほうが大きく向上した（d = [値], 95% CI [..]; 図 [x]）。"),
      D = c("An effect of this size corresponds to [practical meaning]; the interval is compatible with effects from [..] to [..].", "この大きさの効果は [実践的な意味] に相当する。区間は [..] から [..] までの効果と両立する。"))
  ),

  cor = list(
    en = "Correlation & association", ja = "相関と関連", tab = "t7",
    rg = "Ch. 5, Osborne, pp. 55–70 (table p. 56)",
    items = rbind(
      dz(2, "I", "State the goals and the correlational nature of the questions.", "目的と、研究課題が相関的であることを明示する。"),
      dz(5, "M", "Report (ideally a priori) power analyses that fit the sampling plan.", "抽出計画に合った（できれば事前の）検定力分析を報告する。"),
      dz(6, "M/R", "Use multilevel methods if the data are nested (e.g., students in classes).", "データが入れ子（例：クラス内の学生）なら、マルチレベルの方法を用いる。"),
      dz(7, "M/R", "Report reliability and factor structure; do not analyze variables with unacceptable reliability.", "信頼性と因子構造を報告する。信頼性が許容できない変数は分析しない。"),
      dz(8, "M/R", "Give descriptives: scale, mean, SD, skewness, kurtosis.", "記述統計（尺度、平均、SD、歪度、尖度）を示す。"),
      dz(11, "M/R", "Say how outliers were defined, found and handled.", "外れ値をどう定義・発見・処理したかを述べる。"),
      dz(13, "M/R", "Use alternative coefficients when Pearson's assumptions are violated.", "ピアソンの仮定が満たされないときは別の係数を用いる。"),
      dz(14, "R", "Correct for many zero-order tests, or combine them into one multivariate analysis.", "多数の単相関の検定を補正するか、一つの多変量解析にまとめる。"),
      dz(15, "R/D", "Use and interpret partial and semipartial correlations correctly.", "偏相関・部分相関を適切に用い、正しく解釈する。"),
      dz(18, "R/D", "Let effect sizes, not p values, drive the narrative.", "p 値ではなく効果量で議論を導く。"),
      dz(19, "R/D", "Graph curvilinear relations or interactions.", "曲線的な関係や交互作用は図で示す。"),
      dz(20, "R/D", "Avoid causal claims from correlations.", "相関から因果を主張しない。")),
    xref = list(
      c("Larson-Hall §6.3.1, p. 73 & §6.5, pp. 77–78", "Robust correlation, and a partial-correlation example where an age–aptitude link vanishes once age is controlled. Compare desiderata 13 and 15.", "頑健な相関と、年齢を統制すると年齢と適性の関連が消える偏相関の例。望ましい要件 13・15 と比べよう。"),
      c("Larson-Hall Appendix B, p. 306", "Benjamini–Hochberg FDR for many correlations (desideratum 14).", "多数の相関に対する Benjamini–Hochberg の FDR（望ましい要件 14）。"),
      c("App tab 7 (Nomological net)", "Each link in the network is a correlation that needs a CI and a reliability check.", "ネットワークの各つながりは、信頼区間と信頼性の確認を必要とする相関である。")),
    follow = list(
      c("Are your students nested in classes or schools? If so, what is the ICC, and does a single-level r mislead?", "学生はクラスや学校に入れ子になっているか。そうなら ICC はいくつで、単一レベルの r は誤解を招かないか。"),
      c("Given the reliabilities of both measures, what is the maximum correlation you could observe?", "両方の測定の信頼性を考えると、観測しうる最大の相関はいくつか。"),
      c("How many correlations did you test, and how did you control false discoveries?", "いくつの相関を検定し、偽発見をどう制御したか。")),
    code = c("cor.test(x, y, method = 'spearman')", "psych::corr.test(dat, adjust = 'BH')   # FDR (Larson-Hall App. B)",
             "ppcor::pcor(dat[, c('age','LOR','aptitude')])  # partial r (Larson-Hall §6.5)", "x_rel <- .80; y_rel <- .70; sqrt(x_rel * y_rel)  # ceiling on r"),
    starters = list(
      I = c("We examined how strongly [X] relates to [Y] in [population], without implying causation.", "[母集団] において [X] と [Y] がどの程度強く関連するかを検討した。因果を含意するものではない。"),
      M = c("A sample of [n] gave [x]% power to detect r = [value]. Both measures showed adequate reliability (α = [..], [..]).", "[n] 名の標本で r = [値] を検出する検定力は [x]% であった。両測定とも信頼性は十分であった（α = [..], [..]）。"),
      R = c("[X] and [Y] correlated r = [value] (95% CI [..]); controlling for [Z], pr = [value]. p values were adjusted by [method].", "[X] と [Y] の相関は r = [値]（95% CI [..]）、[Z] を統制した偏相関は pr = [値] であった。p 値は [方法] で調整した。"),
      D = c("The association is [size]; experimental work is needed to test whether [X] influences [Y].", "関連の大きさは [大きさ] である。[X] が [Y] に影響するかを検証するには実験的研究が必要である。"))
  ),

  power = list(
    en = "Power analysis", ja = "検定力分析", tab = "t8",
    rg = "Ch. 24, Murphy, pp. 329–336 (table p. 330)",
    items = rbind(
      dz(1, "I/M", "Define the hypotheses (including alternatives) and choose the analysis.", "仮説（対立仮説を含む）を定義し、分析法を選ぶ。"),
      dz(2, "I/M", "Examine the three drivers of power: effect size, sensitivity of the design, and decision criteria (α).", "検定力を決める三要素（効果量、計画の感度、判定基準 α）を検討する。"),
      dz(3, "M", "Estimate power, determine the required sample size, and evaluate the decision criteria.", "検定力を推定し、必要なサンプルサイズを決め、判定基準を評価する。"),
      dz(4, "M/R", "Report the power analysis.", "検定力分析の結果を報告する。"),
      dz(5, "D", "Use power when evaluating prior research and planning future studies.", "先行研究の評価と今後の研究計画に検定力を活かす。")),
    xref = list(
      c("Plonsky (2015), Ch. 3, p. 23", "Power in L2 research is typically low; plan with field-specific effect-size benchmarks.", "L2 研究の検定力は一般に低い。分野固有の効果量の基準で計画する。"),
      c("Larson-Hall §3.5, p. 56", "Listwise deletion silently lowers power; plan for missing data.", "リストワイズ削除は気づかないうちに検定力を下げる。欠測を見込んで計画する。"),
      c("Seaworthy? item S2", "Low power is a statistical-conclusion validity threat.", "低い検定力は統計的結論の妥当性への脅威である。")),
    follow = list(
      c("Where did your target effect size come from: a pilot, a meta-analysis, or the smallest effect that would matter?", "目標の効果量はどこから来たか：予備調査、メタ分析、それとも意味のある最小の効果か。"),
      c("With four students in a seminar, what kind of study is realistic, and what should you report instead of p values?", "ゼミの学生が 4 人なら、どんな研究が現実的か。p 値の代わりに何を報告すべきか。")),
    code = c("pwr::pwr.t.test(d = .5, power = .80, sig.level = .05)", "pwr::pwr.r.test(r = .30, power = .80)", "# simulation-based power for mixed/SEM models: simr, simsem"),
    starters = list(
      I = c("We expected an effect of about [size], based on [source].", "[根拠] にもとづき、約 [大きさ] の効果を予測した。"),
      M = c("To detect [effect] with [power]% power at α = [..], [n] participants were required; we recruited [n′].", "α = [..] で [効果] を検定力 [power]% で検出するには [n] 名が必要であり、[n′] 名を募集した。"),
      R = c("The achieved sample of [n] gives [x]% power for the target effect.", "得られた [n] 名の標本は、目標の効果に対して [x]% の検定力をもつ。"),
      D = c("Null results should be read in light of [power]% power; a replication with [n] would [..].", "有意でない結果は検定力 [power]% に照らして読むべきである。[n] 名での追試は [..]。"))
  ),

  inv = list(
    en = "Multisample SEM & measurement invariance", ja = "多母集団 SEM と測定不変性", tab = "t5",
    rg = "Ch. 29, Lomax, pp. 385–396 (table p. 386)",
    items = rbind(
      dz(1, "I", "Justify the theoretical model and its latent factors.", "理論モデルとその潜在因子を正当化する。"),
      dz(2, "I", "Show path diagrams of the models tested.", "検証するモデルのパス図を示す。"),
      dz(3, "M", "Describe each population and sample, with sampling method and size.", "各母集団と標本を、抽出方法とサイズとともに記述する。"),
      dz(4, "M", "Describe the indicators (scales, reliability, validity).", "指標（尺度、信頼性、妥当性）を記述する。"),
      dz(7, "M/R", "Give correlations, means and SDs for each group; ideally share the raw data.", "各群の相関・平均・SD を示し、可能なら生データを共有する。"),
      dz(10, "R", "Report global fit for each model and χ² difference tests between nested models.", "各モデルの全体的適合度と、入れ子モデル間の χ² 差の検定を報告する。"),
      dz(12, "R", "Test a sequence of increasingly constrained models to check invariance across groups.", "制約を段階的に強めたモデルの系列を検定し、集団間の不変性を確認する。"),
      dz(13, "R", "If comparing latent means, report them with effect sizes.", "潜在平均を比較するなら、効果量とともに報告する。"),
      dz(14, "D", "Discuss what the (non)invariance means for the theory.", "不変性（または非不変性）が理論にとって何を意味するかを論じる。")),
    xref = list(
      c("Plonsky (2015), Ch. 10, Schoonen", "SEM in L2 research; multigroup models for comparing learner groups.", "L2 研究における SEM。学習者集団を比較する多母集団モデル。"),
      c("App tab 5 (DIF across language versions)", "Item-level view of the same problem: a JP item with shifted difficulty breaks scalar invariance.", "同じ問題を項目レベルで見る：困難度のずれた日本語版の項目はスカラー不変性を崩す。"),
      c("Seaworthy? item A6", "Using a translated scale without invariance evidence is an assessment-use threat.", "不変性の証拠なしに翻訳尺度を使うことは、評価の利用に対する脅威である。")),
    follow = list(
      c("Did you reach configural, metric and scalar invariance before comparing Japanese and international means?", "日本人と国際的な標本の平均を比べる前に、配置・計量・スカラー不変性に到達したか。"),
      c("If only partial invariance holds, which items were freed, and is that substantively meaningful (tab 10, Ch. 9: language and thought)?", "部分的な不変性しか成り立たないなら、どの項目を自由にしたか。それは実質的に意味があるか（タブ 10、第 9 章：言語と思考）。")),
    code = c("library(lavaan)", "conf <- cfa(m, dat, group = 'country')",
             "metr <- cfa(m, dat, group = 'country', group.equal = 'loadings')",
             "scal <- cfa(m, dat, group = 'country', group.equal = c('loadings','intercepts'))",
             "lavTestLRT(conf, metr, scal)     # #10, #12"),
    starters = list(
      I = c("Comparing [construct] across [groups] requires that [instrument] measures it the same way in each group.", "[集団] 間で [構成概念] を比較するには、[測定具] が各集団で同じように測定していることが必要である。"),
      M = c("We tested configural, metric and scalar invariance in [software] ([estimator]), judging changes with Δχ² and ΔCFI ≤ .01.", "[ソフトウェア]（[推定法]）で配置・計量・スカラー不変性を検定し、変化は Δχ² と ΔCFI ≤ .01 で判断した。"),
      R = c("Metric invariance held (ΔCFI = [..]); scalar invariance required freeing [item], after which the latent mean difference was d = [value].", "計量不変性は成り立った（ΔCFI = [..]）。スカラー不変性には [項目] を自由にする必要があり、その後の潜在平均差は d = [値] であった。"),
      D = c("The non-invariant item [item] may reflect [cultural/linguistic reason].", "非不変の項目 [項目] は [文化的・言語的理由] を反映している可能性がある。"))
  ),

  mlm = list(
    en = "Multilevel / hierarchical linear models", ja = "多層モデル（階層線形モデル）", tab = "t12",
    rg = "Ch. 10, McCoach, pp. 123–140 (table p. 124)",
    items = rbind(
      dz(1, "I", "The model and its variables follow from the theory and the research questions.", "モデルと変数が理論と研究課題から導かれている。"),
      dz(2, "M/R", "Justify including or excluding each random effect, theoretically and empirically; keep the structure realistic yet parsimonious.", "各ランダム効果を含める・除く理由を理論的にも実証的にも示す。構造は現実的かつ簡潔に保つ。"),
      dz(3, "M", "Present the model, ideally as equations, so readers can see the fixed and random effects at each level.", "各レベルの固定効果とランダム効果がわかるよう、できれば式でモデルを示す。"),
      dz(4, "M", "Give the sample size at each level and show it suffices; describe sampling and any weighting.", "各レベルの標本サイズを示し、十分であることを示す。抽出法と重みづけを記述する。"),
      dz(5, "M", "Describe and justify the measurement of the outcome and all predictors, with reliability and validity evidence.", "結果変数とすべての予測変数の測定を、信頼性と妥当性の証拠とともに記述し正当化する。"),
      dz(6, "M", "Describe and justify the scaling and centering of predictors and the coding of categorical variables, and what centering implies for interpretation.", "予測変数の尺度化と中心化、カテゴリ変数のコーディングを記述・正当化し、中心化が解釈に与える意味を述べる。"),
      dz(7, "M/R", "Report missing data at every level and how it was handled; higher-level units with missing data drop out by default.", "各レベルの欠測とその扱いを報告する。上位レベルの単位は欠測があると既定で分析から外れる。"),
      dz(9, "M/R", "Name the software and the estimation method (REML or ML), and justify the choice.", "ソフトウェアと推定法（REML か ML）を明記し、その選択を正当化する。"),
      dz(10, "M/R", "Describe and check assumptions: normality, outliers, multicollinearity, variance homogeneity, residual diagnostics.", "仮定を記述し確認する：正規性、外れ値、多重共線性、分散の等質性、残差の診断。"),
      dz(13, "R", "Report and interpret the ICC from the unconditional model.", "無条件モデルの ICC を報告し解釈する。"),
      dz(14, "M/R", "Describe the sequence of models: unconditional, random coefficients (lower-level predictors), and full model.", "モデルの系列を記述する：無条件モデル、ランダム係数モデル（下位レベルの予測変数）、完全モデル。"),
      dz(15, "R", "Tabulate both fixed-effect estimates and variance components.", "固定効果の推定値と分散成分の両方を表にする。"),
      dz(16, "R", "Report deviance, AIC and BIC for every model; compare nested models with the likelihood-ratio (χ² difference) test.", "すべてのモデルの逸脱度、AIC、BIC を報告し、入れ子のモデルは尤度比（χ² 差）検定で比較する。"),
      dz(19, "D", "Match causal claims to the strength of the design, not the sophistication of the model.", "因果的な主張は、モデルの高度さではなくデザインの強さに合わせる。")),
    xref = list(
      c("Meteyard & Davies (2020), Table 7", "The 16-item reporting checklist built into tab 12; its items 6, 9–14 overlap McCoach #2, #3, #14–16.",
        "タブ 12 に組み込んだ 16 項目の報告チェックリスト。項目 6、9〜14 は McCoach の #2、#3、#14〜16 と重なる。"),
      c("Larson-Hall §12.5, pp. 253–271", "Mixed-effects models in R with nlme: fixed vs. random effects (Table 12.1, p. 256), ML vs. REML for model comparison (p. 263), checking assumptions (§12.5.6) and reporting (§12.5.7).",
        "nlme による R での混合効果モデル：固定効果と変量効果（表 12.1、p. 256）、モデル比較のための ML と REML（p. 263）、仮定の確認（§12.5.6）と報告（§12.5.7）。"),
      c("Plonsky (2015), Ch. 8, Cunnings & Finlayson, p. 159", "Mixed-effects modeling in second language research: crossed participants and items, and the random-effects structure debate.",
        "第二言語研究における混合効果モデル：参加者と項目の交差、ランダム効果の構造をめぐる議論。")),
    follow = list(
      c("What is your effective N once the ICC and cluster size are taken into account? Would your study still be powered?", "ICC とクラスターサイズを考慮すると実効的な N はいくつか。それでも十分な検定力があるか。"),
      c("Is your key predictor a level-1 or a level-2 variable? If it is assigned to whole classes, how many classes, not students, do you have?", "主要な予測変数はレベル 1 か、レベル 2 か。クラス全体に割り当てたものなら、生徒ではなくクラスはいくつあるか。"),
      c("Did you separate within- from between-group effects? Which one answers your research question?", "集団内と集団間の効果を分けたか。研究課題に答えるのはどちらか。"),
      c("Which random slopes does the design justify, and what did you do when the maximal model failed to converge?", "デザインが正当化するランダム傾きはどれか。最大モデルが収束しなかったとき、どうしたか。"),
      c("Are learners and items crossed? If so, did you include random effects for items?", "学習者と項目は交差しているか。そうなら、項目のランダム効果を入れたか。")),
    code = c("m0 <- lmer(y ~ 1 + (1 | class), d, REML = FALSE); performance::icc(m0)   # #13",
             "d$x_cwc <- d$x - ave(d$x, d$class)                                       # #6 centering",
             "m3 <- lmer(y ~ x_cwc + x_mean + w + (1 + x_cwc | class), d, REML = FALSE)",
             "anova(m0, m3)                                                             # #16 LRT",
             "performance::r2_nakagawa(m3); performance::check_model(m3)               # #10"),
    starters = list(
      I = c("Because [learners] are nested in [classes], we expect [outcome] to vary between [classes] as well as within them.", "[学習者] は [クラス] に入れ子になっているため、[結果変数] は [クラス] 内だけでなく [クラス] 間でも変動すると予想される。"),
      M = c("We fitted linear mixed-effects models in [software] with [N] observations in [J] [classes], building from an unconditional model to [full model], compared by LRT under ML.", "[ソフトウェア] で線形混合効果モデルを当てはめた。[J] の [クラス] における [N] 観測について、無条件モデルから [完全モデル] まで構築し、ML の下で LRT により比較した。"),
      R = c("The ICC was [value]; [predictor] predicted [outcome] within [classes] (γ = [..]), and the slope varied across [classes] (τ11 = [..]).", "ICC は [値] であった。[予測変数] は [クラス] 内で [結果変数] を予測し（γ = [..]）、その傾きは [クラス] 間で変動した（τ11 = [..]）。"),
      D = c("Because [W] was not randomly assigned to [classes], the cross-level interaction is associational.", "[W] は [クラス] に無作為に割り当てられたわけではないので、クロスレベル交互作用は関連を示すにすぎない。"))
  )
)

desid_choices <- function() setNames(names(desid), Lc(vapply(desid, `[[`, "", "en"), vapply(desid, `[[`, "", "ja")))
sec_names <- list(I = c("Introduction", "序論"), M = c("Methods", "方法"), R = c("Results", "結果"), D = c("Discussion", "考察"))

# Compact "Reviewer's lens" box for embedding in method tabs
review_box <- function(key) {
  d <- desid[[key]]
  top <- head(d$items, 4)
  div(class = "review-box",
    div(class = "kicker", L("Reviewer's lens", "査読者の視点")),
    P(paste0("Hancock & Mueller (2010), ", d$rg, ". A few of the chapter's desiderata, paraphrased:"),
      paste0("Hancock & Mueller (2010)、", d$rg, "。この章の望ましい要件の一部（要約）："), cls = "small-note"),
    tags$ul(lapply(seq_len(nrow(top)), function(i) tags$li(span(class = "threat-code", paste0("#", top$no[i])), L(top$en[i], top$ja[i])))),
    tags$ul(class = "xref-list", lapply(d$xref[seq_len(min(2, length(d$xref)))], function(x) tags$li(tags$b(x[1]), " — ", L(x[2], x[3])))),
    tags$a(href = "#", onclick = sprintf("PP.go('t11'); setTimeout(function(){ var s=document.getElementById('dz_method'); if(s){ s.value='%s'; s.dispatchEvent(new Event('change')); } }, 400); return false;", key),
           L("Open the full checklist and write-up builder →", "チェックリスト全体と執筆ビルダーを開く →")))
}
