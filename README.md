# Psychometric Planetarium 心理測定プラネタリウム

A companion for the graduate seminars **Basic / Advanced Study in Academic Ability and Competency Design** (学力・コンピテンシーデザイン基礎研究・発展研究, WNB23504 / WNB24054) at Hiroshima University. It connects three things: the indices used to describe Japanese education, the difference between educational (edumetric) and psychometric measurement, and the 3D models psychometricians use to think about constructs, items, persons and occasions. It also includes **Seaworthy? (耐航性チェック)**, a checklist of threats to validity.

Everything is bilingual in plain English and Japanese. The **EN / EN+日 / 日本語** switch at the top right shows English, both, or Japanese; each browser remembers the choice.

**▶ Open the app:** https://russell-kabir.github.io/psychometric-planetarium/

The app runs entirely in your browser, so there is nothing to install and no data leave the page. The first visit takes 10–30 seconds to load.

## Tabs
| # | Tab | What students do |
|---|-----|------------------|
| 1 | Japan indicators 日本の指標 | Explore nine indices from the Week 2 lecture (access, equality, progress, wellbeing). Each has a "measurement lens": the construct it is read as, its denominator, its validity threats, and how it could be measured better. Also a 3D pathway ribbon (gender × pathway × year), a 3D indicator-quality cube to re-rate, a reform timeline, and a **click-through MEXT Course of Study (Foreign Languages) timeline**, 1947 to the current revision deliberations. Each of 13 stops gives the key changes, what they mean for measurement, a discussion question, sources, and a provisional 0–3 alignment profile against the CEFR / CEFR Companion Volume, the four OECD PISA 2018 Global Competence dimensions, the OECD Learning Compass 2030 and UNESCO GCED (the ratings are discussion starters, meant to be challenged) |
| 2 | Edu vs Psych 教育測定と心理測定 | Carver's two dimensions of tests: keep items for ranking vs. for detecting learning, then compare α and pre–post d. A hensachi calculator contrasts norm- and criterion-referenced scores |
| 3 | Data Box データボックス | **A Theory of Data** (Revelle ch. 2): Coombs' 3 × 2 × 2 grid with a worked example per cell (chess round robin, speed dating, Thurstone vegetables, MDS of US cities, Guttman/high jump, single-peaked attitudes, unfolding) and scale types (Mohs, Beaufort, temperature, Thurstone, logit). Cattell's persons × variables × occasions cube; pick R/Q/P/O/S/T and the slice lights up with its correlation matrix. Includes **From the box to Σ = ΛΦΛ′ + Θ**: a six-step companion to the class worksheet (slice → z-scores → R = Z′Z/n as averaged products → loading sliders and least-squares fit → residuals and df → between- vs within-person slices of a simulated box, i.e. ergodicity) |
| 3b | Matrix lab 行列ラボ | **Matrix basics** in seven steps with Revelle's Appendix E numbers (vectors, inner and outer products, mean and variance with a ones vector, cbind/rbind/transpose, covariance → correlation, identity, inverse and multicollinearity), then A 2 × 2 matrix as a machine that moves arrows (sweep v and see where Av only stretches: eigenvectors and eigenvalues; data cloud for correlation matrices); matrix multiplication cell by cell with the worksheet products (C1, Z′Z/n, λλ′, ΛΦΛ′); a correlation matrix rebuilt from λvv′ layers, contrasting components with ΛΦΛ′ + Θ |
| 4 | Factor space 因子空間 | Items as vectors on the unit sphere, varimax/promax, scree vs. parallel analysis, α and ω, psych/lavaan code |
| 5 | IRT 項目反応理論 | **Ring the bell** (DeVellis's carnival strength tester): difficulty, discrimination and false positives as bell height, ring clarity and a loose bell; ICC built from simulated swings; classical p vs b; where to hang five bells (test information). Compensatory and non-compensatory MIRT surfaces, item/test information, DIF between English and Japanese versions |
| 6 | Construct span 構成概念の幅 | Exact bandwidth–fidelity surfaces: α vs. validity against broad and narrow criteria as span and depth change |
| 7 | Nomological net 法則定立ネットワーク | 3D network (FLCA, GJT, AUT presets) with expected vs. observed r and confidence intervals; MTMM matrix with Campbell–Fiske checks; MDS map (metric/nonmetric, 2D/3D, stress, Shepard plot) of the MTMM matrix, a simulated L2 vowel-perception example, or a pasted matrix; **Dialect space**: vowel spaces and an MDS of dialects, with speaker normalization (simulated demo, or load your own SPADE vowel file) |
| 8 | Seaworthy? 耐航性チェック | Tick threats to construct, statistical-conclusion, internal and external validity (Seaboat items), plus educational assessment-use threats. Rate each validity 1–7, see the hull, and download a report in EN, JA or both |
| 9 | Validation 妥当化 | **Noise audit** (Kahneman, Sibony & Sunstein, *Noise*): essay raters with bias, level, pattern and occasion noise, decision hygiene, averaging k raters, G-theory G/Φ. **Campbell's law & washback**: scores rise while skill and validity fall as stakes rise. Youden sub-tab adds a base-rate icon array and signal detection (d′, c). Validity-argument builder from Boateng et al.'s 9 steps and Isaacs's validity types, the makeup-assignment questions, and a 10-item "which validity is it?" quiz Includes **Cut-scores & Youden's J**: simulated FLCA-screen, placement-test and well-being-screen scenarios (or your own CSV) with score distributions, ROC/AUC, J at every cut-off, a confusion matrix, PPV/NPV at a chosen prevalence, a cost-weighted optimum, a bootstrap CI for the cut-off, a fresh-sample or split-half check of optimism, and pROC/cutpointr code (checked against pROC) |
| 10 | Psycholinguistics 心理言語学 | Steinberg & Sciarini chapters mapped to constructs and threats; a critical-period surface in the style of Hartshorne et al. (2018) |
| 11 | Desiderata 査読チェック | **Forking paths & GRIM** (*Science Fictions*): false-positive simulator, multiverse/specification curve, GRIM calculator. **Data hygiene & statcheck** (*Humble Pi*): spot eight planted spreadsheet errors; recompute p from t/F/r/χ²/z. Reviewer's checklists for 11 methods (IRT, MDS, EFA, CFA, MTMM, reliability/validity, interrater, G-theory, effect sizes, correlation, power, invariance), paraphrased from Hancock & Mueller (2010), with Larson-Hall (2010) and Plonsky (2015) cross-references, follow-up questions, R code, and a write-up builder (author draft or reviewer memo, downloadable). "Reviewer's lens" boxes also appear in the Factor space, IRT, MTMM, MDS and Dialect tabs |
| 12 | Multilevel 多層モデル | **Simpson's paradox**: pass rates on two exam levels reverse when pooled (Berkeley 1973). MLM/HLM for clustered educational and (applied) linguistics data. Three simulated scenarios: Japanese EFL speaking scores (FLCA within intact classes, teacher English use at level 2); Hox-style popularity data; weekly SEIC across an 8-week course. Or upload your own long-format CSV. Sub-tabs: a pooling stepper after Freeman's visual introduction (complete, none, random intercepts, random slopes, both, then a shrinkage plot); ICC and design effect, with the actual Type I error of ignoring clustering; centering (within, between and contextual effects); a 3D cross-level surface; a model ladder M0–M5 (ML/REML, LRT with boundary correction, AIC/BIC, Nakagawa R², equations, lme4 and nlme code, residual checks); and the Meteyard & Davies (2020) Table 7 reporting checklist plus McCoach's desiderata, with an auto-drafted write-up and R script, report and data downloads. Fitted with `nlme` so it runs in the browser |
| 13 | Causal reasoning 因果推論 | **Regression to the mean**: selecting the most anxious students for a workshop, reliability, and a randomized control group. **Experimental tradeoffs** (Diamond, 1986, Table 1.1): laboratory, field, natural trajectory and natural snapshot experiments on eight axes, with ecology and language-education examples and a which-type-is-this-study exercise. **DAG lab**: five scenarios (FLCA × speaking self-efficacy, juku/SES confounding, study-abroad mediation, a selective-programme collider, M-bias). It lists every path from X to Y, marks it open or blocked under your adjustment set, applies the back-door criterion, finds the minimal valid set, and simulates data to compare regression estimates with the true effect; dagitty code included. **Bradford Hill**: the nine viewpoints with editable provisional ratings for four education claims, a radar chart, and the evidence or design that speaks to each. **CLPM vs within-person**: a simulated FLCA/S-SE panel showing spurious cross-lagged effects from correlated stable traits, a person-mean-centred (RI-CLPM logic) comparison, and lavaan RI-CLPM code. **Granger causality**: one learner's diary, F-tests in both directions, and a hidden driver that creates Granger causality without a causal link. **Monty Hall**: a playable game, simulations for 3–10 doors and the random-host "Monty Fall" variant, framed as a collider |
| 14 | Concepts 概念 | **Glossary** of 29 bilingual entries, searchable and filterable: philosophy (Lakatos, Foucault's episteme, the Kuhn cycle, Plato's Forms and the cave, Socratic definition, Wittgenstein's family resemblance, Bronfenbrenner), methods (scales of measurement, operational definitions, validity types and validation, Messick, Meehl, Cronbach, Campbell & Fiske, construct span, nomological networks, DAGs, confounders/mediators/colliders, CLPM, Bradford Hill, Granger, Monty Hall, SES, levels of analysis) and well-being (Ryff, Keyes, MIDUS/MIDJA). Each entry says why it matters for measurement and links to the relevant tabs and sources (SEP, DOIs). **Variable types**: a Stevens NOIR quiz on L2/education variables and a demo of how the spacing of ordinal categories can reverse group means. **Levels of analysis**: a clickable Bronfenbrenner diagram with measurement implications, and a level-by-level table for Japanese EFL research. **Well-being**: Keyes' flourishing/languishing rule on 14 facets, the dual-continua plot, and MIDUS × MIDJA notes |
| – | Readings 文献 | Both 2026 syllabi plus core measurement texts, each with Scholar, DOI and open links |

## Run it in R instead
```r
install.packages(c("shiny", "bslib", "plotly"))
shiny::runGitHub("psychometric-planetarium", "russell-kabir", subdir = "app")
```

## Files
| | |
|---|---|
| `app/app.R` | UI and server for all tabs |
| `app/R/i18n.R` | Bilingual helpers: `L()`, `P()`, `LI()`, `Lc()` (same pattern as Seeing Research Design), radio/checkbox wrappers, and `make_tt()` for plot labels |
| `app/R/mds.R` | MDS map: MTMM-implied matrix, simulated vowel dissimilarities, paste parser, metric/nonmetric MDS with stress |
| `app/R/desiderata.R`, `app/R/desid_tab.R` | Paraphrased reviewer desiderata (with chapter, item and page numbers), cross-references, write-up builder |
| `app/R/dialect.R` | Dialect space: simulated dialect vowels, file loader, normalization, dialect MDS |
| `app/R/boxsigma.R` | Tab 3 sub-tab: worksheet numbers built in, R/P/Q slices, ΛΦΛ′ + Θ with ULS fit, residuals, ergodicity demo |
| `app/R/matrix.R` | Tab 3b: eigen intuition, multiplication cell by cell, eigen-decomposition of R |
| `app/R/coombs.R` | Tab 3 sub-tab: Coombs' theory of data with Revelle's examples and scale types |
| `app/R/matbasics.R` | Tab 3b sub-tab: matrix basics from Revelle's Appendix E |
| `app/R/bell.R` | Tab 5 sub-tab: DeVellis's carnival bell as an intuition for IRT item parameters |
| `app/R/diamond.R` | Tab 13 sub-tab: Diamond's experimental tradeoffs table with education examples |
| `app/R/noise.R`, `goodhart.R` | Tab 9 sub-tabs: rater noise audit; Campbell's law and washback |
| `app/R/forking.R`, `hygiene.R` | Tab 11 sub-tabs: forking paths, multiverse, GRIM; spreadsheet errors and statcheck |
| `app/R/simpson.R` | Tab 12 sub-tab: Simpson's paradox |
| `app/R/rtm.R` | Tab 13 sub-tab: regression to the mean |
| `app/R/youden.R` | Tab 9 sub-tab: ROC, AUC (Hanley–McNeil CI), Youden's J, cost-weighted cut-off, bootstrap and validation of the cut-off |
| `app/R/causal.R` | Tab 13: DAG engine (path enumeration, back-door criterion, minimal sets, simulation), Bradford Hill, CLPM, Granger, Monty Hall |
| `app/R/concepts.R` | Tab 14: glossary data and cards, variable types, Bronfenbrenner/levels, Keyes/Ryff well-being |
| `app/R/mlm.R` | Multilevel tab: simulator, pooling stepper, ICC/design effect, centering, 3D, model ladder, Meteyard & Davies checklist |
| `app/R/cos.R` | MEXT Course of Study timeline: 13 stops with sources, provisional alignment ratings, UI and server |
| `app/R/seaworthy.R` | Seaworthy? checklist: threat items (EN/JA), hull drawing, report builder |
| `app/R/data_japan.R` | Indicator values from the Week 2 slides and their bilingual measurement lenses |
| `app/R/readings.R` | Reading lists with links |
| `app/R/helpers.R` | Statistics and 3D helpers |
| `app/www/lang.js`, `app/www/style.css` | Language switch and styling (same design language as Seeing Research Design: Newsreader / IBM Plex, paper and teal) |
| `.github/workflows/deploy.yml` | Rebuilds and republishes the website whenever `main` changes |

## Notes on data and sources
* Indicator values come from the charts in the Week 2 lecture (Our World in Data; MEXT via nippon.com; NWEC *Gender Statistics of Japan at a Glance 2024*; Edogawa City). Printed values are used where a chart shows them; values read off line charts are approximate and marked in `data_japan.R`.
* The indicator-quality ratings are provisional starting points for class discussion.
* All other data are simulated in the browser. SPADE measures are **not** redistributed here: the UK Data Service lists the collection as open access but names no licence, so students download the vowel measures from the SPADE OSF repository themselves and load them into the Dialect space tab (cite Stuart-Smith, Sonderegger & Mielke, 2024, doi:10.5255/UKDA-SN-854959).
* The desiderata checklists paraphrase, rather than reproduce, the tables in Hancock & Mueller (2010); item numbers and page references point students to the book.

## Credits
* Seaworthy? threat items C1–E6 are from **Seaboat** by Sarah R. Schiavone, Simine Vazire and Kimberly Quinn ([seaboat.io](https://www.seaboat.io/), [source](https://github.com/schiavone1/seaboat)), MIT License; see `NOTICE.md`. Japanese translations and items A1–A8 are Kabir Lab additions.
* Data box, factor-space and psych workflows follow William Revelle's [Personality Project](https://www.personality-project.org/) and *Psychology 405: Psychometric Theory*.
* Validation steps follow Boateng et al. (2018), *Frontiers in Public Health, 6*, 149; validity types follow Isaacs (2025), *University of Sydney Journal of TESOL*.

Kabir Lab · Hiroshima University
