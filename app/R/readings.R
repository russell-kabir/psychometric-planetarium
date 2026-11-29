# Reading list -------------------------------------------------------------
# doi: only where the DOI is known; url: open/publisher page where known.
# Every entry also gets a Google Scholar search link, so each one has at least
# one working route. oa = TRUE marks items known to be free to read.

rd <- function(section, cite, title, doi = NA, url = NA, oa = NA, tabs = "") {
  data.frame(section = section, cite = cite, title = title, doi = doi, url = url,
             oa = oa, tabs = tabs, stringsAsFactors = FALSE)
}

readings <- rbind(
  # ---- Basic Study (WNB23504), 2026 syllabus ---------------------------------
  rd("Basic (WNB23504)", "UNESCO (2021). Reimagining our futures together: A new social contract for education. UNESCO.",
     "Reimagining our futures together: A new social contract for education", oa = TRUE, tabs = "Indicators"),
  rd("Basic (WNB23504)", "Heller, N. (2023, Feb 27). The end of the English major. The New Yorker.",
     "The end of the English major Heller New Yorker",
     url = "https://www.newyorker.com/magazine/2023/03/06/the-end-of-the-english-major"),
  rd("Basic (WNB23504)", "Christakis, E. (2017). Americans have given up on public schools. That's a mistake. The Atlantic.",
     "Americans have given up on public schools. That's a mistake"),
  rd("Basic (WNB23504)", "Hanford, E. (2018, Sept 10). Hard words: Why aren't kids being taught to read? APM Reports.",
     "Hard words: Why aren't kids being taught to read? Hanford APM Reports", oa = TRUE, tabs = "Psycholinguistics"),
  rd("Basic (WNB23504)", "Kikuchi, K., & Browne, C. (2009). English educational policy for high schools in Japan: Ideals vs. reality. RELC Journal, 40(2), 172–191.",
     "English educational policy for high schools in Japan: Ideals vs. reality", tabs = "Indicators"),
  rd("Basic (WNB23504)", "Sorensen, A. (2019). A history of shadow education in Japan and South Korea. English and English-American Literature, 54, 1–42.",
     "A history of shadow education in Japan and South Korea Sorensen", tabs = "Edu vs Psych (hensachi)"),
  rd("Basic (WNB23504)", "Morita, L. (2017). Why Japan needs English. Cogent Social Sciences, 3(1), 1399783.",
     "Why Japan needs English Morita", doi = "10.1080/23311886.2017.1399783", oa = TRUE),
  rd("Basic (WNB23504)", "Hofmeyr, A. S. (2023). Rethinking the concept of global human resources in the Japanese higher education context. Asia Pacific Journal of Education, 43(1), 62–78.",
     "Rethinking the concept of global human resources in the Japanese higher education context"),
  rd("Basic (WNB23504)", "Steele, D., & Zhang, R. (2016). Enhancement of teacher training: Key to improvement of English education in Japan. Procedia – Social and Behavioral Sciences, 217, 16–25.",
     "Enhancement of teacher training: Key to improvement of English education in Japan", oa = TRUE),
  rd("Basic (WNB23504)", "Irie, K. (2021). Self-efficacy. In The Routledge handbook of the psychology of language learning and teaching (pp. 100–111). Routledge.",
     "Irie self-efficacy Routledge handbook psychology of language learning and teaching", tabs = "Nomological network"),
  rd("Basic (WNB23504)", "Colvin, R. L., & Edwards, V. (2018). Teaching for global competence in a rapidly changing world. OECD/Asia Society.",
     "Teaching for global competence in a rapidly changing world", oa = TRUE),
  rd("Basic (WNB23504)", "Moeller, A. K., & Yu, F. (2015). NCSSFL-ACTFL can-do statements: An effective tool for improving language learning within and outside the classroom.",
     "NCSSFL-ACTFL can-do statements: An effective tool for improving language learning", oa = TRUE, tabs = "Edu vs Psych"),
  rd("Basic (WNB23504)", "Savignon, S. J. (2001). Communicative language teaching for the twenty-first century. In M. Celce-Murcia (Ed.), Teaching English as a second or foreign language (3rd ed.).",
     "Communicative language teaching for the twenty-first century Savignon"),
  rd("Basic (WNB23504)", "Deardorff, D. K. (2006). Identification and assessment of intercultural competence as a student outcome of internationalization. Journal of Studies in International Education, 10(3), 241–266.",
     "Identification and assessment of intercultural competence as a student outcome of internationalization",
     doi = "10.1177/1028315306287002", tabs = "Construct span"),
  rd("Basic (WNB23504)", "Guo, J., Tang, X., Marsh, H. W., et al. (2022). The roles of social–emotional skills in students' academic and life success: A multi-informant and multicohort perspective. Journal of Personality and Social Psychology.",
     "The roles of social-emotional skills in students' academic and life success: A multi-informant and multicohort perspective",
     tabs = "MTMM"),
  rd("Basic (WNB23504)", "Santos, D., & Primi, R. (2014). Social and emotional development and school learning: A measurement proposal in support of public policy. Instituto Ayrton Senna.",
     "Social and emotional development and school learning: A measurement proposal in support of public policy", oa = TRUE),
  rd("Basic (WNB23504)", "Skinner, E. A., Kindermann, T. A., Vollet, J. W., & Rickert, N. P. (2023). Motivation in the wild. In Bong, Reeve, & Kim (Eds.), Motivation science. Oxford University Press.",
     "Motivation in the wild: Capturing the complex social ecologies of academic motivation", tabs = "Data Box"),
  # ---- Advanced Study (WNB24054), 2026 syllabus / your reading list ------------
  rd("Advanced (WNB24054)", "Gervais, J. (2016). The operational definition of competency-based education. The Journal of Competency-Based Education, 1(2), 98–106.",
     "The operational definition of competency-based education", doi = "10.1002/cbe2.1011", tabs = "Edu vs Psych"),
  rd("Advanced (WNB24054)", "UNESCO (2020). Global education monitoring report 2020: Inclusion and education: All means all. UNESCO.",
     "Global education monitoring report 2020 Inclusion and education All means all", oa = TRUE, tabs = "Indicators"),
  rd("Advanced (WNB24054)", "Yamanaka, S., & Suzuki, K. H. (2020). Japanese education reform towards twenty-first century education. In F. Reimers (Ed.), Audacious education purposes (pp. 81–103). Springer.",
     "Japanese education reform towards twenty-first century education Yamanaka Suzuki",
     url = "https://link.springer.com/book/10.1007/978-3-030-41882-3", oa = TRUE, tabs = "Indicators (timeline)"),
  rd("Advanced (WNB24054)", "Ryff, C. D., Miyamoto, Y., Boylan, J. M., et al. (2015). Culture, inequality, and health: Evidence from the MIDUS and MIDJA comparison. Culture and Brain, 3, 1–20.",
     "Culture, inequality, and health: evidence from the MIDUS and MIDJA comparison", oa = TRUE, tabs = "Indicators; MTMM"),
  rd("Advanced (WNB24054)", "Hartshorne, J. K., Tenenbaum, J. B., & Pinker, S. (2018). A critical period for second language acquisition: Evidence from 2/3 million English speakers. Cognition, 177, 263–277.",
     "A critical period for second language acquisition: Evidence from 2/3 million English speakers",
     doi = "10.1016/j.cognition.2018.04.007", oa = TRUE, tabs = "Psycholinguistics (critical period)"),
  rd("Advanced (WNB24054)", "Swann, W. B., Jr., Chang-Schneider, C., & Larsen McClarty, K. (2007). Do people's self-views matter? Self-concept and self-esteem in everyday life. American Psychologist, 62(2), 84–94.",
     "Do people's self-views matter? Self-concept and self-esteem in everyday life",
     doi = "10.1037/0003-066X.62.2.84", tabs = "Construct span (bandwidth–fidelity)"),
  rd("Advanced (WNB24054)", "Beaty, R. E., Benedek, M., Silvia, P. J., & Schacter, D. L. (2016). Creative cognition and brain network dynamics. Trends in Cognitive Sciences, 20(2), 87–95.",
     "Creative cognition and brain network dynamics", doi = "10.1016/j.tics.2015.10.004", tabs = "Nomological network (AUT)"),
  rd("Advanced (WNB24054)", "Baghaei, S., Bagheri, M. S., & Yamini, M. (2020). Analysis of IELTS and TOEFL reading and listening tests in terms of revised Bloom's taxonomy. Cogent Education, 7(1), 1720939.",
     "Analysis of IELTS and TOEFL reading and listening tests in terms of revised Bloom's taxonomy",
     doi = "10.1080/2331186X.2020.1720939", oa = TRUE, tabs = "Construct span"),
  rd("Advanced (WNB24054)", "Molenda, M. (2015). In search of the elusive ADDIE model. Performance Improvement, 54(2), 40–42.",
     "In search of the elusive ADDIE model", doi = "10.1002/pfi.21461", tabs = "Validation workbench"),
  rd("Advanced (WNB24054)", "Suzuki, Y., Nakata, T., & DeKeyser, R. (2019). The desirable difficulty framework as a theoretical foundation for optimizing and researching second language practice. The Modern Language Journal, 103(3), 713–720.",
     "The desirable difficulty framework as a theoretical foundation for optimizing and researching second language practice",
     tabs = "IRT (difficulty)"),
  rd("Advanced (WNB24054)", "Carew, T. J., & Magsamen, S. H. (2010). Neuroscience and education: An ideal partnership for producing evidence-based solutions to guide 21st century learning. Neuron, 67(5), 685–688.",
     "Neuroscience and education: An ideal partnership for producing evidence-based solutions to guide 21st century learning",
     doi = "10.1016/j.neuron.2010.08.028", oa = TRUE),
  rd("Advanced (WNB24054)", "Camacho, M. (2016). David Kelley: From design to design thinking at Stanford and IDEO. She Ji, 2(1), 88–101.",
     "David Kelley: From design to design thinking at Stanford and IDEO",
     doi = "10.1016/j.sheji.2016.01.009", oa = TRUE),
  # ---- Course of Study timeline (tab 1) ---------------------------------------
  rd("Measurement core", "MEXT (2017/2018). Course of Study for Foreign Languages: Elementary, Lower and Upper Secondary (official English translations).",
     "MEXT Course of Study: Foreign Languages (English translations)", url = "https://www.mext.go.jp/a_menu/shotou/new-cs/1417513_00009.htm", oa = TRUE, tabs = "Indicators · CoS timeline"),
  rd("Measurement core", "OECD (2018). Preparing our youth for an inclusive and sustainable world: The OECD PISA global competence framework. OECD.",
     "The OECD PISA global competence framework", url = "https://www.oecd.org/en/topics/sub-issues/global-competence/pisa-2018-global-competence.html", oa = TRUE, tabs = "Indicators · CoS timeline"),
  rd("Measurement core", "Council of Europe (2020). Common European Framework of Reference for Languages: Learning, teaching, assessment – Companion volume. Council of Europe.",
     "CEFR Companion Volume", url = "https://www.coe.int/en/web/common-european-framework-reference-languages", oa = TRUE, tabs = "Indicators · CoS timeline"),
  rd("Measurement core", "Butler, Y. G., & Iino, M. (2005). Current Japanese reforms in English language education: The 2003 \"Action Plan\". Language Policy, 4(1), 25–45.",
     "Current Japanese reforms in English language education: The 2003 Action Plan", doi = "10.1007/s10993-004-6563-5", tabs = "Indicators · CoS timeline"),
  # ---- Measurement core for this app ----------------------------------------
  rd("Measurement core", "Isaacs, T. (2025). The ABCs of psychometric validity: A practical guide for English language teachers. University of Sydney Journal of TESOL, 137–162.",
     "The ABCs of psychometric validity: A practical guide for English language teachers",
     doi = "10.5281/zenodo.17590719", oa = TRUE, tabs = "Edu vs Psych; Validation"),
  rd("Measurement core", "Boateng, G. O., Neilands, T. B., Frongillo, E. A., Melgar-Quiñonez, H. R., & Young, S. L. (2018). Best practices for developing and validating scales for health, social, and behavioral research: A primer. Frontiers in Public Health, 6, 149.",
     "Best practices for developing and validating scales for health, social, and behavioral research: A primer",
     doi = "10.3389/fpubh.2018.00149",
     url = "https://www.frontiersin.org/journals/public-health/articles/10.3389/fpubh.2018.00149/full",
     oa = TRUE, tabs = "Validation workbench"),
  rd("Measurement core", "Revelle, W. (in prep.). An introduction to psychometric theory with applications in R. The Personality Project.",
     "Revelle introduction to psychometric theory with applications in R",
     url = "https://personality-project.org/r/book/", oa = TRUE, tabs = "Data Box; Factor space; IRT"),
  rd("Measurement core", "Revelle, W. (2025). Psychology 405: Psychometric theory (syllabus). Northwestern University.",
     "Revelle Psychology 405 psychometric theory syllabus",
     url = "https://personality-project.org/courses/405.syllabus.pdf", oa = TRUE, tabs = "All 3D tabs"),
  rd("Measurement core", "Carver, R. P. (1974). Two dimensions of tests: Psychometric and edumetric. American Psychologist, 29(7), 512–518.",
     "Two dimensions of tests: Psychometric and edumetric", tabs = "Edu vs Psych"),
  rd("Measurement core", "Cronbach, L. J., & Meehl, P. E. (1955). Construct validity in psychological tests. Psychological Bulletin, 52(4), 281–302.",
     "Construct validity in psychological tests", doi = "10.1037/h0040957", tabs = "Nomological network"),
  rd("Measurement core", "Campbell, D. T., & Fiske, D. W. (1959). Convergent and discriminant validation by the multitrait-multimethod matrix. Psychological Bulletin, 56(2), 81–105.",
     "Convergent and discriminant validation by the multitrait-multimethod matrix", doi = "10.1037/h0046016", tabs = "MTMM"),
  rd("Measurement core", "Messick, S. (1995). Validity of psychological assessment. American Psychologist, 50(9), 741–749.",
     "Validity of psychological assessment: Validation of inferences from persons' responses and performances as scientific inquiry into score meaning",
     doi = "10.1037/0003-066X.50.9.741", tabs = "Validation workbench"),
  rd("Measurement core", "Hancock, G. R., & Mueller, R. O. (Eds.). (2010). The reviewer's guide to quantitative methods in the social sciences. Routledge.",
     "The reviewer's guide to quantitative methods in the social sciences Hancock Mueller", tabs = "11 Desiderata; reviewer's-lens boxes"),
  rd("Measurement core", "Larson-Hall, J. (2010). A guide to doing statistics in second language research using SPSS (with online R companion). Routledge.",
     "Larson-Hall A guide to doing statistics in second language research using SPSS", tabs = "11 Desiderata (cross-references)"),
  rd("Measurement core", "Plonsky, L. (Ed.). (2015). Advancing quantitative methods in second language research. Routledge.",
     "Advancing quantitative methods in second language research Plonsky", tabs = "11 Desiderata (cross-references)"),
  rd("Measurement core", "Stuart-Smith, J., Sonderegger, M., & Mielke, J. (2024). Speech Across Dialects of English: Acoustic measures from SPADE project corpora, 1949–2019 [Data collection]. UK Data Service.",
     "Speech Across Dialects of English: Acoustic Measures from SPADE Project Corpora", doi = "10.5255/UKDA-SN-854959", oa = TRUE, tabs = "7 Dialect space"),
  rd("Measurement core", "Tanner, J., Sonderegger, M., Stuart-Smith, J., & Fruehwald, J. (2020). Toward 'English' phonetics: Variability in the pre-consonantal voicing effect across English dialects and speakers. Frontiers in Artificial Intelligence, 3, 38.",
     "Toward English phonetics: Variability in the pre-consonantal voicing effect across English dialects and speakers", doi = "10.3389/frai.2020.00038", oa = TRUE, tabs = "7 Dialect space"),
  rd("Measurement core", "Kruskal, J. B. (1964). Multidimensional scaling by optimizing goodness of fit to a nonmetric hypothesis. Psychometrika, 29(1), 1–27.",
     "Multidimensional scaling by optimizing goodness of fit to a nonmetric hypothesis", doi = "10.1007/BF02289565", tabs = "MDS map"),
  rd("Measurement core", "Borg, I., & Groenen, P. J. F. (2005). Modern multidimensional scaling: Theory and applications (2nd ed.). Springer.",
     "Modern multidimensional scaling: Theory and applications Borg Groenen", tabs = "MDS map"),
  rd("Measurement core", "Hillenbrand, J., Getty, L. A., Clark, M. J., & Wheeler, K. (1995). Acoustic characteristics of American English vowels. Journal of the Acoustical Society of America, 97(5), 3099–3111.",
     "Acoustic characteristics of American English vowels", doi = "10.1121/1.411872", tabs = "MDS map (vowels)"),
  rd("Measurement core", "Best, C. T., & Tyler, M. D. (2007). Nonnative and second-language speech perception: Commonalities and complementarities. In O.-S. Bohn & M. J. Munro (Eds.), Language experience in second language speech learning (pp. 13–34). John Benjamins.",
     "Nonnative and second-language speech perception: Commonalities and complementarities", tabs = "MDS map (vowels)"),
  rd("Measurement core", "Cattell, R. B. (1966). The data box: Its ordering of total resources in terms of possible relational systems. In R. B. Cattell (Ed.), Handbook of multivariate experimental psychology (pp. 67–128). Rand McNally.",
     "Cattell data box ordering of total resources in terms of possible relational systems", tabs = "Data Box"),
  rd("Measurement core", "Steinberg, D. D., & Sciarini, N. V. (2006). An introduction to psycholinguistics (2nd ed.). Pearson Longman.",
     "Steinberg Sciarini An introduction to psycholinguistics 2nd edition", tabs = "Psycholinguistics"),
  rd("Measurement core", "Sugimoto, Y. (2020). An introduction to Japanese society (5th ed.), Ch. 5 Diversity and unity in education. Cambridge University Press.",
     "Sugimoto An introduction to Japanese society education", tabs = "Indicators")
)

media <- data.frame(
  label = c("Srivastava: Construct validity (video, makeup assignment 1 / 補講課題 1)",
            "Strand: Construct validation (video, makeup assignment 2 / 補講課題 2)",
            "The Personality Project (Revelle)",
            "psych package for R",
            "SAPA Project (open personality/ability data)",
            "Seaboat (seaboat.io) and source code",
            "Our World in Data: Global education",
            "NWEC Gender Statistics of Japan (国立女性教育会館)",
            "nippon.com: hikikomori could top 10 million (2019)",
            "nippon.com: 1 in 76 Edogawa residents hikikomori (2022)",
            "Mainichi: Record-high truancy, bullying (2023)"),
  url = c("https://youtu.be/d09XHBFf9DU",
          "https://youtu.be/vURHy46cSWg",
          "https://www.personality-project.org/",
          "https://www.personality-project.org/r/psych/",
          "https://sapa-project.org/",
          "https://github.com/schiavone1/seaboat",
          "https://ourworldindata.org/global-education",
          "https://www.nwec.go.jp/",
          "https://www.nippon.com/en/japan-topics/c05008/japan%E2%80%99s-hikikomori-population-could-top-10-million.html",
          "https://www.nippon.com/en/japan-data/h01358/survey-finds-1-in-76-residents-are-hikikomori-in-edogawa-tokyo.html",
          "https://mainichi.jp/english/articles/20231004/p2a/00m/0na/015000c"),
  stringsAsFactors = FALSE
)

scholar_url <- function(title) {
  paste0("https://scholar.google.com/scholar?q=", utils::URLencode(title, reserved = TRUE))
}

render_readings <- function(df) {
  items <- lapply(seq_len(nrow(df)), function(i) {
    r <- df[i, ]
    links <- list(tags$a(href = scholar_url(r$title), target = "_blank", "Scholar"))
    if (!is.na(r$doi)) links <- c(links, list(" · ", tags$a(href = paste0("https://doi.org/", r$doi), target = "_blank", "DOI")))
    if (!is.na(r$url)) links <- c(links, list(" · ", tags$a(href = r$url, target = "_blank", "Open page")))
    tags$li(
      r$cite, " ",
      if (isTRUE(r$oa)) tags$span(class = "badge bg-success", L("free to read", "無料で読める")) else NULL, " ",
      tags$small(class = "text-muted", "[", links, "]"),
      if (nzchar(r$tabs)) tags$small(class = "text-primary", "  → app: ", r$tabs) else NULL
    )
  })
  tags$ul(class = "reading-list", items)
}
