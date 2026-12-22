# =============================================================================
#  Tab 11 sub-tab — Data hygiene: spot the error, and statcheck   データの衛生
#  Parker (2019), Humble Pi: spreadsheet disasters (gene names turned into
#  dates; the Reinhart–Rogoff range error). A small FLCA spreadsheet with
#  eight planted errors, including Japan-specific Excel traps, and a
#  statcheck-style recomputation of p from the reported test statistic
#  (Nuijten et al., 2016). Base R.
# =============================================================================

hy_cols <- c("ID", "Class", "Q1", "Q2", "Q3 (R)", "Q4", "Total")
hy_rows <- list(
  c("123", "1-1", "4", "3", "2", "4", "13"),
  c("0124", "2-Jan", "3", "3", "3", "3", "12"),
  c("0125", "1-2", "5", "4", "1", "5", "15"),
  c("0126", "1-2", "2", "\uff14", "4", "2", "8"),
  c("0127", "1-3", "4", "6", "2", "4", "16"),
  c("0128", "1-3", "3", "2", "4", "3", "12"),
  c("0125", "1-2", "5", "4", "1", "5", "15"),
  c("0130", "1-1", "0", "3", "3", "4", "10"),
  c("0131", "1-2", "4", "4", "2", "5", "15"))
hy_err <- list(
  "1_1" = list(en = "Leading zero lost: Excel stored the ID 0123 as the number 123, so it will no longer match the roster. Format ID columns as text before pasting.",
               ja = "先頭のゼロが消えた：Excel は ID 0123 を数値 123 として保存したため、名簿と照合できなくなる。貼り付ける前に ID 列を文字列形式にしておく。"),
  "2_2" = list(en = "Class '1-2' became a date (2-Jan). Excel silently converts things that look like dates; geneticists had to rename genes such as SEPT1 and MARCH1 for the same reason.",
               ja = "クラス「1-2」が日付（2-Jan）になった。Excel は日付に見えるものを黙って変換する。遺伝学者は同じ理由で SEPT1 や MARCH1 といった遺伝子の名前を変更しなければならなかった。"),
  "4_4" = list(en = "A full-width digit (\uff14) typed with the Japanese IME is text, not a number. SUM ignores it, which is why this student's total is 8, not 12.",
               ja = "日本語 IME で入力した全角数字（\uff14）は数値ではなく文字列である。SUM はこれを無視するため、この学生の合計は 12 ではなく 8 になっている。"),
  "5_4" = list(en = "Out of range: 6 on a 1–5 scale. A typo, or a different response format in one version of the questionnaire. Check the range of every item before analysis.",
               ja = "範囲外：1〜5 の尺度で 6。誤入力か、質問紙のある版だけ回答形式が違ったのか。分析前にすべての項目の範囲を確認する。"),
  "7_1" = list(en = "Duplicate: student 0125 appears twice (rows 3 and 7), perhaps from merging two survey exports. Duplicates shrink standard errors and bias means.",
               ja = "重複：学生 0125 が 2 回出てくる（3 行目と 7 行目）。二つの調査データを結合したときに生じたのかもしれない。重複は標準誤差を小さくし、平均を偏らせる。"),
  "8_3" = list(en = "0 is not a valid answer on a 1–5 scale: someone coded 'no answer' as 0, so it is being averaged as a real, very low score. Use NA.",
               ja = "0 は 1〜5 の尺度では有効な回答ではない：「無回答」を 0 とコード化したため、本当の非常に低い得点として平均されている。NA を使う。"),
  "h_7" = list(en = "Q3 is reverse-keyed ('I feel relaxed when I speak English'), but the Total adds the raw Q3. Reverse it first (6 − Q3 on a 1–5 scale). A forgotten reversal quietly lowers α and blurs every correlation.",
               ja = "Q3 は逆転項目（「英語を話すときリラックスしている」）なのに、合計は Q3 をそのまま足している。先に逆転する（1〜5 の尺度なら 6 − Q3）。逆転を忘れると α が静かに下がり、すべての相関がぼやける。"),
  "m_7" = list(en = "The class mean uses AVERAGE(G2:G9), so the last student (row 10) is left out. Reinhart and Rogoff's influential 2010 paper on debt and growth had this kind of range error, found by a graduate student, Thomas Herndon.",
               ja = "クラス平均は AVERAGE(G2:G9) を使っているため、最後の学生（10 行目）が除外されている。債務と成長に関する Reinhart と Rogoff の影響力のある 2010 年の論文にはこの種の範囲の誤りがあり、大学院生の Thomas Herndon が発見した。"))

hy_p <- function(type, stat, df1, df2) {
  switch(type, t = 2 * pt(-abs(stat), df1), z = 2 * pnorm(-abs(stat)), F = pf(stat, df1, df2, lower.tail = FALSE),
         chi2 = pchisq(stat, df1, lower.tail = FALSE), r = { tt <- stat * sqrt(df1 / (1 - stat^2)); 2 * pt(-abs(tt), df1) })
}
hy_dec <- function(x) { s <- sub("^[^.]*\\.?", "", format(x, scientific = FALSE, drop0trailing = FALSE)); nchar(s) }

hy_ui <- function() {
  nav_panel(L("Data hygiene & statcheck", "データの衛生と statcheck"), value = "hygiene",
    P("Parker's Humble Pi collects disasters caused by small slips: a spreadsheet range that stops one row short, software that turns text into dates. Most errors in student theses are of this kind, and they are invisible in the final table.",
      "Parker の『Humble Pi』は、小さなミスが引き起こした大惨事を集めている：1 行手前で止まったスプレッドシートの範囲、文字列を日付に変えるソフトウェア。卒業論文の誤りのほとんどはこの種のもので、最終的な表には見えない。", cls = "small-note"),
    layout_columns(col_widths = c(7, 5),
      card(card_header(L("Spot the error: eight are hidden in this FLCA sheet. Click a cell you suspect.", "誤りを探せ：この FLCA シートには 8 つの誤りが隠れている。怪しいセルをクリックしよう。")),
        uiOutput("hy_sheet"), layout_columns(col_widths = c(6, 6),
          actionButton("hy_reveal", L("Show all errors", "すべての誤りを表示"), class = "btn-sm"), actionButton("hy_reset", L("Start again", "やり直す"), class = "btn-sm"))),
      card(card_header(uiOutput("hy_score", inline = TRUE)), uiOutput("hy_found"))),
    card(card_header(L("statcheck: does the p-value match the test statistic?", "statcheck：p 値は検定統計量と一致しているか")),
      layout_columns(col_widths = c(4, 8),
        div(rb("hy_type", L("Test", "検定"), c("t", "F", "r", "chi2", "z"), c("t", "F", "r", "χ²", "z"), c("t", "F", "r", "χ²", "z"), inline = TRUE),
            layout_columns(col_widths = c(6, 6),
              textInput("hy_stat", L("Statistic (as printed)", "統計量（印刷どおり）"), "2.20"),
              numericInput("hy_df1", L("df (df1)", "自由度（df1）"), 28, min = 1)),
            conditionalPanel("input.hy_type == 'F'", numericInput("hy_df2", L("df2", "df2"), 60, min = 1)),
            layout_columns(col_widths = c(4, 8),
              selectInput("hy_cmp", L("p", "p"), c("=", "<", ">"), "<"),
              textInput("hy_pv", L("Reported p", "報告された p"), ".01")),
            P("Example: t(28) = 2.20, p < .01. Try also F(1, 60) = 3.70, p = .04.", "例：t(28) = 2.20, p < .01。F(1, 60) = 3.70, p = .04 も試そう。", cls = "small-note")),
        uiOutput("hy_check"))),
    PB("Which of these checks could you automate for your own thesis data in R before you ever compute a mean? (Hint: range checks, duplicated(), is.na(), and reading every ID column as character.)",
       "これらの確認のうち、平均を計算する前に、自分の卒業論文のデータについて R で自動化できるのはどれか。（ヒント：範囲の確認、duplicated()、is.na()、すべての ID 列を文字列として読み込むこと。）"))
}

hy_server <- function(input, output, session, tt, lg) {
  ttf <- function(en, ja, ...) tt(sprintf(en, ...), sprintf(ja, ...))
  found <- reactiveVal(character(0)); last <- reactiveVal(NULL)
  observeEvent(input$hy_click, { k <- input$hy_click; last(k); if (k %in% names(hy_err)) found(union(found(), k)) })
  observeEvent(input$hy_reveal, found(names(hy_err)))
  observeEvent(input$hy_reset, { found(character(0)); last(NULL) })
  cell <- function(key, txt, th = FALSE) {
    f <- found(); cls <- paste("hy-cell", if (key %in% f) "err" else if (identical(last(), key)) "ok")
    (if (th) tags$th else tags$td)(class = cls, onclick = sprintf("Shiny.setInputValue('hy_click','%s',{priority:'event'})", key), txt)
  }
  output$hy_sheet <- renderUI({
    tot <- as.numeric(vapply(hy_rows, `[`, "", 7)); m <- mean(tot[1:8])
    tags$table(class = "hy-sheet",
      tags$thead(tags$tr(tags$th(class = "hy-rn", ""), lapply(seq_along(hy_cols), function(j) cell(paste0("h_", j), hy_cols[j], TRUE)))),
      tags$tbody(
        lapply(seq_along(hy_rows), function(i) tags$tr(tags$td(class = "hy-rn", i + 1), lapply(seq_along(hy_cols), function(j) cell(paste0(i, "_", j), hy_rows[[i]][j])))),
        tags$tr(tags$td(class = "hy-rn", 11), tags$td(colspan = 5, class = "hy-note", L("Class mean of Total", "合計のクラス平均")), tags$td(""), cell("m_7", sprintf("%.2f", m)))))
  })
  output$hy_score <- renderUI(L(sprintf("Found %d of %d", length(found()), length(hy_err)), sprintf("%d / %d 個発見", length(found()), length(hy_err))))
  output$hy_found <- renderUI({
    f <- found(); k <- last()
    tagList(
      if (!is.null(k) && !(k %in% names(hy_err))) P("That cell is fine. Keep looking.", "そのセルは問題ない。探し続けよう。", cls = "small-note"),
      if (!length(f)) P("Hints: look at IDs, classes, ranges, the reverse-keyed item, duplicates, missing-data codes and the formula in the last row.",
                        "ヒント：ID、クラス、範囲、逆転項目、重複、欠測のコード、最終行の数式を見よう。", cls = "small-note"),
      tags$ul(lapply(rev(f), function(e) LI(hy_err[[e]]$en, hy_err[[e]]$ja))))
  })
  output$hy_check <- renderUI({
    st <- suppressWarnings(as.numeric(input$hy_stat)); pv <- suppressWarnings(as.numeric(input$hy_pv)); ty <- input$hy_type %||% "t"
    df1 <- input$hy_df1; df2 <- input$hy_df2 %||% 60; cmp <- input$hy_cmp %||% "<"
    if (any(is.na(c(st, pv, df1))) || (ty == "r" && abs(st) >= 1)) return(P("Enter a statistic, its df and the reported p.", "統計量、自由度、報告された p を入力しよう。", cls = "small-note"))
    h <- .5 * 10^-hy_dec(input$hy_stat); lo <- min(abs(st) - h, abs(st) + h); hi <- abs(st) + h
    pr <- sort(c(hy_p(ty, max(lo, 0), df1, df2), hy_p(ty, hi, df1, df2))); p0 <- hy_p(ty, abs(st), df1, df2)
    dp <- hy_dec(input$hy_pv)
    ok <- switch(cmp, "=" = round(pr[1], dp) <= pv && pv <= round(pr[2], dp), "<" = pr[1] < pv, ">" = pr[2] > pv)
    rep_sig <- switch(cmp, "=" = pv < .05, "<" = pv <= .05, ">" = FALSE); true_sig <- p0 < .05
    lab <- switch(ty, t = sprintf("t(%d) = %s", df1, input$hy_stat), z = sprintf("z = %s", input$hy_stat), F = sprintf("F(%d, %d) = %s", df1, df2, input$hy_stat),
                  chi2 = sprintf("χ²(%d) = %s", df1, input$hy_stat), r = sprintf("r(%d) = %s", df1, input$hy_stat))
    tagList(
      tags$p(class = "td-formula", sprintf("%s  →  p = %.4f", lab, p0)),
      div(class = paste("dm-fb", if (ok) "ok" else "no"),
        P(if (ok) sprintf("Consistent with the reported p %s %s (allowing for rounding of the statistic: p between %.4f and %.4f).", cmp, input$hy_pv, pr[1], pr[2])
          else if (rep_sig != true_sig) sprintf("Decision error: the reported p %s %s and the recomputed p = %.4f fall on opposite sides of .05.", cmp, input$hy_pv, p0)
          else sprintf("Inconsistent: the reported p %s %s does not match the recomputed p = %.4f.", cmp, input$hy_pv, p0),
          if (ok) sprintf("報告された p %s %s と整合的（統計量の丸めを考慮すると p は %.4f〜%.4f）。", cmp, input$hy_pv, pr[1], pr[2])
          else if (rep_sig != true_sig) sprintf("判断の誤り：報告された p %s %s と再計算した p = %.4f は .05 をはさんで反対側にある。", cmp, input$hy_pv, p0)
          else sprintf("不整合：報告された p %s %s は再計算した p = %.4f と一致しない。", cmp, input$hy_pv, p0))),
      P("Nuijten et al. (2016) ran the statcheck R package over about 250,000 p-values in psychology articles: roughly half of the papers had at least one inconsistent p-value, and about one in eight had one that changed the conclusion. Most are typos or one-tailed tests that were not labelled as such, but they are easy to catch before submission.",
        "Nuijten ら（2016）は R パッケージ statcheck を心理学論文の約 25 万個の p 値に適用した：およそ半数の論文に少なくとも 1 つの不整合な p 値があり、約 8 本に 1 本では結論が変わる不整合があった。多くは誤植や、そうと明記されていない片側検定だが、投稿前に簡単に見つけられる。", cls = "small-note"),
      code_box("install.packages(\"statcheck\")", "statcheck::statcheck(\"t(28) = 2.20, p < .01\")", "statcheck::checkPDF(\"my_thesis.pdf\")"))
  })
}
