# =============================================================================
#  Tab 11 — Reviewer's desiderata & write-up builder 査読チェックと執筆
# =============================================================================

dz_ui <- function() {
  nav_panel(L("11 Desiderata", "11 査読チェック"), value = "t11",
    navset_card_tab(
    nav_panel(L("Reviewer's checklist", "査読チェックリスト"),
    layout_sidebar(
      sidebar = sidebar(width = 330,
        sel("dz_method", L("Method", "分析手法"), desid_choices(), selected = "irt"),
        rb("dz_view", L("I am…", "私は…"), c("author", "reviewer"),
           c("an author drafting a manuscript", "a reviewer reading one"), c("論文を書いている著者", "論文を読んでいる査読者")),
        hr(),
        textInput("dz_title", L("Study (short title)", "研究（短いタイトル）"), "", placeholder = Lc("e.g., FLCA short form in Japanese EFL", "例：日本の EFL における FLCA 短縮版")),
        textInput("dz_construct", L("Construct / variables", "構成概念・変数"), "", placeholder = Lc("e.g., speaking anxiety", "例：スピーキング不安")),
        textInput("dz_sample", L("Sample", "標本"), "", placeholder = Lc("e.g., N = 212 first-year students", "例：大学 1 年生 N = 212")),
        textInput("dz_software", L("Software", "ソフトウェア"), "", placeholder = Lc("e.g., R 4.4, lavaan 0.6", "例：R 4.4、lavaan 0.6")),
        P("The checklists paraphrase the 'desiderata' tables of Hancock & Mueller (Eds., 2010), The Reviewer's Guide to Quantitative Methods in the Social Sciences. Numbers match each chapter's table so you can read the full rationale in the book.",
          "チェックリストは Hancock & Mueller（編, 2010）『The Reviewer's Guide to Quantitative Methods in the Social Sciences』の各章の「望ましい要件（desiderata）」の表を要約したものです。番号は各章の表に対応しているので、詳しい理由は本書で確認できます。", cls = "small-note")),
      uiOutput("dz_head"),
      layout_columns(col_widths = c(7, 5),
        card(card_header(L("Checklist by manuscript section", "論文のセクション別チェックリスト")), uiOutput("dz_checks")),
        card(card_header(L("Coverage", "カバー率")), plotlyOutput("dz_cov", height = "220px"),
             card_header(L("Cross-references", "相互参照")), uiOutput("dz_xref"))),
      layout_columns(col_widths = c(6, 6),
        card(card_header(L("Follow-up questions", "発展的な問い")), uiOutput("dz_follow")),
        card(card_header(L("Try it in R", "R で試す")), uiOutput("dz_code"))),
      card(card_header(uiOutput("dz_write_head", inline = TRUE)),
        uiOutput("dz_write_ui"),
        uiOutput("dz_output"),
        downloadButton("dz_dl", L("Download (Markdown)", "ダウンロード（Markdown）")))
    )),
    fk_ui(),
    hy_ui()))
}

dz_server <- function(input, output, session, tt, lg) {
  cur <- reactive(desid[[input$dz_method %||% "irt"]])

  output$dz_head <- renderUI({
    d <- cur()
    div(class = "dz-head",
      div(class = "kicker", L("Reviewer's Guide", "Reviewer's Guide")),
      h3(L(d$en, d$ja)),
      p(class = "small-note", "Hancock & Mueller (Eds., 2010), ", d$rg, " · ",
        tags$a(href = "#", onclick = sprintf("PP.go('%s'); return false;", d$tab), L("open the matching app tab →", "対応するタブを開く →"))))
  })

  output$dz_checks <- renderUI({
    d <- cur(); it <- d$items
    tagList(lapply(names(sec_names), function(s) {
      rows <- which(substr(it$sec, 1, 1) == s)
      if (!length(rows)) return(NULL)
      div(class = "dz-sec",
        h6(L(sec_names[[s]][1], sec_names[[s]][2])),
        checkboxGroupInput(paste0("dz_chk_", s), NULL, width = "100%",
          choiceNames = lapply(rows, function(i) tagList(span(class = "threat-code", paste0("#", it$no[i])),
                                                          L(it$en[i], it$ja[i]), span(class = "sec-tag", it$sec[i]))),
          choiceValues = as.character(it$no[rows])))
    }))
  })
  # every desideratum is assigned to the first section in its code (e.g., "M/R" → Methods)
  checked <- reactive({
    unlist(lapply(names(sec_names), function(s) input[[paste0("dz_chk_", s)]]))
  })

  output$dz_cov <- renderPlotly({
    d <- cur(); it <- d$items; ck <- checked() %||% character(0)
    s1 <- substr(it$sec, 1, 1)
    secs <- names(sec_names)[names(sec_names) %in% s1]
    tot <- sapply(secs, function(s) sum(s1 == s)); done <- sapply(secs, function(s) sum(s1 == s & as.character(it$no) %in% ck))
    lab <- sapply(secs, function(s) tt(sec_names[[s]][1], sec_names[[s]][2]))
    plot_ly(y = factor(lab, levels = rev(lab)), x = done / tot, type = "bar", orientation = "h",
            text = paste0(done, " / ", tot), textposition = "auto", marker = list(color = pal$blue)) |>
      layout(xaxis = list(range = c(0, 1), tickformat = ".0%", title = ""), yaxis = list(title = ""), margin = list(l = 10, t = 10)) |> pl_clean()
  })

  output$dz_xref <- renderUI({
    d <- cur()
    tags$ul(class = "xref-list", lapply(d$xref, function(x) tags$li(tags$b(x[1]), tags$br(), L(x[2], x[3]))))
  })
  output$dz_follow <- renderUI({
    d <- cur()
    tags$ol(lapply(d$follow, function(x) LIo(x[1], x[2])))
  })
  output$dz_code <- renderUI(code_box(cur()$code))

  output$dz_write_head <- renderUI({
    if ((input$dz_view %||% "author") == "author") L("Write it up: section by section", "書いてみよう：セクションごとに")
    else L("Reviewer memo", "査読メモ")
  })
  output$dz_write_ui <- renderUI({
    if ((input$dz_view %||% "author") != "author")
      return(P("Unticked desiderata become numbered reviewer comments below. Untick what the manuscript does NOT do.",
               "チェックの入っていない望ましい要件が、下に番号つきの査読コメントとして表示されます。論文で行われていない項目のチェックを外してください。", cls = "small-note"))
    d <- cur()
    do.call(layout_columns, c(list(col_widths = c(6, 6)), lapply(names(sec_names), function(s)
      textAreaInput(paste0("dz_txt_", s), L(sec_names[[s]][1], sec_names[[s]][2]), width = "100%", rows = 4,
                    placeholder = Lc(d$starters[[s]][1], d$starters[[s]][2])))))
  })

  build <- function(l) {
    d <- cur(); it <- d$items; ck <- checked() %||% character(0)
    pk <- function(en, ja) if (l == "en") en else if (l == "ja") ja else paste0(en, "\n  ", ja)
    meta <- c(if (nzchar(input$dz_title %||% "")) paste0(pk("Study", "研究"), ": ", input$dz_title),
              if (nzchar(input$dz_construct %||% "")) paste0(pk("Construct", "構成概念"), ": ", input$dz_construct),
              if (nzchar(input$dz_sample %||% "")) paste0(pk("Sample", "標本"), ": ", input$dz_sample),
              if (nzchar(input$dz_software %||% "")) paste0(pk("Software", "ソフトウェア"), ": ", input$dz_software))
    src <- paste0("Hancock & Mueller (Eds., 2010), ", d$rg)
    if ((input$dz_view %||% "author") == "author") {
      out <- c(paste0("# ", pk(paste("Write-up draft:", d$en), paste0("草稿：", d$ja))), meta, "")
      for (s in names(sec_names)) {
        rows <- which(substr(it$sec, 1, 1) == s); if (!length(rows)) next
        txt <- trimws(input[[paste0("dz_txt_", s)]] %||% "")
        out <- c(out, paste0("## ", pk(sec_names[[s]][1], sec_names[[s]][2])),
                 if (nzchar(txt)) txt else paste0("> ", pk(d$starters[[s]][1], d$starters[[s]][2])), "")
        todo <- rows[!as.character(it$no[rows]) %in% ck]
        if (length(todo)) out <- c(out, paste0("*", pk("Still to cover", "まだ扱っていない点"), ":*"),
                                   paste0("- [ ] #", it$no[todo], " ", vapply(todo, function(i) pk(it$en[i], it$ja[i]), "")), "")
      }
      c(out, "---", paste0(pk("Checklist source", "チェックリストの出典"), ": ", src))
    } else {
      todo <- which(!as.character(it$no) %in% ck)
      out <- c(paste0("# ", pk(paste("Reviewer memo:", d$en), paste0("査読メモ：", d$ja))), meta, "",
               pk("The manuscript would be strengthened by addressing the following points.", "以下の点に対応することで、論文はより良くなると考えます。"), "")
      if (!length(todo)) out <- c(out, pk("All desiderata for this method appear to be addressed.", "この手法の望ましい要件はすべて満たされているようです。"))
      else out <- c(out, paste0(seq_along(todo), ". [", it$sec[todo], ", #", it$no[todo], "] ",
                                vapply(todo, function(i) pk(paste("Please address:", it$en[i]), paste0("次の点に対応してください：", it$ja[i])), "")))
      c(out, "", paste0("## ", pk("Questions for the authors", "著者への質問")),
        paste0("- ", vapply(d$follow, function(x) pk(x[1], x[2]), "")), "", "---", paste0(pk("Checklist source", "チェックリストの出典"), ": ", src))
    }
  }
  output$dz_output <- renderUI({
    md <- build(lg())
    tags$pre(class = "code-box draft-box", paste(md, collapse = "\n"))
  })
  output$dz_dl <- downloadHandler(
    filename = function() paste0(if ((input$dz_view %||% "author") == "author") "draft_" else "review_", input$dz_method %||% "irt", ".md"),
    content = function(file) writeLines(enc2utf8(build(lg())), file, useBytes = TRUE))
}
