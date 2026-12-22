# =============================================================================
#  Tab 12 sub-tab — Simpson's paradox   シンプソンのパラドックス
#  Every subgroup can favour A while the pooled data favour B, when A and B
#  are distributed unevenly over subgroups that differ in difficulty
#  (Spiegelhalter, The Art of Statistics; Bickel, Hammel & O'Connell, 1975,
#  Berkeley graduate admissions). Education version: pass rates on two
#  levels of an English exam. Base R.
# =============================================================================

sp_ui <- function() {
  nav_panel(L("Simpson's paradox", "シンプソンのパラドックス"), value = "simpson",
    layout_sidebar(fillable = FALSE, sidebar = sidebar(width = 320,
        P("Two groups sit a university English exam offered at two levels. Group A: graduates of SSH/IB-type high schools. Group B: everyone else.",
          "2 つの集団が、2 つのレベルで実施される大学の英語試験を受ける。A 群：SSH・IB 型の高校の卒業生。B 群：それ以外の学生。", cls = "small-note"),
        sliderInput("sp_adv", L("A's advantage within each level (percentage points)", "各レベル内での A の優位（パーセントポイント）"), -10, 20, 6, step = 1),
        sliderInput("sp_ha", L("Share of A who choose the Advanced level", "Advanced レベルを選ぶ A の割合"), .05, .95, .8, step = .05),
        sliderInput("sp_hb", L("Share of B who choose the Advanced level", "Advanced レベルを選ぶ B の割合"), .05, .95, .2, step = .05),
        sliderInput("sp_ps", L("B's pass rate on Standard", "Standard での B の合格率"), .4, .95, .75, step = .05),
        sliderInput("sp_pa", L("B's pass rate on Advanced", "Advanced での B の合格率"), .05, .7, .3, step = .05)),
      uiOutput("sp_tiles"),
      layout_columns(col_widths = c(7, 5),
        card(card_header(L("Pass rates by level, and pooled", "レベル別と全体の合格率")), plotlyOutput("sp_bars", height = "400px", fill = FALSE)),
        card(card_header(L("What is going on?", "何が起きているのか")), uiOutput("sp_text"))),
      PB("A ministry report compares pass rates of graduates from two kinds of high school and concludes that the SSH/IB curriculum does not help. What one extra column of data would you ask for before believing it?",
         "ある省庁の報告書が 2 種類の高校の卒業生の合格率を比べ、SSH・IB のカリキュラムは役に立たないと結論づけた。それを信じる前に、どんな列のデータを 1 つ追加で求めるか。")))
}

sp_server <- function(input, output, session, tt, lg) {
  ttf <- function(en, ja, ...) tt(sprintf(en, ...), sprintf(ja, ...))
  r <- reactive({
    adv <- (input$sp_adv %||% 6) / 100; ps <- input$sp_ps %||% .75; pa <- input$sp_pa %||% .3; ha <- input$sp_ha %||% .8; hb <- input$sp_hb %||% .2
    A <- c(std = min(.99, ps + adv), adv = min(.99, max(.01, pa + adv))); B <- c(std = ps, adv = pa)
    list(A = A, B = B, Ap = (1 - ha) * A[["std"]] + ha * A[["adv"]], Bp = (1 - hb) * B[["std"]] + hb * B[["adv"]], ha = ha, hb = hb)
  })
  output$sp_tiles <- renderUI({
    x <- r(); rev <- (x$A[["std"]] > x$B[["std"]]) == (x$A[["adv"]] > x$B[["adv"]]) && (x$Ap > x$Bp) != (x$A[["std"]] > x$B[["std"]])
    div(class = "bx-tiles",
      div(class = "stat", div(class = "stat-v", sprintf("%+.0f / %+.0f", 100 * (x$A[["std"]] - x$B[["std"]]), 100 * (x$A[["adv"]] - x$B[["adv"]]))), div(class = "stat-l", L("A − B within Standard / Advanced (points)", "Standard / Advanced 内の A − B（ポイント）"))),
      div(class = "stat", div(class = "stat-v", sprintf("%+.0f", 100 * (x$Ap - x$Bp))), div(class = "stat-l", L("A − B pooled over both levels", "両レベルを合わせた A − B"))),
      div(class = "stat", div(class = "stat-v", if (rev) tt("reversed!", "逆転！") else tt("no reversal", "逆転なし")), div(class = "stat-l", L("Simpson's paradox?", "シンプソンのパラドックス？"))))
  })
  output$sp_bars <- renderPlotly({
    x <- r(); lv <- c(tt("Standard", "Standard"), tt("Advanced", "Advanced"), tt("Pooled", "全体"))
    a <- 100 * c(x$A, x$Ap); b <- 100 * c(x$B, x$Bp)
    plot_ly(x = lv, y = a, type = "bar", name = tt("A: SSH/IB graduates", "A：SSH・IB 卒業生"), marker = list(color = "#12877a"), text = sprintf("%.0f%%", a), textposition = "outside") |>
      add_bars(y = b, name = tt("B: other students", "B：その他の学生"), marker = list(color = "#e0a526"), text = sprintf("%.0f%%", b), textposition = "outside") |>
      layout(barmode = "group", xaxis = list(type = "category", categoryorder = "array", categoryarray = lv, title = "", tickangle = 0), yaxis = list(title = tt("pass rate (%)", "合格率（%）"), range = c(0, 110)),
             shapes = list(list(type = "line", x0 = 1.5, x1 = 1.5, y0 = 0, y1 = 105, line = list(dash = "dot", color = "#9aa3ad"))), legend = list(orientation = "h", y = -.2)) |> pl_clean()
  })
  output$sp_text <- renderUI({
    x <- r()
    tagList(
      P(sprintf("A does better at both levels, but %.0f%% of A choose the hard Advanced level against %.0f%% of B. Pooling mixes 'who you are' with 'which exam you took', so the pooled comparison mostly measures exam choice.", 100 * x$ha, 100 * x$hb),
        sprintf("A はどちらのレベルでも成績がよいが、難しい Advanced を選ぶのは A の %.0f%% に対し B は %.0f%% である。合算すると「誰であるか」と「どの試験を受けたか」が混ざり、全体の比較は主に試験の選択を測ることになる。", 100 * x$ha, 100 * x$hb)),
      P("The famous case: in 1973 Berkeley's graduate school seemed to admit men at a higher rate than women, yet most departments admitted women at an equal or higher rate. Women had applied more often to the departments that rejected most applicants (Bickel, Hammel & O'Connell, 1975).",
        "有名な事例：1973 年、カリフォルニア大学バークレー校の大学院は男性を女性より高い率で合格させているように見えたが、ほとんどの学部では女性の合格率は男性と同等かそれ以上だった。女性は、志願者の大半を不合格にする学部に多く出願していたのである（Bickel, Hammel & O'Connell, 1975）。", cls = "small-note"),
      P("Which comparison is right depends on the causal question (draw the DAG in tab 13: level choice is a mediator or a confounder?). The continuous version is the between- versus within-class reversal in the Centering sub-tab.",
        "どちらの比較が正しいかは因果的な問いによる（タブ 13 で DAG を描こう：レベルの選択は媒介変数か交絡変数か）。連続変数版は「中心化」のサブタブにあるクラス間とクラス内の逆転である。", cls = "small-note"))
  })
}
