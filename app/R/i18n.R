# ---- Bilingual helpers (English / 日本語 / both) ------------------------------
# Same pattern as Seeing Research Design: the navbar switch puts lang-en, lang-ja
# or lang-both on <html>, and CSS shows .en, .ja or both. Static UI never needs
# re-rendering; plotly labels and table headers read input$lang via tt().

`%||%` <- function(a, b) if (is.null(a)) b else a

L  <- function(en, ja) tagList(span(class = "en", en), span(class = "ja", lang = "ja", ja))
P  <- function(en, ja, cls = NULL) tagList(p(class = trimws(paste("en", cls %||% "")), en),
                                           p(class = trimws(paste("ja", cls %||% "")), lang = "ja", ja))
LI <- function(en, ja) tagList(tags$li(class = "en", en), tags$li(class = "ja", lang = "ja", ja))
# <option> labels and placeholders can't hold HTML: they carry "English ｜ 日本語"
# and www/lang.js relabels them when the language changes.
Lc <- function(en, ja) paste0(en, " ｜ ", ja)
sel <- function(id, label, choices, selected = NULL, ...) selectInput(id, label, choices, selected = selected, selectize = FALSE, ...)
# Radio / checkbox groups with bilingual choice labels
rb <- function(id, label, values, en, ja, selected = values[1], ...)
  radioButtons(id, label, choiceNames = unname(Map(L, en, ja)), choiceValues = unname(values), selected = selected, ...)
cb <- function(id, label, values, en, ja, ...)
  checkboxGroupInput(id, label, choiceNames = unname(Map(L, en, ja)), choiceValues = unname(values), ...)

prompt_box <- function(...) div(class = "prompt", ...)
PB <- function(en, ja) prompt_box(P(en, ja))

lang_switch <- bslib::nav_item(shiny::div(class = "lang-switch", role = "group", `aria-label` = "Language",
  shiny::tags$button(type = "button", class = "lang-btn", `data-lang` = "en",   onclick = "PP.setLang('en')", "EN"),
  shiny::tags$button(type = "button", class = "lang-btn", `data-lang` = "both", onclick = "PP.setLang('both')", "EN+日"),
  shiny::tags$button(type = "button", class = "lang-btn", `data-lang` = "ja",   onclick = "PP.setLang('ja')", "日本語")))

# Server-side translator for plot labels and table headers
make_tt <- function(input) {
  function(en, ja, sep = " / ") {
    l <- input$lang %||% "both"
    if (identical(l, "en")) en else if (identical(l, "ja")) ja else paste0(en, sep, ja)
  }
}
# One <li> holding both languages (for numbered lists, so EN+日 doesn't double the numbering)
LIo <- function(en, ja) tags$li(span(class = "en", en), div(class = "ja", lang = "ja", ja))
