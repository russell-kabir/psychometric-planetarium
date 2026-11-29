# Shared helpers ------------------------------------------------------------

logistic <- function(x) 1 / (1 + exp(-x))

pal <- list(blue = "#2E5E8C", red = "#C0392B", green = "#2E8B57", gold = "#C9A227",
            grey = "#7F8C8D", purple = "#6C4F9E", teal = "#1A8A8A", ink = "#22313F")

alpha_from_R <- function(R) {
  k <- ncol(R); if (k < 2) return(NA_real_)
  (k / (k - 1)) * (1 - k / sum(R))
}

omega_total <- function(L) {           # L = loadings vector from 1-factor model
  s <- sum(L); s^2 / (s^2 + sum(1 - L^2))
}

fisher_ci <- function(r, n, level = .95) {
  z <- atanh(r); se <- 1 / sqrt(n - 3); q <- qnorm(1 - (1 - level) / 2)
  tanh(c(z - q * se, z + q * se))
}

# Unit-sphere wireframe for factor space
sphere_wire <- function(n = 12, m = 60) {
  out <- list()
  th <- seq(0, 2 * pi, length.out = m)
  for (lat in seq(-pi / 2, pi / 2, length.out = n)[-c(1, n)]) {
    out[[length(out) + 1]] <- data.frame(x = cos(lat) * cos(th), y = cos(lat) * sin(th), z = rep(sin(lat), m))
    out[[length(out) + 1]] <- data.frame(x = NA, y = NA, z = NA)
  }
  ph <- seq(-pi / 2, pi / 2, length.out = m)
  for (lon in seq(0, pi, length.out = n / 2 + 1)[-(n / 2 + 1)]) {
    out[[length(out) + 1]] <- data.frame(x = cos(ph) * cos(lon), y = cos(ph) * sin(lon), z = sin(ph))
    out[[length(out) + 1]] <- data.frame(x = cos(ph) * cos(lon + pi), y = cos(ph) * sin(lon + pi), z = sin(ph))
    out[[length(out) + 1]] <- data.frame(x = NA, y = NA, z = NA)
  }
  do.call(rbind, out)
}

# Evenly spread points on a sphere (for network layouts)
fib_sphere <- function(n) {
  i <- seq_len(n) - 0.5
  phi <- acos(1 - 2 * i / n); th <- pi * (1 + sqrt(5)) * i
  cbind(x = cos(th) * sin(phi), y = sin(th) * sin(phi), z = cos(phi))
}

scene3d <- function(xt, yt, zt, ...) {
  base <- list(xaxis = list(title = xt), yaxis = list(title = yt), zaxis = list(title = zt),
               camera = list(eye = list(x = 1.6, y = 1.6, z = 0.9)))
  modifyList(base, list(...))
}

pl_clean <- function(p) plotly::config(p, displaylogo = FALSE,
                                       modeBarButtonsToRemove = c("sendDataToCloud", "lasso2d"))

lens_card <- function(ind) {
  j <- ind$ja
  tagList(
    h5(L(ind$title, j$title)),
    p(tags$small(class = "text-muted", "Source / 出典: ", ind$source)),
    tags$dl(
      tags$dt(L("Construct it is read as", "読み取られている構成概念")), tags$dd(L(ind$construct, j$construct)),
      tags$dt(L("Unit / denominator", "単位・分母")), tags$dd(L(ind$unit, j$unit)),
      tags$dt(L("Measurement frame", "測定の枠組み")), tags$dd(L(ind$frame, j$frame)),
      tags$dt(L("Validity threats (CIV = construct-irrelevant variance; CU = construct underrepresentation)",
                "妥当性への脅威（CIV＝構成概念と無関係な分散、CU＝構成概念の過少代表）")),
      tags$dd(tags$ul(Map(LI, ind$threats, j$threats))),
      tags$dt(L("Where measurement could improve", "測定を改善できる点")), tags$dd(L(ind$improve, j$improve))
    )
  )
}

code_box <- function(...) tags$pre(class = "code-box", paste(c(...), collapse = "\n"))

or_ph <- function(x, ph) if (is.null(x) || !nzchar(trimws(x))) ph else x
