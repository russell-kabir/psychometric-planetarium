# Sourced before app.R. Ensures non-ASCII labels (Japanese, θ, –, ≥) used as
# names in choice vectors survive on servers with a non-UTF-8 locale.
if (!isTRUE(l10n_info()$`UTF-8`)) invisible(try(Sys.setlocale("LC_CTYPE", "C.UTF-8"), silent = TRUE))
