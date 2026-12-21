# Keep English messages and decimal points local to Explorer operations.
# Some R builds cache translations until the message locale is refreshed.
with_explorer_english <- function(expr) {
  language <- Sys.getenv("LANGUAGE", unset = NA_character_)
  refresh <- function() {
    if (.Platform$OS.type == "unix") {
      locale <- Sys.getlocale("LC_MESSAGES")
      if (nzchar(locale)) Sys.setlocale("LC_MESSAGES", locale)
    }
  }
  previous <- options(OutDec = ".")
  change <- !identical(language, "en")
  on.exit({
    options(previous)
    if (change) {
      if (is.na(language)) Sys.unsetenv("LANGUAGE") else Sys.setenv(LANGUAGE = language)
      refresh()
    }
  })
  if (change) {
    Sys.setenv(LANGUAGE = "en")
    refresh()
  }
  force(expr)
}
