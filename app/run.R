# Run from this folder in a fresh R session with the required packages installed.
local({
  source("english.R", local = TRUE)
  with_explorer_english({
    source("analysis.R", local = TRUE)
    check_candidate()
    if (!requireNamespace("shiny", quietly = TRUE))
      stop("Shiny needs to be installed in this R library.")
    port <- Sys.getenv("NETREL_DEMO_PORT", "")
    start <- function() {
      marker <- file.path(.libPaths()[1], "source.sha256")
      if (!file.exists(marker) || !identical(readLines(marker,warn=FALSE),candidate_sha))
        stop("Open the Explorer folder and use install.R, then launch.R.")
      restricted <- "--examples-only" %in% commandArgs(TRUE) ||
                    isTRUE(getOption("netRel.examples_only",FALSE))
      previous <- options(netrel.local = !restricted)
      on.exit(options(previous))
      shiny::runApp(".", host = "127.0.0.1",
                    port = if (nzchar(port)) as.integer(port) else NULL,
                    launch.browser = !nzchar(port))
    }
    start()
  })
})
