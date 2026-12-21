# Run from the extracted Explorer folder after install.R.
local({
  launch <- function() {
    if (!file.exists("app/app.R")) stop("Run launch.R from the extracted Explorer folder.")
    folder <- file.path("..", "netRel-runtime-0.9.0",R.version$platform,paste0("R-",getRversion()))
    marker <- file.path(folder,"source.sha256")
    expected <- "dbcbd219bf7138c399430ec60103a20c34a778628a074597cfb3e2c47643945e"
    if (!file.exists(marker) || !identical(readLines(marker,warn=FALSE),expected))
      stop("Run install.R in this folder with the same R version before starting the Explorer.")
    lib <- normalizePath(folder)
    old <- .libPaths()
    on.exit(.libPaths(old),add=TRUE)
    .libPaths(c(lib,old))
    path <- find.package("netRel",lib.loc=lib,quiet=TRUE)
    if (!length(path)) stop("Missing local package. Run install.R first.")
    tracked <- c("DESCRIPTION","NAMESPACE","R/netRel.rdb","R/netRel.rdx")
    manifest <- file.path(lib,"installed.md5")
    if (!file.exists(manifest) ||
        !identical(readLines(manifest),unname(tools::md5sum(file.path(path,tracked)))))
      stop("The Explorer library changed. Install into a fresh extraction.")
    ns <- loadNamespace("netRel",lib.loc=lib)
    if (!identical(normalizePath(getNamespaceInfo(ns,"path")),normalizePath(path)) ||
        as.character(getNamespaceVersion("netRel"))!="0.9.0")
      stop("Restart R without loading another netRel installation, then run launch.R again.")
    spec <- utils::read.csv("app/data/dependencies.csv", colClasses="character")
    need <- spec$package[spec$role == "required"]
    missing <- need[!vapply(need,requireNamespace,logical(1),quietly=TRUE)]
    if (length(missing))
      stop("Cannot load ",paste(missing,collapse=", "),". Run install.R and check versions.csv.")
    port <- Sys.getenv("NETREL_DEMO_PORT","")
    if (nzchar(port) && (!grepl("^[0-9]{1,5}$",port) ||
                         as.integer(port)<1L || as.integer(port)>65535L))
      stop("NETREL_DEMO_PORT must be an integer from 1 through 65535.")
    message("Network Reliability Explorer V1.0.0 | netRel ",getNamespaceVersion("netRel")," | Shiny ",getNamespaceVersion("shiny"),
            " | R ",getRversion())
    examples <- "--examples-only" %in% commandArgs(TRUE) || isTRUE(getOption("netRel.examples_only",FALSE))
    if (examples) {
      message("Built-in examples only. Data import is disabled.")
    } else if (requireNamespace("haven",quietly=TRUE)) {
      message("SPSS import ready with haven ",getNamespaceVersion("haven"),".")
    } else {
      message("CSV and examples are available. For SPSS, run Rscript --vanilla install.R --cran --spss.")
    }
    if (!nzchar(Sys.which(Sys.getenv("R_ZIPCMD","zip"))))
      message("ZIP downloads need a zip executable on PATH or R_ZIPCMD.")
    old_settings <- options(netrel.local = !examples)
    on.exit(options(old_settings), add = TRUE)
    shiny::runApp("app",host="127.0.0.1",
                  port=if (nzchar(port)) as.integer(port) else NULL,
                  launch.browser=!nzchar(port))
  }
  if (!file.exists("app/english.R")) stop("Run this script from the complete, extracted Explorer folder.")
  source("app/english.R", local = TRUE)
  with_explorer_english(launch())
})
