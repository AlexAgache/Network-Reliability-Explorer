# Local installation. Allow missing CRAN dependencies only with --cran
# or options(netRel.explorer.cran = TRUE) in the current R session.
local({
  setup <- function() {
    if (getRversion() < "4.1.0") stop("This source requires R 4.1.0 or later.")
    if (!file.exists("app/app.R")) stop("Run install.R from the extracted Explorer folder.")
    version <- "0.9.0"
    archive <- file.path("package", paste0("netRel_", version, ".tar.gz"))
    expected <- "dbcbd219bf7138c399430ec60103a20c34a778628a074597cfb3e2c47643945e"
    if (!file.exists(archive)) stop("Missing source archive ", archive)
    sha256 <- function(path) {
      if ("sha256sum" %in% getNamespaceExports("tools"))
        return(tolower(unname(getExportedValue("tools","sha256sum")(path))[1L]))
      if (requireNamespace("digest", quietly = TRUE))
        return(digest::digest(file = path, algo = "sha256", serialize = FALSE))
      commands <- list(sha256sum = shQuote(path), shasum = c("-a","256",shQuote(path)),
                       certutil = c("-hashfile",shQuote(path),"SHA256"))
      for (cmd in names(commands)) {
        if (!nzchar(Sys.which(cmd))) next
        value <- tryCatch(system2(cmd, commands[[cmd]], stdout = TRUE, stderr = TRUE),
                          error = function(e) NULL)
        if (!length(value) || !is.null(attr(value,"status"))) next
        lines <- gsub("[[:space:]]", "", value)
        hashes <- grep("^[0-9A-Fa-f]{64}", lines, value = TRUE)
        if (length(hashes)) return(tolower(substr(hashes[1L],1L,64L)))
      }
      stop("A SHA-256 checker is required. See README.md.")
    }
    if (!identical(as.character(sha256(archive)),expected))
      stop("Source SHA-256 mismatch. Extract a fresh copy before installing.")
    if (!file.exists("app/data/BFI25.rds") ||
        !identical(as.character(sha256("app/data/BFI25.rds")), "7712c3272fa6a57c36298505c412ef4495ffd49376b6d9d27493fb1551245588"))
      stop("Saved BFI network check failed. Extract the complete Explorer archive again.")
    message("Verified SHA-256 for ", basename(archive), " and the saved BFI networks.")

    folder <- file.path("..", "netRel-runtime-0.9.0",R.version$platform,paste0("R-",getRversion()))
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(folder) || file.access(folder,2) != 0L)
      stop("Extract to a writable folder and try again.")
    lib <- normalizePath(folder)
    old <- .libPaths()
    on.exit(.libPaths(old),add=TRUE)
    .libPaths(c(lib,old))
    if (!identical(normalizePath(.libPaths()[1]),lib)) stop("Cannot activate local library.")
    if ("netRel" %in% loadedNamespaces() &&
        !identical(dirname(getNamespaceInfo(asNamespace("netRel"),"path")),lib))
      stop("Restart R without loading another netRel installation and try again.")
    allow <- "--cran" %in% commandArgs(trailingOnly = TRUE) ||
      isTRUE(getOption("netRel.explorer.cran", FALSE))
    known <- utils::read.csv("app/data/dependencies.csv", colClasses="character",na.strings="")
    roles <- "required"
    if (!"sha256sum" %in% getNamespaceExports("tools")) roles <- c(roles, "hash")
    if ("--networks" %in% commandArgs(TRUE) || isTRUE(getOption("netRel.explorer.networks")))
      roles <- c(roles, "networks")
    required <- known$package[known$role %in% roles]
    stopifnot(!anyDuplicated(known$package), all(known[known$role=="source",3:4]==version))
    spss <- "--spss" %in% commandArgs(trailingOnly=TRUE) || isTRUE(getOption("netRel.explorer.spss",FALSE))
    requested <- if (spss) c(required,known$package[known$role=="SPSS"]) else required
    installed <- utils::installed.packages(noCache=TRUE)
    # Include missing dependencies of already installed packages too.
    deps <- tools::package_dependencies(intersect(requested,rownames(installed)),
      db=installed,which="strong",recursive=TRUE)
    missing <- setdiff(unique(c(requested,unlist(deps,use.names=FALSE))),c(rownames(installed),"R"))
    if (length(missing) && !allow)
      stop("Missing packages: ",paste(missing,collapse=", "),
           ". Provide them locally or run Rscript --vanilla install.R --cran",
           if ("networks" %in% roles) " --networks" else "", if (spss) " --spss" else "", ".")
    if (length(missing)) {
      repo <- "https://cloud.r-project.org"
      type <- .Platform$pkgType
      available <- utils::available.packages(repos=repo,type=type)
      # Resolve only dependencies that are absent from every visible library.
      todo <- character()
      visit <- function(pkg, stack=character()) {
        if (pkg %in% c("R",rownames(installed),todo)) return(invisible(NULL))
        if (pkg %in% stack) stop("Dependency cycle involving ",pkg)
        if (!pkg %in% rownames(available))
          stop("Missing compatible CRAN build for ",pkg," on this R platform.")
        need <- tools::package_dependencies(pkg,db=available,which="strong")[[pkg]]
        for (dep in need) visit(dep,c(stack,pkg))
        todo <<- c(todo,pkg)
      }
      for (pkg in missing) visit(pkg)
      message("Installing missing dependencies locally: ",paste(todo,collapse=", "))
      for (pkg in todo) {
        if (length(find.package(pkg,quiet=TRUE))) next
        utils::install.packages(pkg,lib=lib,repos=repo,type=type,available=available,
                                dependencies=FALSE)
        if (!length(find.package(pkg,lib.loc=lib,quiet=TRUE)))
          stop("Installation failed for ",pkg,". Check system requirements and existing versions.")
      }
    }
    broken <- requested[!vapply(requested,requireNamespace,logical(1),quietly=TRUE)]
    if (length(broken))
      stop("Cannot load ",paste(broken,collapse=", "),
           ". Check package versions in a fresh session. Existing packages were left in place.")
    marker <- file.path(lib,"source.sha256")
    if (dir.exists(file.path(lib,"netRel"))) {
      if (!file.exists(marker) || !identical(readLines(marker,warn=FALSE),expected) ||
          !identical(as.character(utils::packageVersion("netRel",lib.loc=lib)),version))
        stop("A different local installation exists. Use a fresh Explorer folder.")
      message("Reusing the verified local installation.")
    } else {
      utils::install.packages(archive, lib=lib, repos=NULL, type="source", dependencies=FALSE)
      if (!length(find.package("netRel",lib.loc=lib,quiet=TRUE)) ||
          !identical(as.character(utils::packageVersion("netRel",lib.loc=lib)),version))
        stop("The local netRel installation did not complete.")
      writeLines(expected,marker)
    }
    loadNamespace("netRel",lib.loc=lib)
    tracked <- c("DESCRIPTION","NAMESPACE","R/netRel.rdb","R/netRel.rdx")
    tracked_path <- file.path(lib,"netRel",tracked)
    manifest <- file.path(lib,"installed.md5")
    if (file.exists(manifest)) {
      if (!identical(readLines(manifest),unname(tools::md5sum(tracked_path))))
        stop("The Explorer library changed. Install into a fresh extraction.")
    } else writeLines(unname(tools::md5sum(tracked_path)),manifest)
    if (!all(c("netrel_network","netrel_range_guidance","netrel_palette") %in% getNamespaceExports("netRel")) ||
        !"reaches" %in% names(formals(netRel::netrel_table)))
      stop("The installed netRel lacks the assessment interface.")
    local({
      start <- setwd("app")
      on.exit(setwd(start))
      source("analysis.R",local=TRUE)
      check_candidate()
      invisible(verified_profiles(demo_data("bfi25")))
      message(explorer_label(), ". Verified the BFI25 sample split and both saved profile designs.")
    })
    known$installed <- vapply(known$package,function(pkg) {
      if (pkg=="R") return(as.character(getRversion()))
      if (pkg %in% loadedNamespaces()) return(as.character(getNamespaceVersion(pkg)))
      tryCatch(as.character(utils::packageVersion(pkg)),error=function(e) NA_character_)
    },character(1))
    known$matches_44 <- known$installed==known$tested_44
    known$matches_46 <- known$installed==known$tested_46
    utils::write.csv(known,file.path(lib,"versions.csv"),row.names=FALSE,na="absent")
    print(known,row.names=FALSE)
    if (!nzchar(Sys.which(Sys.getenv("R_ZIPCMD","zip"))))
      message("No zip executable found. ZIP downloads need zip on PATH or R_ZIPCMD.")
    message("Ready. Version log: ",file.path(folder,"versions.csv"))
    message("Start with Rscript --vanilla launch.R or source(\"launch.R\").")
  }
  if (!file.exists("app/english.R")) stop("Run this script from the complete, extracted Explorer folder.")
  source("app/english.R", local = TRUE)
  with_explorer_english(setup())
})
