# Rebuild from the installed package in a fresh R session.
# Rscript --vanilla build-profiles.R new-BFI25.rds
args <- commandArgs(TRUE)
if (length(args) != 1L || file.exists(args[1L]))
  stop("Provide one unused output filename. The distributed fits are preserved.")
target <- file.path(normalizePath(dirname(args[1L])), basename(args[1L]))
lib <- file.path("..","netRel-runtime-0.9.0",R.version$platform,paste0("R-",getRversion()))
if (dir.exists(lib)) .libPaths(c(lib, .libPaths()))
setwd("app")
source("analysis.R")
check_candidate()
source_file <- file.path("..", "package", "netRel_0.9.0.tar.gz")
stopifnot(identical(profile_hash(source_file), candidate_sha))
set.seed(2026, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
x <- demo_data("bfi25")
pool <- stats::na.omit(psych::bfi[1:25])
calibration <- setdiff(rownames(pool), rownames(x))
stopifnot(length(calibration) == 2136L)
run_design <- function(type)
  netRel::netrel_regularized(x, c(.83,.95), B=500, seed=2026, gamma=.50, design=type)
uniform <- run_design("uniform")
combined <- run_design("combined")
direct <- netRel::netrel(x,uniform$profiles)
store <- list(fits=list(direct=direct,regularized=uniform), combined=combined,
              nodes=names(x),sample=rownames(x),calibration=calibration,
              version=as.character(getNamespaceVersion("netRel")),
              R=as.character(getRversion()),sha256=candidate_sha,
              profile_source="build-profiles.R",seed=c(sample=2025L,profile=2026L),
              versions=vapply(c("psych","qgraph","glasso"), function(id)
                as.character(utils::packageVersion(id)), character(1)))
# The Explorer only needs fitted network arrays, diagnostics and the input
# correlation matrix. Remove participant records and redundant derived tables.
compact_profiles <- function(store) {
  trim <- function(fit) {
    fit$input$observations <- NULL
    fit$correlations <- fit$edges <- fit$centrality <- fit$metrics <- fit$fit <- NULL
    fit
  }
  trim_reg <- function(reg) {
    reg$input$observations <- NULL
    reg$fits <- lapply(reg$fits,trim)
    reg
  }
  store$fits$direct <- trim(store$fits$direct)
  store$fits$regularized <- trim_reg(store$fits$regularized)
  store$combined <- trim_reg(store$combined)
  store
}
store <- compact_profiles(store)
validate_profiles(store,x)
saveRDS(store,target,compress="gzip",version=3)
message("Saved the 500 and 1,002 profile fits. SHA-256 ",profile_hash(target))
