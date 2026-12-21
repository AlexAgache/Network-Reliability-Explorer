# The package generated these saved profiles. Reclassify
# it in the installed package without new draws or a new regularization fit.
profile_file <- file.path("data","BFI25.rds")
matches_plan <- function(opts,plan) {
  identical(opts$dataset,"bfi25") && nrow(plan)==25L &&
    all(plan$lower==.83 & plan$upper==.95)
}
scenario_code <- function() c(
  '# Saved fits reproduce the same 500 profiles without fitting another EBIC model.',
  'cache <- file.path(root,"app","data","BFI25.rds")',
  'if (!file.exists(cache)) cache <- file.path("data","BFI25.rds")',
  'if (file.exists(cache)) {',
  '  hash <- if ("sha256sum" %in% getNamespaceExports("tools")) unname(getExportedValue("tools","sha256sum")(cache))[1] else digest::digest(cache,file=TRUE,algo="sha256",serialize=FALSE)',
  sprintf('  stopifnot(identical(tolower(as.character(hash)), "%s"))', cache_sha),
  '  saved <- readRDS(cache)',
  '  stopifnot(identical(saved$sha256,source_hash), identical(saved$sample,rownames(x)),',
  '            isTRUE(all.equal(cor(x),saved$fits$direct$input$R,tolerance=1e-12)))',
  '  fits <- saved$fits',
  '} else {',
  '  # Optional independent recomputation requires qgraph and glasso.',
  '  set.seed(2026,kind="Mersenne-Twister",normal.kind="Inversion",sample.kind="Rejection")',
  '  reg <- netrel_regularized(x,c(.83,.95),B=500,seed=2026,gamma=.50)',
  '  fits <- list(direct=netrel(x,reg$profiles),regularized=reg)',
  '}',
  'tables <- c("scenario_profiles","scenario_edges","scenario_summary",',
  '            "selection_effect","scenario_correlations")',
  'evaluated <- setNames(lapply(tables,function(id)',
  '  netrel_table(fits,id,effect_threshold=tau)),tables)',
  'print(evaluated$scenario_summary)',
  'plot(fits$direct,view="shares",effect_threshold=tau[1],edges=c("E4--E5","C2--C5","A1--C5"))')
# Validate the stored inputs before exposing a fitted profile.
cache_sha <- "7712c3272fa6a57c36298505c412ef4495ffd49376b6d9d27493fb1551245588"
profile_hash <- function(file) {
  h <- if ("sha256sum" %in% getNamespaceExports("tools"))
    unname(getExportedValue("tools","sha256sum")(file))[1L] else
    digest::digest(file, file=TRUE, algo="sha256", serialize=FALSE)
  tolower(as.character(h))
}

validate_profiles <- function(cache,x) {
  if (!identical(cache$sha256,candidate_sha) ||
      !identical(cache$version,as.character(getNamespaceVersion("netRel"))))
    stop("The saved BFI25 profiles belong to a different netRel build.")
  ids <- paste0("draw_",seq_len(500L))
  full <- c(ids,"lower","upper",paste0("corner_",seq_len(500L)))
  pool <- rownames(stats::na.omit(psych::bfi[1:25]))
  stopifnot(identical(dim(x),c(300L,25L)), identical(cache$sample,rownames(x)),
            length(cache$calibration)==2136L, identical(cache$calibration,setdiff(pool,rownames(x))),
            identical(cache$nodes,colnames(x)), is.character(cache$R), length(cache$R)==1L,
            identical(cache$seed,c(sample=2025L,profile=2026L)))
  expected <- stats::cor(x)
  check_fit <- function(fit,nm) {
    ord <- c("observed",nm)
    stopifnot(isTRUE(all.equal(fit$input$R,expected,tolerance=1e-12)),
              identical(dimnames(fit$networks),list(names(x),names(x),ord)),
              all(is.finite(fit$networks)),
              identical(as.character(fit$diagnostics$scenario),ord),
              isTRUE(all(fit$diagnostics$admissible)), all(fit$diagnostics$status=="ok"))
  }
  check_design <- function(reg,nm,type) {
    stopifnot(identical(reg$design,type),identical(reg$gamma,.50),
              identical(rownames(reg$totals),nm), identical(rownames(reg$profiles),nm),
              identical(colnames(reg$profiles),names(x)),
              all(is.finite(reg$profiles)&reg$profiles>=.83&reg$profiles<=.95))
    for (rule in c("fixed","retuned")) {
      fit <- reg$fits[[rule]]
      check_fit(fit,nm)
      stopifnot(length(fit$diagnostics$lambda)==length(nm)+1L,
                all(is.finite(fit$diagnostics$lambda)))
    }
  }
  check_fit(cache$fits$direct,ids)
  u <- cache$fits$regularized
  b <- cache$combined
  check_design(u,ids,"uniform")
  check_design(b,full,"combined")
  stopifnot(all(b$profiles["lower",]==.83), all(b$profiles["upper",]==.95),
            all(b$profiles[503:1002,] %in% c(.83,.95)),
            all(u$profiles==b$profiles[ids,]))
  for (rule in c("fixed","retuned"))
    stopifnot(identical(u$fits[[rule]]$networks,
                        b$fits[[rule]]$networks[,,c("observed",ids)]))
  invisible(TRUE)
}

verified_profiles <- function(x,file=profile_file) {
  if (!file.exists(file))
    stop("The saved BFI25 profiles are missing. Extract the complete Explorer archive again.")
  if (!identical(profile_hash(file),cache_sha))
    stop("The saved BFI25 profiles failed the SHA-256 check. Extract a matching archive.")
  store <- readRDS(file)
  tryCatch(validate_profiles(store,x),error=function(e)
    stop("The saved BFI25 profiles failed validation. ",conditionMessage(e)))
  store
}

evaluated_for <- function(opts,plan,x) {
  if (!matches_plan(opts,plan) || !is.null(error_spec(opts))) return(NULL)
  cache <- verified_profiles(x)
  tau <- opts$effect_threshold
  tables <- c("scenario_profiles","scenario_edges","scenario_summary",
              "selection_effect","scenario_correlations")
  out <- setNames(lapply(tables,function(id)
    netRel::netrel_table(cache$fits,id,effect_threshold=tau)),tables)
  out$evaluated_reliabilities <- data.frame(profile=rownames(cache$fits$regularized$profiles),
                                          cache$fits$regularized$profiles)
  out$design <- data.frame(source_sha256=candidate_sha,version=cache$version,
    effect_threshold=tau,participants=nrow(x),sample_seed=2025,profile_seed=2026,
    design="500 matched independent uniform draws",lower=.83,upper=.95,
    gamma=.50,source_R=cache$R,profile_source=cache$profile_source)
  out
}
selection_for <- function(opts, evaluated=NULL) {
  if (is.null(evaluated)) return(NULL)
  stopifnot(is.data.frame(evaluated$scenario_edges),
            nrow(evaluated$scenario_edges)==900L*length(opts$effect_threshold))
  tab <- select_edge(evaluated$scenario_edges,opts$left,opts$right)
  d <- tab[tab$effect_threshold==opts$effect_threshold[1],,drop=FALSE]
  keep <- c("n_positive","n_zero","n_negative")
  res <- d[1,c("node1","node2"),drop=FALSE]
  for (policy in c("retuned","fixed")) {
    part <- d[d$estimator==policy,keep,drop=FALSE]
    stopifnot(nrow(part)==1L, !anyNA(part), sum(part)==500L)
    names(part) <- paste(policy,c("positive","zero","negative"),"n",sep="_")
    res <- cbind(res,part)
  }
  res
}
