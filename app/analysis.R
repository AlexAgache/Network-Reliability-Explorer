# All edge estimates and enclosure calculations use the installed package.
candidate_sha <- "dbcbd219bf7138c399430ec60103a20c34a778628a074597cfb3e2c47643945e"
explorer_version <- "1.0.0"
sample_label <- function(dataset) {
  switch(dataset, bfi25 = "Network subsample, n = 300",
         bfi5 = "Full analysis sample, N = 2,694",
         spi = "Full analysis sample, N = 4,000",
         figure = "Illustrative correlation matrix", "Selected local sample")
}
explorer_label <- function() sprintf("Network Reliability Explorer V%s (netRel %s)",
                                     explorer_version, getNamespaceVersion("netRel"))
check_candidate <- function() {
  if (!requireNamespace("netRel", quietly = TRUE) ||
      as.character(getNamespaceVersion("netRel")) != "0.9.0" ||
      !"effect_threshold" %in% names(formals(netRel::netrel_sensitivity))) {
    stop("Start a fresh R session with the installed netRel 0.9.0.")
  }
  path <- normalizePath(getNamespaceInfo(asNamespace("netRel"),"path"))
  # A hosted library can follow another library without a netRel installation.
  # Reject a shadowed namespace. The local launcher also verifies its own library.
  visible <- find.package("netRel", lib.loc = .libPaths(), quiet = TRUE)
  if (!length(visible) || !identical(path, normalizePath(visible[1L])))
    stop("Restart R with the matching netRel installation first in the library search order.")
  marker <- file.path(dirname(path),"source.sha256")
  if (file.exists(marker) && !identical(readLines(marker), candidate_sha))
    stop("This Explorer requires the matching netRel 0.9.0 source archive.")
  if (!file.exists(marker)) {
    # Distinguish installations with different documentation under the same version.
    news <- file.path(path, "NEWS.md")
    if (!file.exists(news) || !identical(profile_hash(news), "b1161229f79f3ce7f57d21ac5c371998d79bbaa55ae7c08828ac7b625a01522f"))
      stop("Install netRel 0.9.0 from the source supplied with this Explorer.")
  }
}

# The exported file can use the installed companion or a standalone package.
replay_setup <- function(require_folder = FALSE) c(
  sprintf('source_hash <- "%s"',candidate_sha),
  'root <- Sys.getenv("NETREL_EXPLORER", unset = ".")',
  'local_copy <- nzchar(Sys.getenv("NETREL_EXPLORER")) || file.exists(file.path(root,"app","analysis.R"))',
  if (require_folder) 'if (!local_copy) stop("Set NETREL_EXPLORER to the extracted Explorer folder.")',
  'if (local_copy) {',
  '  lib <- file.path(root, "..", "netRel-runtime-0.9.0", R.version$platform, paste0("R-",getRversion()))',
  '  marker <- file.path(lib,"source.sha256")',
  '  if (!file.exists(file.path(root,"app","analysis.R")) || !file.exists(marker) ||',
  '      !identical(readLines(marker, warn=FALSE),source_hash))',
  '    stop("Run install.R in the matching Explorer folder and check NETREL_EXPLORER.")',
  '  .libPaths(c(lib,.libPaths()))',
  '}',
  'if (!requireNamespace("netRel", quietly=TRUE) ||',
  '    as.character(getNamespaceVersion("netRel")) != "0.9.0" ||',
  '    (local_copy && !identical(normalizePath(getNamespaceInfo(asNamespace("netRel"),"path")),',
  '                             normalizePath(file.path(lib,"netRel"),mustWork=FALSE))))',
  '  stop("Start a fresh session with the matching netRel installation.")',
  'library(netRel)')

demo_data <- function(id) {
  switch(id,
    figure = {
      ids <- c("Memory", "Reading", "Vocabulary")
      matrix(c(1, .35, .49, .35, 1, .50, .49, .50, 1), nrow = 3,
             dimnames = list(ids, ids))
    },
    bfi25 = {
      x <- stats::na.omit(psych::bfi[, seq_len(25)])
      # Use the same sample as Application B without altering the session RNG.
      existed <- exists(".Random.seed", .GlobalEnv, inherits = FALSE)
      if (existed) state <- get(".Random.seed", .GlobalEnv)
      old <- RNGkind()
      on.exit({
        do.call(RNGkind, as.list(old))
        if (existed) assign(".Random.seed", state, .GlobalEnv)
        else if (exists(".Random.seed", .GlobalEnv, inherits = FALSE))
          rm(".Random.seed", envir = .GlobalEnv)
      })
      set.seed(2025, kind = "Mersenne-Twister", normal.kind = "Inversion",
               sample.kind = "Rejection")
      x[sample(nrow(x), 300L), ]
    },
    bfi5 = stats::na.omit(psych::bfi[, paste0("N", 1:5)]),
    spi = psychTools::spi[, 11:45],
    stop("Choose one of the four examples.")
  )
}

demo_options <- function(id = "bfi25") {
  x <- demo_data(id)
  selection <- switch(id, figure = colnames(x), bfi25 = c("E4", "E5", "A4"), bfi5 = c("N2", "N4", "N3"),
                      spi = c("q_253", "q_952", names(x)[3]))
  list(dataset = id, mode = "bounds", overrides = "", left = selection[1], right = selection[2], vary = selection[3],
       lo = if (id == "bfi5") .65 else if (id == "spi") .822 else .83, hi = if (id == "bfi5") .90 else .95,
       first_lo = .76, first_hi = .95, search = "auto", budget = 1024L,
       accuracy = .001, effect_threshold=.10, band=TRUE, extra="")
}

# Only imported matrices carry the confirmed sample size. Keep the Figure 1
# correlation matrix as an example with no sample size.
model_input <- function(x) {
  n <- attr(x, "n", exact=TRUE)
  if (is.matrix(x) && length(n)==1L && is.finite(n)) list(R=x,n=as.integer(n)) else x
}

plan_for <- function(opts, x) {
  if (!all(c(opts$left, opts$right, opts$vary) %in% colnames(x)))
    stop("Use items from the selected dataset.")
  if (!is.finite(opts$budget) || opts$budget < 0 || opts$budget != floor(opts$budget) ||
      opts$budget > 8192) stop("Use a whole number of splits from 0 to 8,192.")
  if (!is.finite(opts$accuracy) || opts$accuracy <= 0 ||
      opts$accuracy > 1) stop("Choose a positive accuracy up to 1.")
  # Overrides replace the relevant group defaults before any validity check.
  nodes <- colnames(x)
  lower <- rep(opts$lo,length(nodes))
  upper <- rep(opts$hi,length(nodes))
  if (opts$dataset == "bfi5") {
    lower[1:2] <- opts$first_lo
    upper[1:2] <- opts$first_hi
  }
  edit_bounds(data.frame(node=nodes,lower=lower,upper=upper),opts$overrides)
}

select_edge <- function(tab, a, b) {
  tab[(tab$node1 == a & tab$node2 == b) |
      (tab$node1 == b & tab$node2 == a), , drop = FALSE]
}

# These two paths illustrate evaluated profiles. They do not certify every
# reliability between successive grid points.
example_paths <- function(x, plan, opts, fixed_network = NULL) {
  lower <- setNames(plan$lower, plan$node)
  upper <- setNames(plan$upper, plan$node)
  if (!is.null(fixed_network)) {
    # One fitted profile, even when both illustrative paths collapse to it.
    endpoints <- sort(match(c(opts$left,opts$right),colnames(fixed_network)))
    return(data.frame(path=opts$vary, reliability=unname(lower[opts$vary]),
      weight=fixed_network[endpoints[1],endpoints[2]], status="ok",
      as.data.frame(as.list(lower)), row.names=NULL, check.names=FALSE))
  }
  make_path <- function(lo, hi, mode) {
    if (lo > hi) return(NULL)
    grid <- netRel::netrel_grid(colnames(x), unique(seq(lo, hi, length.out = 61L)),
        mode = mode, node = opts$vary, baseline = lower)
    fit <- netRel::netrel(model_input(x), reliability = grid, coef_type = "assumed", error_cov=error_spec(opts))
    e <- select_edge(fit$edges, opts$left, opts$right)
    rows <- match(rownames(grid), e$scenario)
    stopifnot(!anyNA(rows))
    data.frame(path = if (mode == "all") "common" else opts$vary,
               reliability = grid[, opts$vary], weight = e$partial[rows],
               status = fit$diagnostics$status[match(rownames(grid),
                                                     fit$diagnostics$scenario)],
               as.data.frame(grid), row.names = NULL, check.names = FALSE)
  }
  common <- if (any(lower < upper)) make_path(max(lower), min(upper), "all")
  rbind(common, make_path(lower[opts$vary], upper[opts$vary], "one"))
}

source("profiles.R", local=TRUE)
source("shared-errors.R", local=TRUE)

# Only the focal maximum and illustrative paths depend on the pair.
# A path-item edit reuses the previously bounded maximum as well.
focus_result <- function(out, opts, x) {
  previous <- out$opts
  out$opts <- opts
  if (!identical(out$diagnostics$status, "ok")) return(out)
  if (opts$left == opts$right) {
    out$focused <- out$selection <- out$paths <- NULL
    out$focus_error <- "Choose two different items to inspect a pair."
    return(out)
  }
  out$focus_error <- NULL
  pair <- c(opts$left, opts$right)
  changed <- is.null(out$focused) || !identical(pair,c(previous$left, previous$right))
  notes <- out$network_notes
  capture_notes <- function(expr) withCallingHandlers(expr, warning = function(w) {
    notes <<- unique(c(notes, conditionMessage(w)))
    invokeRestart("muffleWarning")
  })
  if (changed) {
    out$focused <- capture_notes(netRel::netrel_sensitivity(model_input(x),
      ranges=out$plan, error_cov=error_spec(opts), focal=pair, target="max_abs", search=opts$search,
      tolerance=opts$accuracy, max_splits=as.integer(opts$budget), max_corners=1024L))
    out$selection <- selection_for(opts,out$evaluated)
  }
  if (changed || !identical(previous$vary,opts$vary)) {
    out$paths <- capture_notes(example_paths(x, out$plan, opts, out$signs$network))
    if (out$diagnostics$n_varying == 0L && out$diagnostics$margin < .05)
      out$paths$status <- "near-singular"
    out$notes <- notes
  }
  out
}

demo_run <- function(opts, x = demo_data(opts$dataset), comparison = NULL) {
  opts <- validated_options(opts)
  check_candidate()
  plan <- plan_for(opts, x)
  if (opts$left == opts$right) stop("Choose two different items for the edge.")
  notes <- character()
  capture_notes <- function(expr) withCallingHandlers(expr, warning = function(w) {
    notes <<- unique(c(notes, conditionMessage(w)))
    invokeRestart("muffleWarning")
  })
  k <- error_spec(opts)
  assess <- function(tau, compare=FALSE) capture_notes(netRel::netrel_sensitivity(
    model_input(x),ranges=plan, error_cov=k, compare=compare, effect_threshold=tau,
    search=opts$search,tolerance=opts$accuracy,max_splits=as.integer(opts$budget),max_corners=1024L))
  if (!is.null(k) && is.null(comparison)) comparison <- assess(opts$effect_threshold[1L],TRUE)
  signs <- if (!is.null(comparison) && length(opts$effect_threshold)==1L)
    comparison$fits$shared else assess(opts$effect_threshold)
  info <- signs$diagnostics
  out <- list(opts = opts, n = sample_size(x), plan = plan, diagnostics = info,
              version = as.character(utils::packageVersion("netRel")),
              signs = signs, notes = notes, sha256=candidate_sha)
  if (!is.null(comparison)) {
    out$comparison <- comparison
    out$compare_summary <- comparison$summary
    out$compare_pairs <- comparison$all_pairs
    out$implied <- signs$error_details
  }
  if (info$status != "ok") {
    high <- setNames(plan$upper,plan$node)
    top <- capture_notes(netRel::netrel(model_input(x),reliability=high,coef_type="assumed",error_cov=k))$diagnostics
    out$upper_margin <- top$margin[top$scenario=="fixed"]
    return(out)
  }
  for (what in c("effect_summary","effect_thresholds","magnitude_summary","exceptions"))
    out[[what]] <- netRel::netrel_table(signs,what)
  # The flat export and client tables carry the denominator in every row.
  attr(out$effect_thresholds, "total_pairs") <- NULL
  out$evaluated <- capture_notes(evaluated_for(opts,plan,x))
  out$network_notes <- notes
  focus_result(out, opts, x)
}

# One full-precision R object plus CSV files for inspection outside R.
write_csv <- function(x, name) {
    if (is.null(x)) return()
    d <- as.data.frame(x, stringsAsFactors = FALSE)
    d[] <- lapply(d, function(v) {
      if (!is.double(v)) return(v)
      # Encode the full decimal precision. The RDS preserves the exact
      # bits even if a CSV reader rounds the last digit differently.
      ifelse(is.na(v), NA_character_, formatC(v, format = "g", digits = 17L,
                       width = 1L, decimal.mark = "."))
    })
    utils::write.csv(d, name, na = "", row.names = FALSE, fileEncoding = "UTF-8")
  }

export_analysis <- function(result, file, extra = NULL) {
  stage <- tempfile("netrel-demo-")
  dir.create(stage)
  previous <- getwd()
  on.exit({ setwd(previous); unlink(stage, recursive = TRUE) }, add = TRUE)
  file <- file.path(normalizePath(dirname(file)), basename(file))
  assets <- list(css=readLines("www/results.css"), js=readLines("www/results.js"))
  setwd(stage)
  result$explorer <- explorer_version
  result$fit <- NULL
  saveRDS(result, "assessment.rds")
  write <- write_csv
  error_export(result,write)
  details <- result$opts
  details$effect_threshold <- paste(rnum(details$effect_threshold),collapse=" ")
  details <- c(details, list(explorer=explorer_version, sample=sample_label(result$opts$dataset),source_sha256=candidate_sha, comparison="absolute weight >= threshold", participants = result$n, netRel = result$version,
                  R = as.character(getRversion()), method = "pearson",
                  estimation = "unregularized", measurement_errors = error_label(result$opts)))
  if (result$opts$dataset != "bfi5") details[c("first_lo", "first_hi")] <- NULL
  write(details, "choices.csv")
  writeLines(c(analysis_code(result),extra$view$code,extra$pairs$code), "reproduce.R")
  writeLines(result$notes, "warnings.txt")
  writeLines(paste("Magnitude threshold",paste(tau_label(show_value(result$opts$effect_threshold)), collapse=", "),
    "inclusive for either sign."),"threshold-rule.txt")
  if (!is.null(result$current)) {
    write(result$profile, "current-profile.csv")
    write(result$current, "selected-edge.csv")
    write(result$diagnostics, "point-diagnostics.csv")
    write(result$threshold, "threshold.csv")
    write(result$paths, "illustrated-path.csv")
    graph <- as.character(point_chart(result,standalone=TRUE))
    writeLines(sub("(?s)^.*?(<svg.*</svg>).*?$","\\1",graph,perl=TRUE),"point.svg")
    writeLines(c(scope_line(result$opts$dataset,result$opts),explorer_label(),sample_label(result$opts$dataset), "Fixed observed correlations and unregularized partial correlations.",
      "Run reproduce.R with netRel 0.9.0 and the packages for this example. Set NETREL_EXPLORER to reuse the local Explorer installation.",
      "The R script re-creates the selected analysis. The profile lists every assumed reliability.",
      "Inversion requires a reliability margin above 0.0000001. Blank weights indicate an unavailable estimate.",
      "A sign-change threshold applies only to the named varying item and fixed other reliabilities.",
      "The RDS contains full numerical precision. The plotted path contains evaluated values only.",
      result$notes), "README.txt")
  } else {
  write(result$plan, "ranges.csv")
  write(result$diagnostics, "compatibility.csv")
  for (part in c("signs", "focused")) {
    assessment <- result[[part]]
    if (is.null(assessment)) next
    write(assessment$edges, paste0(part, "-edges.csv"))
    write(assessment$witnesses, paste0(part, "-profiles.csv"))
    scalar <- vapply(assessment$settings, function(x) is.atomic(x) && length(x) == 1L,
                     logical(1))
    write(assessment$settings[scalar], paste0(part, "-settings.csv"))
  }
  write(result$paths, "illustrated-paths.csv")
  write(result$selection, "separate-EBICglasso-example.csv")
  for (name in c("effect_summary","effect_thresholds","magnitude_summary","exceptions"))
    write(result[[name]],paste0(name,".csv"))
  for (name in names(result$evaluated))
    write(result$evaluated[[name]],paste0(name,".csv"))
  if (!is.null(result$effect_summary)) {
    write(result$signs$sign_summary,"sign_summary.csv")
    write(result$signs$witnesses,"witnesses.csv")
    grDevices::pdf("overview-and-intervals.pdf",title=explorer_label(),width=10,height=6.5)
    tryCatch({
      if (!is.null(result$comparison) && all(result$compare_summary$compatible)) {
        plot(result$comparison)
        plot(result$comparison,classification="sign")
      }
      plot(result$signs)
      for (t in result$opts$effect_threshold)
        for (page in seq_len(ceiling(nrow(result$signs$edges)/15)))
          plot(result$signs,view="intervals",effect_threshold=t,top=15,page=page)
    },finally=grDevices::dev.off())
    writeLines(as.character(network_panel(result,standalone=TRUE,assets=assets)),"explore.html",useBytes=TRUE)
  }
  writeLines(c("Sensitivity to assumed measurement reliabilities",scope_line(result$opts$dataset,result$opts),explorer_label(),sample_label(result$opts$dataset),
    "The sample is fixed. The ranges are illustrative.",
    "The magnitude threshold is inclusive for either sign. The default is \u03c4 = .10. Choose a value relevant to your research question.",
    "Open explore.html locally for accessible tables, interactive plots and pair filters when the ranges are admissible.",
    "Run reproduce.R with netRel 0.9.0 and the packages for this example. Set NETREL_EXPLORER to reuse the local Explorer installation.",
    "The signs files cover all pairs over the specified ranges. Reference weights come from the network estimated from the observed correlations.",
    if (!is.null(result$comparison))
      paste("The shared error comparison uses the first threshold",rnum(result$opts$effect_threshold[1]),"under identical reliability assumptions. See error-model-pairs.csv."),
    "For each threshold inspect effect_thresholds.csv. The sign_status and magnitude columns give separate conclusions.",
    "The stop_reason column identifies open cases. A true budget_exhausted flag means that more splits could affect a decision.",
    "The focused files bound the largest absolute weight of the selected pair.",
    "Both bounds apply to one maximum. Their difference describes numerical precision.",
    "A profile contains a reliability for every item. Group the rows by edge and role.",
    "The displayed paths contain only evaluated values. The recorded reliabilities allow each calculation to be checked.",
    "The exploratory EBICglasso example, when included, summarizes 500 profiles at .83 to .95, seed 2026 and gamma .50.",
    if (!is.null(extra$overview)) "For the separate regularized comparison run overview.R. See overview-notes.txt.",
    "For penalized estimates a zero means the estimator did not select that edge.",
    "The RDS contains the original package outputs and full numerical precision.",
    result$notes), "README.txt")
  }
  if (!is.null(extra)) export_view_files(extra, result, function(name) name, write)
  if (!is.null(extra$overview)) overview_files(extra$overview,write)
  status <- utils::zip("results.zip", list.files(), flags = "-qX")
  if (status != 0L || !file.copy("results.zip", file, overwrite = TRUE))
    stop("Unable to create the export ZIP.")
  invisible(file)
}
