# Custom downloads have a separate, closed schema. Never serialize the upload,
# the package fit, its input, Shiny state, arbitrary notes, or raw editor text.
# Rebuild even the allowed tables, dropping row names and nested attributes.
export_field <- function(x) {
  stopifnot(is.null(dim(x)), typeof(x) %in% c("character", "integer", "double", "logical"))
  attributes(x) <- NULL
  x
}

export_table <- function(x, fields) {
  if (is.null(x)) return(NULL)
  cols <- strsplit(fields, " ", fixed = TRUE)[[1L]]
  stopifnot(is.data.frame(x), all(cols %in% names(x)))
  list2DF(setNames(lapply(cols, function(id) export_field(x[[id]])), cols))
}

custom_recipe <- function(result, prepared) {
  o <- result$opts
  s <- prepared$settings
  ids <- export_field(s$ids)
  key <- export_table(prepared$key, "id position original label display")
  stopifnot(identical(o$dataset, "custom"), o$mode %in% c("one", "common", "bounds"),
            all(grepl("^V[0-9]+$", ids)), !anyDuplicated(ids),
            identical(ids, key$id), identical(ids, colnames(prepared$R)),
            identical(ids, rownames(prepared$R)), result$n == prepared$n,
            all(c(o$left, o$right, o$vary) %in% ids), s$format %in% c("csv", "sav","network"))
  opts <- list(dataset = "custom", mode = export_field(o$mode),
               left = export_field(o$left), right = export_field(o$right),
               vary = export_field(o$vary), effect_threshold = export_field(o$effect_threshold))
  settings <- list(format = export_field(s$format), ids = ids, complete = isTRUE(s$complete),
                   method = "Pearson", estimator = "invert",
                   measurement_errors = if (is.null(error_spec(o))) "independent" else error_label(o))
  if (!is.null(o$err_mode)) {
    stopifnot(o$err_mode %in% c("pair","all"),o$err_unit %in% c("percent","covariance"),
              all(error_items(o) %in% ids))
    opts$err_mode <- export_field(o$err_mode)
    opts$err_unit <- export_field(o$err_unit)
    opts$err_nodes <- paste(error_items(o),collapse=" ")
    opts$err_value <- as.numeric(o$err_value)
  }
  if (s$format == "csv") {
    stopifnot(s$sep %in% c(",", ";"), s$dec %in% c(".", ","))
    settings$sep <- export_field(s$sep)
    settings$dec <- export_field(s$dec)
    settings$missing <- export_field(as.character(s$missing))
  } else if (s$format=="sav") settings$haven <- as.character(getNamespaceVersion("haven"))
  else settings$source_kind <- s$source_kind
  out <- list(explorer = explorer_version, version = as.character(getNamespaceVersion("netRel")), sha256 = candidate_sha,
              r_version = as.character(getRversion()), key = key, settings = settings,
              original_n = as.integer(prepared$original_n), excluded = as.integer(prepared$excluded),
              n = as.integer(prepared$n))
  if (o$mode == "bounds") {
    stopifnot(o$search %in% c("auto", "adaptive", "corners"))
    opts$search <- export_field(o$search)
    opts$budget <- as.integer(o$budget)
    opts$accuracy <- export_field(o$accuracy)
    out$plan <- export_table(result$plan, "node lower upper inherited")
    stopifnot(identical(out$plan$node, ids),is.logical(out$plan$inherited))
  } else {
    opts$band <- isTRUE(o$band)
    out$profile <- export_table(result$profile, "item rho")
    stopifnot(identical(out$profile$item, ids))
  }
  if (s$format=="network") out$R <- matrix(as.double(prepared$R),length(ids),dimnames=list(ids,ids))
  out$opts <- opts
  out
}

custom_aggregates <- function(result, prepared) {
  d <- custom_recipe(result, prepared)
  ids <- d$settings$ids
  d$R <- matrix(as.double(prepared$R), length(ids), dimnames = list(ids, ids))
  k <- !is.null(error_spec(d$opts))
  if (k) {
    d$implied <- export_table(result$implied, "profile from to kappa delta")
    d$compare_pairs <- export_table(result$compare_pairs,if (d$opts$mode=="bounds")
      paste("model edge node1 node2 sign_from sign_to magnitude_from magnitude_to",
            "sign_changed magnitude_changed direction_from direction_to direction_changed class_from class_to",
            "changed unresolved effect_threshold") else
      "edge node1 node2 independent shared difference threshold opposite_signs magnitude_changed")
    d$compare_summary <- export_table(result$compare_summary,
      paste("model compatible margin error_margin pairs sign_changed magnitude_changed changed percent_changed",
            "unresolved reason sign_or_magnitude direction_changed percent_direction percent_sign",
            "percent_magnitude always sometimes never open assumption effect_threshold"))
  }
  if (d$opts$mode != "bounds") {
    d$diagnostics <- export_table(result$diagnostics, paste(
      "scenario status admissible margin near_singular margin_status certification lambda_boundary",
      "min_eigen_latent_cov min_eigen_latent_cor condition_latent_cor rho_min rho_max lambda lambda_index"))
    d$current <- export_table(result$current, paste("node1 node2 input unadjusted adjusted direction",
      "margin status limit pd_tol zero_tol effect_threshold reached"))
    d$threshold <- export_table(result$threshold, paste("varied node1 node2 edge lower upper",
      "weight_lower weight_upper threshold status reference limit exploratory fixed"))
    d$paths <- export_table(result$paths, "reliability weight margin status")
    if(k) {
      d$diagnostics$error_margin <- export_field(result$diagnostics$error_margin)
      d$current$error_margin <- export_field(result$current$error_margin)
      d$current$upper_limit <- export_field(result$current$upper_limit)
      d$paths$independent <- export_field(result$paths$independent)
      d$paths$error_margin <- export_field(result$paths$error_margin)
      if (!is.null(d$threshold)) d$threshold$upper_limit <- export_field(result$threshold$upper_limit)
    }
    return(d)
  }
  diagnostics <- "status margin condition_bound n_nodes n_varying corner_cost n_fixed"
  if (k) diagnostics <- paste(diagnostics,"error_margin error_ok")
  fixed <- isTRUE(result$diagnostics$n_varying == 0L)
  common <- paste("edge node1 node2 sign_status basis target requested_search actual_search",
    "n_controls_varying splits evaluations sign_reason stop_reason zero_tol tolerance",
    "max_lower max_upper gap accuracy_met")
  if (fixed) common <- paste(common, "weight")
  edges <- paste(common, "unadjusted P_lower P_upper N_lower N_upper min_lower min_upper",
    "signed_min_lower signed_min_upper signed_max_lower signed_max_upper span_lower span_upper",
    "imbalance evidence max_splits max_corners witness_min witness_max min_profile max_profile")
  witnesses <- "edge node1 node2 role weight node reliability"
  assessment <- function(a, all_pairs) {
    if (is.null(a)) return(NULL)
    fields <- c("version", "target", "search", "method", "max_splits", "max_corners",
                "tolerance", "zero_tol", "pd_tol", if (all_pairs) "effect_threshold")
    list(settings = setNames(lapply(fields, function(id) export_field(a$settings[[id]])), fields),
         diagnostics = export_table(a$diagnostics, diagnostics),
         edges = export_table(a$edges, if (all_pairs) edges else common),
         witnesses = export_table(a$witnesses, if (all_pairs) paste(witnesses, "profile_id") else witnesses))
  }
  d$diagnostics <- export_table(result$diagnostics, diagnostics)
  if (length(result$upper_margin)) d$upper_margin <- as.double(result$upper_margin)
  d$signs <- assessment(result$signs, TRUE)
  if (k) d$signs$error_cov <- matrix(as.double(result$signs$error_cov),length(ids),dimnames=list(ids,ids))
  d$focused <- assessment(result$focused, FALSE)
  d$signs$sign_summary <- export_table(result$signs$sign_summary,
    "positive negative both_signs zero_contact identically_zero open total")
  d$effect_summary <- export_table(result$effect_summary,
    "effect_threshold class sign position n total percent interpretation positive_only negative_only")
  d$effect_thresholds <- export_table(result$effect_thresholds, paste(c(edges,
    "effect_threshold total", if (fixed) "reached",
    "positive_reached negative_reached magnitude class interpretation reason budget_exhausted threshold_gap reached_direction sample_conclusion next_step"),
    collapse = " "))
  d$magnitude_summary <- export_table(result$magnitude_summary,
    "effect_threshold always sometimes never open stable_sometimes total")
  d$exceptions <- export_table(result$exceptions, "reason n effect_threshold total percent")
  d$paths <- export_table(result$paths, paste(c("path reliability weight status", ids), collapse = " "))
  d
}

# Render only the small recipe on slider edits. The script runs both before
# and after download. Treat all free text as UTF-8 data, never as R syntax.
custom_code <- function(result, prepared) custom_script(custom_recipe(result, prepared))

custom_script <- function(d) {
  o <- d$opts
  s <- d$settings
  numbers <- function(x) paste0("c(", paste(rnum(x), collapse = ", "), ")")
  # JSON arrays retain empty, duplicate and quoted headers. Base64 keeps
  # arbitrary strings out of executable statements and the HTML code block.
  metadata <- list(original = d$key$original, label = d$key$label, display = d$key$display,
                   missing = as.character(s$missing))
  json <- jsonlite::toJSON(metadata, na = "null", auto_unbox = FALSE)
  encoded <- strsplit(jsonlite::base64_enc(charToRaw(enc2utf8(json))), "\n", fixed = TRUE)[[1L]]
  c(paste0("# ",explorer_label()), sprintf("# R %s. Use the matching Explorer installation.", d$r_version),
    if (s$format=="network") '# Reuse the aggregate Pearson matrix from the checked network.' else
      '# Select the original file locally, or set NETREL_INPUT for a noninteractive run.',
    replay_setup(require_folder=TRUE),
    'app <- file.path(root, "app")',
    'for (module in c("english.R", "read-data.R", "analysis.R", "explore.R"))',
    '  source(file.path(app, module), local = TRUE, chdir = TRUE, encoding = "UTF-8")',
    sprintf('stopifnot(identical(candidate_sha, "%s"))', d$sha256),
    'check_candidate()',
    '',
    '# Selected names, variable labels, display names and missing codes as data.',
    'metadata <- jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(paste0(',
    paste0('  "', encoded, '"', ifelse(seq_along(encoded) < length(encoded), ",", "")),
    '))))',
    sprintf('ids <- c(%s)', paste(sprintf('"%s"', s$ids), collapse = ", ")),
    sprintf('complete_cases <- %s', s$complete),
    if (s$format == "sav") sprintf('# SPSS import used haven %s, with system and user missing values.', s$haven),
    if (s$format=="network") c(
       sprintf('x <- matrix(%s, nrow = length(ids), dimnames = list(ids,ids))',numbers(as.double(d$R))),
       sprintf('attr(x,"n") <- %dL',d$n),
       'prepared <- list(R=x,n=attr(x,"n"),key=data.frame(id=ids,display=metadata$display))') else c(
    'prepared <- local({',
    '  path <- Sys.getenv("NETREL_INPUT")',
    '  if (!nzchar(path)) path <- file.choose()',
    if (s$format == "csv") c(
      sprintf('  original <- read_local_data(path, "csv", sep = "%s", dec = "%s",', s$sep, s$dec),
      '                              missing = as.character(metadata$missing))')
    else '  original <- read_local_data(path, "sav")',
    '  prepare_local(original, ids, metadata$display, complete = complete_cases)',
    '})',
    'stopifnot(identical(prepared$key$original, as.character(metadata$original)),',
    '          identical(prepared$key$label, as.character(metadata$label)),',
    sprintf('          prepared$original_n == %dL, prepared$excluded == %dL, prepared$n == %dL)',
            d$original_n, d$excluded, d$n)),
    '# Pearson correlations of recorded scores. Direct inversion.',
    '# The Explorer passes list(R = x, n = prepared$n) to netRel.',
    'x <- prepared$R',
    'stopifnot(identical(colnames(x), ids), attr(x, "n") == prepared$n)',
    sprintf('tau <- %s  # |w| >= tau', numbers(o$effect_threshold)),
    sprintf('opts <- list(dataset = "custom", mode = "%s", effect_threshold = tau,', o$mode),
    sprintf('             left = "%s", right = "%s", vary = "%s")', o$left, o$right, o$vary),
    if (!is.null(o$err_mode)) c(
       sprintf('opts$err_mode <- "%s"',o$err_mode),
       sprintf('opts$err_nodes <- "%s"',o$err_nodes),
       sprintf('opts$err_unit <- "%s"',o$err_unit),
       sprintf('opts$err_value <- %s',rnum(o$err_value)),
       error_code(o)),
    if (o$mode == "bounds") c(
      '# Effective lower and upper bounds in the selected order. Equal bounds fix an item.',
      sprintf('lower <- %s', numbers(d$plan$lower)),
      sprintf('upper <- %s', numbers(d$plan$upper)),
      '# An explicit override can be numerically identical to the shared setting.',
      sprintf('inherited <- c(%s)',paste(d$plan$inherited,collapse=", ")),
      'first_default <- if (any(inherited)) which(inherited)[1] else 1L',
      'opts$lo <- lower[first_default]',
      'opts$hi <- upper[first_default]',
      'opts$overrides <- paste(ids[!inherited], rnum(lower[!inherited]),',
      '                        rnum(upper[!inherited]), collapse = "\\n")',
      sprintf('opts$search <- "%s"', o$search),
      sprintf('opts$budget <- %dL  # max_splits per pair, max_corners = 1024', o$budget),
      sprintf('opts$accuracy <- %s', rnum(o$accuracy)),
      '# netRel::netrel_sensitivity for all pairs and a focused maximum absolute weight.',
      if (is.null(error_spec(o))) 'result <- with_explorer_english(demo_run(opts, x = x))' else c(
        '# Compare error models at the first threshold over the same ranges.',
        'ranges <- netRel::netrel_ranges(ids, lower = lower, upper = upper)',
        'print(netRel::netrel_limits(list(R=x, n=prepared$n), ranges=ranges, error_cov=shared), digits=7)',
        'comparison <- netRel::netrel_sensitivity(list(R=x, n=prepared$n), ranges=ranges,',
        '  effect_threshold=tau[1], error_cov=shared, compare=TRUE, search=opts$search,',
        '  tolerance=opts$accuracy, max_splits=opts$budget, max_corners=1024L)',
        'print(comparison)',
        'changes <- netRel::netrel_table(comparison,"changes")',
        'if (interactive() && all(comparison$summary$compatible)) plot(comparison)',
        'result <- with_explorer_english(demo_run(opts, x=x, comparison=comparison))'),
      'signs <- result$signs',
      'focused <- result$focused',
      'print(result$diagnostics)',
      'if (!is.null(focused)) {',
      '  print(result$effect_summary)',
      '  print(focused$edges)',
      '  if (interactive()) plot(signs, effect_threshold = tau[1])',
      '}')
    else c(
      sprintf('rho <- setNames(%s, ids)', numbers(d$profile$rho)),
      'opts$value <- unname(rho[opts$vary])',
      sprintf('opts$band <- %s', o$band),
      if (o$mode == "one") c(
        'opts$base <- rho[[1]]',
        'held <- ids[ids != opts$vary]',
        'opts$extra <- paste(held, rnum(rho[held]), collapse = "\\n")'),
      '# netRel::netrel at the current reliabilities and along the illustrated path.',
      'result <- with_explorer_english(point_run(opts, x = x))',
      if (!is.null(error_spec(o))) c(
        '# The same observed correlations and reliabilities under both error models.',
        'print(netRel::netrel_limits(list(R=x, n=prepared$n), reliability=rho, error_cov=shared), digits=7)',
        'independent <- netRel::netrel(list(R=x,n=prepared$n), reliability=rho, coef_type="assumed")',
        'fit <- netRel::netrel(list(R=x,n=prepared$n), reliability=rho, error_cov=shared, coef_type="assumed")',
        'print(result$compare_pairs)',
        'print(fit$error_details)'),
      'print(result$current)',
      'if (!is.null(result$threshold)) print(result$threshold)'))
}

# Render from the allowlisted aggregate fields only. Use safe IDs in paths,
# charts and the offline HTML report. Resolve them via the separate name key.
custom_plots <- function(d, path, comparison=NULL) {
  if (!is.null(d$current)) {
    chart <- as.character(point_chart(d, standalone = TRUE))
    writeLines(sub("(?s)^.*?(<svg.*</svg>).*?$", "\\1", chart, perl = TRUE),
               path("point.svg"), useBytes = TRUE)
    return(invisible(NULL))
  }
  if (is.null(d$effect_summary)) return(invisible(NULL))
  assets <- list(css = readLines("www/results.css"), js = readLines("www/results.js"))
  html <- network_panel(d, standalone = TRUE, assets = assets)
  writeLines(as.character(html), path("explore.html"), useBytes = TRUE)
  # Reconstruct the minimum plot input. Omit PDF author and path metadata.
  signs <- d$signs
  signs$effect_summary <- d$effect_summary
  signs$effect_thresholds <- d$effect_thresholds
  class(signs) <- "nr_assessment"
  args <- list(file = path("overview-and-intervals.pdf"), width = 10, height = 6.5,
               title = explorer_label(), colormodel = "rgb", compress = FALSE)
  if ("author" %in% names(formals(grDevices::pdf))) args$author <- ""
  do.call(grDevices::pdf, args)
  on.exit(grDevices::dev.off())
  tau <- d$opts$effect_threshold
  if (!is.null(comparison) && all(comparison$summary$compatible)) {
    plot(comparison)
    plot(comparison,classification="sign")
  }
  if (d$diagnostics$n_varying > 0) for (group in split(tau, ceiling(seq_along(tau) / 4)))
    plot(signs, effect_threshold = group)
  for (t in tau)
    for (page in seq_len(ceiling(nrow(signs$edges) / 15)))
      plot(signs, view = "intervals", effect_threshold = t, top = 15, page = page)
}

export_custom <- function(result, file, prepared, extra = NULL) {
  d <- custom_aggregates(result, prepared)
  stage <- tempfile("netrel-")
  if (!dir.create(stage, mode = "0700")) stop("Cannot prepare the download.")
  on.exit(unlink(stage, recursive = TRUE))
  files <- character()
  path <- function(name) {
    member <- file.path(stage, name)
    files <<- c(files, member)
    member
  }
  csv <- function(tab, filename) {
    if (is.null(tab)) return()
    x <- as.data.frame(tab, stringsAsFactors = FALSE)
    x[] <- lapply(x, function(col) if (is.double(col)) rnum(col) else col)
    utils::write.csv(x, path(filename), na = "", row.names = FALSE, fileEncoding = "UTF-8")
  }
  error_export(d,csv)
  saveRDS(d, path("assessment.rds"))
  writeLines(c(custom_script(d),extra$view$code,extra$pairs$code), path("reproduce.R"), useBytes = TRUE)
  writeLines(local_tsv(d$key), path("name-key.tsv"), useBytes = TRUE)
  csv(data.frame(id = d$key$id, d$R, check.names = FALSE), "correlations.csv")
  o <- d$opts
  s <- d$settings
  s$ids <- paste(s$ids, collapse = " ")
  if (s$format == "csv") s$missing <- as.character(jsonlite::toJSON(s$missing))
  o$effect_threshold <- paste(rnum(o$effect_threshold), collapse = " ")
  csv(c(o, s, list(original_n = d$original_n, excluded = d$excluded, n = d$n,
                   R = d$r_version, explorer = explorer_version, netRel = d$version, source_sha256 = d$sha256)), "choices.csv")
  if (o$mode == "bounds") {
    csv(d$plan, "ranges.csv")
    csv(d$diagnostics, "compatibility.csv")
    if (!is.null(d$upper_margin)) csv(list(upper_margin = d$upper_margin), "upper-margin.csv")
    for (part in c("signs", "focused")) {
      a <- d[[part]]
      if (is.null(a)) next
      csv(a$edges, paste0(part, "-edges.csv"))
      csv(a$witnesses, paste0(part, "-profiles.csv"))
      csv(a$settings, paste0(part, "-settings.csv"))
    }
    csv(d$paths, "illustrated-paths.csv")
    csv(d$signs$sign_summary, "sign_summary.csv")
    for (part in c("effect_summary", "effect_thresholds", "magnitude_summary", "exceptions"))
      csv(d[[part]], paste0(part, ".csv"))
  } else {
    csv(d$profile, "current-profile.csv")
    csv(d$current, "selected-edge.csv")
    csv(d$diagnostics, "point-diagnostics.csv")
    csv(d$threshold, "threshold.csv")
    csv(d$paths, "illustrated-path.csv")
  }
  custom_plots(d, path, result$comparison)
  writeLines(c(
    explorer_label(), "Unregularized partial correlations for locally selected scores",scope_line("custom",o),
    "Keep this export private. It includes the aggregate Pearson correlation matrix,",
    "selected variable names, SPSS variable labels, display names and import settings.",
    "The name key uses the source column positions. Control characters are escaped",
    "and formula-like cells protected for spreadsheets. assessment.rds retains the",
    "exact key, settings and aggregate results, with no case records or original file.",
    "",
    "Start a fresh R session in the installed Explorer folder, or set NETREL_EXPLORER",
    if (s$format=="network") "to that folder. Source reproduce.R to use the included aggregate correlation matrix." else
      c("to that folder. Source reproduce.R and select the original local file.",
        "For a noninteractive run, set NETREL_INPUT to the original file path first."),
    "Check the selected names, counts and correlations against the archived results.",
    "The prepared object contains the new matrix and key. result holds the analysis.",
    "",
    "The main analysis holds the sample fixed and uses direct inversion.",
    if (!is.null(extra$view$plot)) c(
      "The network files use the estimator chosen in the network view.",
      "See network.txt for the displayed fit and any comparison of error models."),
    "Reliabilities apply to the recorded scores. A compatibility limit alone gives",
    "no evidence about reliability. A margin above 1e-7 is required for inversion.",
    "The .05 warning is a practical prompt to inspect weights at nearby reliabilities.",
    "The magnitude criterion includes equality for either sign. Illustrated paths",
    "show only evaluated settings. Blank weights indicate unavailable estimates.",
    if (o$mode != "bounds")
      "A one-item sign-change threshold holds the other reliabilities fixed."
    else if (is.null(d$effect_summary))
      "The matrix checks failed. The complete plan could not be assessed."
    else if (d$diagnostics$n_varying == 0L)
      c("All reliabilities are fixed. The results describe one fitted setting.",
        "In effect_thresholds.csv, weight is the signed partial correlation and",
        "reached shows whether its magnitude meets the threshold. Each total",
        "counts eligible pairs. The focused table gives the selected pair.",
        "In ranges.csv, inherited marks the items using the shared setting.",
        "Open explore.html locally for filters, weights and plots.")
    else c("Open explore.html locally for pair filters, tables and plots.",
           "In ranges.csv, inherited marks the items using the shared setting.",
           "The signs tables cover all pairs. Inspect effect_thresholds.csv for",
           "direction, magnitude and unresolved cases at each threshold.",
           "The focused tables bound one maximum absolute weight for the selected pair.",
           "The profiles are assumed reliabilities for each item.")), path("README.txt"))
  if (!is.null(extra)) export_view_files(extra, result, path, csv)
  # Strip all path components and extra file-system fields (e.g. uid/gid).
  # Keep the process working directory unchanged across other sessions.
  archive <- file.path(stage, "results.zip")
  status <- utils::zip(archive, files, flags = "-qjX")
  if (status != 0L || !file.copy(archive, file, overwrite = TRUE))
    stop("Unable to create the export ZIP.")
  invisible(file)
}
