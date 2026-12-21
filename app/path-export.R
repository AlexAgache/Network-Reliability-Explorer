# Standalone profile downloads. Keep uploaded rows, paths and labels out of the
# export. Only the aggregate matrix and item codes are required to replay a fit.
path_code <- function(cfg, args) {
  quote_id <- function(x) encodeString(x, quote = '"')
  vector <- function(x) paste0("c(", paste(quote_id(x), collapse = ", "), ")")
  exact <- function(x) {
    val <- rnum(x)
    adjust <- as.numeric(val) != x
    val[adjust] <- sprintf("%a", x[adjust])
    val
  }
  grid <- cfg$grid
  ticks <- round(1000 * grid)
  if (all(grid == ticks / 1000) && length(unique(diff(ticks))) == 1L) {
    init <- sprintf("rho <- seq(%d, %d, by = %d) / 1000", ticks[1], tail(ticks, 1), diff(ticks)[1])
  } else {
    init <- strwrap(paste0("rho <- c(", paste(exact(grid), collapse = ", "), ")"), width = 90, exdent = 2)
  }
  setup <- switch(cfg$dataset,
    bfi5 = 'x <- na.omit(psych::bfi[paste0("N", 1:5)])',
    bfi25 = c('complete <- na.omit(psych::bfi[, 1:25])',
              'set.seed(2025, kind = "Mersenne-Twister", normal.kind = "Inversion",',
              '         sample.kind = "Rejection")',
              'x <- complete[sample(nrow(complete), 300), ]'),
    spi = 'x <- psychTools::spi[, 11:45]',
    custom = c('# Use the aggregate Pearson matrix shipped with this download.',
      'filearg <- grep("^--file=", commandArgs(), value = TRUE)',
      'here <- if (length(filearg)) dirname(sub("^--file=", "", filearg[1L])) else "."',
      'input_file <- file.path(here, "aggregate.rds")',
      'if (!file.exists(input_file)) input_file <- "aggregate.rds"',
      'x <- readRDS(input_file)'))
  fit <- if (cfg$method == "invert") c(
    sprintf('grid <- netrel_grid(%s, values = list(%s = rho), others = %s)',
            if (cfg$dataset == "custom") "colnames(x$R)" else "x",
            quote_id(cfg$item), exact(cfg$base)), sprintf("fit <- netrel(x, grid%s)",error_arg(cfg))) else c(
    sprintf("reference <- netrel(x, reliability = %s, gamma = .50%s)",if (is.null(error_spec(cfg))) "1" else exact(cfg$base),error_arg(cfg)),
    if (cfg$dataset == "bfi25") "reference$range <- c(.83, .95)  # Label the tutorial range",
    sprintf('fit <- netrel_vary_node(reference, %s = %s, background = %s,',
            quote_id(cfg$item), exact(cfg$end), exact(cfg$base)),
    '                        profile = TRUE, grid = rho)')
  defaults <- switch(cfg$dataset,
    bfi25 = c('groups <- split(names(x), substr(names(x), 1, 1))',
      'names(groups) <- c("Agreeableness", "Conscientiousness", "Extraversion",',
      '                   "Neuroticism", "Openness")'),
    bfi5 = c('groups <- list(Neuroticism = names(x))',
      'labels <- c(N1 = "Anger", N2 = "Irritation", N3 = "Mood swings",',
      '            N4 = "Feeling blue", N5 = "Panic")'))
  c(paste0("# ",explorer_label()), paste0("# ",sample_label(cfg$dataset)),
    '# One-item reliability profile. Run with the matching netRel installation.',
    replay_setup(),
    setup, init, error_code(cfg), fit,
    if(!is.null(error_spec(cfg))) c(
       sub("fit <-", "independent <-",sub(", error_cov = shared","",fit,fixed=TRUE),fixed=TRUE),
       'print(independent)'),
    defaults,
    sprintf('display <- plot(fit, view = %s,', quote_id(args$view)),
    sprintf('  edges = %s,', vector(args$edges)),
    if (!is.null(args$penalty)) sprintf('  penalty = %s,', quote_id(args$penalty)),
    if (!is.null(args$focal)) sprintf('  focal = %s, at = %s,', quote_id(args$focal),
        if (is.character(args$at)) quote_id(args$at) else exact(args$at)),
    if (!is.null(args$groups)) '  groups = groups,',
    if (!is.null(args$labels)) '  labels = labels, legend.mode = "none",',
    sprintf('  sample_role = "%s", effect_threshold = %s)', args$sample_role, exact(args$effect_threshold)),
    'print(display$counts)', 'print(display$transitions)')
}

path_export <- function(saved, frame, file, prepared = NULL) {
  cfg <- saved$cfg
  z <- frame$plot
  direct <- cfg$method == "invert"
  fits <- if (direct) list(invert = saved$fit) else saved$fit$fits
  grid <- if (direct) saved$fit$reliability[-1L, , drop = FALSE] else saved$fit$grid
  stage <- tempfile("netrel-path-")
  dir.create(stage)
  destination <- file.path(normalizePath(dirname(file)), basename(file))
  old <- setwd(stage)
  on.exit({setwd(old); unlink(stage, recursive = TRUE)}, add = TRUE)
  write <- function(data, filename) {
    data[] <- lapply(data, function(x) if (is.double(x)) {
      ifelse(is.na(x), NA_character_, sprintf("%.17g", x))
    } else x)
    utils::write.csv(data, filename, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }
  settings <- data.frame(explorer = explorer_version, sample = sample_label(cfg$dataset), dataset = cfg$dataset, n = cfg$n, item = cfg$item,
    others = cfg$base, lower = min(cfg$grid), upper = max(cfg$grid),
    method = cfg$method, displayed_rule = z$penalty, view = z$view,
    focal = frame$args$edges[1], criterion = z$criterion,
    panel_A = z$at[1], panel_B = z$at[2], threshold = z$effect_threshold,
    netRel = as.character(getNamespaceVersion("netRel")), R = as.character(getRversion()),
    package_sha256 = candidate_sha)
  if (cfg$dataset == "custom") {
    ids <- colnames(prepared$R)
    stopifnot(all(grepl("^V[0-9]+$", ids)), identical(ids, colnames(grid)))
    settings$imported <- prepared$original_n
    settings$excluded <- prepared$excluded
    saveRDS(list(R = matrix(as.double(prepared$R), length(ids), dimnames = list(ids, ids)),
                 n = as.integer(prepared$n)), "aggregate.rds")
  }
  # Keep full network arrays for all fitted settings, including the observed
  # reference. Never serialize the raw app input or a user's full fit object.
  networks <- lapply(fits, function(x) x$networks)
  checks <- do.call(rbind, lapply(names(fits), function(k) {
    d <- fits[[k]]$diagnostics
    data.frame(rule = k, reliability = fits[[k]]$reliability[d$scenario, cfg$item],
               d[, setdiff(names(d), "message"), drop = FALSE], row.names = NULL)
  }))
  if (!is.null(saved$reference)) {
    settings$error_model <- error_label(cfg)
    settings$kappa <- error_kappa(cfg)
    write(saved$fit$error_details,"implied-error-correlations.csv")
    v <- saved$reference
    independent <- if (direct) list(invert=v$networks) else lapply(v$fits,function(a) a$networks)
    saveRDS(independent,"independent-networks.rds")
  }
  write(settings, "settings.csv")
  write(data.frame(scenario = rownames(grid), grid, check.names = FALSE), "reliabilities.csv")
  write(checks, "fit-checks.csv")
  write(checks[!checks$fitted, , drop = FALSE], "exclusions.csv")
  write(z$counts, "counts.csv")
  write(z$profile[, setdiff(names(z$profile), "message"), drop = FALSE], "profile.csv")
  write(z$transitions, "transitions.csv")
  write(data.frame(reliability = z$ties), "ties.csv")
  saveRDS(list(networks = networks, checks = checks, grid = grid, settings = settings),
          "fitted-networks.rds")
  writeBin(frame$bytes, "profile.png")
  writeLines(path_code(cfg, frame$args), "reproduce.R", useBytes = TRUE)
  writeLines(c(explorer_label(),sample_label(cfg$dataset),"One-item reliability profile",
    "Open reproduce.R in R with the matching netRel installation.",
    "If needed, set NETREL_EXPLORER to the installed Explorer folder.",
    "Fitted networks and diagnostics cover the reference and the full calculated grid.",
    "Counts, pair weights and transitions describe the displayed rules on that grid.",
    "Transitions compare adjacent usable settings in ascending reliability order.",
    "Reliabilities and weights in the RDS preserve the original stored precision.",
    error_label(cfg),
    "Compatibility requires a positive score margin and a nonnegative error margin. Numerical checks and fit status are separate.",
    "An unavailable estimate is recorded as missing. Check exclusions.csv for status codes.",
    if (!direct) "A regularized weight is selected exactly when nonzero. Magnitude uses abs(w) >= tau.",
    if (!direct) "EBIC selection after adjustment at nominal sample size is exploratory.",
    if (cfg$dataset == "custom") "The aggregate matrix can be sensitive. Review before sharing."),
    "README.txt")
  status <- utils::zip("results.zip", list.files(), flags = "-qX")
  if (status != 0L || !file.copy("results.zip", destination, overwrite = TRUE))
    stop("Unable to create the profile ZIP.")
  invisible(file)
}
