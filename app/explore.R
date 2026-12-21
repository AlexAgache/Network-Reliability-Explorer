# Reuse netRel for point estimation, admissibility, profile weights and thresholds.
sample_size <- function(x) {
  if (!is.matrix(x)) return(nrow(x))
  n <- attr(x,"n",exact=TRUE)
  if (length(n)==1L && is.finite(n)) as.integer(n) else NA_integer_
}

edit_bounds <- function(plan, text) {
  inherited <- rep(TRUE, nrow(plan))
  if (!is.null(text) && nzchar(trimws(text))) {
    lines <- trimws(sub("#.*$", "", strsplit(text, "\n", fixed = TRUE)[[1]]))
    parts <- strsplit(lines[nzchar(lines)], "[[:space:]]+")
    shared <- vapply(parts, function(p) length(p) == 2L && p[2L] == "shared", logical(1))
    incomplete <- !shared & lengths(parts) != 3L
    if (any(incomplete))
      stop("Enter one item and two bounds per line. Complete line ", which(nzchar(lines))[which(incomplete)[1]], ".")
    keys <- vapply(parts, "[[", character(1), 1L)
    if (anyDuplicated(keys)) {
      key <- keys[anyDuplicated(keys)]
      stop("Each item can have one override. Remove the duplicate row",if (key %in% plan$node) paste("for",key),".")
    }
    rows <- match(keys, plan$node)
    if (anyNA(rows)) stop("Unknown item on line ",which(nzchar(lines))[which(is.na(rows))[1]],". Use an exact name or code from the item selector.")
    if (any(!shared)) {
      rows <- rows[!shared]
      entries <- do.call(rbind, parts[!shared])
      plan$lower[rows] <- decimal(entries[,2])
      plan$upper[rows] <- decimal(entries[,3])
      inherited[rows] <- FALSE
    }
  }
  bad <- function(test,message) if (any(test)) stop(plan$node[which(test)[1]]," — ",message,call.=FALSE)
  bad(!is.finite(plan$lower) | !is.finite(plan$upper),"enter two numeric bounds.")
  bad(plan$lower<=0 | plan$upper<=0 | plan$lower>1 | plan$upper>1,"each reliability must exceed 0 and be at most 1.")
  bad(plan$lower>plan$upper,"the lower bound exceeds the upper bound.")
  out <- netRel::netrel_ranges(plan$node,lower=plan$lower,upper=plan$upper)
  out$inherited <- inherited
  out
}

decimal <- function(x) suppressWarnings(as.numeric(sub(",", ".", x, fixed = TRUE)))

validated_options <- function(opts) {
  if (is.null(opts$effect_threshold)) opts$effect_threshold <- .10
  if (is.null(opts$band)) opts$band <- TRUE
  if (is.null(opts$extra)) opts$extra <- ""
  tau <- opts$effect_threshold
  if (!length(tau) || any(!is.finite(tau)) || any(tau<=0 | tau>=1))
    stop("Each absolute partial correlation threshold must be greater than zero and less than one.")
  if (anyDuplicated(tau)) stop("Enter each threshold once.")
  opts
}

point_profile <- function(x, opts) {
  items <- colnames(x)
  if (!all(c(opts$left, opts$right, opts$vary) %in% items))
    stop("Use items from the selected sample.")
  if (opts$left == opts$right) stop("Choose two different items for the edge.")
  rho <- setNames(rep(opts$value, length(items)), items)
  if (opts$mode == "one") {
    rho[] <- if (opts$dataset == "figure") c(opts$memory, opts$reading, opts$vocabulary) else opts$base
    if (opts$dataset!="figure" && !is.null(opts$extra) && nzchar(opts$extra)) {
      fields <- strsplit(trimws(strsplit(opts$extra,"\n",fixed=TRUE)[[1]]),"[[:space:]]+")
      if (any(lengths(fields)!=2L)) stop("Use one item and value per line.")
      edits <- do.call(rbind,fields)
      if (anyDuplicated(edits[,1]) || any(!edits[,1] %in% items))
        stop("Use each item name once.")
      rho[edits[,1]] <- decimal(edits[,2])
    }
    rho[opts$vary] <- opts$value
  }
  if (any(!is.finite(rho)) || any(rho <= 0 | rho > 1))
    stop("Reliability must be greater than zero and at most one. A zero true-score variance cannot support a partial correlation.")
  rho
}

# The line illustrates only grid evaluations. Changing the current point
# reuses this line while always requesting a fresh fit for the actual value.
point_curve <- function(x, opts, rho, limit, root) {
  mode <- if (opts$mode == "common") "all" else "one"
  values <- (1:100) / 100
  if (is.finite(limit)) values <- c(values, floor(limit*1000)/1000+(0:15)/1000,
    limit+c(1e-5,1e-4,2e-4,5e-4))
  if (length(root) && is.finite(root)) values <- c(values,root)
  if (length(opts$cap) && is.finite(opts$cap))
    values <- c(values,opts$cap,opts$cap-1e-4)
  values <- sort(unique(values[values>0 & values<=1]))
  grid <- netRel::netrel_grid(colnames(x), values, mode = mode,
                              node = opts$vary, baseline = rho)
  f <- withCallingHandlers(
    netRel::netrel(model_input(x), reliability = grid, coef_type = "assumed",error_cov=error_spec(opts)),
    warning = function(w) if (grepl("Small reliability margin", conditionMessage(w)))
      invokeRestart("muffleWarning"))
  tab <- select_edge(f$edges, opts$left, opts$right)
  at <- match(rownames(grid), tab$scenario)
  d <- f$diagnostics[match(rownames(grid), f$diagnostics$scenario), ]
  stopifnot(!anyNA(at), !anyNA(d$scenario))
  out <- data.frame(reliability = grid[, opts$vary], weight = tab$partial[at],
             margin = d$margin, status = d$status, row.names = NULL)
  if (!is.null(error_spec(opts))) {
    base <- suppressWarnings(netRel::netrel(model_input(x),reliability=grid,coef_type="assumed"))
    old <- select_edge(base$edges,opts$left,opts$right)
    out$independent <- old$partial[match(rownames(grid),old$scenario)]
    out$error_margin <- d$error_margin
  }
  out
}

# Cache only the most recent grid, separately for every browser session.
curve_reader <- function() {
  key <- last <- NULL
  function(x, opts, rho, limit, root) {
    request <- list(x,limit,root,opts$cap,error_spec(opts),candidate_sha,opts$dataset, opts$mode, opts$left, opts$right, opts$vary,
                    if (opts$mode == "one") rho[names(rho) != opts$vary])
    if (!identical(key, request)) {
      last <<- point_curve(x, opts, rho, limit, root)
      key <<- request
    }
    last
  }
}

point_run <- function(opts, read_curve = point_curve, x = demo_data(opts$dataset)) {
  opts <- validated_options(opts)
  rho <- point_profile(x, opts)
  notes <- character()
  k <- error_spec(opts)
  fit <- withCallingHandlers(
    netRel::netrel(model_input(x), reliability = rho, coef_type = "assumed",error_cov=k),
    warning = function(w) {
      notes <<- c(notes, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  diagnostics <- fit$diagnostics
  d <- diagnostics[diagnostics$scenario == "fixed", , drop = FALSE]
  stopifnot(nrow(d) == 1)
  weight <- unname(fit$network[opts$left, opts$right])
  recorded <- select_edge(fit$edges, opts$left, opts$right)
  reference <- recorded$partial[recorded$scenario == "observed"]
  # At .70 the numerator .35 - .49 * .50 / .70 cancels in Figure 1.
  # A small estimate alone cannot establish that an association is zero.
  known_zero <- is.null(k) && opts$dataset == "figure" &&
    setequal(c(opts$left, opts$right), c("Memory", "Reading")) &&
    rho[["Vocabulary"]] == .70
  direction <- if (!isTRUE(d$admissible) || !is.finite(weight)) "Unavailable" else
    if (known_zero || weight == 0) "Zero" else if (abs(weight) <= 1e-8) "Near zero" else
      if (weight > 0) "Positive" else "Negative"
  threshold <- NULL
  cap <- 1
  if (opts$mode == "one") {
    tab <- netRel::netrel_table(fit, "thresholds")
    threshold <- select_edge(tab[tab$varied == opts$vary, ], opts$left, opts$right)
    stopifnot(nrow(threshold) == 1)
    limit <- threshold$limit
    if (!is.null(k)) cap <- threshold$upper_limit
  } else {
    lim <- netRel::netrel_limits(model_input(x),error_cov=k)
    limit <- lim$common_limit
    if (!is.null(k)) cap <- lim$common_upper
  }
  reach <- if (is.finite(weight)) {
    edge_table <- netRel::netrel_table(fit, "scenario_edges",pair=c(opts$left,opts$right),
                                        effect_threshold=opts$effect_threshold)
    stopifnot(nrow(edge_table)==1L)
    edge_table$n_reached == 1
  } else NA
  current <- data.frame(node1 = opts$left, node2 = opts$right,
    input = opts$value, unadjusted = reference, adjusted = weight,
    direction = direction, margin = d$margin, status = d$status, limit = limit,
    pd_tol = 1e-7, zero_tol = 1e-8, effect_threshold=opts$effect_threshold, reached=reach)
  cfg <- opts
  compare <- NULL
  if (!is.null(k)) {
    cfg$cap <- cap
    current$upper_limit <- cap
    current$error_margin <- d$error_margin
    ref <- suppressWarnings(netRel::netrel(model_input(x), reliability=rho, coef_type="assumed"))
    compare <- error_point_comparison(fit,ref,opts$effect_threshold)
  }
  list(opts = opts, current = current, fit = fit, profile = data.frame(item = names(rho), rho = unname(rho)),
       compare_pairs=compare, implied=fit$error_details,
       n = sample_size(x), diagnostics = diagnostics, threshold = threshold, notes = notes,
       paths = read_curve(x, cfg, rho, limit, threshold$threshold), sha256=candidate_sha, version = as.character(getNamespaceVersion("netRel")))
}

# Produce executable code from validated controls and fixed example identifiers.
# Never evaluate text supplied to the app.
rnum <- function(x) {
  s <- sprintf("%.15g",x)
  precise <- is.finite(x) & suppressWarnings(as.numeric(s)) != x
  s[precise] <- sprintf("%.17g",x[precise])
  s[is.na(x)] <- NA_character_
  s
}
analysis_code <- function(result) {
  o <- result$opts
  q <- function(x) encodeString(x, quote = '"')
  data_code <- switch(o$dataset,
    figure = c('ids <- c("Memory", "Reading", "Vocabulary")',
      'x <- matrix(c(1, .35, .49, .35, 1, .50, .49, .50, 1),',
      '            nrow = 3, dimnames = list(ids, ids))'),
    bfi25 = c('complete <- na.omit(psych::bfi[, 1:25])',
      'set.seed(2025, kind = "Mersenne-Twister", normal.kind = "Inversion",',
      '         sample.kind = "Rejection")',
      'x <- complete[sample(nrow(complete), 300), ]'),
    bfi5 = 'x <- na.omit(psych::bfi[, paste0("N", 1:5)])',
    spi = 'x <- psychTools::spi[, 11:45]')
  code <- c(paste0("# ", explorer_label()), paste0("# ",sample_label(o$dataset)),
    replay_setup(),
    data_code, error_code(o),
    sprintf("tau <- c(%s)",paste(rnum(o$effect_threshold),collapse=", ")),
            sprintf("pair <- c(%s, %s)", q(o$left), q(o$right)))
  if (!is.null(result$current)) {
    rho <- result$profile
    if (o$mode == "common")
      init <- sprintf("rho <- setNames(rep(%s, ncol(x)), colnames(x))", rnum(o$value))
    else if (o$dataset == "figure")
      init <- paste0("rho <- c(", paste(rho$item, rnum(rho$rho), sep = " = ", collapse = ", "), ")")
    else init <- c(sprintf("rho <- setNames(rep(%s, ncol(x)), colnames(x))", rnum(o$base)),
                   sprintf("rho[%s] <- %s", q(rho$item[rho$rho!=o$base | rho$item==o$vary]),
                           rnum(rho$rho[rho$rho!=o$base | rho$item==o$vary])))
    return(c(code, init,
      if(!is.null(error_spec(o))) c(
        '# The same observed correlations and reliabilities under both error models.',
        'print(netrel_limits(x, reliability = rho, error_cov = shared), digits = 7)',
        'independent <- netrel(x, reliability = rho, coef_type = "assumed")'),
      sprintf('fit <- netrel(x, reliability = rho, coef_type = "assumed"%s)',error_arg(o)),
      if(!is.null(error_spec(o))) c(
        'c(independent = independent$network[pair[1], pair[2]], shared = fit$network[pair[1], pair[2]])',
        'fit$error_details', 'fit$diagnostics[, c("scenario", "status", "error_margin")]'),
      'fit$diagnostics[, c("scenario", "admissible", "margin")]',
      'fit$network[pair[1], pair[2]]',
      if (is.finite(result$current$adjusted))
        'netrel_table(fit,"scenario_edges",pair=pair,effect_threshold=tau)',
      if (o$mode == "one") c('tab <- netrel_table(fit, "thresholds")',
        sprintf('tab[tab$varied == %s & tab$node1 %%in%% pair & tab$node2 %%in%% pair,',q(o$vary)),
        if (is.null(error_spec(o))) '    c("limit", "threshold", "status")]' else
          '    c("limit", "upper_limit", "threshold", "status")]') else
          if(is.null(error_spec(o))) 'netrel_limits(x)$common_limit' else
            'netrel_limits(x,error_cov=shared)$common'))
  }
  plan <- result$plan
  if(!is.finite(o$lo) || !is.finite(o$hi) || o$lo<=0 || o$hi>1 || o$lo>o$hi) {
    o$lo <- plan$lower[1]
    o$hi <- plan$upper[1]
  }
  exceptions <- plan$lower != o$lo | plan$upper != o$hi | (plan$inherited %in% FALSE)
  init <- sprintf("ranges <- netrel_ranges(x, default = c(%s, %s)", rnum(o$lo), rnum(o$hi))
  if (any(exceptions)) {
    d <- plan[exceptions, ]
    values <- ifelse(d$lower==d$upper, rnum(d$lower), sprintf("c(%s, %s)", rnum(d$lower), rnum(d$upper)))
    init <- paste(c(init, sprintf("  %s = %s", d$node, values)),
                  collapse = ",\n")
  }
  arguments <- c(sprintf('  search = %s, tolerance = %s,', q(o$search), rnum(o$accuracy)),
                 sprintf('  max_splits = %dL, max_corners = 1024L)', o$budget))
  c(code, paste0(init, ")"),
    if(!is.null(error_spec(o))) c(
      '# Compare both error models at the first threshold over exactly the same ranges.',
      'print(netrel_limits(x, ranges = ranges, error_cov = shared), digits = 7)',
      'comparison <- netrel_sensitivity(x, ranges = ranges, effect_threshold = tau[1],',
      '  error_cov = shared, compare = TRUE,',arguments,'print(comparison)',
      'changes <- netrel_table(comparison, "changes")',
      'if (all(comparison$summary$compatible)) plot(comparison)'),
    if (!is.null(error_spec(o)) && length(o$effect_threshold)==1L)
      'signs <- comparison$fits$shared' else c(
      sprintf('signs <- netrel_sensitivity(x, ranges = ranges, effect_threshold = tau%s,',error_arg(o)),
      arguments), "signs$diagnostics", "print(signs)",
    if (isTRUE(result$diagnostics$status=="ok")) c(
      'overview <- netrel_table(signs,"effect_summary")',
      'details <- netrel_table(signs,"effect_thresholds")',
      'details[details$node1 %in% pair & details$node2 %in% pair,',
      '        c("effect_threshold", "sign_status", "magnitude", "class",',
      '          "stop_reason", "budget_exhausted")]', 
      'profiles <- netrel_table(signs,"witnesses")',
      'plot(signs)'),
    if (!is.null(result$focused)) c(
       'focused <- netrel_sensitivity(x, ranges = ranges, target = "max_abs",',
       sprintf('  focal = pair%s,',error_arg(o)), arguments, "focused$edges", "focused$witnesses"),
    if (!is.null(result$evaluated)) scenario_code())
}
