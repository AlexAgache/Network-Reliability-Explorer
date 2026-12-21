# The explicit one-item comparison has its own controls and one session-local fit.
path_visible <- "input.mode == 'one' && input.dataset != 'figure' && input.path_open === true"

path_controls <- function() {
  div(id = "path_controls",
    select("path_method", "Estimation",
           c("Unregularized" = "invert", "Graphical lasso" = "regularized"), "invert"),
    select("path_item", "Vary one item", character(), NULL),
    conditionalPanel("input.path_method == 'invert'",
      control("path_start", "Lower reliability", .76)),
    control("path_base", "Other items", .85),
    control("path_end", "Upper reliability", .95),
    select("path_step", "Step size", c(".001" = "0.001", ".005" = "0.005", ".01" = "0.01"), "0.001"),
    uiOutput("path_plan"),
    actionButton("path_run", "Calculate profile", class = "go"),
    div(class = "range-title", "Display fitted settings"),
    select("path_pair", "Focal pair", character(), NULL),
    select("path_second", "Second pair", c("None" = "none"), "none"),
    conditionalPanel("input.path_method == 'regularized'",
      select("path_rule", "Penalty",
             c("Keep the original penalty" = "fixed", "Reselect at each setting" = "retuned",
               "Compare both rules" = "both"), "fixed"),
      conditionalPanel("input.path_rule == 'both'",
        select("path_criterion", "Compare at",
               c("Largest weight difference" = "max_difference",
                 "Different selection" = "selection_disagreement",
                 "Specific reliability" = "manual"), "max_difference"),
        conditionalPanel("input.path_criterion == 'manual'",
          control("path_at", "Exact grid value", .95),
          conditionalPanel("input.dataset == 'bfi25' && input.path_item == 'N1'",
            div(class = "path-positions", lapply(c(".719", ".720", ".882", ".883", ".950"),
              function(v) tags$button(type = "button", "data-at" = v, v))))))),
    select("path_display", "View", c("Networks and curves" = "network_profile",
                                    "Curves only" = "profile"), "network_profile"),
    control("path_tau", "Magnitude threshold (\u03c4)", .10),
    hint("The default of .10 is illustrative. Choose a magnitude relevant to your question."))
}

path_ui <- function() {
  tagList(tags$head(tags$link(rel = "stylesheet", href = "path.css"),
                    tags$script(src = "path.js", defer = NA)),
    tags$section(id = "path_results", "aria-label" = "Reliability profile",
      div(role = "status", uiOutput("path_note")),
      conditionalPanel("output.path_ready === true",
        div(class = "path-image", imageOutput("path_picture", height = "auto")),
        tags$details(id="path_source", tags$summary("R code and profile download"),
          conditionalPanel("input.dataset == 'custom'",
            hint("The ZIP includes the aggregate Pearson matrix, sample size and item codes. ",
                 "It excludes participant rows, the original filename and labels. Review before sharing.")),
          downloadButton("path_download", "Download profile", class = "export"),
          tags$button(type="button", class="copy plain", "Copy R code"),
          uiOutput("path_code")))))
}

path_choices <- function(id, x, prepared) {
  ids <- colnames(x)
  label <- if (id == "custom") paste(ids, prepared$key$display) else ids
  n <- paste0("N", 1:5)
  if (id %in% c("bfi5", "bfi25")) {
    short <- c("Anger", "Irritation", "Mood swings", "Feeling blue", "Panic")
    label[match(n, ids)] <- paste(n, short)
  }
  ij <- utils::combn(seq_along(ids), 2)
  pairs <- setNames(paste(ids[ij[1, ]], ids[ij[2, ]], sep = "--"),
                    edge_name(label[ij[1, ]], label[ij[2, ]]))
  bfi <- id %in% c("bfi5", "bfi25")
  list(items = setNames(ids, label), pairs = pairs,
       item = if (bfi) "N1" else ids[min(3L, length(ids))],
       first = if (bfi) "N2--N3" else unname(pairs[1L]),
       second = if (bfi) "N1--N5" else "none")
}

# Retain the exact entered limits. For decimal grid points use integer numerators
# so that manual entries such as .882 refer to the same doubles as in the tutorial.
path_grid <- function(from, to, step) {
  if (!is.numeric(step) || length(step) != 1L || !step %in% c(.001, .005, .01))
    stop("Select a step size.")
  ends <- sort(c(from, to), na.last = TRUE)
  if (length(ends) != 2L || !all(is.finite(ends) & ends > 0 & ends <= 1) || ends[1] == ends[2])
    stop("Choose two distinct reliabilities above zero and at most 1.")
  grid <- (ends[1] * 1000 + seq_len(floor(diff(ends) / step)) * (step * 1000)) / 1000
  c(ends[1], grid[grid < ends[2] - 2 * .Machine$double.eps], ends[2])
}

path_spec <- function(input, x, revision = NULL) {
  method <- match.arg(input$path_method, c("invert", "regularized"))
  base <- decimal(input$path_base)
  end <- decimal(input$path_end)
  start <- if (method == "invert") decimal(input$path_start) else base
  if (length(base) != 1L || !is.finite(base) || base <= 0 || base > 1)
    stop("Choose a reliability above zero and at most 1 for the other items.")
  if (method == "invert" && length(start) && length(end) && isTRUE(start >= end))
    stop("The lower value must be smaller than the upper value.")
  if (!isTRUE(input$path_item %in% colnames(x))) stop("Select the item to vary.")
  if (method == "regularized") {
    issue <- network_ebic_issue(sample_size(x))
    if (length(issue)) stop(issue)
  }
  k <- error_fields(input)
  error_spec(k)
  c(k, list(dataset = input$dataset, revision = revision, build = candidate_sha,
       method = method, n = sample_size(x), item = input$path_item, base = base, end = end,
       grid = path_grid(start, end, decimal(input$path_step))))
}

path_fit <- function(cfg, x) {
  notes <- character()
  run <- function(k) withCallingHandlers({
    if (cfg$method == "invert") {
      g <- netRel::netrel_grid(x, values = setNames(list(cfg$grid), cfg$item), others = cfg$base)
      netRel::netrel(model_input(x), g, error_cov=k)
    } else {
      # The manuscript range only labels a segment of the path. No simulated
      # settings enter its estimates. Other samples carry no BFI range label.
      ref <- netRel::netrel(model_input(x), reliability = if(is.null(k)) 1 else cfg$base, gamma = .50, error_cov=k)
      if (cfg$dataset == "bfi25") ref$range <- c(.83, .95)
      do.call(netRel::netrel_vary_node, c(list(x = ref), setNames(list(cfg$end), cfg$item),
              list(background = cfg$base, profile = TRUE, grid = cfg$grid)))
    }
  }, warning = function(e) {
    notes <<- unique(c(notes, conditionMessage(e)))
    invokeRestart("muffleWarning")
  })
  k <- error_spec(cfg)
  fit <- run(k)
  reference <- if (!is.null(k)) run(NULL)
  list(cfg = cfg, fit = fit, reference=reference, notes = notes)
}

path_comparison <- function(profile,ref) {
  if (is.null(ref)) return(profile)
  profile$independent <- vapply(seq_len(nrow(profile)),function(i) {
    d <- profile[i,]
    W <- if (d$penalty=="invert") ref$networks else ref$fits[[d$penalty]]$networks
    unname(W[d$node1,d$node2,d$scenario])
  },numeric(1L))
  profile$change_from_independent <- profile$weight-profile$independent
  profile
}

path_display <- function(input, cfg, nodes) {
  tau <- decimal(input$path_tau)
  if (length(tau) != 1L || !is.finite(tau) || tau <= 0 || tau >= 1)
    stop("Choose a magnitude threshold between 0 and 1.")
  pairs <- c(input$path_pair, if (!identical(input$path_second, "none")) input$path_second)
  args <- list(view = match.arg(input$path_display, c("network_profile", "profile")),
               edges = pairs, effect_threshold = tau,
               sample_role = if (cfg$dataset == "bfi25") "subsample" else "full")
  if (cfg$dataset == "bfi5") {
    args$labels <- network_names(cfg$dataset, nodes, NULL)
    args$legend.mode <- "none"
  }
  args$groups <- network_groups(cfg$dataset, nodes)
  if (cfg$method == "regularized") {
    args$penalty <- match.arg(input$path_rule, c("fixed", "retuned", "both"))
    if (args$penalty == "both") {
      args$focal <- input$path_pair
      args$at <- if (identical(input$path_criterion, "manual")) decimal(input$path_at)
                 else input$path_criterion
    }
  }
  args
}

path_draw <- function(fit, args) {
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file), add = TRUE)
  height <- if (args$view == "profile") 4.1 else 7.6
  if (identical(args$penalty, "both") && length(args$edges) == 2L) height <- height + 3
  device <- list(filename = file, width = 8, height = height, units = "in", res = 175)
  if (capabilities("cairo")) device$type <- "cairo"
  do.call(grDevices::png, device)
  z <- tryCatch(do.call(plot, c(list(x = fit), args)), finally = grDevices::dev.off())
  list(plot = z, bytes = readBin(file, "raw", n = file.size(file)), args = args)
}

path_label <- function(rule) switch(rule, fixed = "Fixed", retuned = "Reselected",
                                    invert = "Unregularized")

path_result <- function(z) {
  tab <- z$profile
  marker <- unique(z$at)
  display_rho <- function(x) if (x == round(x, 3)) fmt(x,3) else show_value(x)
  shown <- tab[tab$rho %in% marker, , drop = FALSE]
  regularized <- z$penalty != "invert"
  tau <- show_value(z$effect_threshold)
  if (z$penalty == "both") {
    title <- switch(z$criterion, manual = "Specified setting",
                    max_difference = "Largest weight difference",
                    selection_disagreement = "Largest difference among selection disagreements")
    title <- paste0(title, " for ", sub("--", "\u2013", z$focal, fixed = TRUE),
                    " at ", display_rho(marker), ".")
  } else title <- paste0("Comparing ", display_rho(z$at[1]), " and ", display_rho(z$at[2]), ".")
  counts <- z$counts
  tagList(div(class = "scope-line", strong(title),
      if (z$penalty == "both") paste(" Absolute difference", fmt(z$difference, 5),
        "across the two estimates at this setting.",
        z$jointly_usable, "jointly usable settings."),
      if (length(z$ties) > 1L) paste(length(z$ties),
        "settings tied. The smallest is shown. See ties.csv for all values.")),
    if (any(shown$near_singular, na.rm = TRUE))
      div(class = "notice", "Small margin at a displayed setting. Inspect nearby assumptions. ",
          "A positive margin below .05 is a caution, separate from a failed fit."),
    if (any(!shown$usable)) hint("An unavailable estimate is shown as a gap. See the fit checks below."),
    div(class = "scroll", tags$table(
      tags$thead(tags$tr(lapply(c("Pair", "Rule", z$by, if(!is.null(tab$independent)) c("Independent","Shared") else "Weight", if (regularized) "Selected",
                                  paste0("|w| \u2265 ",tau), "Margin", if (regularized) "\u03bb"), tags$th))),
      tags$tbody(lapply(seq_len(nrow(shown)), function(i) {
        d <- shown[i, ]
        yn <- function(flag) if (!d$usable) "\u2014" else if (isTRUE(flag)) "Yes" else "No"
        tags$tr(tags$th(scope = "row", sub("--", "\u2013", d$edge, fixed = TRUE)),
          tags$td(path_label(d$penalty)), tags$td(display_rho(d$rho)),
          if (!is.null(tab$independent)) tags$td(fmt(d$independent, 5, TRUE)),
          tags$td(fmt(d$weight, 5, TRUE)), if (regularized) tags$td(yn(d$selected)),
          tags$td(yn(d$reaches)), tags$td(fmt(d$margin, 3)),
          if (regularized) tags$td(fmt(d$lambda, 6)))
      })))),
    hint("Counts use the evaluated settings in this sample. ",
         if (regularized) "Every nonzero weight is selected. ",
         "Magnitude uses the unrounded absolute weight."),
    tags$details(id = "path_checks", tags$summary("Fit checks and transitions"),
      lapply(seq_len(nrow(counts)), function(i) {
        d <- counts[i, ]
        p(strong(path_label(d$penalty)), ". Of ", d$attempted, " settings, ",
          d$compatible, " were compatible, ", d$admissible, " passed numerical checks and ",
          d$fitted, " yielded fits. ", d$small_margin, " small margins.")
      }),
      hint("The score margin is the smallest eigenvalue of the covariance matrix at the assumed reliabilities before ",
           "conversion to correlations. The score margin must be positive and the error margin nonnegative. ",
           "Measurement evidence informs the choice of reliabilities."),
      lapply(unique(tab$edge), function(id) lapply(unique(tab$penalty), function(rule) {
        d <- tab[tab$edge == id & tab$penalty == rule & tab$usable, , drop = FALSE]
        tr <- z$transitions
        changes <- sum(tr$selection_change & tr$edge == id & tr$penalty == rule)
        p(strong(sub("--", "\u2013", id, fixed = TRUE)), ", ", path_label(rule), ". ",
          "Of ", nrow(d), " usable settings, ", sum(d$reaches), " reached ", tau, " in magnitude. ",
          if (regularized) paste(sum(d$selected), "selected.", changes, "selection changes between adjacent usable settings."))
      })),
      if (regularized) p("The EBIC tuning parameter is \u03b3 = .50. The penalty \u03bb chosen for ",
        "the observed correlations can yield different shrinkage and selected edges when held fixed. ",
        "Reselection repeats the search over 100 penalties per adjusted matrix using the original ",
        "sample size. This comparison is exploratory."),
      hint("The curve holds participants and other reliabilities fixed. A transition to zero ",
           "indicates no connection in that fit. A sign reversal requires opposite nonzero signs.")))
}

path_server <- function(input, output, session, network, prepared) {
  active <- reactive(isTRUE(input$path_open) && identical(input$mode, "one") &&
                       isTRUE(input$dataset %in% c("bfi5","bfi25","spi","custom")))
  stored <- reactiveVal(NULL)
  observeEvent(list(input$dataset, prepared()$revision), {
    stored(NULL)
    if (is.null(input$dataset) || input$dataset == "figure" ||
        (input$dataset == "custom" && is.null(prepared()))) return()
    id <- input$dataset
    spec <- path_choices(id, network(), prepared())
    b <- id == "bfi25"
    updateSelectInput(session, "path_method", selected = if (b) "regularized" else "invert")
    updateSelectInput(session, "path_item", choices = spec$items, selected = spec$item)
    updateSelectInput(session, "path_pair", choices = spec$pairs, selected = spec$first)
    second <- c("None" = "none", spec$pairs)
    updateSelectInput(session, "path_second", choices = second, selected = spec$second)
    updateSelectInput(session, "path_rule", selected = "fixed")
    updateSelectInput(session, "path_criterion", selected = "max_difference")
    updateSelectInput(session, "path_display", selected = "network_profile")
    updateSelectInput(session, "path_step", selected = "0.001")
    updateTextInput(session, "path_start", value = if (id == "bfi5") ".76" else ".70")
    updateTextInput(session, "path_base", value = if (id == "bfi5") ".85" else ".95")
    updateTextInput(session, "path_end", value = if (b) ".70" else ".95")
    updateTextInput(session, "path_at", value = ".950")
    updateTextInput(session, "path_tau", value = ".10")
  }, priority = 24)
  observeEvent(input$path_method, {
    invert <- input$path_method == "invert"
    session$sendCustomMessage("path-label", if (invert) "Upper reliability" else "Change to")
  })
  config <- reactive({
    req(active(), input$path_method, input$path_item, input$path_step)
    with_explorer_english(tryCatch(path_spec(input, network(), prepared()$revision),
                         error = function(e) list(error = conditionMessage(e))))
  })
  output$path_plan <- renderUI({
    cfg <- config()
    if (!is.null(cfg$error)) return(div(class = "problem", cfg$error))
    hint(if (cfg$method == "regularized")
           paste("Start all items at", show_value(cfg$base), "and vary", cfg$item, "only. "),
         paste(length(cfg$grid), "settings from", show_value(min(cfg$grid)), "to", show_value(max(cfg$grid))),
         if (cfg$method == "regularized") " under both penalty rules.")
  })
  observeEvent(config(), {
    old <- stored()
    if (!identical(old$cfg, config())) stored(NULL)
  }, priority = 12)
  observeEvent(input$path_run, {
    req(active(), input$path_run > 0L)
    cfg <- config()
    if (!is.null(cfg$error) || (identical(cfg, stored()$cfg) && !is.null(stored()$fit))) return()
    fit <- withProgress(message = "Fitting the reliability profile", value = .05, {
      setProgress(value = .15, detail = paste(length(cfg$grid), "settings",
        if (cfg$method == "regularized") "under both penalty rules" else "by direct inversion"))
      z <- with_explorer_english(tryCatch(path_fit(cfg, network()),
                              error = function(e) list(cfg = cfg, error = conditionMessage(e))))
      setProgress(value = .95, detail = "Preparing the comparison")
      z
    })
    stored(fit)
  })
  current <- reactive({
    if (!active()) return(NULL)
    cfg <- config()
    item <- stored()
    if (!is.null(cfg$error) || !identical(cfg, item$cfg)) return(NULL)
    if (!is.null(item$error)) return(item)
    with_explorer_english(tryCatch({
      args <- path_display(input, cfg, colnames(network()))
      frame <- path_draw(item$fit, args)
      frame$plot$profile <- path_comparison(frame$plot$profile,item$reference)
      frame
    }, error = function(e) list(error = conditionMessage(e))))
  })
  output$path_ready <- function(...) !is.null(current()$plot)
  outputOptions(output, "path_ready", suspendWhenHidden = FALSE)
  output$path_note <- renderUI({
    cfg <- config()
    view <- current()
    if (!is.null(view$error)) return(div(class = "problem", view$error))
    if (!is.null(cfg$error)) return(NULL)
    if (is.null(view)) return(panel(h3("Compare networks across settings"),
      p("Choose the item and its reliability settings, then calculate the curve. ",
        "Change the pair, penalty view or threshold without fitting again. ",
        "After changing the error model or the other reliabilities, calculate the curve again."),
      if (cfg$dataset == "custom") hint("This comparison uses the prepared sample and Pearson correlations."),
      class = "pending"))
    path_result(view$plot)
  })
  output$path_picture <- renderImage({
    frame <- current()
    req(!is.null(frame$plot))
    f <- tempfile(fileext = ".png")
    writeBin(frame$bytes, f)
    list(src = f, contentType = "image/png", alt = paste("Edge weights by reliability of",
            frame$plot$by, "for", paste(frame$args$edges, collapse = " and ")))
  }, deleteFile = TRUE)
  output$path_code <- renderUI({
    frame <- current()
    req(!is.null(frame$plot))
    tags$pre(tags$code(paste(path_code(stored()$cfg, frame$args), collapse = "\n")))
  })
  output$path_download <- downloadHandler(filename = "netRel-profile.zip",
    contentType = "application/zip", content = function(file) {
      frame <- current()
      req(!is.null(frame$plot), identical(stored()$cfg, config()))
      with_explorer_english(path_export(stored(), frame, file, prepared()))
    })
  list(current = current, stored = stored, config = config)
}
