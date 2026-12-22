# The fitted matrix, display mask, coordinates, colors and all counts come
# from netRel. These controls change only the optional graph.
network_ui <- function() {
  picker <- function(id, label, values)
    selectInput(id, label, values, width = "100%", selectize = FALSE)
  tagList(tags$head(tags$link(rel = "stylesheet", href = "network.css"),
                    tags$script(src = "network.js", defer = NA)),
    tags$section(id = "network_view", "aria-label" = "Fitted network",
      checkboxInput("show_network", "Show network at this setting", FALSE, width = "100%"),
      conditionalPanel("input.show_network === true",
        div(class = "net-options",
          picker("net_estimator", "Network estimator",
                 c("Unregularized" = "invert", "Regularized (EBICglasso)" = "ebicglasso")),
          conditionalPanel("output.network_saved === true",
            picker("net_source", "Network setting",
                   c("All lower bounds" = "setting", "Saved BFI 25 profiles" = "saved"))),
          conditionalPanel("output.network_saved === true && input.net_source === 'saved'",
            picker("net_profile", "Fitted profile", c("Observed input" = "observed",
              setNames(paste0("draw_", seq_len(500)), paste("Profile", seq_len(500)))))),
          conditionalPanel(paste("output.network_saved === true && input.net_source === 'saved'",
                                 "&& input.net_estimator === 'ebicglasso'"),
            picker("net_penalty", "Penalty policy", c("Reselect for each profile" = "retuned",
                                                    "Hold observed penalty fixed" = "fixed")))),
        tags$details(id = "network_display", tags$summary("Display"),
          div(class = "net-options",
            picker("net_labels", "Node labels", c(Auto = "auto", Inside = "inside",
                   Outside = "outside", Hidden = "hidden")),
            picker("net_legend", "Legend", c(Auto = "auto", Groups = "groups",
                   "Item names" = "names", Both = "both", Off = "off")),
            conditionalPanel("output.network_multiple === true",
              picker("net_tau", "Network threshold", character()))),
          div(class = "net-options net-checks",
            checkboxInput("net_filter", "Hide small weights", TRUE, width = "100%"),
            conditionalPanel("input.dataset === 'bfi5' || input.dataset === 'bfi25'",
              checkboxInput("net_groups", "Color nodes by scale", TRUE, width = "100%")))),
        conditionalPanel("output.network_can_fit === true",
          actionButton("fit_network", "Fit EBICglasso at this setting", class = "export")),
        div(id = "network_artifacts",
          div(role = "status", uiOutput("network_readout")),
          conditionalPanel("output.network_ready === true",
            plotOutput("network_plot", width = "100%", height = "auto"),
            tags$details(id = "network_items", tags$summary("Item names and fitted values"),
                         uiOutput("network_key")))))))
}

network_names <- function(id, ids, prepared) {
  label <- switch(id,
    bfi5 = c("Anger", "Irritation", "Mood swings", "Feeling blue", "Panic"),
    bfi25 = as.character(psychTools::bfi.dictionary[ids, "Item"]),
    spi = as.character(psychTools::spi.dictionary[ids, "item"]),
    custom = as.character(prepared$key$display), ids)
  setNames(label, ids)
}

network_groups <- function(id, ids) {
  if (id == "bfi5") return(list(Neuroticism = ids))
  if (id != "bfi25") return(NULL)
  out <- split(ids, substr(ids, 1, 1))
  names(out) <- c("Agreeableness", "Conscientiousness", "Extraversion",
                  "Neuroticism", "Openness")
  out
}

network_ebic_issue <- function(n) {
  if (length(n) != 1L || !is.finite(n))
    return("EBICglasso needs a sample size. The illustrative correlation matrix has none.")
  if (n < 4L) return("EBICglasso needs at least four complete records.")
  missing <- c("qgraph", "glasso")
  missing <- missing[!vapply(missing, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing))
    return(paste0("To fit EBICglasso, install the optional R package",
                  if (length(missing) > 1L) "s" else "", " ", paste(missing, collapse = " and "), "."))
  NULL
}

# Show short reliability labels for a single point. Preserve every digit in
# the fitted object, the source inputs, and the downloaded data.
network_caption <- function(view) {
  if (nrow(view$reliability) != 1L || view$summary$scenario != "fixed") return(NULL)
  rho <- view$reliability[1, ]
  brief <- display_rho_value(rho)
  if (all(brief == show_value(rho))) return(NULL)
  if (is.null(view$by)) {
    if (length(unique(rho)) == 1L) return(paste("Common reliability =", brief[1]))
    return(NULL)
  }
  j <- match(view$by, colnames(view$reliability))
  # Only the assigned ID enters executable text, never an uploaded label.
  if (is.na(j) || !grepl("^[A-Za-z][A-Za-z0-9_]*$", view$by)) return(NULL)
  other <- unique(rho[-j])
  paste0(view$by, " reliability = ", brief[j],
         if (length(other) == 1L) paste("   /   others =", display_rho_value(other)) else "")
}

# Numeric vectors are encoded in fitted order. Uploaded names remain data,
# even if they happen to contain valid expressions or HTML.
network_code <- function(view, request, settings) {
  ids <- view$nodes$id
  quote_string <- function(x) encodeString(x, quote = '"')
  # R's decimal parser can vary by one binary digit across platforms.
  # Use hexadecimal literals for the layout to preserve every bit.
  literal <- function(v) {
    values <- rnum(v)
    differs <- as.numeric(values) != v
    values[differs] <- sprintf("%a", v[differs])
    values
  }
  vector_code <- function(v, exact = FALSE) {
    values <- if (exact) sprintf("%a", v) else literal(v)
    paste0("c(", paste(values, collapse = ", "), ")")
  }
  o <- request$opts
  source <- if (request$saved) {
    if (request$regularized) "network_fit <- fits$regularized" else "network_fit <- fits$direct"
  } else c(
    paste0("network_rho <- setNames(", vector_code(request$rho), ", colnames(x))"),
    if (o$dataset == "custom") "network_input <- list(R = x, n = prepared$n)" else "network_input <- x",
    error_code(o),
    sprintf('network_fit <- netRel::netrel(network_input, network_rho, estimator = "%s",',
            if (request$regularized) "ebicglasso" else "invert"),
    sprintf('                                   coef_type = "assumed", gamma = .50%s)',error_arg(o)),
    if (!is.null(error_spec(o))) c(
      sprintf('network_independent <- netRel::netrel(network_input, network_rho, estimator = "%s",',
              if (request$regularized) "ebicglasso" else "invert"),
      '                                    coef_type = "assumed", gamma = .50)',
      'network_independent$network'))
  labels <- switch(o$dataset,
    bfi25 = 'as.character(psychTools::bfi.dictionary[colnames(x), "Item"])',
    bfi5 = 'c("Anger", "Irritation", "Mood swings", "Feeling blue", "Panic")',
    spi = 'as.character(psychTools::spi.dictionary[colnames(x), "item"])',
    custom = "as.character(prepared$key$display)", "colnames(x)")
  groups <- if (is.null(settings$groups)) "network_groups <- NULL" else if (o$dataset == "bfi5")
    "network_groups <- list(Neuroticism = colnames(x))" else
    c("network_groups <- split(colnames(x), substr(colnames(x), 1, 1))",
      'names(network_groups) <- c("Agreeableness", "Conscientiousness",',
      '                           "Extraversion", "Neuroticism", "Openness")')
  xy <- view$coordinates
  c("", "# The displayed network at one fitted setting. Reuse its exact positions.",
    source, groups, sprintf("network_labels <- setNames(%s, colnames(x))", labels),
    sprintf("network_xy <- cbind(x = %s,", vector_code(xy[, 1L], TRUE)),
    sprintf("                    y = %s)", vector_code(xy[, 2L], TRUE)),
    "rownames(network_xy) <- colnames(x)",
    "network_view <- netRel::netrel_network(network_fit,",
    sprintf("  scenarios = %s, layout = network_xy,", quote_string(request$scenario)),
    if (!is.null(settings$penalty)) sprintf("  penalty = %s,", quote_string(settings$penalty)),
    sprintf("  edge = colnames(x)[%s],", vector_code(match(settings$edge, ids))),
    if (!is.null(settings$by)) sprintf("  by = colnames(x)[%dL],", match(settings$by, ids)),
    "  labels = network_labels, groups = network_groups,",
    sprintf('  effect_threshold = %s, sample_role = "%s",', literal(view$effect_threshold), view$sample_role),
    sprintf('  label_position = "%s", filter = %s,', view$label_position, view$filter),
    sprintf('  legend = %s, legend.mode = "%s")', view$legend, view$legend.mode),
    if (!is.null(view$comparison_labels))
      paste0("network_view$comparison_labels <- ", quote_string(view$comparison_labels)),
    "print(network_view$summary)",
    "print(network_view$edges[network_view$edges$highlighted, ])",
    "plot(network_view)")
}

network_readout <- function(state) {
  if (is.null(state)) return(NULL)
  if (!is.null(state$message)) return(hint(state$message))
  v <- state$plot
  d <- v$summary
  focus <- v$edges[v$edges$highlighted, ]
  tau <- show_value(v$effect_threshold)
  setting <- state$setting
  signed <- if (focus$status %in% c("zero", "penalized_zero")) "0" else fmt(focus$weight, 3, TRUE)
  status <- switch(focus$status, penalized_zero = "Set to zero by the estimator",
    zero = "Zero to numerical precision", below = if (v$filter)
      "Below the display threshold, shown dotted" else "Below the magnitude threshold",
    reaches = "Reaches the magnitude threshold")
  regularized <- !is.na(d$penalty)
  tagList(
    div(class = "net-status",
      strong(paste(v$heading, setting, sep = ", ")),
      div(if(d$scenario=="observed") "Network estimated from the observed correlations"
          else "Partial correlations at the assumed reliabilities"),
      div(class = "net-value",
        tags$span(edge_name(focus$node1, focus$node2)),
        strong(style = paste0("color:", focus$color), tags$em("w"), " = ", signed),
        tags$span(status)),
      if (!is.null(state$compare)) {
        z <- select_edge(state$compare,focus$node1,focus$node2)
        hint("Independent errors at the same reliabilities ",
             if (is.finite(z$independent)) fmt(z$independent,3,TRUE) else "unavailable",".")
      },
      div(class="estimate-status",
        if(focus$status %in% c("zero","penalized_zero")) "Zero at this setting" else
          sign_reading(if(abs(focus$weight)<=1e-8) "Near zero" else if(focus$weight>0) "Positive" else "Negative",focus$weight),
        tau_reading(focus$reaches,v$effect_threshold), paste("Score margin",fmt(d$margin,3))),
      tags$details(class="precise",tags$summary("Full precision"),
        p("A reliability profile assigns one reliability to each node. An edge is selected when its unrounded weight differs from zero. The display filter determines which selected edges are visible."),
        p("Fitted weight ",rnum(focus$weight),". Smallest eigenvalue of the implied covariance matrix ",rnum(d$margin),".",
          if(regularized) paste(" Penalty",rnum(d$lambda)))) ,
      div(paste0(num(d$reaches), " of ", num(d$pairs), " pairs reach |w| \u2265 ", tau, ". ",
        paste0(num(sum(v$edges$selected & !v$edges$visible))," nonzero weights hidden."))),
      if (regularized) div(paste0(num(d$selected), " selected, ", num(d$zero),
        " set to zero. ", num(d$below), " selected below ", tau, ". ",
        if (d$penalty == "fixed") "Observed penalty held fixed" else
          if (d$scenario == "observed") "Observed penalty selected" else "Penalty reselected",
        " (\u03b3 = ", fmt(d$gamma, 2), ", \u03bb = ", fmt(d$lambda, 6), ").")),
      if (d$near_singular) div(class = "flag",
        paste("Small eigenvalue margin", fmt(d$margin, 6), "at this setting. The matrix is close to singularity. Compare nearby assumptions using the same estimator."))),
    if (regularized) hint(
      "Exploratory EBIC comparison. ", if(isTRUE(state$saved)) "Saved BFI fit. " else "Live fit. ",
      if (d$penalty == "retuned" && d$scenario != "observed")
        "EBIC selection after reliability adjustment is heuristic. ",
      "This is one fitted network. The curves and range assessments below use unregularized partial correlations."),
    if (startsWith(state$method, "Circular")) hint(state$method))
}

network_item_key <- function(v) {
  nodes <- v$nodes
  groups <- any(!is.na(nodes$group))
  observed <- v$summary$scenario == "observed"
  div(class = "net-key scroll",
    tags$table(tags$thead(tags$tr(tags$th("ID"), tags$th("Item"),
                                  if (groups) tags$th("Scale"), if (!observed) tags$th("Reliability"))),
      tags$tbody(lapply(seq_len(nrow(nodes)), function(i) {
        id <- nodes$id[i]
        tags$tr(tags$th(scope = "row", style = paste0("background:", nodes$fill[i]), id),
          tags$td(nodes$label[i]), if (groups) tags$td(nodes$group[i]),
          if (!observed) tags$td(display_rho_value(v$reliability[1, id])))
      }))))
}

network_server <- function(input, output, session, answer, fresh, choices, network, prepared) {
  # Only this browser session owns its positions, lower-bound fit and most
  # recent explicitly requested regularized fit. Drop them on data changes.
  memo <- new.env(parent = emptyenv())
  ebic <- reactiveVal(NULL)
  observeEvent(list(input$dataset, prepared()$revision), {
    memo$reference <- memo$lower <- NULL
    ebic(NULL)
    # A new sample starts with direct inversion. Appearance controls are
    # independent of the model and remain in place.
    updateSelectInput(session, "net_estimator", selected = "invert")
    updateSelectInput(session, "net_source", selected = "setting")
    updateSelectInput(session, "net_profile", selected = "observed")
  }, priority = 25)
  saved <- reactive({
    if (identical(input$dataset, "bfi25")) verified_profiles(network())
  })
  can_replay <- reactive({
    isTRUE(input$show_network) && identical(input$dataset, "bfi25") &&
      identical(input$mode, "bounds") && isTRUE(fresh()) &&
      !is.null(answer()$evaluated) && matches_plan(choices(), answer()$plan) &&
      !is.null(saved())
  })
  output$network_saved <- function(...) can_replay()
  thresholds <- reactive({
    if (!isTRUE(input$show_network)) return(NULL)
    z <- choices()$effect_threshold
    if (length(z) > 1L && all(is.finite(z) & z > 0 & z < 1)) unique(z)
  })
  output$network_multiple <- function(...) length(thresholds()) > 1L
  observeEvent(thresholds(), {
    z <- thresholds()
    if (length(z) > 1L && !identical(z, memo$thresholds)) {
      memo$thresholds <- z
      updateSelectInput(session, "net_tau", choices = setNames(rnum(z), show_value(z)),
                        selected = rnum(z[1L]))
    }
  })

  request <- reactive({
    if (!isTRUE(input$show_network)) return(NULL)
    o <- choices()
    ranges <- o$mode == "bounds"
    if (!fresh()) return(list(message = "Assess the current ranges to view a fitted setting."))
    a <- answer()
    if (!is.null(a$error) || !is.null(a$focus_error) || is.null(a$diagnostics))
      return(list(message = "Check the selected pair and reliability values before showing the network."))
    if (ranges && !identical(a$diagnostics$status, "ok"))
      return(list(message = "Check the reliability bounds and measurement error assumptions before fitting a network."))
    if (!ranges && !isTRUE(is.finite(a$current$adjusted)))
      return(list(message = "No network is available for this setting. Check the compatibility message below."))
    replay <- can_replay() && identical(input$net_source, "saved")
    regularized <- identical(input$net_estimator, "ebicglasso")
    scenario <- "fixed"
    if (replay) {
      scenario <- input$net_profile
      if (is.null(scenario)) scenario <- "observed"
      stored <- saved()$fits
      if (length(scenario) != 1L ||
          !scenario %in% c("observed", rownames(stored$regularized$profiles)))
        return(list(message = "Choose one of the verified fitted profiles."))
      rho <- stored$direct$reliability[scenario, ]
      setting <- if (scenario == "observed") "Observed input" else
        paste("Saved profile", match(scenario, rownames(stored$regularized$profiles)), "of 500")
    } else if (ranges) {
      rho <- setNames(a$plan$lower, a$plan$node)[colnames(network())]
      setting <- if (all(a$plan$lower == a$plan$upper)) "Fixed setting" else "All lower bounds"
    } else {
      rho <- a$fit$point
      setting <- if (o$mode == "common") paste("Common reliability =", display_rho_value(o$value)) else
        paste(o$vary, "reliability =", display_rho_value(o$value))
    }
    if (!replay && regularized) {
      issue <- network_ebic_issue(a$n)
      if (!is.null(issue)) return(list(message = issue))
    }
    key <- list(source = o$dataset, revision = o$revision, build = candidate_sha, rho = rho, error=error_spec(o))
    list(opts = o, key = key, rho = rho, regularized = regularized,
         saved = replay, scenario = scenario, setting = setting)
  })

  output$network_can_fit <- function(...) {
    r <- request()
    isTRUE(r$regularized) && !r$saved &&
      (!identical(r$key, ebic()$key) || !is.null(ebic()$error))
  }
  observeEvent(input$fit_network, {
    r <- request()
    req(input$fit_network > 0, isTRUE(r$regularized), !r$saved)
    if (identical(r$key, ebic()$key) && is.null(ebic()$error)) return()
    # Only an explicit action can fit a new EBICglasso setting. The package
    # returns the selected lambda, the safeguard margin and any fit failure.
    result <- with_explorer_english(tryCatch({
      fit <- suppressMessages(suppressWarnings(netRel::netrel(model_input(network()),
        reliability = r$rho, estimator = "ebicglasso", coef_type = "assumed", gamma = .50, error_cov=r$key$error)))
      d <- fit$diagnostics[fit$diagnostics$scenario == "fixed", ]
      if (!isTRUE(d$status %in% c("ok", "near-singular")) || !all(is.finite(fit$network)))
        stop("EBICglasso could not fit this setting. ", d$message, call. = FALSE)
      independent <- if (!is.null(r$key$error)) suppressMessages(suppressWarnings(
        netRel::netrel(model_input(network()),r$rho, estimator="ebicglasso",coef_type="assumed",gamma=.50)))
      list(key = r$key, fit = fit, independent=independent)
    }, error = function(e) list(key = r$key, error = conditionMessage(e))))
    ebic(result)
  }, ignoreInit = TRUE)

  direct <- function(r) {
    if (r$saved) return(saved()$fits$direct)
    if (r$opts$mode != "bounds") return(answer()$fit)
    if (!identical(memo$lower$key, r$key)) {
      fit <- suppressWarnings(netRel::netrel(model_input(network()), r$rho, coef_type = "assumed",error_cov=r$key$error))
      memo$lower <- list(key = r$key, fit = fit)
    }
    memo$lower$fit
  }
  positions <- function(r) {
    if (is.null(memo$reference)) {
      # Application B uses all 112 selected observed edges for placement.
      # Never substitute a saved draw for a user's chosen setting.
      ref <- if (!is.null(saved())) saved()$fits$regularized else direct(r)
      basis <- netRel::netrel_network(ref, scenarios = "observed")
      memo$reference <- list(coordinates = basis$coordinates, method = basis$layout$method)
    }
    memo$reference
  }
  display <- function(r) {
    o <- r$opts
    ids <- colnames(network())
    groups <- if (!identical(input$net_groups, FALSE)) network_groups(o$dataset, ids)
    labels <- network_names(o$dataset, ids, prepared())
    label <- if (is.null(input$net_labels)) "auto" else
      match.arg(input$net_labels, c("auto", "inside", "outside", "hidden"))
    legend <- if (is.null(input$net_legend)) "auto" else
      match.arg(input$net_legend, c("auto", "groups", "names", "both", "off"))
    key <- if (legend == "off") "none" else if (legend == "auto") {
      if (length(groups)) "groups" else "none"
    } else legend
    tau <- o$effect_threshold[1L]
    if (length(thresholds()) > 1L && !is.null(input$net_tau)) {
      at <- match(input$net_tau, rnum(thresholds()))
      if (!is.na(at)) tau <- thresholds()[at]
    }
    list(scenarios = r$scenario, layout = positions(r)$coordinates,
         edge = c(o$left, o$right), by = if (o$mode == "one") o$vary,
         labels = labels, effect_threshold = tau,
         penalty = if (r$saved && r$regularized)
           if (identical(input$net_penalty, "fixed")) "fixed" else "retuned",
         groups = groups, label_position = label, legend = legend != "off", legend.mode = key,
         sample_role = if (o$dataset == "bfi25") "subsample" else "full",
         filter = !identical(input$net_filter, FALSE))
  }
  state <- reactive({
    r <- request()
    if (is.null(r) || !is.null(r$message)) return(r)
    if (r$regularized && !r$saved) {
      if (!identical(ebic()$key, r$key)) return(list(message = paste0(
        r$setting, ". Fit this exact setting to see the regularized network. ",
        "The penalty is reselected (\u03b3 = .50). The curve below uses unregularized partial correlations.")))
      if (!is.null(ebic()$error)) return(list(message = ebic()$error))
    }
    with_explorer_english(tryCatch({
      fit <- if (!r$regularized) direct(r) else if (r$saved) saved()$fits$regularized else ebic()$fit
      settings <- display(r)
      view <- do.call(netRel::netrel_network, c(list(x = fit), settings))
      stopifnot(identical(unname(view$reliability[1, ]), unname(r$rho)))
      view$comparison_labels <- network_caption(view)
      compare <- if(!is.null(r$key$error)) {
        independent <- if(r$regularized) ebic()$independent else suppressWarnings(
          netRel::netrel(model_input(network()),r$rho,coef_type="assumed"))
        error_point_comparison(fit,independent,view$effect_threshold)
      }
      list(plot = view, code = network_code(view, r, settings), setting = r$setting,
           compare=compare,
           method = positions(r)$method, saved = r$saved)
    }, error = function(e) list(message = paste("Network unavailable.", conditionMessage(e)))))
  })
  output$network_ready <- function(...) !is.null(state()$plot)
  for (id in c("network_saved", "network_multiple", "network_can_fit", "network_ready"))
    outputOptions(output, id, suspendWhenHidden = FALSE)
  output$network_readout <- renderUI(network_readout(state()))
  # Shiny opens the PNG device before it evaluates the plotting expression.
  # Wait for usable dimensions when the panel opens or changes size.
  plot_dimension <- function(size) {
    req(is.numeric(size), length(size) == 1L, is.finite(size), size >= 1)
    ratio <- session$clientData$pixelratio
    if (!is.null(ratio))
      req(is.numeric(ratio), length(ratio) == 1L, is.finite(ratio), size * ratio >= 1)
    size
  }
  output$network_plot <- renderPlot({
    view <- state()$plot
    req(!is.null(view))
    plot(view)
  },
    width = function() plot_dimension(session$clientData$output_network_plot_width),
    height = function() plot_dimension(session$clientData$output_network_plot_height),
    res = 90, execOnResize = TRUE,
    alt = "Fitted partial correlations. See the signed value and item key.")
  output$network_key <- renderUI({
    view <- state()$plot
    if (!is.null(view)) network_item_key(view)
  })
  reactive({
    x <- state()
    if (!is.null(x$plot)) x[c("plot", "code", "saved", "compare")]
  })
}
