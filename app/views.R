# Local presentation helpers. All numerical estimates come from netRel.
fmt <- function(x, digits = 3L, signed = FALSE) {
  tiny <- is.finite(x) & x != 0 & abs(x) < .5 * 10^(-digits)
  z <- formatC(abs(x), digits = digits, decimal.mark = ".", format = "f")
  z[tiny] <- formatC(abs(x[tiny]), digits = 2L, decimal.mark = ".", format = "e")
  z[!is.na(x) & x == 0] <- "0"
  z <- sub("^0\\.", ".", z)
  ifelse(!is.finite(x), "\u2014",
         paste0(ifelse(x < 0, "\u2212", ifelse(signed & x > 0, "+", "")), z))
}
num <- function(x) format(x, big.mark = ",", decimal.mark = ".", scientific = FALSE, trim = TRUE)
word <- function(x) gsub("_", " ", x, fixed = TRUE)
display_node <- function(opts,code) {
  if(is.null(opts$labels) || !(code %in% names(opts$labels))) return(code)
  paste(code,opts$labels[[code]])
}
display_edge <- function(o) edge_name(display_node(o,o$left),display_node(o,o$right))
edge_name <- function(a, b) paste(a, "\u2013", b)
rho_label <- function(value) paste("\u03c1 =",value)
tau_label <- function(value) paste("\u03c4 =",value)
partial_label <- function() tagList("Adjusted partial correlation (",tags$em("w"),")")
bound_text <- function(a, b) {
  d <- 3L
  # The displayed interval can only widen under rounding.
  lo <- floor(a * 10^d) / 10^d
  hi <- ceiling(b * 10^d) / 10^d
  paste(fmt(lo, d), "to", fmt(hi, d))
}

panel <- function(..., class = "") tags$section(class = paste("panel-card", class), ...)
hint <- function(...) tags$p(class = "hint", ...)
badge <- function(text, type = "ok") tags$span(class = paste("indicator", type), text)

edge_title <- c(positive = "Positive", negative = "Negative",
  both_signs = "Both signs", zero_contact = "Zero contact",
  identically_zero = "Identically zero", uncertified = "Uncertified",
  unresolved = "Unresolved", numerical_uncertainty = "Numerically uncertain",
  inadmissible = "Incompatible ranges")

# Count complete settings, since two paths can collapse to the same point.
same_path_point <- function(paths) {
  nrow(paths)==2L && length(unique(paths$path))==2L &&
    all(paths[1,-(1:4),drop=FALSE]==paths[2,-(1:4),drop=FALSE])
}

# Plot the evaluated profiles only. Coordinates are SVG display units.
path_chart <- function(paths, item) {
  valid <- is.finite(paths$weight)
  if (!all(valid)) return(hint("Not all grid points yielded estimates. Inspect the exported statuses."))
  if (same_path_point(paths))
    return(hint("Both illustrations give the same point. Every item has ",
      rho_label(show_value(paths$reliability[1])),", with ",tags$em("w")," = ",
      strong(style=paste0("color:",signed_color(paths$weight[1])),
             fmt(paths$weight[1],3,TRUE)),"."))
  marks <- c("circle","square")
  line_group <- function(g) paths[paths$path == g, , drop = FALSE]
  yr <- range(0,paths$weight)
  if (diff(yr) < 1e-6) yr <- c(-.10,.10)
  ticks <- pretty(yr, n = 4L)
  xt <- range(paths$reliability)
  px <- if (diff(xt)) function(a) 72 + 614 * (a - xt[1]) / diff(xt) else function(a) rep(379, length(a))
  py <- function(a) 172 - 153 * (a - min(ticks)) / diff(range(ticks))
  xx <- unique(seq(xt[1], xt[2], length.out = 5L))
  axis_numbers <- function(values, min_d) {
    d <- min_d
    while (d < 9 && anyDuplicated(round(values, d))) d <- d + 1L
    fmt(values, d, signed = min(values)<0)
  }
  horizontal <- sprintf(paste0('<path d="M72 %.4f H686" stroke="%s" %s/>',
    '<text x="60" y="%.4f" text-anchor="end">%s</text>'),
    py(ticks), ifelse(abs(ticks) < 1e-13, "#728698", "#d9e3eb"),
    ifelse(abs(ticks) < 1e-13, 'stroke-dasharray="4 4"', ""),
    py(ticks) + 4, axis_numbers(ticks, 2L))
  xaxis <- sprintf('<text x="%.3f" y="196" text-anchor="middle">%s</text>',
                   px(xx), axis_numbers(xx, 2L))
  groups <- c("common", item)
  curves <- lapply(1:2, function(i) {
    z <- line_group(groups[i])
    if (!nrow(z)) return("")
    pts <- unique(c(seq(1L,nrow(z),by=12L),nrow(z)))
    x <- px(z$reliability[pts]); y <- py(z$weight[pts])
    color <- signed_color(z$weight[pts])
    marker <- if (marks[i]=="circle") sprintf('<circle cx="%.4f" cy="%.4f" r="4" fill="white" stroke="%s" stroke-width="2"/>',x,y,color) else
      sprintf('<rect x="%.4f" y="%.4f" width="8" height="8" fill="white" stroke="%s" stroke-width="2"/>',x-4,y-4,color)
    paste0(segments_svg(z,px,py),paste(marker,collapse=""))
  })
  desc <- paste(vapply(groups, function(id) {
    z <- line_group(id)
    label <- if (id == "common") "All items together" else paste(id, "only")
    if (!nrow(z)) return(paste(label, "has no shared reliability."))
    if (nrow(z)==1L) return(paste(label, "at one point,", rho_label(show_value(z$reliability)),
                                  "and w =",fmt(z$weight,3,TRUE)))
    paste(label, "from", fmt(z$weight[1], 5), "to", fmt(tail(z$weight, 1), 5),
          "over", nrow(z), "evaluated settings.")
  }, character(1)), collapse = " ")
  svg <- paste0('<svg viewBox="0 0 720 231" role="img" aria-label="',
    htmltools::htmlEscape(desc, attribute = TRUE), '" xmlns="http://www.w3.org/2000/svg">',
    '<g fill="#4a6374" font-size="13.5">', paste(horizontal, collapse = ""),
    paste(xaxis, collapse = ""), '<text x="379" y="224" text-anchor="middle" font-weight="550">',
    'Reliability (\u03c1)</text></g>', paste(unlist(curves), collapse = ""), '</svg>')
  only <- line_group(item)
  common <- line_group("common")
  count <- sum(c(nrow(only), nrow(common)) > 1L)
  tags$figure(class = "paths",
    div(class = "legend-line", strong(partial_label()),
      div(class = "keys path-key",
        if (nrow(common)) tags$span("All items together ",if (nrow(common)>1L) "(circles)" else "(one circle)"),
        tags$span(item, if (nrow(only)>1L) " only (squares)" else " fixed (one square)"))),
    HTML(svg),
    tags$figcaption(
      if (nrow(common)>1L) "The common path covers the overlap of all intervals. "
      else if (nrow(common)==1L) paste0("The intervals share one point at ",
        rho_label(show_value(common$reliability)), " (w = ",fmt(common$weight,3,TRUE),"). "),
      if (nrow(only) > 1L)
        paste("Varying", item, "alone moves the estimate from", fmt(only$weight[1], 5, TRUE),
              "to", paste0(fmt(tail(only$weight, 1), 5, TRUE), "."))
      else paste(item,"is fixed at",rho_label(show_value(only$reliability)),
                 paste0("(w = ",fmt(only$weight,3,TRUE),").")),
      " The square markers hold the other items at their lower bounds.",
      if (count) " Lines connect evaluated settings on these illustrative paths only. Negative segments are dashed."))
}

profile_table <- function(res, e) {
  x <- res$focused$witnesses
  if (select_edge(res$signs$edges, e$node1, e$node2)$sign_status == "both_signs" &&
      !all(c("negative", "positive") %in% x$role))
    x <- select_edge(res$signs$witnesses, e$node1, e$node2)
  if (!nrow(x)) return(NULL)
  roles <- if (all(c("positive", "negative") %in% x$role))
    c("positive", "negative") else if ("candidate" %in% x$role) "candidate" else unique(x$role)
  labels <- c(positive = "Positive", negative = "Negative", zero = "Zero", candidate = "Example")
  details <- lapply(roles, function(role) x[x$role == role, , drop = FALSE])
  rows <- lapply(seq_along(details), function(i) {
    r <- details[[i]]
    groups <- lapply(sort(unique(r$reliability)), function(value) {
      ids <- r$node[r$reliability == value]
      div(class = "profile-level", strong(rho_label(show_value(value))),
          tags$span(if (length(ids) == nrow(r)) "All items" else paste(ids, collapse = ", ")))
    })
    tags$tr(tags$th(scope = "row", labels[roles[i]]), tags$td(class = "weight",
             style=paste0("color:",signed_color(r$weight[1])),
             fmt(r$weight[1], digits = 6, signed = TRUE)), tags$td(groups))
  })
  tags$details(class = "profile-details",
    tags$summary(if (length(roles) == 2L)
      "Assumptions giving opposite signs" else "View an evaluated profile"),
    div(class = "scroll", tabindex = 0, tags$table(class = "profiles",
      tags$thead(tags$tr(lapply(list("Profile", tagList("Weight (", tags$em("w"), ")"), "Reliability by item (\u03c1)"),
                       function(n) tags$th(scope = "col", n)))), tags$tbody(rows))),
    hint("Download the profiles for full precision.",
         if (length(roles) == 2L) " Other reversing profiles can exist."))
}

edge_panel <- function(res) {
  opts <- res$opts
  e <- res$focused$edges
  # The network analysis classifies signs. The separate focused search
  # reports bounds for the largest absolute weight of this pair.
  item <- select_edge(res$signs$edges, opts$left, opts$right)
  status <- item$sign_status
  if (res$diagnostics$n_varying == 0L)
    return(panel(h2(display_edge(opts)),
      p("Unregularized partial correlation at the single fixed setting, ",
        tags$em("w"), " = ",strong(style=paste0("color:",signed_color(item$weight)),
                                  title=rnum(item$weight),fmt(item$weight,3,TRUE)),"."),
      tags$details(tags$summary("Full precision"),p("Adjusted weight ",rnum(item$weight))),
      hint("Every reliability is fixed. This setting gives no comparison across assumptions."),
      class="focal"))
  common <- res$paths$weight[res$paths$path == "common"]
  prefix <- if (!length(common)) "These item ranges do not overlap." else
    paste("At", length(common), if (length(common) == 1) "evaluated shared value" else "evaluated shared values",
          if (!all(is.finite(common))) "some estimates were unavailable." else if (all(common > e$zero_tol))
            "the edge is positive." else if (all(common < -e$zero_tol))
              "the edge is negative." else if (min(common) < -e$zero_tol && max(common) > e$zero_tol)
                "the estimates include both signs." else "at least one estimate is close to zero.")
  action <- switch(status, both_signs = "When item reliabilities can differ, the edge takes both signs.",
     positive = "It stays positive across the full set of assumptions.",
     negative = "It stays negative across the full set of assumptions.",
     zero_contact = "A profile with zero weight is possible.",
     numerical_uncertainty = "Numerical uncertainty prevents a reliable sign decision.",
     identically_zero = "The weight is zero throughout the specified ranges.",
     unresolved = "The search did not settle the direction across the ranges.",
     "Check the reported diagnostic.")
  if (is.null(error_spec(opts)) && opts$dataset == "figure" && setequal(c(opts$left, opts$right), c("Memory", "Reading")) &&
      all(res$plan[res$plan$node == "Vocabulary", c("lower", "upper")] == .70) &&
      status == "unresolved")
    action <- "At exactly .70 for Vocabulary, the decimal values cancel. The numerical search leaves the strict sign unresolved."
  gap <- if (is.finite(e$gap)) format(e$gap, digits = 3, decimal.mark = ".", trim = TRUE) else "unavailable"
  panel(
    div(class = "title-row",
      h2(display_edge(opts)),
      badge(unname(edge_title[status]), if (status %in% c("positive","negative")) "ok" else "inspect")),
    tags$p(class = "answer", paste(prefix, action)),
    path_chart(res$paths, opts$vary),
    div(class = "enclosure",
      div(strong("Largest absolute weight (|", tags$em("w"), "|)"),
          div(class = "caption", if (isTRUE(e$accuracy_met)) "Requested precision reached"
              else "Precision still open")),
      div(class = "bounds",
        if (all(is.finite(c(e$max_lower, e$max_upper)))) bound_text(e$max_lower, e$max_upper)
        else "Unavailable")),
    if (isFALSE(e$accuracy_met))
      div(class = "notice", paste("Gap", gap, "at the current limit."),
          if (e$stop_reason != "split_budget") " Numerical precision limits this assessment."
          else if (opts$budget < 8192) " The split limit prevented further refinement. A higher limit may narrow these bounds."
          else " The Explorer allows at most 8,192 splits per edge."),
    tags$details(tags$summary("Full precision"),
      p("Bounds on the largest absolute weight ",rnum(e$max_lower)," to ",rnum(e$max_upper),".")),
    profile_table(res, e),
    tags$details(tags$summary("Search details"),
      hint("The two limits bound a single maximum absolute partial correlation. They do not give the signed range or a confidence interval. The limits are rounded outwards."),
      hint(paste("The requested search was", paste0(opts$search, "."),
                 "The package used", word(e$actual_search), "with",
                 paste0(word(e$basis), "."))),
      hint(paste(num(e$evaluations), "evaluations and", num(e$splits), "splits across",
                 e$n_controls_varying, "varying controls. The gap is", paste0(gap, "."))),
      hint(paste("Stopping rule", paste0("(", word(e$stop_reason), ")."), "Zero tolerance", paste0(rnum(e$zero_tol), "."))),
      if (length(res$notes)) hint(paste(res$notes, collapse = " "))),
    class = "focal")
}

source("results.R",local=TRUE)

focus_title <- function(result) {
  if (!is.null(result$focus_error)) return("Selected pair")
  change <- sum(table(result$paths$path)>1L)
  description <- if (result$diagnostics$n_varying==0L) "One fixed setting" else
    switch(as.character(change), "0"=if (nrow(result$paths)==1L || same_path_point(result$paths)) "One point" else "Two points",
           "1"=if (any(table(result$paths$path)==1L)) "One path and one point" else "One path",
           "2"="Two paths")
  paste("Selected pair",display_edge(result$opts),"\u00b7",description)
}

demo_view <- function(result) {
  if (is.null(result$diagnostics))
    return(panel(h2("Check your inputs"),p(result$error),class="problem"))
  info <- result$diagnostics
  if (info$status!="ok" && !is.null(result$signs$error_check)) {
    z <- result$signs$error_check
    return(panel(h2("Check the shared error assumptions"),
      p(if (nzchar(z$reason)) z$reason else "A numerical safeguard prevented assessment."),
      p("Smallest eigenvalue of the implied covariance matrix at the lower bounds ",fmt(z$margin,6),
        ". Smallest eigenvalue of the error covariance matrix at the upper bounds ",fmt(z$error_margin,6),"."),
      hint("The Step 3 panel shows which assumptions the sample correlations can accommodate."),
      class="problem"))
  }
  if (info$status!="ok") {
    low <- info$margin
    tol <- result$signs$settings$pd_tol
    partial <- isTRUE(result$upper_margin > tol)
    return(panel(
      h2(if (low<=0) "The ranges are incompatible at their lower bounds" else "Numerically uncertain"),
      p("At the lower bounds, the reliability margin (smallest eigenvalue) is ", fmt(low,8L),"."),
      if (low<=0) p("The adjusted covariance matrix is not positive definite at these lower bounds.")
      else if (low<=tol) p("The adjusted matrix is positive definite but below the numerical safety margin for inversion.")
      else p("The package could not assess the region reliably. Check conditioning and numerical precision."),
      if (partial) p("The upper bounds allow estimation. Some combinations inside the ranges may work. Narrower ranges require measurement evidence.")
      else p("Even the upper bounds do not clear the inversion safeguard."),
      class="problem"))
  }
  tagList(error_comparison_view(result),network_panel(result),
    tags$details(class="region",tags$summary("Compatibility and search"),
      p(if (is.null(error_spec(result$opts))) "The lower limits work together under independent errors." else
        "The score covariance passes at the lower bounds and the error covariance passes at the upper bounds.",
        " All combinations are compatible with the sample correlations. Measurement evidence informs which values are plausible."),
      p(tags$code("sign_status"), " describes the possible signs of an edge in this sample. ",
        tags$code("class"), " combines that result with the magnitude threshold. For example, ",
        tags$code("switch_neither"), " means that both signs occur and neither reaches the threshold."),
      p(info$n_varying," of ",info$n_nodes," reliabilities vary. ",
        "Smallest eigenvalue of the adjusted covariance matrix at the lower bounds = ",
        rnum(info$margin),"."),
      hint("An equal decrease of this size in every diagonal entry would make the matrix singular. ",
           "That hypothetical change can fall outside the plan. Below .05, compare the edge weight at nearby reliabilities. The .05 warning is a practical prompt. ",
           "Assess the plausibility of the reliabilities separately."),
      if(length(result$notes)) p(paste(result$notes,collapse=" "))),
    tags$details(class="focus",tags$summary(focus_title(result)),
      if (!is.null(result$focus_error)) hint(result$focus_error) else edge_panel(result)))
}

# The matching handbook is served by Shiny in both configurations.
resource_panel <- function(file = file.path("data", "links.csv")) {
  entries <- utils::read.csv(file, colClasses = "character", na.strings = "",
                             fileEncoding = "UTF-8", check.names = FALSE)
  urls <- trimws(entries$url)
  guide <- !is.na(urls) & urls == "User-Guide.html" & entries$label == "User Guide"
  contact <- !is.na(urls) & urls == "mailto:alex.agache@gmail.com" & entries$label == "Explorer contact"
  active <- guide | contact | (!is.na(urls) & grepl("^https://[a-zA-Z0-9.-]+/[^[:space:]]*$", urls))
  package <- which(active & entries$label == "R package")
  rows <- lapply(which(!guide), function(i) {
    label <- entries$reference[i]
    value <- if (active[i])
      tags$a(href = urls[i], target = "_blank", rel = "noopener noreferrer", label)
    else if (entries$label[i] == "Preprint") "See the accompanying preprint"
    else label
    div(tags$dt(entries$label[i]), tags$dd(value))
  })
  tagList(
    if (any(guide)) div(class = "resources",
      tags$a(href = urls[which(guide)[1L]], target = "_blank", rel = "noopener noreferrer",
             "User Guide")),
    tags$details(class = "resources",
      tags$summary("Package, code and preprint"),
      tags$dl(rows),
      if (length(package) == 1L) {
        doi <- urls[package]
        tags$p(class = "package-citation",
          "Agache, A. (2026). ",
          tags$em("netRel: Sensitivity of psychological networks to measurement reliability"),
          " (Version 0.9.0) [Computer software]. Zenodo. ",
          tags$a(href = doi, target = "_blank", rel = "noopener noreferrer", doi))
      },
      if (any(!active & entries$label != "Preprint"))
        hint("Use the matching package archive and the tutorial supplied with the study.")))
}

scope_line <- function(dataset, o=NULL) paste(
  if (identical(dataset,"figure")) "These results describe the supplied correlations"
  else "These results describe the current sample",
  if (is.null(error_spec(o))) "under independent measurement errors." else
    paste0("with shared measurement error. ",error_label(o),"."),
  "To assess sampling uncertainty, resample participants in R (Step 6).")

sign_reading <- function(direction,w) {
  if(direction=="Zero") return("Zero at this setting")
  if(direction=="Unavailable" || !is.finite(w)) return("Unavailable")
  paste0(if(w<0) "Negative" else "Positive"," estimate at this setting",
         if(direction=="Near zero") " (within numerical tolerance of zero)" else "")
}
tau_reading <- function(reached,tau) paste("|w|", if (isTRUE(reached)) "\u2265" else "<",
                                          show_value(tau))

