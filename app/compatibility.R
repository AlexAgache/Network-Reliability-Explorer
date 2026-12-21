# Direct inversion with independent errors. netRel owns every decision,
# typed-value check and slider search. The Explorer formats their results.
compat_tol <- 1e-7
compat_small <- .05

compat_groups <- function(opts, plan) {
  groups <- if (identical(opts$dataset, "bfi5"))
    list("N1 and N2" = c("N1", "N2"), "N3 to N5" = c("N3", "N4", "N5"))
  else list("Shared controls" = plan$node)
  lapply(groups, intersect, y = plan$node[which(plan$inherited)])
}

compat_ranges <- function(x, plan, opts, item, input = model_input(x)) {
  lim <- netRel::netrel_limits(input, ranges = plan, labels = opts$labels)
  netRel::netrel_range_guidance(lim, item = item, groups = compat_groups(opts, plan))
}

compat_point <- function(x, opts, input = model_input(x)) {
  rho <- point_profile(x, opts)
  plan <- netRel::netrel_ranges(names(rho), lower = rho, upper = rho)
  lim <- netRel::netrel_limits(input, ranges = plan)
  a <- netRel::netrel_range_guidance(lim, item = opts$vary)
  c(if (identical(opts$mode, "common")) a$common else a$all, list(check = a$check))
}

# Display helpers. Never use rounded labels for a comparison.
compat_name <- function(opts, id) {
  label <- opts$labels[id]
  if (!length(label) || is.na(label) || !nzchar(label) || label == id) return(id)
  paste0(id, " (", label, ")")
}

compat_value <- function(x, digits = 2L) {
  if (x == round(x, digits)) return(fmt(x, digits))
  sub("^0\\.", ".", rnum(x))
}

compat_failure <- function(margin) {
  if (margin > 0) "The margin is positive but too small for safe inversion."
  else "These reliabilities and observed correlations leave a score covariance matrix that cannot be inverted as required."
}

compat_caution <- function(margin) {
  if (margin > compat_tol && margin < compat_small)
    tags$p(class = "compat-caution",
           "Small margin. The matrix is close to singular, so small changes can shift the weight sharply. The .05 warning is a practical convention. Compare the edge at nearby reliabilities.")
}

compat_table <- function(headers, rows, label) {
  tags$table(class = "compat-table", 'aria-label' = label,
    tags$thead(tags$tr(lapply(headers, function(h) tags$th(scope = "col", h)))),
    tags$tbody(rows))
}

point_guide <- function(x, opts, input = model_input(x)) {
  a <- compat_point(x, opts, input)
  common <- identical(opts$mode, "common")
  name <- if (!common) compat_name(opts, opts$vary)
  first <- fmt(a$tick)
  ok <- a$check$admissible
  tags$div(class = "compat-point",
    tags$p(tags$strong(if (!is.finite(a$tick)) {
      if (common) "No common reliability up to 1 works."
      else paste("No value up to 1 works for", name, "with these fixed scores.")
    } else if (common) {
      paste0("With a common reliability, the first passing slider value is ρ = ", first, ".")
    } else paste0(name, ". The first passing slider value is ρ = ", first,
                   " with the other scores held fixed."))),
    if (!ok) tags$p(class = "compat-caution", compat_failure(a$check$margin))
    else if (opts$value < a$tick)
      tags$p(paste0("Your typed value of ", compat_value(opts$value), " also works.")),
    compat_caution(a$check$margin),
    tags$details(tags$summary("What does this limit mean?"),
      tags$p("The first passing slider value is a grid result (step .001). Measurement evidence helps identify plausible values."),
      if (common && is.finite(a$tick)) tags$p(paste0(
        "The common limit is about ", fmt(a$limit, 4), ". Every combination with ρ ≥ ",
        first, " for each item also works in this sample. Individual items may go lower, ",
        "depending on the other reliabilities.")),
      if (common) tags$p("A mean reliability above the limit gives no such guarantee.")
      else if (is.finite(a$limit)) tags$p(paste0(
        "With the other values fixed, the mathematical limit is about ", fmt(a$limit, 4), "."))
      else tags$p("The other scores already fail the check. Review their fixed values."),
      if (is.finite(a$tick)) tags$p("Reliability must exceed the exact limit and leave a margin above .0000001. ",
             "A typed value between the limit and the first passing tick may also pass. ",
             "The check uses full precision."),
      tags$p("Compatibility determines whether w can be calculated. A sign change concerns ",
             "where w equals zero. The criterion τ applies to the size of w."),
      tags$p("Use measurement evidence to choose ρ. A compatibility limit gives no estimate of reliability.")))
}

compat_bands <- function(a) a$bands

compat_item <- function(a, opts) {
  id <- a$item
  name <- compat_name(opts, id)
  move <- a$all
  value <- compat_value(a$lower[[id]])
  fixed <- a$lower[[id]] == a$upper[[id]]
  n <- length(a$others)
  condition <- if (n == 0L) "work with the other scores fixed" else
    "cover every combination of the other items"
  settings <- if (!n) c(none = "Fails", all = "Works") else
    c(none = "None", some = "Some", all = "All")
  example <- NULL
  if (n == 1L) {
    other <- a$others[[1L]]
    label <- compat_name(opts, other)
    lo <- compat_value(a$lower[[other]])
    hi <- compat_value(a$upper[[other]])
    condition <- paste("cover every", label, "value from", lo, "to", hi)
    if (a$current == "some")
      example <- paste0("With ", label, " = ", hi, " it works. With ", label,
                        " = ", lo, " it fails.")
  } else if (a$current == "some")
    example <- "It works when the others take their upper values and fails at their lower values."
  hint <- if (move$typed) {
    paste0("The typed upper bound ", compat_value(move$cap),
           " works with every setting of the other items. No .001 tick up to that bound does.")
  } else if (fixed) {
    "This value stays fixed in every combination."
  } else if (!is.finite(move$usable)) {
    "Changing this lower bound alone cannot make the full ranges compatible."
  } else paste0("The slider allows ρ = ", fmt(move$tick), " or higher to ", condition, ".")
  status <- if (!n) {
    if (a$current == "all") "works with the fixed scores." else "fails with the fixed scores."
  } else switch(a$current,
    none = "works with no setting of the other items.",
    some = "works with some settings of the other items.",
    all = "works with every setting of the other items.")
  bands <- compat_bands(a)
  rows <- lapply(seq_len(nrow(bands)), function(i) {
    band <- bands[i, ]
    ticks <- if (band$from == band$to) fmt(band$from) else
      paste0(fmt(band$from), "–", fmt(band$to))
    tags$tr(class = paste0("band-", band$status), tags$th(scope = "row", ticks),
            tags$td(tags$span(class = "band-label", settings[[band$status]])))
  })
  tags$div(class = "compat-item",
    tags$p(tags$strong(paste0(name, " · ", hint))),
    tags$p(paste(if (fixed) "The fixed value" else "The current lower bound", value, status)),
    if (!is.null(example)) tags$p(example),
    if (a$check$admissible && is.finite(move$tick) && a$lower[[id]] < move$tick)
      tags$p("Your typed value passes below the first passing slider tick."),
    if (!is.finite(move$tick)) tags$p(if (!is.finite(move$limit))
      "The other lower bounds already fail together. Even ρ = 1 cannot fix this."
      else "Even ρ = 1 fails with the other items at their lower bounds."),
    if (length(rows))
        compat_table(c("Slider ρ", if (!n) "Result" else "Settings"), rows,
                     paste("Editing options for", name))
      else tags$p("There is no positive slider tick up to the typed upper bound."),
    tags$details(tags$summary("What do these bands mean?"),
      tags$p(if (!n) "All other scores stay fixed." else
        "None, Some and All describe which settings of the other items work at each value."),
      tags$p("The table shows .001 steps up to the upper bound. Values below the current lower bound are for editing only."),
      tags$p(paste0("With all other reliabilities at 1, the strict one-item limit is about ",
                     fmt(a$guidance$one_node_limit, 4), ".")),
      if (a$any$typed && !move$typed) tags$p(paste0("At the typed upper bound ",
        compat_value(a$any$cap), " some settings work, even though no slider tick in range passes.")),
      if (is.finite(move$limit)) tags$p(paste0(
        "With the other items at their lower bounds, the mathematical limit is about ",
        fmt(move$limit, 4), ". Reliability must exceed the exact limit and pass the margin check.")),
      tags$p("Typed values are checked at full precision. A limit gives no reliability estimate.")))
}

compat_shared <- function(a) {
  if (all(lengths(a$shared) == 0L))
    return(tags$div(class = "compat-shared",
      "Every item has an individual setting. The shared controls have no effect."))
  tags$div(class = "compat-shared", lapply(names(a$shared), function(group) {
    move <- a$shared[[group]]
    if (is.null(move)) return(tags$p(paste0(group, " · Individual bounds replace this control.")))
    ids <- move$ids
    caption <- if (length(ids) == length(a$lower)) "All items" else if (length(ids) <= 3L)
      paste(ids, collapse = ", ") else paste(length(ids), "items without overrides")
    tagList(tags$p(tags$strong(paste0(caption, " · ")), if (move$typed)
      paste0("The typed upper bound ", compat_value(move$cap),
             " works as the lower bound. No slider tick within these bounds works.")
    else if (!is.finite(move$usable)) "Changing this lower bound alone cannot cover all settings."
    else paste0("The first passing lower bound on the slider is ρ = ", fmt(move$tick), ".")),
      if (length(ids) > 3L && length(ids) < length(a$lower))
        tags$details(tags$summary("Items using this control"), tags$p(paste(ids, collapse = ", "))))
  }))
}

compat_alternatives <- function(a, opts) {
  ids <- names(a$alternatives)
  if (!length(ids)) return(tags$p("No single lower bound can resolve this within the entered ranges."))
  rows <- lapply(seq_along(ids), function(i) {
    id <- ids[[i]]
    move <- a$alternatives[[id]]
    tags$tr(tags$th(scope = "row", if (i > 1L) tags$em("or "), compat_name(opts, id)),
      tags$td(compat_value(a$lower[[id]], 3L)),
      tags$td(tags$strong(compat_value(move$usable, 3L)), if (move$typed) " (typed upper)"))
  })
  tagList(tags$h3("Change one lower bound"),
    tags$p("Each row works on its own with all other bounds unchanged. Recheck after each edit."),
    compat_table(c("Item", "Current ρ", "Usable lower ρ"), rows, "One-item alternatives"),
    tags$p(class = "hint", "Each slider value is the first passing .001 tick."),
    if (any(vapply(a$alternatives, function(m) m$typed, logical(1))))
      tags$p("Where no slider tick fits, the exact typed upper bound is one verified option."),
    if (any(vapply(a$alternatives, function(m) m$usable_margin < compat_small, logical(1))))
      tags$p(class = "compat-caution", "A first passing value can leave a small margin. Check nearby values."))
}

compat_preview <- function(a, opts) {
  joint <- a$joint
  if (is.null(joint)) return(NULL)
  ids <- names(a$lower)[joint$lower > a$lower]
  rows <- lapply(ids, function(id) tags$tr(
    tags$th(scope = "row", compat_name(opts, id)),
    tags$td(compat_value(a$lower[[id]], 3L)),
    tags$td(compat_value(joint$lower[[id]], 3L))))
  tags$details(tags$summary("Show one joint option"),
    tags$p(paste0("Preview only. Raise each varying item’s lower bound by ",
      fmt(joint$increment), ", stopping at its upper bound. ",
      "All upper bounds and fixed items stay unchanged.")),
    compat_table(c("Item", "Current ρ", "Preview ρ"), rows, "Joint changes to the lower bounds"),
    tags$p(paste0("This is the first passing .001 increment along that path. ",
      "The proposed lower bounds pass together with a margin of ", fmt(joint$check$margin, 8),
      ". Other choices may work. Recheck the whole plan after editing.")),
    compat_caution(joint$check$margin))
}

compat_summary <- function(a, opts) {
  ok <- a$check$admissible
  fixed <- all(a$lower == a$upper)
  heading <- if (fixed) {
    if (ok) "The fixed values work together" else "The fixed values fail together"
  } else if (ok) "The ranges are compatible" else if (a$upper_ok)
    "Some combinations work" else "No combination works"
  tags$section(class = paste("panel-card compat-plan", if (ok) "compat-ok" else "compat-warn"),
    tags$h2(heading),
    tags$p(class = "plan-counts", paste0(a$check$n_fixed, " fixed · ", a$check$n_varying,
      " varying", if (fixed) " · One setting only" else if (ok) " · Every combination works" else "")),
    tags$p(paste0(if (fixed) "The fixed values" else "The lower bounds",
      if (ok) " pass" else " fail", " together with a margin of ", fmt(a$check$margin, 8), ". ",
      if (!ok) compat_failure(a$check$margin) else "")),
    compat_caution(a$check$margin),
    if (!ok && !fixed) tags$p(paste0("The upper bounds ", if (a$upper_ok) "pass" else "also fail",
      " together with a margin of ", fmt(a$upper_margin, 8), ". ",
      if (!a$upper_ok) compat_failure(a$upper_margin) else "")),
    if (!ok && a$upper_ok) compat_caution(a$upper_margin),
    if (!ok) tags$p("The full plan cannot be assessed as entered. Changing τ or the split budget cannot fix this."),
    if (!ok && a$upper_ok) compat_alternatives(a, opts),
    compat_preview(a, opts),

    tags$details(tags$summary("Compatibility limits and the margin"),
      tags$p(tags$strong("Smallest eigenvalue of the adjusted covariance matrix"),
             paste0(if (fixed) " at the fixed values = " else " at the lower bounds = ",
                    rnum(a$check$margin), ".")),
      if (a$check$margin > compat_tol) tags$p(paste0(
        "Decreasing all reliabilities together by about ", fmt(a$check$margin, 5),
        " would make the matrix singular. This hypothetical change can go outside the plan ",
        "or change fixed values. Compare nearby settings to see how much an individual edge changes.")),
      tags$p(paste0("With one common reliability, the strict boundary is about ",
        fmt(a$common_limit, 8), ". ", if (is.finite(a$common$tick))
          paste0("The first passing slider step is ", fmt(a$common$tick), ". Individual items may go lower.")
          else "No common slider value passes.")),
      tags$p("Choose reliabilities from measurement evidence. Mathematical compatibility does not establish empirical plausibility."),
      tags$p("Under independent errors, increasing any reliability cannot decrease the smallest eigenvalue of the adjusted matrix. ",
             "This eigenvalue is the margin. It must exceed .0000001 for safe inversion."),
      tags$p("The lower bounds give the most restrictive check. The upper bounds give the most permissive check. ",
             "These checks cover all combinations, including those between slider ticks."),
      tags$p("A usable matrix lets us calculate w. Checking the sign of w and whether its magnitude reaches τ requires a separate assessment.")))
}

range_guide <- function(x, plan, opts, item, input = model_input(x)) {
  a <- compat_ranges(x, plan, opts, item, input)
  list(summary = compat_summary(a, opts), item = compat_item(a, opts),
       shared = compat_shared(a), ok = a$check$admissible, data = a)
}
