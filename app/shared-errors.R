# The Explorer stores only validated controls. All fits and compatibility
# limits come from the installed public package.
# Convert the value before Shiny receives the new unit. A separate server
# round trip could briefly fit 4 as a covariance, or .04 as a percentage.
error_unit_script <- function() tags$script(HTML('
document.addEventListener("DOMContentLoaded", function () {
  const units = document.getElementById("error_units")
  const amount = document.getElementById("error_value")
  const notice = document.getElementById("error_notice")
  const clear = () => { notice.textContent = "" }
  let previous = units.value
  amount.addEventListener("input", clear)
  document.getElementById("error_scope").addEventListener("change", clear)
  // Programmatic changes on data replacement come with a fresh value.
  $(document).on("shiny:updateinput", event => {
    if (event.target === amount || event.target === units) {
      clear()
      setTimeout(() => { previous = units.value }, 0)
    }
  })
  // Shift decimal digits directly so alternating units never rounds the input.
  function convert(raw, toPercent) {
    if (!raw) return ""
    const x = Number(raw)
    const m = raw.match(/^([+-]?)([0-9]*)(?:[.]([0-9]*))?(?:[eE]([+-]?[0-9]+))?$/)
    if (!m || !(m[2] || m[3]) || !Number.isFinite(x) ||
        x < 0 || x > (toPercent ? 1 : 100)) {
      notice.textContent = toPercent && x < 0
        ? "A negative covariance has no equivalent shared variance. Enter a percentage or switch back and enter a signed covariance."
        : "The previous value could not be converted. Enter a value in the selected unit."
      return ""
    }
    if (x === 0) return "0"
    const digits = m[2] + (m[3] || "")
    const point = m[2].length + Number(m[4] || 0) + (toPercent ? 2 : -2)
    const left = point < 1 ? "0" : digits.slice(0,point).padEnd(point,"0")
    const right = ("0".repeat(Math.max(0,-point)) + digits.slice(Math.max(0,point))).replace(/0+$/, "")
    return left.replace(/^0+(?=[0-9])/, "") + (right ? "." + right : "")
  }
  units.addEventListener("change", () => {
    if (previous === units.value) return
    previous = units.value
    clear()
    amount.value = convert(amount.value.trim().replace(",", "."), units.value === "percent")
    amount.dispatchEvent(new Event("change", { bubbles: true }))
  }, true)
})
'))

error_controls <- function() {
  tags$details(id="error_step", class="shared-step",
    tags$summary("Step 3. Could the items share a source of measurement error?",
      tags$span(style="display:block;font-weight:400;overflow-wrap:anywhere",
                textOutput("error_model", inline=TRUE))),
    hint("New analyses assume independent errors. You can compare an alternative when the measurement process suggests a specific shared influence."),
    select("error_scope", "Measurement errors",
      c("Independent errors"="independent", "Shared error for selected items"="pair",
        "Shared error for every item, including controls"="all"), "independent"),
    conditionalPanel("input.error_scope === 'pair'",
      selectizeInput("error_items", "Items sharing the influence", initial_items(),
                     selected = initial_items()[1:2], multiple = TRUE,
                     options = list(plugins=list("remove_button"))),
      hint("Select a pair or a group. Every pair in a group receives the same covariance.")),
    conditionalPanel("input.error_scope !== 'independent'",
      select("error_units", "Assumption",
             c("Shared variance (%)"="percent",
               "Error covariance (\u03ba)"="covariance"), "percent"),
      textInput("error_value","Value","0",width="100%"),
      tags$span(id="error_notice",role="status",class="hint"),
      conditionalPanel("input.error_units === 'percent'",
        hint("Enter a percentage of each item's observed variance. It must fit within the available error variance. For example, 4% means \u03ba = .04 and requires each affected reliability to be at most .96.")),
      conditionalPanel("input.error_units === 'covariance'",
        hint("Enter a covariance in standardized units. Items may be affected to different degrees. Opposite coding can imply a negative covariance.")),
      uiOutput("error_feedback")),
    tags$details(tags$summary("Choosing an assumption"),
      hint("Shared content and recurring wording effects may belong to the score. The measurement target guides the choice."),
      hint("A source of variance one with a loading of .20 on both standardized items contributes .20 \u00d7 .20 = .04 to their covariance. The assumed reliabilities stay unchanged."),
      hint("The Explorer holds the covariance fixed. Its implied error correlation changes with reliability. In R, error_cor holds the error correlation fixed. For example, .40 implies covariance .06 when both reliabilities are .85.")),
    error_unit_script())
}
initial_items <- function() c("Memory","Reading","Vocabulary")

error_model_server <- function(input, output, session, network) {
  output$error_model <- renderText({
    cfg <- error_fields(input)
    if (is.null(cfg$err_mode)) return("Independent errors")
    ids <- colnames(network())
    tryCatch({
      selected <- error_items(cfg)
      if (!all(selected %in% ids)) return("Select items from the current data.")
      if (is.null(error_spec(cfg))) return("Independent errors (zero covariance)")
      if (identical(cfg$err_mode, "all"))
        return(sub("All items", paste("All", length(ids), "nodes, including any controls"),
                   error_label(cfg), fixed=TRUE))
      error_label(cfg)
    }, error=function(e) conditionMessage(e))
  })
  outputOptions(output, "error_model", suspendWhenHidden=FALSE)
}

error_fields <- function(input) {
  scope <- input$error_scope
  if (is.null(scope) || identical(scope,"independent")) return(list())
  list(err_mode=scope, err_nodes=if(scope=="pair") paste(input$error_items, collapse=" ") else "",
       err_unit=input$error_units, err_value=decimal(input$error_value))
}

error_kappa <- function(o) {
  if (is.null(o$err_mode)) return(0)
  v <- o$err_value
  if (!is.numeric(v) || length(v)!=1L || !is.finite(v)) stop("Enter a numeric value for shared error.", call.=FALSE)
  if (identical(o$err_unit,"percent")) {
    if (v<0 || v>100) stop("Enter a shared percentage from 0 to 100.",call.=FALSE)
    v <- v / 100
  } else if (!identical(o$err_unit,"covariance") || abs(v)>1)
    stop("Enter an error covariance from -1 to 1.", call.=FALSE)
  v
}

error_items <- function(o) {
  if (is.null(o$err_mode) || identical(o$err_mode,"all")) return(NULL)
  if (!identical(o$err_mode,"pair"))
    stop("Choose independent errors, selected items or all items.", call.=FALSE)
  if (!is.character(o$err_nodes) || length(o$err_nodes)!=1L || is.na(o$err_nodes))
    stop("Choose at least two different items for shared error.", call.=FALSE)
  ids <- strsplit(o$err_nodes," ",fixed=TRUE)[[1L]]
  if (length(ids)<2L || anyDuplicated(ids) || !all(grepl("^[A-Za-z][A-Za-z0-9_]*$",ids)))
    stop("Choose at least two different items for shared error.",call.=FALSE)
  ids
}

error_spec <- function(o, probe=FALSE) {
  ids <- error_items(o)
  k <- error_kappa(o)
  if (!k && !probe) return(NULL)
  # A unit direction asks netrel_limits() for an interval at zero covariance.
  # This direction is never used for estimation.
  if (!k) k <- 1
  else if (o$err_unit=="percent")
    return(if (length(ids)) list(shared_percent=o$err_value, items=ids) else
             list(shared_percent=o$err_value))
  if (!length(ids)) return(list(common=k))
  pairs <- utils::combn(ids,2L)
  data.frame(from=pairs[1L,],to=pairs[2L,],kappa=k)
}

error_label <- function(o) {
  if (is.null(error_spec(o))) return("Independent errors")
  paste0(if(o$err_mode=="all") "All items" else paste(error_items(o),collapse=", "),
         if(o$err_unit=="percent") paste0(" (",rnum(o$err_value),"% shared)") else "",
         ", \u03ba = ",show_value(error_kappa(o)))
}

error_code <- function(o) {
  a <- error_spec(o)
  if (is.null(a)) return(NULL)
  ids <- error_items(o)
  if (o$err_unit=="percent")
    return(paste0("shared <- list(shared_percent = ",rnum(o$err_value),
      if(length(ids)) paste0(", items = c(",paste(encodeString(ids,quote='"'),collapse=", "),")"),
      ")"))
  if (!length(ids)) return(paste0("shared <- list(common = ",rnum(o$err_value),")"))
  quote_vec <- function(v) paste0("c(",paste(encodeString(v,quote='"'),collapse=", "),")")
  paste0("shared <- data.frame(from = ",quote_vec(a$from),", to = ",quote_vec(a$to),
         ", kappa = ",rnum(o$err_value),")")
}

error_arg <- function(o) if (is.null(error_spec(o))) "" else ", error_cov = shared"

error_plan <- function(x,o) {
  if (o$mode == "bounds") return(plan_for(o,x))
  v <- point_profile(x,o)
  netRel::netrel_ranges(names(v),lower=v,upper=v)
}

share_reason <- function(d,o) {
  if (!isTRUE(d$error_ok) || !isTRUE(d$score_ok)) return(d$reason)
  paste(d$reason, "A covariance of", show_value(error_kappa(o)),
        "is compatible if the items can be affected to different degrees.",
        "Choose error covariance to examine that model.")
}

# Changing units can impose an additional equal-loading assumption.
# Keep the entered values and stop before either fit or profile search.
check_shared_request <- function(x,o) {
  if (identical(o$err_unit,"percent") && error_kappa(o) > 0) {
    d <- netRel::netrel_limits(model_input(x), ranges=error_plan(x,o),
                                error_cov=error_spec(o))$range_check
    if (identical(d$share_ok,FALSE)) stop(share_reason(d,o),call.=FALSE)
  }
  invisible(TRUE)
}

# Status panel following the independent check. The lower score and upper
# error corners both matter. No control values are changed here.
error_status <- function(x,o,plan) {
  k <- error_kappa(o)
  z <- netRel::netrel_limits(model_input(x), ranges=plan, error_cov=error_spec(o,probe=TRUE))
  b <- z$covariance_limits
  s <- z$shared_percent_limits
  if (k==0)
    z <- netRel::netrel_limits(model_input(x), ranges=plan)
  d <- z$range_check
  if (!k) {
    d$error_margin <- min(1-plan$upper)
    d$error_ok <- TRUE
    d$score_ok <- d$admissible
  }
  good <- isTRUE(d$admissible)
  numerical <- !good && isTRUE(d$margin > 0) && isTRUE(d$error_ok) &&
    !identical(d$share_ok,FALSE)
  small <- good && d$margin < .05
  fmt_delta <- function(id) {
    a <- z$error_details
    v <- if (!k) 0 else a$delta[a$profile==id]
    v <- v[is.finite(v)]
    if (!length(v)) "undefined" else paste(unique(fmt(range(v),3)),collapse=" to ")
  }
  ranged <- any(plan$lower != plan$upper)
  interval <- function(v,unit="") {
    bound <- function(t) paste0(format(signif(t,6),trim=TRUE,decimal.mark="."),unit)
    paste0(if(v$lower_inclusive) "[" else "(", bound(v$lower),", ",bound(v$upper),
           if(v$upper_inclusive) "]" else ")")
  }
  tags$section(class=paste("shared-check",if (numerical || small) "near" else if (!good) "fail" else "pass"),
    strong(if (numerical) "Numerical inversion check" else if (!good) "Incompatible assumptions" else if (small) "Compatible, small margin" else
           if (!k) "Independent errors" else "Compatible assumptions"),
    if (k!=0) p(error_label(o)),
    if (identical(d$share_ok,FALSE)) p(share_reason(d,o))
    else if (!good) p(if (!k) compat_failure(d$margin) else d$reason),
    if (small) p("A small positive value is a reason to compare the edge at nearby reliabilities. The size of that change tells us how sensitive the edge is. The .05 warning is a practical guide."),
    if (!is.null(b)) p(paste0("Compatible \u03ba for this pattern (rounded) ",interval(b),"."))
    else p("The independent model fails the inversion check at the lower values. Check each proposed covariance separately."),
    if (isTRUE(s$available)) p(paste0("Equal shared component (rounded) ",interval(s,"%"),".")),
    if (good && k>0 && o$err_unit=="covariance" && isTRUE(s$available) &&
        k > s$upper / 100 + 8*.Machine$double.eps)
      p("This covariance fits, but an equal share would exceed the available error variance for at least one item."),
    if (good && k!=0) p(if (ranged) paste0("Implied error correlation at the lower bounds ",fmt_delta("lower"),
                    ", at the upper bounds ",fmt_delta("upper"),".") else
                    paste0("Implied error correlation ",fmt_delta("lower"),".")),
    tags$details(tags$summary("Matrix checks"),
      hint("Smallest eigenvalue of the implied covariance matrix ",fmt(d$margin,6),
           ". Smallest eigenvalue of the error covariance matrix ",fmt(d$error_margin,6),"."),
      hint("The implied score covariance must be positive definite. Inversion also requires a smallest eigenvalue above .0000001. The error covariance must be positive semidefinite and may have a zero eigenvalue."),
      if (!is.null(b)) hint("Square brackets include the limit. Parentheses exclude it. The check uses full precision."),
      if (!is.null(z$common)) hint(if (z$common$available)
        paste0("A common reliability must exceed ",fmt(z$common_limit,6)," and can be at most ",fmt(z$common_upper,6),".")
        else "No common reliability meets all requirements.")),
    hint("These limits describe mathematical compatibility with this sample. Choose the assumption using measurement evidence."))
}

error_point_comparison <- function(fit,ref,tau) {
  d <- fit$edges[fit$edges$scenario=="fixed",,drop=FALSE]
  r <- ref$edges[ref$edges$scenario=="fixed",,drop=FALSE]
  stopifnot(identical(d$edge,r$edge))
  data.frame(d[c("edge","node1","node2")],independent=r$partial,shared=d$partial,
             difference=d$partial-r$partial,threshold=tau,
             opposite_signs=(d$partial > 1e-8 & r$partial < -1e-8) |
                            (d$partial < -1e-8 & r$partial > 1e-8),
             magnitude_changed=(abs(d$partial)>=tau)!=(abs(r$partial)>=tau),row.names=NULL)
}

error_comparison_view <- function(a) {
  if (is.null(a$compare_pairs)) return(NULL)
  o <- a$opts
  d <- a$compare_pairs
  if (o$mode!="bounds") {
    focal <- select_edge(d,o$left,o$right)
    weight <- function(v) if (is.finite(v)) fmt(if(abs(v)<1e-14) 0 else v,3,TRUE) else "unavailable"
    return(div(class="error-pair",
       strong("Same reliabilities"), "   Independent errors ",weight(focal$independent),
       "   /   Shared error ",weight(focal$shared),
       if(is.finite(focal$difference)) paste0("   /   Change ",weight(focal$difference))))
  }
  z <- a$compare_summary
  alt <- z[z$model=="shared",]
  if(is.na(alt$changed)) return(hint("A comparison requires compatible ranges under both models. ",alt$reason))
  take <- d[d$changed %in% TRUE | d$unresolved,,drop=FALSE]
  tags$details(class="shared-compare",tags$summary(paste(
    alt$changed,"of",alt$pairs,"pairs change class with shared error at",fmt(alt$effect_threshold,3),
    if (length(o$effect_threshold)>1L) "(first threshold)")),
    if (length(o$effect_threshold)>1L)
      hint("The error models are compared at the first threshold. The network table reports the proposed model at every requested threshold."),
    hint(sprintf("%.1f%% of pairs change class. The same participants and reliability ranges are used for both models.",alt$percent_changed)),
    p("At the same reliability ranges, ",alt$sign_changed," change sign class, ",
       alt$magnitude_changed," change magnitude class and ",alt$direction_changed,
       " change which sign reaches the threshold. A pair may contribute to several counts."),
    if(alt$unresolved) hint(alt$unresolved," pairs have at least one open decision."),
    tags$details(tags$summary("Compare classifications"),
      hint("Rows show independent errors. Columns show the proposed shared error. Each cell counts pairs."),
      plotOutput("error_changes",height="290px")),
    if(nrow(take)) div(class="shared-scroll",compat_table(c("Pair","Sign","Magnitude","Direction reaching threshold"),
      lapply(seq_len(nrow(take)),function(i) {
        v <- take[i,]
        change <- function(a,b) tags$td(gsub("_"," ",if (identical(a,b)) a else paste(a,"\u2192",b)))
        tags$tr(tags$th(sub("--","\u2013",v$edge,fixed=TRUE)),
                change(v$sign_from,v$sign_to),change(v$magnitude_from,v$magnitude_to),
                change(v$direction_from,v$direction_to))
      }),"Independent errors to shared error")),
    hint("Arrows run from independent errors to shared error. The download identifies every pair."))
}

error_export <- function(a, write) {
  write(a$compare_pairs, "error-model-pairs.csv")
  write(a$compare_summary, "error-model-summary.csv")
  write(a$implied, "implied-error-correlations.csv")
}
