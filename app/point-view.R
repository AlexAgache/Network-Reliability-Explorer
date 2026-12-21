# Plot coordinates are derived from netRel fits, with linear interpolation
# between adjacent admissible evaluations only.
show_value <- function(x) ifelse(x == round(x, 2), fmt(x,2), sub("^0\\.", ".", rnum(x)))
# Keep the original value in the input, downloads and executable code.
display_rho_value <- function(x) {
  shown <- ifelse(abs(x - round(x, 3)) < 1e-10, round(x, 3), x)
  show_value(shown)
}
show_threshold <- function(x,digits) if (abs(x - round(x,2)) <= 1e-14)
  fmt(x, 2) else fmt(x, digits)
pal <- setNames(unname(netRel::netrel_palette()[c("positive","negative","zero","zero","zero")]),
                c("Positive","Negative","Zero","Near zero","Unavailable"))
signed_color <- function(y) unname(pal[ifelse(!is.finite(y), "Unavailable",
  ifelse(abs(y) <= 1e-8, "Near zero", ifelse(y > 0,"Positive","Negative")))])

segments_svg <- function(pts,X,Y,dashed=FALSE,reference=FALSE) {
  # Split at the analytic root when it is on the path (point_curve).
  # In the absence of an analytic root, split the drawn segment at zero.
  n <- nrow(pts)
  if (n<2L) return("")
  x <- pts$reliability
  y <- pts$weight
  y[is.finite(y) & abs(y)<=1e-8] <- 0
  i <- which(is.finite(y[-n]) & is.finite(y[-1L]))
  if (!length(i)) return("")
  a <- x[i]; b <- x[i+1L]; u <- y[i]; v <- y[i+1L]
  across <- u*v < 0
  if (any(across)) {
    cross <- a[across] - u[across]*(b[across]-a[across])/(v[across]-u[across])
    a <- c(a,cross); u <- c(u,cross*0)
    b <- c(replace(b,across,cross), b[across]); v <- c(replace(v,across,0), v[across])
  }
  color <- signed_color(ifelse(abs(u)>abs(v),u,v))
  if(reference) color[] <- "#627382"
  # Carry the dash pattern through consecutive vertices.
  ord <- order(a,b)
  a<-a[ord]; b<-b[ord]; u<-u[ord]; v<-v[ord]; color<-color[ord]
  idx <- seq_along(a)
  k <- cumsum(c(TRUE,color[-1]!=color[-length(a)] | a[-1]!=b[-length(b)]))
  paste(vapply(split(idx,k),function(j) {
    first <- j[1]
    xy <- paste(sprintf("%.5f,%.5f",X(c(a[first],b[j])),Y(c(u[first],v[j]))),collapse=" ")
    sprintf('<polyline points="%s" fill="none" stroke="%s" stroke-width="3" stroke-linejoin="round" %s/>',
      xy,color[first],if (dashed || color[first]==pal[["Negative"]]) 'stroke-dasharray="7 5"' else "")
  }, ""),collapse="")
}

# Describe a crossing only when the package confirms one and the evaluated
# weights identify its direction. A common profile has no one-item threshold.
crossing_reading <- function(pts, root, item, tol) {
  left <- pts$weight[is.finite(pts$weight) & pts$reliability < root & abs(pts$weight) > tol]
  right <- pts$weight[is.finite(pts$weight) & pts$reliability > root & abs(pts$weight) > tol]
  direction <- if (length(left) && length(right) && all(left < 0) && all(right > 0)) {
    "changes from negative to positive"
  } else if (length(left) && length(right) && all(left > 0) && all(right < 0)) {
    "changes from positive to negative"
  } else "changes sign"
  paste("The association", direction, "as", item, "reliability rises past",
        paste0(show_threshold(root, 6), "."))
}

point_chart <- function(a, standalone=FALSE) {
  o <- a$opts
  e <- a$current
  pts <- a$paths
  reference <- if (!is.null(pts$independent))
    data.frame(reliability=pts$reliability,weight=pts$independent)
  pts <- pts[c("reliability","weight","margin","status")]
  cap <- if (is.null(e$upper_limit)) 1 else max(0,min(1,e$upper_limit))
  valid <- is.finite(pts$weight)
  left <- if (is.finite(e$limit)) e$limit else if (!any(valid)) 1 else NA_real_
  if (!is.finite(cap) || (!any(valid) && !is.finite(e$adjusted))) {left <- 1; cap <- 1}
  left <- min(1,max(0,left))
  root <- if (!is.null(a$threshold) && a$threshold$status == "Sign change")
    a$threshold$threshold else NA_real_
  at <- if (e$direction == "Zero") 0 else e$adjusted
  if (is.finite(at)) pts <- rbind(pts, data.frame(reliability=e$input,
    weight=at,margin=e$margin,status=e$status))
  pts <- pts[order(pts$reliability), ]
  tau <- e$effect_threshold
  band <- isTRUE(o$band)
  yr <- range(c(0,pts$weight,reference$weight),finite=TRUE)
  if (diff(yr)<.02) yr <- range(c(yr,-.10,.10))
  if (band) yr <- range(c(yr,-tau,tau))
  ticks <- pretty(yr,n=5)
  X <- function(x) 88 + 548*x
  Y <- function(y) 230 - 204*(y-min(ticks))/diff(range(ticks))
  label <- if (o$mode=="one") paste(o$vary, "reliability (\u03c1)") else "Common reliability (\u03c1)"
  root_label <- if (is.finite(root)) paste("Sign-change threshold",rho_label(show_threshold(root,5))) else NULL
  current_label <- paste("Current", rho_label(display_rho_value(e$input)))
  description <- paste(e$node1,"and",e$node2,label,display_rho_value(e$input),e$direction,
    "partial correlation at the assumed reliabilities",fmt(at,6),"compatibility limit",fmt(e$limit,6),
    "magnitude threshold",show_value(tau),if (is.finite(root)) root_label else "")
  # The downloaded SVG keeps the legend that otherwise sits outside the chart.
  heading <- if (standalone) paste(c("Unregularized partial correlations",current_label, if (band) paste("Magnitude threshold",tau_label(show_value(tau))),
                                    root_label),collapse="    ")
  tone <- "#14394f"
  g <- c(
    sprintf('<svg viewBox="%s" role="img" font-family="sans-serif" font-size="14" xmlns="http://www.w3.org/2000/svg">',
      if (standalone) "0 -32 706 372" else "0 0 706 296"),
    paste0('<title>',htmltools::htmlEscape(description),'</title>'),
    if (standalone) sprintf('<text x="353" y="-10" text-anchor="middle" xml:space="preserve" font-size="13" font-family="sans-serif">%s</text>',heading),
    if (band) sprintf('<rect x="88" y="%.5f" width="548" height="%.5f" fill="#fcf1d8"/>',Y(tau),Y(-tau)-Y(tau)),
    if (is.finite(left))
      sprintf('<rect x="88" y="14" width="%.5f" height="216" fill="#e1e6eb"/>',548*left),
    if (cap<1) sprintf('<rect x="%.5f" y="14" width="%.5f" height="216" fill="#e1e6eb"/>',X(cap),548*(1-cap)),
    sprintf('<path d="M88 %.4f H636" stroke="#bccbd5" stroke-width="1"/>',Y(ticks)),
    sprintf('<text x="81" y="%.4f" text-anchor="end">%s</text>',Y(ticks)+5,fmt(ticks,2,TRUE)),
    sprintf('<path d="M88 %.4f H636" stroke="#526778" stroke-width="1.4" stroke-dasharray="5 4"/>',Y(0)),
    if (band) sprintf('<path d="M%.4f %.4f H636" stroke="#936318" stroke-width="1.4" stroke-dasharray="2 3"/>',
      if (is.finite(left)) X(left) else 88,Y(c(tau,-tau))),
    if (band && tau >= .01 && max(nchar(show_value(tau))) <= 6) sprintf('<text x="642" y="%.4f" fill="#714c12" font-weight="550">%s</text>',
      c(min(Y(tau),Y(0)-10),max(Y(-tau),Y(0)+10))+4,fmt(c(tau,-tau),min(4,nchar(show_value(tau))-1),TRUE)),
    sprintf('<text x="%.3f" y="254" text-anchor="middle">%s</text>',
      X(0:10/10), c("0", paste0(".",1:9), "1")),
    sprintf('<text x="362" y="286" text-anchor="middle" font-weight="550">%s</text>',label),
    '<text transform="translate(16,123) rotate(-90)" text-anchor="middle" font-weight="550">Partial correlation (<tspan font-style="italic">w</tspan>)</text>',
    if (is.finite(left) && left>.18)
      sprintf('<text transform="translate(%.3f,121) rotate(-90)" text-anchor="middle" font-weight="550">Incompatible</text>', X(left/2)),
    if (length(reference)) segments_svg(reference,X,Y,dashed=TRUE,reference=TRUE),
    segments_svg(pts,X,Y),
    sprintf('<path d="M%.4f 14V230" stroke="#505863" stroke-width="1.4" stroke-dasharray="5 4"/>',X(e$input)),
    if (is.finite(at)) sprintf('<circle cx="%.4f" cy="%.4f" r="%.2f" stroke="%s" stroke-width="2.5" fill="white"/>',
                              X(e$input), Y(at),if(is.finite(root) && abs(X(root)-X(e$input))<10) 14 else 9,tone),
    if (is.finite(root)) sprintf('<path class="root" transform="translate(%.4f %.4f)" d="M0 -6L6 0L0 6L-6 0Z" fill="#bc252b" stroke="white" stroke-width=".8"/>', X(root),Y(0)),
    if (standalone) c(
      sprintf('<text x="353" y="310" text-anchor="middle" font-size="12">%s</text>',
              htmltools::htmlEscape(if(length(reference)) paste("Gray dashed curve: independent errors. Gray areas: incompatible with shared error.") else
                sub(" To assess.*","",scope_line(o$dataset,o)))),
      sprintf('<text x="353" y="329" text-anchor="middle" font-size="12">%s. Unregularized partial correlations.</text>',htmltools::htmlEscape(explorer_label()))),
    '</svg>')
  tags$figure(class="profile-chart",
    div(class="legend-line",
      div(class="keys",tags$span(class="shade","Incompatible"),
          if (band) tags$span(class="band",tags$span(HTML("|<em>w</em>| &lt; "),show_value(tau))),
          tags$span(class="pin",current_label),
          if (is.finite(root)) tags$span(class="diamond",root_label))),
    HTML(paste(g,collapse="")),
    tags$figcaption(
      if (length(reference))
        tags$span(class="gray-key","Gray dashed curve: independent errors. Gray areas: incompatible with the shared error assumption. ")
      else if (is.finite(left) && left > 0) tags$span(class="gray-key","The gray area marks reliabilities incompatible with these observed correlations. "),
      if (o$mode=="common")
      paste("The same value applies to all",nrow(a$profile),"items. The curve connects evaluated points.")
      else if (!is.finite(left)) "The boundary could not be calculated reliably."
      else if (left>=1) "Varying this item alone cannot make the matrix admissible."
      else if (a$threshold$status=="Zero throughout" && !length(reference) && o$dataset=="figure" &&
              setequal(c(o$left,o$right),c("Memory","Reading")) && o$vary!="Vocabulary" && o$vocabulary==.70)
        paste("Vocabulary reliability is fixed at .70. The partial correlation between Memory and Reading is zero for every admissible reliability of",
          paste0(o$vary,"."),"Vary Vocabulary to explore the sign change.")
      else if (a$threshold$status=="Zero throughout")
        "With the other values fixed, the estimate stays at zero along this admissible path."
      else if (is.finite(root))
        crossing_reading(pts,root,o$vary,e$zero_tol)
      else if (o$vary %in% c(o$left,o$right) && isTRUE(abs(at)>1e-8))
        paste("Changing",o$vary,"alone can change the magnitude but leaves the sign fixed under this error model.")
      else if (a$threshold$status=="No sign change within this range")
        "Changing this item alone cannot reverse this edge over its admissible range."
      else paste0(a$threshold$status,".")))
}

point_view <- function(result) {
  o <- result$opts
  e <- result$current
  ok <- is.finite(e$adjusted)
  stable <- ok && e$margin >= .05
  common <- o$mode == "common"
  profile <- result$profile
  chosen <- if (common) paste("Common reliability",rho_label(display_rho_value(e$input)))
    else paste(profile$item,rho_label(display_rho_value(profile$rho)),collapse=",  ")
  limit <- if (is.finite(e$limit)) paste(
    if (common) "The common reliability must exceed" else paste("With the other values fixed, reliability for",o$vary,"must exceed"),
    paste0("approximately ",fmt(e$limit,7),"."))
  if (!is.null(e$upper_limit))
    limit <- if(is.finite(e$upper_limit) && is.finite(e$limit) && e$limit<e$upper_limit)
      paste(limit,"The error variances permit values up to",paste0(fmt(e$upper_limit,7),".")) else
      "No value on this path passes both checks."
  reason <- if (!ok) {
    message <- result$diagnostics$message[result$diagnostics$scenario=="fixed"]
    if (length(message) && isTRUE(nzchar(message,keepNA=TRUE))) message
    else if (e$margin <= 0)
      "The implied score covariance matrix is not positive definite."
    else "The smallest eigenvalue is positive but too close to zero for reliable inversion at the current tolerance."
  }
  shown <- if (!ok) "Unavailable" else if (e$direction == "Zero")
    ".000" else fmt(e$adjusted,3,TRUE)
  tagList(
    panel(
      div(class="plot-quantity","Unregularized partial correlations"),
      div(class="title-row",h2(display_edge(o)),
        div(class="estimate",style=paste0("color:",pal[e$direction]),strong(if (ok) tagList(tags$em("w")," = "),shown))),
      div(class="estimate-status",
          if(ok) strong(style=paste0("color:",pal[e$direction]),sign_reading(e$direction,e$adjusted)),
          if(ok) strong(tau_reading(e$reached,e$effect_threshold)),
          tags$span(paste("Margin",fmt(e$margin,3)))),
      error_comparison_view(result),
      tags$details(class="precise",tags$summary("Full precision"),
        p("Weight at the assumed reliabilities ",if(ok) rnum(e$adjusted) else "unavailable",
          ". Weight from the observed correlations ",rnum(e$unadjusted),". Margin ",rnum(e$margin),"."),
        if (ok && e$direction=="Zero" && e$adjusted!=0) hint("The supplied decimal values cancel exactly. The raw estimate retains the floating-point remainder.")),
      if (!ok) div(class="notice",reason," No adjusted estimate is reported. Check the limits before trying another setting.")
      else if (!stable) div(class="notice","Small margin. The .05 warning is a practical guide. Compare the edge at nearby reliabilities to see how much it changes."),
      if(length(o$labels) && !common) hint("Varying ",display_node(o,o$vary)),
      point_chart(result),
      class="focal live"),
    tags$details(class="guide",
      tags$summary("Assumptions and admissibility"),
      p(chosen),
      if (ok) p(class="threshold-read",paste("The absolute partial correlation",
        if(isTRUE(e$reached)) "reaches" else "is below","the magnitude threshold",
        paste0(tau_label(show_value(e$effect_threshold)),"."))),
      p(paste0("Partial correlation from the observed correlations ",fmt(e$unadjusted,3,TRUE),
        ". Partial correlation at the assumed reliabilities ",shown,".")),
      p(strong(if (stable) "Admissible. " else if (ok) "Admissible, small margin. " else
          if (e$margin <= 0 || identical(e$status,"incompatible_error")) "Inadmissible. " else "Numerically uncertain. "),
        paste0(limit," The smallest eigenvalue of the covariance matrix at the assumed reliabilities is ",fmt(e$margin,7),". Inversion requires a margin above 0.0000001.")),
      if (ok) p("The margin measures how far all assumed reliabilities can fall together before the adjusted matrix becomes singular."),
      p(strong("Plausibility. "),"Measurement evidence helps establish whether these assumptions are plausible for these scores."),
      if (!common) p(strong("Sign-change threshold. "),"The edge reaches zero at this value when one reliability varies and the others stay fixed. A reversal requires opposite signs on either side within the compatible range.")
      else p("To check a sign-change threshold, choose One item and hold the others fixed."),
      hint("The curve joins evaluated values. Crossings on the common path are interpolated. A nonzero estimate within 1e-8 of zero carries a numerical caution.")))
}
