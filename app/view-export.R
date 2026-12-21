# Rebuild the requested subset using documented package filters. Only known IDs
# and codes are eligible for executable text. Never include an uploaded label.
pair_export <- function(result, pick) {
  if (is.null(pick) || is.null(result$effect_thresholds) ||
      !identical(pick$key, result$assessment_id) || !isTRUE(pick$valid) ||
      !identical(pick$tab,"Pairs")) return(NULL)
  tau <- suppressWarnings(as.numeric(pick$effect_threshold))
  if (length(tau)!=1L || !is.finite(tau) || !tau %in% result$opts$effect_threshold) return(NULL)
  ids <- result$plan$node
  args <- list(effect_threshold=tau)
  allowed <- list(class=unique(result$effect_summary$class),
     sign=c("positive","negative","stable","changes","zero_contact","identically_zero","open"),
     direction=c("positive","negative"),reaches=c("positive","negative","both","neither","open"),
     sort_by=c("name","imbalance","width"),item=ids,pair=ids)
  for (field in names(allowed)) {
    v <- unlist(pick[[field]],use.names=FALSE)
    if (!length(v) || identical(v,"")) next
    if (!is.character(v) || length(v)!=(if(field=="pair") 2L else 1L) ||
        anyNA(v) || any(!v %in% allowed[[field]]) || anyDuplicated(v)) return(NULL)
    args[[field]] <- v
  }
  if(!is.null(args$direction)&&!is.null(args$reaches))return(NULL)
  tab <- do.call(netRel::netrel_table,c(list(x=result$signs,type="effect_thresholds"),args))
  code <- vapply(args,function(x) {
    if(is.numeric(x)) return(rnum(x))
    value <- encodeString(x,quote='"')
    if(length(x)==1) value else paste0("c(",paste(value,collapse=", "),")")
  },"")
  list(table=tab,code=c("", "# Pairs matching the selected filters, including all pages.",
     'filtered <- netRel::netrel_table(signs, "effect_thresholds",',
     paste0("  ",paste(names(args),code,sep=" = ",collapse=",\n  "),")"),"print(filtered)"))
}

# Network files contain only aggregate statistics, IDs, plot settings and
# coordinates. The custom name key is written separately with protected cells.
export_view_files <- function(extra, result, path, write_csv) {
  if (!is.null(extra$pairs)) write_csv(extra$pairs$table, "filtered-pairs.csv")
  view <- extra$view$plot
  if (is.null(view)) return(invisible(NULL))
  stopifnot(inherits(view,"netrel_network"),nrow(view$summary)==1L)
  xy <- view$coordinates
  write_csv(data.frame(id=rownames(xy),x=xy[,1],y=xy[,2]),"network-coordinates.csv")
  write_csv(view$summary,"network-summary.csv")
  write_csv(view$edges,"network-weights.csv")
  write_csv(data.frame(id=colnames(view$reliability),
             reliability=as.numeric(view$reliability[1,])),"network-reliabilities.csv")
  n <- if(length(view$n)==1L && is.finite(view$n))
    paste(if(view$sample_role=="subsample") "n" else "N","=",num(view$n))
  regularized <- !is.na(view$summary$penalty)
  compare <- extra$view$compare
  if (!is.null(compare)) {
    compare$estimator <- if (regularized) "EBICglasso" else "direct inversion"
    compare$penalty_rule <- if (regularized) "retuned for each error model" else "none"
    compare$shared_model <- error_label(result$opts)
    write_csv(compare, "network-error-comparison.csv")
  }
  note <- c(view$heading,n,scope_line(result$opts$dataset,result$opts),
    paste(sum(view$edges$selected & !view$edges$visible),"nonzero weights hidden."),
    "Each weight is the partial correlation after accounting for the other scores.",
    paste("Displayed setting",view$summary$scenario),
    if (!is.null(compare)) c(
       paste("network-error-comparison.csv compares the displayed network with independent errors at",
             "the same reliabilities using", compare$estimator[1], "for both fits."),
       if (regularized) "EBICglasso reselects the penalty for each error model.",
       "The difference is the shared-error weight minus the independent-error weight.",
       "error-model-pairs.csv describes direct inversion for the main analysis."),

    paste("Magnitude threshold",rnum(view$effect_threshold),"(absolute weight, inclusive)."),
    if(view$filter) "Dotted lines mark nonzero highlighted edges below the threshold."
      else "All nonzero edges are shown.",
    if(!is.na(view$summary$penalty)) c(
       if (isTRUE(extra$view$saved)) "Exploratory saved BFI fit." else "Exploratory live fit.",
       paste("Penalty",view$summary$penalty,"gamma",view$summary$gamma,"lambda",rnum(view$summary$lambda)),
       "Conclusions describe this fitted setting. EBIC selection after adjustment is heuristic."),
    "The direct curve uses unregularized estimates. The network files describe the selected display.",
    paste("Coordinates",view$layout$method),paste("netRel",result$version),paste("SHA-256",result$sha256))
  writeLines(note,path("network.txt"),useBytes=TRUE)
  grDevices::pdf(path("network.pdf"),title=explorer_label(),width=9,height=9,useDingbats=FALSE)
  tryCatch(plot(view),finally=grDevices::dev.off())
  invisible(NULL)
}

