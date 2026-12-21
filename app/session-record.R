# One analysis means a completed result the reader explicitly marks for
# inclusion. A failed matrix check can be recorded. Edits and navigation
# alone never create entries. Each CSV row describes one item in one entry.
session_ui <- function() tags$details(id="session_record",
  tags$summary("Session record"),
  p("Choose Record current analysis to save this result or compatibility check. Only clicks on this button add entries. Moving a slider alone leaves the record unchanged."),
  hint("The CSV lists settings, item codes and results without uploaded rows, file names or labels. Review it before sharing. Clear the record or end the session to discard it."),
  div(class="record-actions",
      actionButton("record_view","Record current analysis",class="plain"),
      downloadButton("record_csv","Download record",class="plain"),
      actionButton("clear_record","Clear record",class="plain")),
  div(role="status",textOutput("record_count",inline=TRUE)))
 
record_table <- function(a,graph,index,when=Sys.time()) {
  o <- a$opts
  ranged <- identical(o$mode,"bounds")
  v <- graph$plot
  d <- v$summary
  focus <- if(!is.null(v)) v$edges[v$edges$highlighted,]
  if (ranged) {
    plan <- a$plan
    rows <- if(!is.null(a$effect_thresholds)) select_edge(a$effect_thresholds,o$left,o$right)
    pair_status <- if(length(rows$class)) paste(rows$class,collapse=" ") else "Unavailable"
  } else {
    plan <- data.frame(node=a$profile$item,lower=a$profile$rho,upper=a$profile$rho)
    pair_status <- a$current$direction
  }
  # IDs for uploaded scores are generated locally. Exclude all raw editor
  # fields (even comments), paths, file metadata, arbitrary labels and rows.
  stopifnot(all(grepl("^[A-Za-z][A-Za-z0-9_]*$",plan$node)),
            all(c(o$left,o$right,o$vary) %in% plan$node))
  data.frame(entry=index, committed_utc=format(when,"%Y-%m-%dT%H:%M:%OS3Z",tz="UTC"),
    explorer=explorer_version, netRel=a$version, source_sha256=a$sha256, data=o$dataset, scope=scope_line(o$dataset,o),
    participants=if (isTRUE(is.finite(a$n))) a$n else NA_integer_,
    mode=o$mode, first=o$left, second=o$right, path_item=if(o$mode=="common") NA else o$vary,
    item=plan$node, lower=rnum(plan$lower), upper=rnum(plan$upper),
    thresholds=paste(rnum(o$effect_threshold),collapse=" "),
    search=if(ranged) o$search else NA, split_limit=if(ranged) o$budget else NA,
    corner_limit=if(ranged) 1024L else NA, target_gap=if(ranged) rnum(o$accuracy) else NA,
    errors=if (!length(error_spec(o))) "independent" else error_label(o),
    kappa=rnum(error_kappa(o)), shared_items=if(!is.null(o$err_mode))
      if (o$err_mode=="all") "all" else o$err_nodes else NA,
    error_margin=if (is.null(error_spec(o))) NA else if(ranged) rnum(a$diagnostics$error_margin) else rnum(a$current$error_margin),
    assessment="unregularized",
    compatibility=if(ranged) a$diagnostics$status else a$current$status,
    margin=if(ranged) rnum(a$diagnostics$margin) else rnum(a$current$margin),
    pair_result=pair_status, point_weight=if(!ranged) rnum(a$current$adjusted) else NA,
    network_model=if(length(d)) d$estimator else NA,
    network_source=if(length(d)) if(isTRUE(graph$saved)) "saved" else "live" else NA,
    network_setting=if(length(d)) d$scenario else NA,
    network_rho=if(length(d)) rnum(v$reliability[1,plan$node]) else NA,
    network_tau=if(length(d)) rnum(v$effect_threshold) else NA,
    network_weight=if(length(d)) rnum(focus$weight) else NA,
    penalty=if(length(d)) d$penalty else NA,
    gamma=if(length(d)) rnum(d$gamma) else NA,lambda=if(length(d)) rnum(d$lambda) else NA,
    row.names=NULL,stringsAsFactors=FALSE)
}

session_record <- function(input,output,session,answer,fresh,linked) {
  entries <- reactiveVal(list())
  notice <- reactiveVal("")
  observeEvent(input$record_view,{
    a <- answer()
    if(!isTRUE(fresh())||is.null(a$diagnostics)||!is.null(a$focus_error)) {
      notice("Complete the current analysis first.")
      return()
    }
    graph <- linked()
    if(isTRUE(input$show_network) && is.null(graph$plot) &&
        (isTRUE(is.finite(a$current$adjusted)) || identical(a$diagnostics$status,"ok"))) {
      notice("Fit the chosen network or turn off the network view first.")
      return()
    }
    current <- entries()
    current[[length(current)+1L]] <- record_table(a,graph,length(current)+1L)
    entries(current)
    notice("Recorded.")
  },ignoreInit=TRUE)
  observeEvent(input$clear_record,{entries(list()); notice("Cleared.")},ignoreInit=TRUE)
  output$record_count <- renderText(paste(notice(),"Analyses recorded",length(entries())))
  output$record_csv <- downloadHandler(filename="netRel-session.csv",
    contentType="text/csv",content=function(path) {
      rows <- entries()
      if(!length(rows)) writeLines("entry,committed_utc",path)
      else utils::write.csv(do.call(rbind,rows),path,na="",row.names=FALSE,fileEncoding="UTF-8")
    })
}

