# Package calculations supply all counts and decisions. The same browser view
# is available as a standalone offline report in each valid range download.
network_panel <- function(res,standalone=FALSE,assets=NULL) {
  key <- if (!standalone) res$assessment_id
  shell <- function(...) div(class="study","data-key"=key,
    "data-left"=res$opts$left,"data-right"=res$opts$right,...)
  # Acknowledge a report only after the browser has mounted it. Later
  # focus changes reuse that exact table, its open rows and its scroll state.
  session <- shiny::getDefaultReactiveDomain()
  if (!is.null(key) && !is.null(session) &&
      identical(shiny::isolate(session$input$range_filters$key), key))
    return(shell())
  d <- res$effect_thresholds
  fixed <- isTRUE(res$diagnostics$n_varying == 0L)
  # Use package order, including class order and ties in the R locale.
  # For sanitized offline exports reconstruct just the public table input.
  assessment <- res$signs
  assessment$effect_thresholds <- d
  class(assessment) <- "nr_assessment"
  row_id <- function(tab) paste(tab$edge,rnum(tab$effect_threshold),sep="/")
  for (order in c("imbalance","width","name")) {
    sorted <- netRel::netrel_table(assessment,"effect_thresholds",sort_by=order)
    d[[paste0("rank_",order)]] <- match(row_id(d),row_id(sorted))
  }
  # Each witness profile repeats the same role and weight once per node.
  # Collapse these repetitions only for the browser's display copy.
  w <- NULL
  if (!fixed && nrow(res$signs$witnesses)) {
    src <- res$signs$witnesses
    j <- which(!duplicated(src$profile_id))
    groups <- match(src$profile_id,src$profile_id[j])
    values <- paste0(src$node," \u03c1 = ",sub("^0\\.",".",rnum(src$reliability)))
    w <- src[j,c("edge","role","weight")]
    w$assumptions <- unname(vapply(split(values,groups),paste,collapse=", ",FUN.VALUE=""))
  }
  numbers <- function(x) {
    if (!is.data.frame(x)) return(x)
    x[] <- lapply(x,function(v) if (is.double(v)) ifelse(is.na(v),NA_character_,rnum(v)) else v)
    x
  }
  colors <- netRel::netrel_palette()
  data <- list(fixed=fixed, colors=as.list(colors[c("positive","negative","zero")]),
    sampleSize=if (isTRUE(is.finite(res$n))) num(res$n),
    sampleRole=if (identical(res$opts$dataset,"bfi25")) "n" else "N",
    summary=res$effect_summary, magnitude=res$magnitude_summary,
    signs=res$signs$sign_summary, exceptions=res$exceptions,
    edges=d, witnesses=w, left=res$opts$left, right=res$opts$right,
    version=res$version, archive=res$sha256)
  if (!standalone && length(res$opts$labels)) data$labels <- as.list(res$opts$labels)
  ids <- res$plan$node
  words <- switch(res$opts$dataset,
    bfi5=, bfi25=as.character(psychTools::bfi.dictionary[ids,"Item"]),
    spi=as.character(psychTools::spi.dictionary[ids,"item"]),NULL)
  if (length(words)) data$wording <- as.list(setNames(words,ids))
  if (!is.null(res$evaluated)) {
    trim <- function(x) x[,!names(x)%in%c("nodes","filter","design","weighting",
                                         "paired","effective_n","scope","seed"),drop=FALSE]
    data <- c(data,lapply(res$evaluated[c("scenario_summary","scenario_edges",
       "selection_effect","scenario_correlations")],trim))
  }
  encoded <- jsonlite::toJSON(lapply(data,numbers),dataframe="rows",na="null",null="null",auto_unbox=TRUE)
  html <- shell(
    tags$textarea(hidden=NA,class="payload",as.character(encoded)),
    div(class="report",role="region","aria-label"="Sensitivity results"))
  if (!standalone) return(html)
  paste0('<!doctype html><html lang="en"><head>',
    as.character(tagList(tags$meta(charset="utf-8"),tags$meta(name="viewport",content="width=device-width, initial-scale=1"),
       tags$title(explorer_label()),
       tags$style(HTML(paste(c("body{max-width:970px;padding:20px;margin:auto;font:15px/1.45 system-ui;color:#172e3e}",assets$css),collapse="\n"))))),
    "</head>",as.character(
    tags$body(h2(explorer_label()),p(sample_label(res$opts$dataset)),p(scope_line(res$opts$dataset,res$opts)),
      p("Unregularized partial correlations. ", error_label(res$opts), ". Magnitude threshold: ", paste(rnum(res$opts$effect_threshold),collapse=", "), ". The default .10 is illustrative."),
      if(length(res$evaluated)) p("The saved BFI comparisons are exploratory. Each fitted network describes one setting."),html,
      p("Source archive SHA-256 ",res$sha256),
      tags$script(HTML(paste(assets$js,collapse="\n"))))),"</html>")
}
