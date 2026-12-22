# The hosted application always uses the four built-in examples.
library(shiny)
source("english.R", local = TRUE)
source("analysis.R", local = TRUE)
source("views.R", local = TRUE)
source("explore.R", local = TRUE)
source("point-view.R", local = TRUE)
source("compatibility.R", local = TRUE)
source("read-data.R", local = TRUE)
source("import-panel.R", local = TRUE)
source("custom-export.R", local = TRUE)
source("editor.R", local = TRUE)
source("network-view.R", local = TRUE)
source("overview.R", local = TRUE)
source("network-path.R", local = TRUE)
source("path-export.R", local = TRUE)
source("view-export.R", local = TRUE)
source("session-record.R", local = TRUE)
check_candidate()

# Keep the guide available when only the Shiny app directory is deployed.
guide_pdf_file <- file.path(getwd(), "docs", "User-Guide.pdf")
if (file.exists(guide_pdf_file))
  shiny::addResourcePath("guide-docs", dirname(guide_pdf_file))
# Keep the server-side upload block active even if a startup profile enables local import.
local_import <- FALSE
data_names <- c("Figure 1 (3 scores)" = "figure", "BFI (25 items)" = "bfi25", "BFI (5 items)" = "bfi5",
                "SPI (35 items)" = "spi", "Load your own data…" = "custom")
if (!local_import) data_names <- data_names[data_names != "custom"]
initial <- demo_options("figure")
items <- colnames(demo_data(initial$dataset))
select <- function(id, label, options, value) {
  selectInput(id, label, options, selected = value, selectize = FALSE, width = "100%")
}
control <- function(id, label, value, title = label) div(class = "coupled",
  div(class = "pair-caption", tags$label("for" = id, label),
      textInput(id, NULL, fmt(value, 2))),
  tags$input(type = "range", min = "0", max = "1", step = ".001",
      value = rnum(value), "aria-label" = title, "data-number" = id))
interval <- function(a, b, suffix = "") div(class = "form-pair",
  control(a, paste0("Lower", suffix), initial[[a]]),
  control(b, paste0("Upper", suffix), initial[[b]]))

ui <- fluidPage(
  lang = "en", title = explorer_label(),
  tags$head(tags$meta(name = "viewport",content = "width=device-width, initial-scale=1"),
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$link(rel = "stylesheet", href = "results.css"),
    tags$link(rel = "stylesheet",href="import.css"),
    tags$link(rel = "stylesheet",href="shared-errors.css"),
    tags$link(rel = "stylesheet",href="editor.css"),
    tags$link(rel = "stylesheet",href="companion.css"),
    tags$script(src="results.js",defer=NA),
    tags$script(src = "controls.js", defer = NA),
    tags$script(src="editing.js",defer=NA),
    if (local_import) tags$script(src="imports.js",defer=NA)),
  tags$header(translate = "no", div(class = "frame mast",
    div(class = "brand",
        HTML('<svg width="34" height="34" viewBox="0 0 34 34" aria-hidden="true" focusable="false">
          <path d="M5 22 14 6 29 11 24 29 5 22 29 11 M14 6 24 29" fill="none" stroke="#358097" stroke-width="1.45"/>
          <circle cx="5" cy="22" r="4.3" fill="#005973"/>
          <circle cx="14" cy="6" r="4.5" fill="#c55127"/>
          <circle cx="29" cy="11" r="4.3" fill="#127489"/>
          <circle cx="24" cy="29" r="4.2" fill="#005973"/>
        </svg>'),
        div(class = "identity", strong("Network Reliability Explorer"),
            tags$small(paste0("Version ", explorer_version, " (netRel ", getNamespaceVersion("netRel"), ")")))),
    downloadButton("guide_pdf", "User Guide (PDF)"),
    radioButtons("mode", "Exploration", choices = c("One item" = "one",
       "All items together" = "common", "Item-specific ranges" = "bounds"),
       selected = "one", inline = TRUE, width = "100%"))),
  tags$main(class = "frame", translate = "no",
    div(class = "opening",
      h1("How sensitive is your network to assumptions about measurement reliability?"),
      p("The observed bivariate correlations stay fixed as assumed reliabilities change."),
      p(strong("Examples only. "), "Enter analysis settings here. Keep participant data and identifiers out of all fields.")),
    div(class = "desk",
      tags$aside(
        panel(
          select("dataset", "Data source", data_names, initial$dataset),
          uiOutput("sample_info"),
          if (local_import) import_controls(),
          conditionalPanel("input.dataset != 'custom' || output.prepared === true",
          conditionalPanel("input.mode == 'one' && input.dataset != 'figure'",
            checkboxInput("path_open", "Compare networks across settings", FALSE, width="100%")),
          conditionalPanel(path_visible, path_controls()),
          conditionalPanel(paste0("!(",path_visible,")"),
          div(class = "form-pair", select("left", "First item", items, initial$left),
              select("right", "Second item", items, initial$right)),
          conditionalPanel("input.mode != 'common'",
            select("vary", "Vary one item", items, initial$vary)),
          conditionalPanel("input.mode == 'one'",
            control("target", "Assumed reliability (\u03c1)", .70, "Assumed reliability"),
            uiOutput("one_limit"),
            div(class = "range-title", "Fixed reliabilities (\u03c1)"),
            conditionalPanel("input.dataset == 'figure'",
              conditionalPanel("input.vary != 'Memory'", control("memory", "Memory", .80)),
              conditionalPanel("input.vary != 'Reading'", control("reading", "Reading", .90)),
              conditionalPanel("input.vary != 'Vocabulary'", control("vocabulary", "Vocabulary", .70))),
            conditionalPanel("input.dataset != 'figure'", control("base", "Other items", .83),
              div(id="held",role="status"),div(style="display:none",textAreaInput("extra",NULL,"")),
              tags$button(id="clearheld",class="plain",type="button","Reset fixed items to the shared value"))),
          conditionalPanel("input.mode == 'common'",
            control("shared", "Common reliability (\u03c1)", .85, "Common reliability"),
            uiOutput("common_limit")),
          conditionalPanel("input.mode == 'bounds'",
          div(class = "range-title", "Reliability ranges (\u03c1)"),
          conditionalPanel("input.dataset != 'custom'",hint("Preset ranges are examples. Choose bounds using measurement evidence.")),
          conditionalPanel("input.dataset == 'bfi5'", interval("first_lo", "first_hi", "  N1, N2")),
          conditionalPanel("input.dataset == 'bfi5'", div(class = "subtle", "N3, N4 and N5")),
          interval("lo", "hi"),
          uiOutput("shared_limit"),
          tags$details(id = "advanced", tags$summary("Advanced settings"),
            select("search", "Search", c("Automatic" = "auto", "Adaptive" = "adaptive",
                  "All relevant corners" = "corners"), "auto"),
            div(class = "form-pair",
              select("budget", "Splits per edge", c(0, 4, 16, 64, 256, 1024, 4096, 8192), "1024"),
              select("accuracy", "Target gap", c(".01" = "0.01", ".001" = "0.001",
                                  ".0001" = "0.0001"), "0.001")),
            hint("The corner search allows up to 1,024 profiles. The target gap specifies how closely the search should bound the largest absolute partial correlation. An edge may already be classified while the search is still refining this bound.")),
          NULL),
          div(class="tau",
            control("tau","Magnitude threshold (\u03c4)",.10,"Magnitude threshold"),
            div(class="shortcuts",lapply(c(".05",".10",".20",".30"),function(t)
              tags$button(type="button","data-tau"=t,t))),
            hint("The .10 default is illustrative."),
            conditionalPanel("input.mode != 'bounds'",checkboxInput("band","Show the threshold band",TRUE)),
            conditionalPanel("input.mode == 'bounds'",
              checkboxInput("multiple","Compare thresholds",FALSE),
              conditionalPanel("input.multiple",textInput("vector","Thresholds separated by spaces",".05 .10 .20"))),
            tags$details(tags$summary("Choosing a magnitude threshold"),
              p("The threshold applies to the absolute partial correlation. The illustrative default of .10 needs a substantive justification."),
              hint("Both +.10 and \u2212.10 meet that threshold. A sign change can occur below it."))),
          NULL),
          error_controls()),
          class = "controls")),
      div(class = "response",
         if (local_import) import_workspace(),
         conditionalPanel("input.dataset != 'custom' || output.prepared === true",
         conditionalPanel("input.mode == 'bounds'",
          range_editor(items, initial$vary)),
         div(class = "working", role = "status", "Calculating\u2026"),
         conditionalPanel(path_visible, path_ui()),
         conditionalPanel(paste0("!(",path_visible,")"),
         uiOutput("scope"),
         network_ui(),
         overview_ui(),
         div("aria-live" = "polite", uiOutput("results")),
         tags$details(class = "background", tags$summary("About this analysis"),
           p("Markus (2010, p. 164) imagined turning a knob to change the random error in observed scores. Here the observed correlation matrix stays fixed. The controls change how reliable we assume each score to be."),
           p("The Explorer holds the sample correlations fixed. Counts describe the profiles examined. Resampling participants in R addresses sampling uncertainty at a specified setting."),
           p("The default model assumes independent measurement errors. In Step 3, consider a shared source of error if the measurement process suggests one."),
           p("In R, ", tags$code("netrel_regularized()"), " compares edge selection and weights across reliability profiles (Step 5). Under independent errors, ",
             tags$code("netrel_selection()"), " compares selection across profiles with selection across participant resamples at one common reliability (Step 6). EBIC reselects the penalty in both analyses."),
           p("Use ", tags$code("netrel_boot()"), " for edge-weight accuracy at a stated reliability setting (Step 6) and ",
             tags$code("netrel_stability()"), " for centrality stability when omitting participants (Step 7)."),
           hint("In R, the help pages ", tags$code("?netRel::netrel_boot"), " and ", tags$code("?netRel::netrel_stability"), " describe both procedures."),
           hint("K. A. Markus (2010). Questions about networks, measurement, and causation. Behavioral and Brain Sciences, 33, 164\u2013165. doi:10.1017/S0140525X10000658")),
         session_ui()),
         resource_panel()))))
)

server <- function(input, output, session) {
  output$guide_pdf <- downloadHandler(
    filename = "User-Guide.pdf",
    contentType = "application/pdf",
    content = function(path) {
      if (!file.exists(guide_pdf_file) || !file.copy(guide_pdf_file, path))
        stop(if (local_import)
          "The PDF guide is unavailable. Extract the full Explorer folder, including app/docs/."
        else "The PDF is unavailable. Open User Guide at the foot of the page for the text version.",
        call. = FALSE)
    })
  paths <- curve_reader()
  interval_result <- reactiveVal(NULL)
  reset_results <- function() {
    paths <<- curve_reader()
    interval_result(NULL)
  }
  if (!local_import) {
    # Block the upload protocol as well as omitting the local import module.
    deny_file <- function(...) stop("This installation only accepts built-in examples.", call. = FALSE)
    # R6 locks methods on each new session. Change only this session.
    # Refuse startup if a future version uses a different upload interface.
    disable_upload <- function(id) {
      if (!is.environment(session) || !exists(id, session, inherits = FALSE))
        stop("The examples-only upload check needs a supported Shiny version.")
      if (bindingIsLocked(id, session)) {
        unlockBinding(id, session)
        on.exit(lockBinding(id, session))
      }
      assign(id, deny_file, envir = session)
      stopifnot(identical(session[[id]], deny_file))
    }
    disable_upload("@uploadInit")
    disable_upload("@uploadEnd")
    observeEvent(input$dataset, {
      if (!(input$dataset %in% unname(data_names))) session$close()
    }, priority = 1000)
  }
  prepared <- if (local_import) import_server(input,output,session,reset_results) else reactive(NULL)
  custom <- reactive(identical(input$dataset,"custom"))
  network <- reactive({
    req(input$dataset %in% unname(data_names))
    if (!custom()) return(demo_data(input$dataset))
    req(!is.null(prepared()))
    prepared()$R
  })
  error_model_server(input, output, session, network)
  observeEvent(list(input$dataset,prepared()), {
    reset_results()
    if(custom() && is.null(prepared())) {
      for(id in c("left","right","vary"))updateSelectInput(session,id,choices=character())
      updateSelectizeInput(session,"active_node",choices=character())
      for(id in c("extra","overrides"))updateTextAreaInput(session,id,value="")
      return()
    }
    ids <- colnames(network())
    if (custom()) {
      p <- prepared()
      opts <- list(left=ids[1],right=ids[2],vary=ids[if(length(ids)>2L)3L else 1L],
                   lo=1,hi=1,first_lo=1,first_hi=1)
      labels <- paste(ids,p$key$display,sep="  ")
      choices <- setNames(ids,labels)
      start <- base <- shared <- 1
    } else {
      opts <- demo_options(input$dataset)
      choices <- ids
      start <- switch(input$dataset,figure=.70,bfi5=.85,.83)
      base <- if (input$dataset=="bfi5") .85 else .83
      shared <- .85
    }
    updateSelectInput(session,"error_scope",selected="independent")
    updateTextInput(session,"error_value",value="0")
    updateSelectInput(session,"error_units",selected="percent")
    updateSelectizeInput(session,"error_items",choices=choices,
      selected=if (custom()) character() else if (input$dataset %in% c("bfi5","bfi25")) c("N1","N2") else ids[1:2])
    for (id in c("left","right","vary"))
      updateSelectInput(session,id,choices=choices,selected=opts[[id]])
    # Search by code, item wording, display name or original variable label.
    words <- switch(input$dataset,
      bfi25=, bfi5=as.character(psychTools::bfi.dictionary[ids,"Item"]),
      spi=as.character(psychTools::spi.dictionary[ids,"item"]),
      custom=vapply(seq_along(ids),function(i) {
        terms <- unique(c(p$key$display[i],p$key$original[i],p$key$label[i]))
        paste(terms[!is.na(terms) & nzchar(terms)],collapse=" / ")
      },character(1)),NULL)
    active <- if(is.null(words)) choices else setNames(ids,paste(ids,words,sep="  "))
    updateSelectizeInput(session,"active_node",choices=active,selected=opts$vary)
    for (id in c("first_lo","first_hi","lo","hi"))
      updateTextInput(session,id,value=show_value(opts[[id]]))
    preset <- c(target=start,base=base,memory=.80,reading=.90,vocabulary=.70,shared=shared)
    for (id in names(preset))updateTextInput(session,id,value=fmt(preset[[id]],2))
    updateTextAreaInput(session,"overrides",value="")
    updateTextAreaInput(session,"extra",value="")
  },ignoreInit=TRUE,priority=30)
  output$sample_info <- renderUI(switch(input$dataset,
    figure="Illustrative correlation matrix",
    bfi25=tagList( "Network subsample, ",tags$em("n")," = 300"),
    bfi5=tagList("BFI, ",tags$em("N")," = 2,694"),
    spi=tagList("SPI, ",tags$em("N")," = 4,000"),
    custom={
      p <- prepared()
      if(!is.null(p)) {
        k <- ncol(p$R)
        div(class="sample-ready",
            strong("Pearson matrix ready"),
            if (identical(p$settings$format,"network"))
              div("From ",p$settings$source_kind,". The Explorer estimates new networks from the verified correlations.")
            else div("Imported rows ",num(p$original_n),", excluded ",num(p$excluded)),
            div("Analysis ",tags$em("N")," = ",num(p$n),", ",k," nodes, ",num(choose(k,2))," pairs"),
            div("Positive definite"),
            div("The starting value of 1 reproduces the observed correlations."))
      }
    }))
  choices <- reactive({
    req(input$dataset,input$left,input$right,input$vary,input$mode)
    fields <- list(dataset=input$dataset,mode=input$mode,left=input$left,
                   right=input$right,vary=input$vary,
                   band=!identical(input$band,FALSE),build=candidate_sha,
                   effect_threshold=if(is.null(input$tau)) .10 else decimal(input$tau))
    if (custom()) {
      p <- prepared()
      req(!is.null(p))
      fields$revision <- p$revision
      fields$labels <- setNames(p$key$display,p$key$id)
    }
    if (input$mode=="bounds" && isTRUE(input$multiple)) {
      fields$effect_threshold <- decimal(strsplit(trimws(input$vector),"[[:space:]]+")[[1]])
      if (!length(fields$effect_threshold)) fields$effect_threshold <- NA_real_
    }
    fields <- c(fields,error_fields(input))
    fields$extra <- ""
    if (input$mode=="bounds") {
      req(input$search,input$budget,input$accuracy)
      return(c(fields,list(lo=decimal(input$lo),hi=decimal(input$hi),
        first_lo=decimal(input$first_lo),first_hi=decimal(input$first_hi),
        overrides=input$overrides,search=input$search,budget=as.integer(input$budget),
        accuracy=as.numeric(input$accuracy))))
    }
    if (input$mode=="common")return(c(fields,list(value=decimal(input$shared))))
    fields$value <- decimal(input$target)
    if (input$dataset=="figure") {
      fields$memory <- decimal(input$memory)
      fields$reading <- decimal(input$reading)
      fields$vocabulary <- decimal(input$vocabulary)
    } else {
      fields$base <- decimal(input$base)
      if(!is.null(input$extra))fields$extra <- input$extra
    }
    fields
  })
  output$error_feedback <- renderUI({
    req(!is.null(input$error_scope),input$error_scope!="independent")
    x <- network()
    with_explorer_english(tryCatch({
      if (isTRUE(input$path_open) && identical(input$mode,"one") && input$dataset!="figure") {
        cfg <- path_spec(input,x)
        v <- setNames(rep(cfg$base,ncol(x)),colnames(x))
        lo <- hi <- v
        lo[cfg$item] <- min(cfg$grid)
        hi[cfg$item] <- max(cfg$grid)
        plan <- netRel::netrel_ranges(names(v),lower=lo,upper=hi)
      } else {
        cfg <- choices()
        plan <- error_plan(x,cfg)
      }
      error_status(x,cfg,plan)
    },error=function(e) div(class="problem",conditionMessage(e))))
  })
  # Editing a bound never launches a sign or magnitude search.
  # Cache the prepared correlation input within this session/data revision.
  compatibility_input <- reactive({
    x <- network()
    ref <- netRel::netrel_ranges(colnames(x), default = 1)
    netRel::netrel_limits(model_input(x), ranges = ref)$input
  })
  request <- reactive({
    cfg <- choices()
    # A focus change must not temporarily clear or resize the plan check.
    if (cfg$mode == "bounds") cfg[c("left", "right", "vary")] <- NULL
    list(opts=cfg,active=if(cfg$mode=="bounds") input$active_node else NULL)
  })
  settled <- debounce(request,180)
  guidance <- reactive({
    before <- settled()
    if(!identical(before,request())) return(NULL)
    x <- network()
    cfg <- choices()
    with_explorer_english(tryCatch({
      if (!is.null(cfg$err_mode)) {
        info <- tags$details(tags$summary("Independent errors (Step 2)"),
          if (cfg$mode=="bounds") range_guide(x,plan_for(cfg,x),cfg,before$active,compatibility_input())$summary else
            point_guide(x,cfg,compatibility_input()))
        return(if (cfg$mode=="bounds") list(summary=info, item=hint("The Step 3 panel checks both matrices for the proposed ranges.")) else list(point=info))
      }
      if (cfg$mode!="bounds")return(list(point=point_guide(x,cfg,compatibility_input())))
      if(!isTRUE(before$active %in% colnames(x)))return(NULL)
      range_guide(x,plan_for(cfg,x),cfg,before$active,compatibility_input())
    },error=function(e) {
      msg <- div(class="problem",conditionMessage(e))
      list(summary=msg,item=msg,point=msg,ok=FALSE)
    }))
  })
  output$one_limit <- renderUI(if(identical(input$mode,"one"))guidance()$point)
  output$common_limit <- renderUI(if(identical(input$mode,"common"))guidance()$point)
  output$item_limit <- renderUI(if(identical(input$mode,"bounds"))guidance()$item)
  output$shared_limit <- renderUI(if(identical(input$mode,"bounds"))guidance()$shared)
  output$range_summary <- renderUI(if(identical(input$mode,"bounds"))guidance()$summary)
  for(id in c("item_limit","one_limit","common_limit","shared_limit","range_summary"))
    outputOptions(output,id,suspendWhenHidden=FALSE)
  observe({
    req(identical(input$mode, "bounds"))
    pairs <- choose(ncol(network()), 2L)
    label <- if (pairs == 1) "Assess the pair" else paste("Assess all", num(pairs), "pairs")
    updateActionButton(session, "apply", label = label)
  })
  assess <- function(config,x) with_explorer_english({
    tryCatch({
      check_shared_request(x,config)
      if(config$mode=="bounds") demo_run(config,x) else point_run(config,paths,x)
    }, error=function(e)list(opts=config,error=conditionMessage(e)))
  })
  # This is a one-entry cache in the current Shiny session. An upload
  # revision identifies its prepared matrix. Example data are immutable.
  choice_key <- function(config) {
    if (!identical(config$mode,"bounds")) return(NULL)
    tryCatch({
      cfg <- validated_options(config)
      plan <- plan_for(cfg,network())
      list(source=cfg$dataset, revision=cfg$revision, build=cfg$build, plan=plan, error=error_spec(cfg),
           threshold=cfg$effect_threshold, search=cfg$search, splits=cfg$budget,
           tolerance=cfg$accuracy, max_corners=1024L)
    },error=function(e)NULL)
  }
  cache_key <- NULL
  assessment_number <- 0L
  observeEvent(choices(),{
    cfg <- choices()
    old <- interval_result()
    if (is.null(old) || identical(old$opts,cfg)) return()
    if (is.null(cache_key) || !identical(cache_key,choice_key(cfg)) ||
        is.null(old$diagnostics)) {
      interval_result(NULL)
      return()
    }
    # Keep the verified network, including open cases and scenario tables.
    # A transient invalid pair while swapping endpoints affects only its panel.
    current <- with_explorer_english(tryCatch(focus_result(old,cfg,network()),
      error=function(e) {
        old$opts <- cfg
        old$focus_error <- conditionMessage(e)
        old$focused <- old$paths <- old$selection <- NULL
        old
      }))
    interval_result(current)
  },ignoreInit=TRUE,priority=20)
  observeEvent(input$apply,{
    req(input$mode=="bounds",isTRUE(input$apply>0))
    cfg <- choices()
    key <- choice_key(cfg)
    if (!is.null(interval_result()$diagnostics) && !is.null(key) &&
        identical(key,cache_key)) return()
    result <- assess(cfg,network())
    cache_key <<- key
    assessment_number <<- assessment_number+1L
    result$assessment_id <- as.character(assessment_number)
    interval_result(result)
  })
  answer <- reactive({
    cfg <- choices()
    if(cfg$mode!="bounds")return(assess(cfg,network()))
    interval_result()
  })
  fresh <- reactive(!is.null(answer()) && identical(choices(),answer()$opts))
  active_path <- path_server(input, output, session, network, prepared)
  linked_view <- network_server(input,output,session,answer,fresh,choices,network,prepared)
  overview_state <- overview_server(input,output,session,answer,fresh,network)
  output$error_changes <- renderPlot({
    req(fresh(),!is.null(answer()$comparison), all(answer()$compare_summary$compatible))
    plot(answer()$comparison)
  },res=95,alt="Classification counts at the first threshold, from independent to shared errors.")
  output$scope <- renderUI({
    req(input$dataset)
    div(class="scope-line", tryCatch(scope_line(input$dataset, choices()),error=function(e) conditionMessage(e)))
  })
  session_record(input,output,session,answer,fresh,linked_view)
  render_result <- function() {
    if(!fresh())return(panel(
      h3(if(isTRUE(input$apply>0))"Inputs changed" else "Edge signs and magnitudes"),
      p("After assessment, Network shows a table and plot for all pairs. Pairs lets you filter the results by item, sign and magnitude."),
      class="pending"))
    result <- answer()
    has_result <- !is.null(result$diagnostics) && is.null(result$focus_error)
    tagList(if (is.null(result$current)) demo_view(result) else point_view(result),
      if (has_result)
        tags$details(class="syntax",tags$summary("R code and download"),
          hint("The ZIP contains only the active analysis. Use Session record for selected settings."),
          if(custom())hint("The ZIP includes the aggregate Pearson matrix, selected names and labels, missing codes, analysis settings and results. Check labels before sharing. Participant rows stay out of the export."),
          downloadButton("download","Download script and results",class="export"),
          tags$button(type="button",class="copy plain","Copy R code"),
          uiOutput("replay_code")))
  }
  output$results <- renderUI(with_explorer_english(render_result()))
  outputOptions(output,"results",suspendWhenHidden=FALSE)
  # Keep the table, scroll position and selected filters intact as code changes.
  export_state <- reactive({
    req(fresh(), !is.null(answer()$diagnostics), is.null(answer()$focus_error))
    list(view=linked_view(), pairs=pair_export(answer(),input$range_filters),
         overview=overview_state())
  })
  output$replay_code <- renderUI({
    z <- export_state()
    script <- if (custom()) custom_code(answer(), prepared()) else analysis_code(answer())
    tags$pre(tags$code(paste(c(script, z$view$code, z$pairs$code),collapse="\n")))
  })
  output$download <- downloadHandler(
    filename=function(){
      a <- answer()$opts
      if(custom())return("netRel-custom.zip")
      paste("netRel",a$dataset,a$left,paste0(a$right,".zip"),sep="-")
    },
    content=function(path) {
      req(fresh(),!is.null(answer()$diagnostics))
      with_explorer_english(if(custom())export_custom(answer(),path,prepared(),export_state()) else export_analysis(answer(),path,export_state()))
    },contentType="application/zip")
}

shinyApp(ui=ui,server=server)
