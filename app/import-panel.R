# Each server call owns one local upload and its prepared aggregate.
import_controls <- function() conditionalPanel("input.dataset == 'custom'",
  conditionalPanel("!output.prepared",div(id="data-setup",
    if(!is.null(getOption("netRel.explorer_input")))
      actionButton("use_network","Use network from R",class="plain"),
    uiOutput("filepicker"),
    uiOutput("detection"),
    conditionalPanel("output.csv_file === true",
      div(class="form-pair",
        selectInput("delimiter","Separator",c("Detected"="auto","Comma"=",","Semicolon"=";"),selectize=FALSE,width="100%"),
        selectInput("decimal_mark","Decimal",c("Detected"="auto","Point"=".","Comma"=","),selectize=FALSE,width="100%")),
      tags$details(id="missing-settings",tags$summary("CSV missing values"),
        hint("Blank fields and NA count as missing. Enter additional codes exactly as recorded, one per line."),
        textAreaInput("missing_codes","Additional codes","",rows=2,width="100%"))),
    hint("Each row represents one participant. Each selected column represents one numeric score."))),
  conditionalPanel("output.prepared === true",
    actionButton("revise","Change selection",class="plain"),style="display:inline-block"),
  actionButton("reset_upload","Clear file",class="plain"),
  uiOutput("data_key"))

import_workspace <- function() conditionalPanel("input.dataset == 'custom' && !output.prepared",
  div(class="import-panel",
    h2("Prepare your network"),
    p("Remove identifiers and reverse-score items before import. Pearson correlations use the recorded scores, including numeric ratings."),
    hint("In the local app, Shiny can store the original file temporarily on this computer. Exported labels and aggregate correlations may also be sensitive."),
    hint("File import is available only in the local Explorer."),
    uiOutput("load_status"),
    div(id="checklist",hidden=NA,
      div(class="choose-layout",
        div(class="choose-available",
          div(class="list-caption",h3("Available columns"),tags$span(id="column_count")),
          tags$label("for"="find_column","Search names or labels"),
          tags$input(id="find_column",type="search",autocomplete="off",class="form-control",placeholder="Filter columns"),
          div(id="columns_list",role="group","aria-label"="Select scores",class="scroll")),
        div(class="choose-selected",
          div(class="list-caption",h3("Network order"),tags$span(id="selected_count","aria-live"="polite")),
          hint("Optional display names must be unique."),
          div(id="node_order",class="scroll",role="group","aria-label"="Selected scores"))),
      div(class="counts","aria-live"="polite",uiOutput("sample_counts")),
      div(id="exclude_decision",hidden=NA,
          checkboxInput("allow_exclusion","Use complete cases across the selected scores",FALSE,width="100%")),
      tags$details(id="preview_control",tags$summary("Preview selected scores"),uiOutput("preview")),
      actionButton("prepare","Prepare network",class="go"),
      div(role="alert",uiOutput("preparation_error")))))

matrix_table <- function(x,caption) {
  div(class="scroll data-grid",tabindex=0,role="region","aria-label"=caption,
    tags$table(tags$thead(tags$tr(lapply(colnames(x),function(z)tags$th(scope="col",z)))),
      tags$tbody(lapply(seq_len(nrow(x)),function(i)
        tags$tr(lapply(seq_len(ncol(x)),function(j) tags$td(as.character(x[i,j]))))))))
}

import_server <- function(input, output, session, clear_results) {
  prepared <- reactiveVal(NULL)
  raw <- reactiveVal(NULL)
  file <- reactiveVal(NULL)
  message <- reactiveVal(NULL)
  failure <- reactiveVal(NULL)
  epoch <- reactiveVal(0L)
  serial <- reactiveVal(0L)
  revision <- reactiveVal(0L)
  clear_upload <- function() {
    # Shiny deletes its own upload directory on disconnect. Also remove a
    # replaced payload immediately, without touching the analyst's source.
    old <- isolate(file())
    if (!is.null(old) && file.exists(old$path) &&
        startsWith(normalizePath(old$path),paste0(normalizePath(tempdir()),"/")) &&
        grepl("^[0-9]+[.][a-zA-Z0-9]+$",basename(old$path))) unlink(old$path)
    file(NULL)
  }
  clear_prepared <- function() {
    prepared(NULL)
    failure(NULL)
    revision(isolate(revision())+1L)
    clear_results()
  }
  catalog <- function(z=NULL) {
    serial(isolate(serial())+1L)
    raw(z)
    clear_prepared()
    keys <- if (is.null(z)) list() else lapply(seq_len(nrow(z$key)),function(i)as.list(z$key[i,,drop=FALSE]))
    session$sendCustomMessage("columns",list(serial=isolate(serial()),keys=keys))
  }
  reset <- function(redraw=TRUE) {
    clear_upload()
    catalog()
    message(NULL)
    updateSelectInput(session,"delimiter",selected="auto")
    updateSelectInput(session,"decimal_mark",selected="auto")
    updateTextAreaInput(session,"missing_codes",value="")
    if(redraw) epoch(isolate(epoch())+1L)
  }
  session$onSessionEnded(function() {
    clear_upload()
    raw(NULL)
    prepared(NULL)
    clear_results()
  })
  output$filepicker <- renderUI({
    epoch()
    fileInput("upload","Local CSV or SPSS file",accept=c(".csv",".sav"),width="100%",
              buttonLabel="Browse",placeholder="Select a file")
  })
  output$csv_file <- reactive(identical(file()$format,"csv"))
  output$prepared <- reactive(!is.null(prepared()))
  for(id in c("csv_file","prepared"))outputOptions(output,id,suspendWhenHidden=FALSE)
  observeEvent(input$reset_upload,reset(),ignoreInit=TRUE)
  observeEvent(input$use_network,{
    req(input$dataset=="custom",input$use_network>0)
    reset()
    tryCatch({
      p <- with_explorer_english(prepare_network(getOption("netRel.explorer_input")))
      p$revision <- revision()
      prepared(p)
      session$sendCustomMessage("preparedNetwork",list())
    },error=function(e)message(conditionMessage(e)))
  })
  observeEvent(input$dataset,if (input$dataset!="custom") reset(),ignoreInit=TRUE,priority=100)
  observeEvent(input$upload_start,reset(FALSE),ignoreInit=TRUE,priority=120)
  observeEvent(input$revise, {
    clear_prepared()
    session$sendCustomMessage("reviewSelection",list())
  },ignoreInit=TRUE)
  observeEvent(input$upload, {
    req(identical(input$dataset,"custom"))
    u <- input$upload
    req(nrow(u)==1L)
    clear_upload()
    catalog()
    message(NULL)
    tryCatch({
      format <- tolower(tools::file_ext(u$name[[1]]))
      if (!(format %in% c("csv","sav")))stop("Choose a CSV or an SPSS .sav file.")
      path <- u$datapath[[1]]
      detected <- if(format=="csv") detect_csv(path) else NULL
      file(list(path=path,format=format,detected=detected))
    },error=function(e)message(conditionMessage(e)))
  },ignoreNULL=TRUE,priority=90)
  output$detection <- renderUI({
    f <- file()
    if(is.null(f))return(NULL)
    if(f$format=="sav") return(hint("SPSS numeric codes are retained. System and user-defined missing values are excluded from complete cases."))
    hint(paste("Detected",if(f$detected$sep==";")"semicolon separator" else "comma separator",
               "and",if(f$detected$dec==",")"decimal comma." else "decimal point."))
  })
  observe({
    f <- file()
    if(is.null(f)) return()
    cfg <- list(format=f$format)
    if(f$format=="csv") {
      cfg$sep <- if(identical(input$delimiter,"auto")||is.null(input$delimiter))f$detected$sep else input$delimiter
      cfg$dec <- if(identical(input$decimal_mark,"auto")||is.null(input$decimal_mark))f$detected$dec else input$decimal_mark
      cfg$missing <- parse_missing(if(is.null(input$missing_codes)) "" else input$missing_codes)
    }
    message(NULL)
    tryCatch({
      z <- with_explorer_english(do.call(read_local_data,c(list(path=f$path),cfg)))
      catalog(z)
    },error=function(e) {
      catalog()
      message(conditionMessage(e))
    })
  },priority=70)
  output$load_status <- renderUI({
    if(!is.null(message())) return(div(class="problem",role="alert",message()))
    if(is.null(raw()))return(hint("Choose a file to see the available columns."))
    z <- raw()
    if(nrow(z$key)<2L)return(div(class="problem","Only one column detected. Check the separator or choose another file."))
    NULL
  })
  selected <- reactive({
    req(!is.null(raw()))
    dat <- input$node_selection
    req(!is.null(dat),isTRUE(dat$serial==serial()))
    ids <- as.character(unlist(dat$ids,use.names=FALSE))
    display <- as.character(unlist(dat$display,use.names=FALSE))
    req(length(ids)==length(display),!anyDuplicated(ids),all(ids %in% raw()$key$id))
    list(ids=ids,display=display)
  })
  observeEvent(input$node_selection, {
    failure(NULL)
    if (!is.null(prepared()) && prepared()$settings$format!="network") clear_prepared()
  },priority=50)
  output$sample_counts <- renderUI({
    if(is.null(raw()))return(NULL)
    ids <- selected()$ids
    if(!length(ids))return(hint("Select at least two numeric scores."))
    tryCatch({
      counts <- local_counts(raw(),ids)
      div(class="sample-line", "data-drop"=counts$excluded,
          tags$span("Original N ",strong(num(counts$original_n))),
          tags$span("Excluded ",strong(num(counts$excluded))),
          tags$span("Analysis N ",strong(num(counts$n))),
          if(counts$excluded>0)hint("Confirm complete cases below or revise the scores you selected."))
    },error=function(e) div(class="problem",conditionMessage(e)))
  })
  output$preview <- renderUI({
    if(is.null(raw())||!isTRUE(input$show_preview))return(NULL)
    ids <- selected()$ids
    if(!length(ids))return(hint("Select columns first."))
    x <- raw()$data
    matrix_table(head(x[,ids,drop=FALSE],5),"First five rows of selected scores")
  })
  observeEvent(input$prepare, {
    req(input$dataset=="custom",!is.null(raw()))
    clear_prepared()
    sel <- selected()
    tryCatch({
      p <- with_explorer_english(prepare_local(raw(),sel$ids,sel$display,isTRUE(input$allow_exclusion)))
      attr(p$R,"n") <- as.integer(p$n)
      p$revision <- revision()
      prepared(p)
      session$sendCustomMessage("preparedNetwork",list())
    },error=function(e)failure(conditionMessage(e)))
  })
  output$preparation_error <- renderUI(if(!is.null(failure()))div(class="problem",failure()))
  output$data_key <- renderUI({
    p <- prepared()
    if(is.null(p))return(NULL)
    tagList(tags$details(class="mapping",tags$summary("Name key"),
      tags$button(type="button",class="copy plain","Copy name key"),
      tags$pre(tags$code(local_tsv(p$key)))),
      tags$details(class="mapping",tags$summary("Observed Pearson correlations"),
        div(class="matrix-scroll",matrix_table(cbind(Item=rownames(p$R),format(round(p$R,4),nsmall=4)),
                      "Observed Pearson matrix"))),
      hint("All reliabilities start at 1 for the unadjusted network. Enter assumptions for your scores."))
  })
  prepared
}
