# Application B. Selection and magnitude use different reference denominators.
overview_ui <- function() {
  picker <- function(id,label,choices)
    selectInput(id,label,choices,width="100%",selectize=FALSE)
  conditionalPanel("output.overview_available === true",
    tags$details(id="overview_box",
      tags$summary("Regularized networks across reliability profiles"),
      div(class="overview-options",
        picker("overview_design","Reliability profiles",
          c("1,002 combined"="combined","500 uniform draws"="uniform")),
        picker("overview_rule","Penalty",
          c("Held fixed"="fixed","Reselected by EBIC"="retuned")),
        picker("overview_view","Display",c("Networks"="network","Matrices"="matrix")),
        conditionalPanel("output.overview_multiple === true",
          picker("overview_tau","Magnitude threshold",c(".10"=".10")))),
      uiOutput("overview_note"),
      conditionalPanel("output.overview_shared === true",
        conditionalPanel("output.overview_ready === false",
          hint("Refit the same profiles under the proposed error model. Both penalty rules are computed together. This may take several minutes."),
          actionButton("overview_run","Fit shared error model")),
        conditionalPanel("output.overview_ready === true",
          checkboxInput("overview_changes","Show changes from independent errors",TRUE,width="100%"))),
      conditionalPanel("output.overview_ready === true",
      div(id="overview_progress", role="status", hidden=NA, "Updating the network comparison…"),
      div(id="overview_results",
        conditionalPanel("input.overview_view === 'network' && !(output.overview_shared && input.overview_changes)",
          checkboxInput("overview_filter","Hide weaker reference edges in A",FALSE,width="100%")),
        div(class="overview-scroll",plotOutput("overview_plot",height="auto")),
        uiOutput("overview_summary"),
        tags$details(tags$summary("Counts for all 300 pairs"),
          conditionalPanel("output.overview_shared && input.overview_changes",
            hint("Each transition runs from independent errors to the proposed error model.")),
          conditionalPanel("!(output.overview_shared && input.overview_changes)",
            hint("Zero counts include every profile with an unselected edge. Below-threshold counts include zeros.")),
          div(class="overview-table",tableOutput("overview_pairs"))),
        tags$details(class="overview-syntax",tags$summary("Overview data and R code"),
          hint("Includes both plots, all pairs, reliabilities and penalty values for this design and penalty rule."),
          downloadButton("overview_download","Download overview",class="export"),
          tags$button(type="button",class="copy plain","Copy R code"),
          uiOutput("overview_replay"))))))
}

overview_code <- function(g,design,view,opts=NULL) {
  c(paste0("# ",explorer_label()), "# Application B. Refit the exact profiles when the saved networks are unavailable.",
    replay_setup(),
    'pool <- na.omit(psych::bfi[1:25])',
    'set.seed(2025,kind="Mersenne-Twister",normal.kind="Inversion",sample.kind="Rejection")',
    'x <- pool[sample(nrow(pool),300), ]',
    'file <- file.path(root,"app","data","BFI25.rds")',
    'if (file.exists(file)) {',
    '  hash <- if ("sha256sum" %in% getNamespaceExports("tools")) unname(getExportedValue("tools","sha256sum")(file))[1] else digest::digest(file,file=TRUE,algo="sha256",serialize=FALSE)',
    sprintf('  stopifnot(identical(tolower(as.character(hash)), "%s"))',cache_sha),
    '  saved <- readRDS(file)',
    '  stopifnot(identical(saved$sha256,source_hash), identical(saved$sample,rownames(x)))',
    if(design=="combined") '  reg <- saved$combined' else '  reg <- saved$fits$regularized',
    '} else {',
    '  # Independent refit with qgraph and glasso.',
    '  reg <- netrel_regularized(x,c(.83,.95),B=500,seed=2026,gamma=.50,',
    sprintf('                             design="%s")',design),
    '}',
    if(!is.null(error_spec(opts))) c(error_code(opts),
      sprintf('reg <- netrel_regularized(reg, error_cov = shared, effect_threshold = %s)',rnum(g$effect_threshold)),
      'print(reg$comparison_summary)'),
    'groups <- split(names(x), substr(names(x),1,1))',
    'names(groups) <- c("Agreeableness","Conscientiousness","Extraversion","Neuroticism","Openness")',
    sprintf('overview <- netrel_network(reg,overview=TRUE,penalty="%s",',g$profiles$penalty[1]),
    '  groups=groups,sample_role="subsample",label_position="inside",',
    sprintf('  effect_threshold=%s,filter=%s)',rnum(g$effect_threshold),g$filter),
    'print(overview$summary)',
    'pairs <- overview$edges',
    if(view=="comparison") c(
      sprintf('changes <- subset(reg$comparison,penalty=="%s")',g$profiles$penalty[1]),
      sprintf('plot(reg,view="comparison",penalty="%s",groups=groups,',g$profiles$penalty[1]),
      '     sample_role="subsample",label_position="inside")') else
      if(view=="network") "plot(overview)" else 'plot(overview,view="matrix")')
}

overview_files <- function(state, write) {
  g <- state$g
  if (!is.null(g$comparison)) {
    write(g$comparison,"overview-error-comparison.csv")
    write(state$summary,"overview-error-summary.csv")
    write(state$compatibility,"overview-error-compatibility.csv")
  }
  write(g$summary,"overview-summary.csv")
  write(g$edges,"overview-pairs.csv")
  write(g$reference_summary,"overview-reference.csv")
  write(cbind(g$profiles,g$profile_reliabilities),"overview-profiles.csv")
  write(data.frame(node=rownames(g$coordinates),g$coordinates),"overview-layout.csv")
  write(data.frame(explorer=explorer_version,sample_role="subsample",source_sha256=candidate_sha,profiles_sha256=cache_sha,
                   design=state$design,view=state$view,sample_seed=2025,profile_seed=2026,
                   measurement_errors=error_label(state$opts),kappa=error_kappa(state$opts),
                   n=300,calibration=2136,gamma=.50,threshold=g$effect_threshold,
                   penalty=g$profiles$penalty[1],filter=g$filter,
                   netRel=as.character(getNamespaceVersion("netRel"))),"overview-settings.csv")
  saveRDS(g,"overview.rds")
  writeLines(state$code,"overview.R")
  grDevices::pdf("overview.pdf",title=explorer_label(),width=11.6,height=6.8)
  tryCatch({
    plot(g,view="overview")
    plot(g,view="matrix")
    if (!is.null(g$comparison)) plot(g,view="comparison")
  },finally=grDevices::dev.off())
  writeLines(c(explorer_label(), "Regularized partial correlations in the BFI 25 network subsample, n = 300.",
    paste("Penalty:",g$profiles$penalty[1]," | Design:",state$design," | Magnitude threshold:",rnum(g$effect_threshold)),
    "Run overview.R with netRel 0.9.0 and psych. The local Explorer supplies saved fits. A fresh fit also requires qgraph and glasso. The .rds file preserves full precision.",
    "The files cover the selected penalty rule. Download each rule separately to compare both.",
    if (!is.null(g$comparison)) paste("Matched error models. Suffixes ref and alt mean independent errors and",error_label(state$opts)),
    "The reference uses observed correlations. Selected edges have nonzero unrounded weights.",
    "Zero counts refer to all reference edges. Below counts refer to those reaching the magnitude threshold.",
    "The full pair table includes gains and pairs absent throughout. The display filter changes panel A only.",
    "Frequencies count reliability profiles for the same participants. Sampling uncertainty requires a separate analysis.",
    "Gamma is .50. See overview-reference.csv for the original penalty and overview-profiles.csv for each fitted value."),
    "overview-notes.txt")
}

overview_server <- function(input,output,session,answer,fresh,network) {
  available <- reactive({
    isTRUE(fresh()) && is.null(answer()$focus_error) &&
      (!is.null(answer()$evaluated) || (identical(answer()$opts$mode,"bounds") &&
       identical(answer()$diagnostics$status,"ok") && matches_plan(answer()$opts,answer()$plan) &&
       !is.null(error_spec(answer()$opts))))
  })
  shared <- reactive(available() && !is.null(error_spec(answer()$opts)))
  output$overview_shared <- function(...) shared()
  output$overview_available <- function(...) available()
  thresholds <- reactive({req(available());answer()$opts$effect_threshold})
  output$overview_multiple <- function(...) available() && length(thresholds())>1L
  for(id in c("overview_available","overview_multiple","overview_shared")) outputOptions(output,id,suspendWhenHidden=FALSE)
  observeEvent(thresholds(),{
    z <- thresholds()
    if(length(z)>1L) updateSelectInput(session,"overview_tau",
      choices=setNames(rnum(z),show_value(z)),selected=rnum(z[1]))
  })
  saved <- reactive({
    req(identical(input$dataset,"bfi25"))
    verified_profiles(network())
  })
  # Cache only exact matches. The selected penalty rule and rendering can
  # change without refitting. Both designs use the original seeded sample.
  fitted <- reactiveVal(NULL)
  key <- reactive({
    req(available())
    z <- thresholds()
    threshold <- if(length(z)>1L && isTRUE(as.numeric(input$overview_tau) %in% z))
      as.numeric(input$overview_tau) else z[1L]
    list(design=req(input$overview_design),tau=threshold,error=error_spec(answer()$opts))
  })
  ready <- reactive(available() && (!shared() || identical(key(),fitted()$key)))
  output$overview_ready <- function(...) ready()
  outputOptions(output,"overview_ready",suspendWhenHidden=FALSE)
  reference <- reactive(if(key()$design=="combined") saved()$combined else saved()$fits$regularized)
  observeEvent(input$overview_run,{
    req(shared())
    k <- key()
    tryCatch(withProgress(message="Fitting both penalties on matched profiles",value=.25,{
      reg <- netRel::netrel_regularized(reference(),error_cov=k$error,effect_threshold=k$tau)
      fitted(list(key=k,reg=reg))
    }),error=function(e) showNotification(conditionMessage(e),type="error",duration=12))
  })
  state <- reactive({
    if (!ready()) return(NULL)
    design <- key()$design
    view <- if (shared() && isTRUE(input$overview_changes)) "comparison" else req(input$overview_view)
    reg <- if (shared()) fitted()$reg else reference()
    rule <- req(input$overview_rule)
    g <- netRel::netrel_network(reg, overview=TRUE, penalty=rule,
      groups=network_groups("bfi25",names(network())), sample_role="subsample",
      label_position="inside",effect_threshold=key()$tau,
      filter=view=="network" && isTRUE(input$overview_filter))
    if (shared()) {
      g$comparison <- reg$comparison[reg$comparison$penalty==rule,,drop=FALSE]
      stopifnot(identical(g$comparison$edge,g$edges$edge))
    }
    opts <- answer()$opts
    list(g=g,rule=rule,design=design,view=view,opts=opts,code=overview_code(g,design,view,opts),
         summary=if(shared()) reg$comparison_summary[reg$comparison_summary$penalty==rule,,drop=FALSE],
         compatibility=reg$compatibility)
  })
  output$overview_note <- renderUI({
    req(available())
    hint(if(input$overview_design=="combined")
      "500 uniform draws, 500 random corners and two common settings (.83 and .95)." else
      "500 uniform draws from .83 to .95 for each item.",
      " Each profile uses the same 300 participants.",
      if (shared()) paste0(" ",error_label(answer()$opts),"."),

      if(input$overview_rule=="retuned") " Reselecting the penalty after reliability adjustment is exploratory.")
  })
  output$overview_plot <- renderPlot({
    s <- req(state())
    plot(s$g,view=if(s$view=="network") "overview" else s$view)
  }, res=105,alt="Reference edges, counts of zero weights and counts below the chosen magnitude threshold.")
  output$overview_summary <- renderUI({
    s <- req(state())
    g <- s$g
    if (s$view=="comparison") {
      h <- s$summary
      return(tagList(div(class="overview-line", `data-rule`=s$rule, `data-design`=s$design,
        sprintf("%d of %d pairs (%.1f%%) change class across %d matched profiles.",h$any_changed,
          h$pairs,h$percent_changed,h$usable)),
        hint(sprintf("Selection class changes for %d pairs, sign class for %d and magnitude class for %d. A pair can contribute to several counts. We compare signs for pairs selected at least once under each error model.",
                     h$selection_changed,h$sign_changed,h$magnitude_changed))))
    }
    d <- g$summary
    tagList(div(class="overview-line", `data-rule`=s$rule, `data-design`=s$design,
      sprintf("Of %d selected reference edges, %d drop out at least once. Of %d reaching %s, %d fall below it.",
        d$denominator[1],d$always[1]+d$sometimes[1],d$denominator[2],
        show_value(g$effect_threshold), d$always[2]+d$sometimes[2])),
      div(class="overview-counts",
        tags$table(tags$thead(tags$tr(tags$th("Across profiles"),tags$th("Always"),
          tags$th("Sometimes"),tags$th("Never"))),
          tags$tbody(lapply(1:2,function(i) tags$tr(
            tags$th(if(i==1L) "Zero" else "Below threshold"),
            tags$td(d$always[i]),tags$td(d$sometimes[i]),tags$td(d$never[i])))))),
      hint(sprintf("%d previously absent pairs appear. %d remain absent. The display filter leaves all counts unchanged.",
                   sum(g$edges$gain),sum(g$edges$permanently_absent))))
  })
  output$overview_pairs <- renderTable({
    s <- req(state())
    if (s$view=="comparison") {
      t <- s$g$comparison
      return(data.frame(Pair=t$edge,Selection=paste(t$selection_ref,"to",t$selection_alt),
        Sign=paste(t$sign_ref,"to",t$sign_alt),Magnitude=paste(t$magnitude_ref,"to",t$magnitude_alt)))
    }
    t <- s$g$edges
    data.frame(Pair=t$edge, Reference=sprintf("%.6f",t$observed), Selected=t$n_selected,
               Zero=t$n_zero, Below=t$n_below, Reached=t$n_reached, Profiles=t$settings)
  },digits=0,rownames=FALSE,striped=TRUE,spacing="xs")
  output$overview_replay <- renderUI(tags$pre(tags$code(paste(req(state())$code,collapse="\n"))))
  output$overview_download <- downloadHandler(filename=function()
    paste("BFI25",input$overview_design,input$overview_rule,"overview.zip",sep="-"),
    content=function(file) {
      s <- req(state())
      dir <- tempfile()
      dir.create(dir)
      old <- setwd(dir)
      on.exit({setwd(old);unlink(dir,recursive=TRUE)})
      overview_files(s,write_csv)
      if (utils::zip("files.zip",list.files(),flags="-qX")!=0 ||
          !file.copy("files.zip",file,overwrite=TRUE)) stop("Unable to create the overview ZIP.")
    },contentType="application/zip")
  state
}
