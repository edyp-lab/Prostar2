#' @title PipelinePeptide DifferentialAnalysis module
#'
#' @description
#' This module contains the differential analysis step of the peptide pipeline.
#' 
#' @param id A `character(1)` which is the 'id' of the module.
#' @param dataIn An instance of the class `MultiAssayExperiment`
#' @param steps.enabled A vector of boolean which has the same length of the steps
#' of the pipeline. This information is used to enable/disable the widgets. It is not
#' a communication variable between the caller and this module, thus there is no
#' corresponding output variable
#' @param remoteReset It is a remote command to reset the module. An `integer()` that
#' indicates is the pipeline has been reseted by a program of higher level
#' Basically, it is the program which has called this module
#' @param steps.status A vector of `character()` which indicates the status of each step
#' which can be either 'validated', 'undone' or 'skipped'. Enabled or disabled in the UI.
#' @param current.pos A `integer(1)` which acts as a remote command to make
#'  a step active in the timeline. Default is 1.
#' @param path A `character()` which is the path to the directory which 
#' contains the files and directories of the pipeline.
#' 
#' @return An instance of the class `MultiAssayExperiment`
#' 
#' @examples
#' if (interactive()) {
#'   Prostar2("PipelinePeptide_DifferentialAnalysis")
#' }
#' 
#' @name PipelinePeptide_DifferentialAnalysis
#' 
#' @importFrom stats setNames rnorm
#' @importFrom shinyjs useShinyjs
#' @importFrom QFeatures addAssay removeAssay
#' @import DaparToolshed
#' 
NULL


#' @rdname PipelinePeptide_DifferentialAnalysis
#' @export
#' 
PipelinePeptide_DifferentialAnalysis_conf <- function(){
  MagellanNTK::Config(
    fullname = 'PipelinePeptide_DifferentialAnalysis',
    mode = 'process',
    steps = c("Scenario", "Hypothesis test", "Fine tuning", "P-value calibration", "FDR control"),
    mandatory = c(TRUE, TRUE, TRUE, TRUE, TRUE)
  )
}


#' @rdname PipelinePeptide_DifferentialAnalysis
#' @export
#'
PipelinePeptide_DifferentialAnalysis_ui <- function(id){
  ns <- NS(id)
}


#' @rdname PipelinePeptide_DifferentialAnalysis
#' @export
#' 
PipelinePeptide_DifferentialAnalysis_server <- function(id,
  dataIn = reactive({NULL}),
  steps.enabled = reactive({NULL}),
  remoteReset = reactive({0}),
  steps.status = reactive({NULL}),
  current.pos = reactive({1}),
  btnEvents = reactive({NULL})
){
  pkgs_require(c('QFeatures', 'SummarizedExperiment', 'S4Vectors', 'magrittr', 'grDevices'))
  requireNamespace('DaparToolshed')
  
  # Default values for widgets
  widgets.default.values <- list(
    Scenario_choice = "Contrast",
    
    Hypothesistest_test = "Limma",
    Hypothesistest_ttestOptions = "Student",
    Hypothesistest_thlogFC = 0,
    Hypothesistest_contrastchoice = "Stacked",
    Hypothesistest_uniquechoice = "None",
    Hypothesistest_contrastchoiceAgg = "OnevsOne",
    
    Finetuning_cluster_protprofile = "Mean",
    Finetuning_cluster_method = "kmeans",
    Finetuning_cluster_nbclust = 2,
    Finetuning_aggreg_method = "MinPval",
    
    Pvaluecalibration_calibrationMethod = "Benjamini-Hochberg",
    Pvaluecalibration_numericValCalibration = "None",
    Pvaluecalibration_nBinsHistpval = 80,
    
    FDRcontrol_showtable = FALSE,
    FDRcontrol_viewAdjPval = FALSE,
    FDRcontrol_volcanocontrast = NULL,
    FDRcontrol_tooltipInfo = NULL,
    FDRcontrol_cluster_plot_type = "Fixed", 
    FDRcontrol_aggreg_plot_type = "Fixed",
    FDRcontrol_aggreg_plot_rep = "Associated FC",
    FDRcontrol_cluster_plot_clust = NULL,
    FDRcontrol_cluster_plot_clust_fixed = NULL
  )
  
  # Default values for reactive values
  rv.custom.default.values <- list(
    history = MagellanNTK::InitializeHistory(),
    
    logFC_onevsone = NULL,
    logFC_onevsall = NULL,
    logFC_stacked = NULL,
    enable_Limma = NULL,
    containsNA = FALSE,
    logFC = NULL,
    listNamesComparaison = NULL,
    swap.history = NULL,
    res_pval_FC = NULL,
    res_pval_FC_complete = NULL,
    res_pval_FC_stacked = NULL,
    contrast_list = NULL,
    comparison = NULL,
    names_condition = NULL,
    Scenario_constratnames = NULL,
    res_pval_tmp = NULL,
    push_pval_data = NULL,
    pushPval_SummaryDT = data.frame(
      comparison = "-",
      query = "-",
      nbPushed = "0",
      TotalPushed = "0",
      TotalNonPushed = "-",
      stringsAsFactors = FALSE),
    pushed = NULL,
    rowdatacolname = NULL,
    centered_means = NULL,
    colidx_pvalagg = NULL,
    AnaDiff_indices = reactive({NULL}),
    errMsgcalibrationPlotALL = NULL,
    errMsgCalibrationPlot = NULL,
    pi0 = NULL,
    adjusted_pvalues = NULL,
    FDRcontrol_thpval = 0,
    FDR = NULL,
    FDRcontrol_tooltipInfo = NULL
  )
  
  ### -------------------------------------------------------------###
  ###                                                              ###
  ### -------------------- MODULE SERVER --------------------------###
  ###                                                              ###
  ### -------------------------------------------------------------###
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Code hosted by MagellanNTK to create the process
    # DO NOT MODIFY THESE LINES
    core.code <- MagellanNTK::Get_Workflow_Core_Code(
      mode = 'process',
      name = id,
      w.names = names(widgets.default.values),
      rv.custom.names = names(rv.custom.default.values)
    )
    
    eval(str2expression(core.code))
    add_resourcePath()
    
    ###########################################################################-
    #
    #-----------------------------DESCRIPTION-----------------------------------
    #
    ###########################################################################-
    output$Description <- renderUI({
      file <- normalizePath(file.path(
        system.file('workflow', package = 'Prostar2'),
        unlist(strsplit(id, '_'))[1], 
        'md', 
        paste0(id, '.Rmd')))
      
      MagellanNTK::process_layout(session,
        ns = NS(id),
        sidebar = tagList(),
        content = tagList(
          if (file.exists(file))
            includeMarkdown(file)
          else
            p('No Description available')
        )
      )
    })
    
    ### btnEvent -----
    observeEvent(req(btnEvents()), ignoreInit = TRUE, ignoreNULL = TRUE, {
      req(grepl('Description', btnEvents()))
      req(dataIn())
      req(inherits(dataIn(), 'QFeatures'))
      
      shiny::withProgress(message = paste0("Reseting process", id), {
        shiny::incProgress(0.5)
        
        # Copy the input dataset to use it during this step
        rv$dataIn <- dataIn()
        
        # Adds an assay to work on
        last_se <- rv$dataIn[[length(rv$dataIn)]]
        rv$dataIn <- Prostar2::addDatasets(
          rv$dataIn,
          last_se,
          "DifferentialAnalysis"
        )
        
        # Check if contains NA
        rv.custom$containsNA <- checkNA(rv$dataIn)
        
        # DO NOT MODIFY THE NEXT THREE LINES
        dataOut$trigger <- MagellanNTK::Timestamp()
        dataOut$value <- NULL
        rv$steps.status['Description'] <- MagellanNTK::stepStatus$VALIDATED
        shiny::incProgress(1)
      })
    })

    ###########################################################################-
    #
    #--------------------------------SCENARIO-----------------------------------
    #
    ###########################################################################-
    output$Scenario <- renderUI({
      shinyjs::useShinyjs()
      
      MagellanNTK::process_layout(session,
        ns = NS(id),
        sidebar = tagList(
          uiOutput(ns('Scenario_choice_UI'))
        ),
        content = tagList(
          uiOutput(ns('Scenario_warningNA_UI')),
          uiOutput(ns('Scenario_desc_UI'))
        )
      )
    })
    
    #### _sidebar -----
    # Widget - scenario choice
    output$Scenario_choice_UI <- renderUI({
      req(rv$dataIn)
      
      widget <- selectInput(ns("Scenario_choice"), "Scenario",
                            choices = c("Contrast", "Cluster", "Aggregation"),
                            selected = rv.widgets$Scenario_choice,
                            width = "200px")
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled["Scenario"])
    })
    
    #### _content -----
    # Txt warning if missing values in quantitative data
    output$Scenario_warningNA_UI <- renderUI({
      req(rv$dataIn)
      
      if (rv.custom$containsNA) {
        tags$b(style = "color: red;",
               "Your dataset contains missing values. Please filter or impute them before proceeding.")
      }
    })
    
    # Description of each scenario
    output$Scenario_desc_UI <- renderUI({
      scenarioInfos()
    })
    
    
    ### btnEvent -----
    observeEvent(req(btnEvents()), ignoreInit = TRUE, ignoreNULL = TRUE, {
      req(grepl('Scenario', btnEvents()))
      req(rv$dataIn)
      
      if (!(rv.widgets$Scenario_choice %in% c("Contrast", "Cluster", "Aggregation"))) {
        shinyjs::info(btnVentsMasg)
        
      } else if (rv.custom$containsNA){
        warntxt <- "Your dataset contains missing values. Please filter or impute them before proceeding."
        MagellanNTK::mod_errorModal_server('warn_NA',
                                           title = 'Warning',
                                           text = warntxt)
        
      } else {
        shiny::withProgress(message = paste0("Initializing scenario", id), {
          shiny::incProgress(0.5)
          
          if (rv.widgets$Scenario_choice == "Contrast"){
            # Get logFC
            rv.custom$logFC_onevsone <- as.data.frame(getlogFC(rv$dataIn, type = "OnevsOne"))
            rv.custom$logFC_onevsall <- as.data.frame(getlogFC(rv$dataIn, type = "OnevsAll"))
            rv.custom$logFC_stacked <- data.frame(cond1_vs_cond2_logFC = unlist(rv.custom$logFC_onevsone, use.names = FALSE))
            rv.custom$logFC <- as.data.frame(rv.custom$logFC_stacked)
            
            # Get comparison names*
            comp <- colnames(rv.custom$logFC_onevsone)
            rv.custom$listNamesComparaison <- unlist(strsplit(comp, split = "_logFC"))
            # Get number of comparison
            n <- length(comp)
            rv.custom$swap.history <- rep(FALSE, n)
            rv.custom$contrast_list <- rep(rv.custom$listNamesComparaison, each = nrow(rv$dataIn[[length(rv$dataIn)]]))
          }
          
          # Check if limma can be used
          rv.custom$enable_Limma <- checkLimma(rv$dataIn)
          
          # Update history
          rv.custom$history <- Prostar2::Add2History(rv.custom$history, "DifferentialAnalysis", "Scenario", "Scenario", rv.widgets$Scenario_choice)
          
          # DO NOT MODIFY THE NEXT THREE LINES
          dataOut$trigger <- MagellanNTK::Timestamp()
          dataOut$value <- NULL
          rv$steps.status["Scenario"] <- MagellanNTK::stepStatus$VALIDATED
          shiny::incProgress(1)
        })
      }
    })
    
    
    ###########################################################################-
    #
    #---------------------------HYPOTHESIS TEST---------------------------------
    #
    ###########################################################################-
    output$Hypothesistest <- renderUI({
      shinyjs::useShinyjs()
      
      MagellanNTK::process_layout(session,
        ns = NS(id),
        sidebar = tagList(
          uiOutput(ns('Hypothesistest_contrastchoiceAgg_ui')),
          uiOutput(ns('Hypothesistest_contrastchoice_ui')),
          uiOutput(ns('Hypothesistest_uniquechoice_ui')),
          uiOutput(ns('Hypothesistest_test_ui')),
          uiOutput(ns("Hypothesistest_ttestOptions_ui")),
          uiOutput(ns('Hypothesistest_thlogFC_ui')),
        ),
        content = tagList(
          uiOutput(ns('Hypothesistest_warning_conditions_ui')),
          uiOutput(ns('Hypothesistest_plots_ui'))
        )
      )
    })
    
    ### Common to all (Contrast/Cluster/Aggregation) -----
    # Widget - test choice
    output$Hypothesistest_test_ui <- renderUI({
      req(rv$dataIn)
      req(rv.custom$enable_Limma)
      
      if (rv.widgets$Scenario_choice == "Cluster") {
        methods <- c("None" = "None", "ANOVA" = "ANOVA")
      } else {
        methods <- c("None" = "None", "t-tests" = "ttests")
      }
      if (rv.custom$enable_Limma) {
        methods <- c(methods, "Limma" = "Limma")
      }
      
      widget <- selectInput(ns("Hypothesistest_test"), "Statistical test",
                            choices = methods,
                            selected = rv.widgets$Hypothesistest_test,
                            width = "200px")
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled['Hypothesistest'])
    })
    
    # Widget - parameters for t-test
    output$Hypothesistest_ttestOptions_ui <- renderUI({
      req(rv.widgets$Hypothesistest_test == "ttests")
      
      widget <- radioButtons(ns("Hypothesistest_ttestOptions"),
                             "t-tests options",
                             choices = c("Student", "Welch"),
                             selected = rv.widgets$Hypothesistest_ttestOptions,
                             width = "200px"
      )
      MagellanNTK::toggleWidget(widget, rv$steps.enabled["Hypothesistest"])
    })
    
    
    # Txt if limma cannot be applied
    output$Hypothesistest_warning_conditions_ui <- renderUI({
      req(rv.custom$enable_Limma)
      if (!rv.custom$enable_Limma) {
        tagList(
          tags$p("Info: Limma has been disabled because the design of your dataset:"),
          tags$ul(
            tags$li(p("is of level 1 and contains more than 26 conditions,")),
            tags$li("is of level 2 or 3 and contains more than 9 conditions.")
          ),
          tags$p("Prostar does not currently handle these cases.")
        )
      }
    })
    
    
    ### Aggregation - Contrast type -----
    # Widget - contrast type
    output$Hypothesistest_contrastchoiceAgg_ui <- renderUI({
      req(rv$steps.status["Scenario"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Aggregation")
      
      widget <- selectInput(ns("Hypothesistest_contrastchoiceAgg"), "Contrast type",
                            choices = c("One vs One" = "OnevsOne", "One vs All" = "OnevsAll"),
                            selected = rv.widgets$Hypothesistest_contrastchoiceAgg,
                            width = "200px")
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled['Hypothesistest'])
    })
    
    
    ### Contrast - Fold Change -----
    #### _sidebar -----
    # Widget - logFC value
    output$Hypothesistest_thlogFC_ui <- renderUI({
      req(rv$steps.status["Scenario"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Contrast")
      
      widget <- shinyWidgets::autonumericInput(
        ns("Hypothesistest_thlogFC"),
        label = "log(FC) threshold",
        value = isolate(rv.widgets$Hypothesistest_thlogFC),
        width = "200px",
        minimumValue = 0,
        decimalCharacter = ".",
        decimalPlaces = 2,
        modifyValueOnWheel = TRUE,
        align = "left"
      )
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled['Hypothesistest'])
    })
    
    # Widget - contrast type
    output$Hypothesistest_contrastchoice_ui <- renderUI({
      req(rv$steps.status["Scenario"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Contrast")
      
      widget <- selectInput(ns("Hypothesistest_contrastchoice"), "Contrast type",
                            choices = c("Stacked" = "Stacked", "One vs One" = "Unique_OvO", "One vs All" = "Unique_OvA"),
                            selected = rv.widgets$Hypothesistest_contrastchoice,
                            width = "200px")
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled['Hypothesistest'])
    })
    
    # Widget - unique contrast choice
    output$Hypothesistest_uniquechoice_ui <- renderUI({
      req(rv$steps.status["Scenario"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Hypothesistest_contrastchoice %in% c("Unique_OvO", "Unique_OvA"))

      choices <- c("None", rv.custom$listNamesComparaison)
      
      widget <- selectInput(ns("Hypothesistest_uniquechoice"), "Contrast",
                            choices = choices,
                            selected = rv.widgets$Hypothesistest_uniquechoice,
                            width = "200px")
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled['Hypothesistest'])
    })
    
    #### _content -----
    # All content for contrast scenario
    output$Hypothesistest_plots_ui <- renderUI({
      req(rv$steps.status["Scenario"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv$dataIn)
      req(rv.widgets$Scenario_choice == "Contrast")
      
      tagList(
        plotly::plotlyOutput(ns("Hypothesistest_Plot")),
        uiOutput(ns("Hypothesistest_swapConds_ui"))
      )
    })
    
    # Plot - logFC
    output$Hypothesistest_Plot <- plotly::renderPlotly({
      req(rv$steps.status["Scenario"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Contrast")
      req(rv.widgets$Hypothesistest_thlogFC)
      req(rv.custom$logFC)
      logFC_th <- Extract_Value(rv.widgets$Hypothesistest_thlogFC, "numeric")
      req(!is.na(logFC_th))
      
      withProgress(message = "Computing plot...", detail = "", value = 0.5, {
        pal <- DaparToolshed::ExtendPalette(ncol(rv.custom$logFC), "Paired")
        
        DaparToolshed::hc_logFC_DensityPlot(
          df_logFC = rv.custom$logFC,
          th_logFC = logFC_th,
          pal = pal
        )
      })
    })
    
    # Change which logFC to show on the plot
    observeEvent(rv.widgets$Hypothesistest_contrastchoice, {
      req(rv$dataIn)
      
      # Get logFC
      rv.custom$logFC <- switch(rv.widgets$Hypothesistest_contrastchoice,
                   Unique_OvO = as.data.frame(rv.custom$logFC_onevsone),
                   Unique_OvA = as.data.frame(rv.custom$logFC_onevsall),
                   Stacked = as.data.frame(rv.custom$logFC_stacked)
      )
      
      if(rv.widgets$Hypothesistest_contrastchoice == "Stacked") {
        # Get comparison names
        comp <- colnames(as.data.frame(rv.custom$logFC_onevsone))
        rv.custom$listNamesComparaison <- unlist(strsplit(comp, split = "_logFC"))
        # Get number of comparison
        n <- length(comp)
        rv.custom$swap.history <- rep(FALSE, n)
      } else {
        # Get comparison names
        comp <- colnames(rv.custom$logFC)
        rv.custom$listNamesComparaison <- unlist(strsplit(comp, split = "_logFC"))
        # Get number of comparison
        n <- length(comp)
        rv.custom$swap.history <- rep(FALSE, n)
      }
    })
    
    # Widget - swap conditions
    output$Hypothesistest_swapConds_ui <- renderUI({
      req(rv.widgets$Hypothesistest_contrastchoice)
      req(rv.custom$listNamesComparaison)
      
      n <- length(rv.custom$listNamesComparaison)
      
      widget <- lapply(seq_len(n), function(i) {
        conds <- strsplit(rv.custom$listNamesComparaison[i], "_vs_", fixed = TRUE)[[1]]
        
        div(
          style = "margin-bottom: -15px;",
          div(
            style = "display: inline-block; margin-right: 10px;",
            checkboxInput(
              inputId = ns(paste0("compswap_", i)),
              label = NULL,
              value = rv.custom$swap.history[i],
              width = "100%"
            )
          ),
          div(
            style = "display: inline-block;",
            paste0(gsub("[()]", "", conds[1]), "   VS   ", gsub("[()]", "", conds[2]))
          )
        )
      })
      
      widget <- tagList(
        h3("Swap conditions"),
        widget
      )
      
      MagellanNTK::toggleWidget(
        widget,
        rv$steps.enabled["Hypothesistest"]
      )
    })
    
    # When changes in swap conditions checkbox
    observeEvent(lapply(
      seq_along(rv.custom$listNamesComparaison),
      function(i) {
        input[[paste0("compswap_", i)]]
      }
    ), ignoreInit = TRUE, {
      n <- length(rv.custom$listNamesComparaison)
      
      swap <- vapply(
        seq_len(n),
        function(i) {
          isTRUE(input[[paste0("compswap_", i)]])
        },
        logical(1)
      )
      ind.swap <- which(
        swap != rv.custom$swap.history
      )
      
      req(length(ind.swap) > 0)
      
      # Save checkbox state
      rv.custom$swap.history <- swap
      
      # Apply swaps
      if (rv.widgets$Hypothesistest_contrastchoice == "Stacked") {
        for (i in ind.swap) {
          result <- swapConditionsStacked(
            logFC = rv.custom$logFC,
            contrastSwap = rv.custom$listNamesComparaison[i],
            contrastList = rv.custom$contrast_list
          )
            
          # Swap logFC values
          rv.custom$logFC <- result$values
        }
        
      } else {
        for (i in ind.swap) {
          result <- swapConditions(
            logFC = rv.custom$logFC,
            i = i
          )
          
          # Swap comparison name
          colnames(rv.custom$logFC)[i] <- result$name
          
          # Swap logFC values
          rv.custom$logFC[, i] <- result$values
        }
      }
    })
    
    
    ### btnEvent -----
    observeEvent(req(btnEvents()), ignoreInit = TRUE, ignoreNULL = TRUE, {
      req(grepl('Hypothesistest', btnEvents()))
      req(rv$dataIn)
      
      if (!(rv.widgets$Hypothesistest_test %in% c("ttests", "Limma", "ANOVA")) 
          || (rv.widgets$Hypothesistest_contrastchoice %in% c("Unique_OvO", "Unique_OvA") & rv.widgets$Hypothesistest_uniquechoice == "None") 
          || (rv.widgets$Hypothesistest_method == "ttests" && !(rv.widgets$Hypothesistest_ttestOptions %in% c("Student", "Welch")))) {
        shinyjs::info(btnVentsMasg)
        
      } else {
        shiny::withProgress(message = paste0("Performing hypothesis test", id), {
          shiny::incProgress(0.5)
          # Perform hypothesis test sub-step
          switch(rv.widgets$Scenario_choice,
                 Contrast = {
                   result <- hypothesisTestPeptContrast(data = rv$dataIn,
                                                        history = rv.custom$history,
                                                        method = rv.widgets$Hypothesistest_test,
                                                        ttest_type = rv.widgets$Hypothesistest_ttestOptions,
                                                        contrastchoice = rv.widgets$Hypothesistest_contrastchoice,
                                                        thlogFC = rv.widgets$Hypothesistest_thlogFC,
                                                        uniquechoice = rv.widgets$Hypothesistest_uniquechoice,
                                                        swap = rv.custom$swap.history)
                   # Update values
                   rv.custom$res_pval_FC_stacked <- result$AllPairwiseComp_stacked
                   rv.custom$res_pval_tmp <- result$res_pval_tmp
                   rv.custom$push_pval_data <- result$push_pval_data
                   rv.custom$cond <- result$cond
                   rv.custom$contrast_list <- result$contrast_list
                   rv.custom$names_condition <- result$names_condition
                   rv.custom$pushPval_SummaryDT <- result$SummaryDT
                   rv.widgets$FDRcontrol_tooltipInfo <- result$tooltipInfo 
                   rv.custom$FDRcontrol_tooltipInfo <- result$tooltipInfo 
                 },
                 
                 Cluster = {
                   result <- hypothesisTestPeptCluster(data = rv$dataIn,
                                                       history = rv.custom$history,
                                                       method = rv.widgets$Hypothesistest_test,
                                                       ttest_type = rv.widgets$Hypothesistest_ttestOptions)
                   # Update values
                   rv.custom$res_clusters <- result$clusters
                 },
                 
                 Aggregation = {
                   result <- hypothesisTestPeptAggregation(data = rv$dataIn,
                                                           history = rv.custom$history,
                                                           method = rv.widgets$Hypothesistest_test,
                                                           ttest_type = rv.widgets$Hypothesistest_ttestOptions,
                                                           design = rv.widgets$Hypothesistest_contrastchoiceAgg)
                   # Update values
                   rv.custom$res_pval_FC_complete <- result$AllPairwiseComp
                   
                 })
          
          # Update values
          rv$dataIn <- result$data
          rv.custom$comparison <- result$comparison
          rv.custom$rowdatacolname <- result$rowdatacolname
          rv.custom$history <- result$history
          
          if (!is.null(rv.custom$res_pval_FC_complete)) {
            rv.custom$res_pval_FC <- rv.custom$res_pval_FC_complete
            
          } else if (!is.null(rv.custom$res_pval_FC_stacked)) {
            rv.custom$res_pval_FC <- list(
              logFC = rv.custom$res_pval_FC_stacked$logFC,
              P_Value = rv.custom$res_pval_FC_stacked$P_Value)
            
          } else {
            tmp <- DaparToolshed::HypothesisTest(rv$dataIn[[length(rv$dataIn)]])
            logfc <- paste0(rv.custom$comparison, "_logFC")
            pval <- paste0(rv.custom$comparison, "_pval")
            
            rv.custom$res_pval_FC <- list(
              logFC = tmp[, logfc],
              P_Value = tmp[, pval])
            }
          
          
          # DO NOT MODIFY THE NEXT THREE LINES
          dataOut$trigger <- MagellanNTK::Timestamp()
          dataOut$value <- NULL
          rv$steps.status["Hypothesistest"] <- MagellanNTK::stepStatus$VALIDATED
        })
      }
    })
    
    
    ###########################################################################-
    #
    #-----------------------------FINE TUNING-----------------------------------
    #
    ###########################################################################-
    output$Finetuning <- renderUI({
      shinyjs::useShinyjs()
      
      MagellanNTK::process_layout(session,
        ns = NS(id),
        sidebar = tagList(
          uiOutput(ns('Finetuning_pushpval_param_ui')),
          uiOutput(ns('Finetuning_cluster_param_ui')),
          uiOutput(ns('Finetuning_cluster_param_kmeans_ui')),
          uiOutput(ns('Finetuning_aggregation_param_ui'))
        ),
        content = tagList(
          uiOutput(ns('Finetuning_pushpval_ui')),
          uiOutput(ns('Finetuning_cluster_ui')),
          uiOutput(ns('Finetuning_aggregation_ui'))
        )
      )
    })
    
    ### Contrast - Push p-val -----
    #### _sidebar -----
    # Widget - filter creation for push p-values (ui)
    output$Finetuning_pushpval_param_ui <- renderUI({
      req(rv$steps.status["Hypothesistest"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Contrast")
      
      widget <- tagList(
        h3("Push p-value"),
        Prostar2::mod_qMetacell_FunctionFilter_Generator_ui(ns("AnaDiff_query"))
      )
      MagellanNTK::toggleWidget(widget, rv$steps.enabled["Finetuning"])
    })

    # Widget - filter creation for push p-values (server)
    observe({
      req(rv$steps.status["Hypothesistest"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Contrast")
      req(rv.custom$push_pval_data)
      req(rv.custom$res_pval_tmp)
      
      ## A MODIFIER QUAND RAJOUT DE ALL COMME CONTRAST
      # if (length(grep("all-", rv.widgets$Pairwisecomparison_Comparison)) == 1) {
      #   conds <- DaparToolshed::design_qf(rv$dataIn)$Condition
      # } else {
      #   split <- unlist(strsplit(rv.widgets$Pairwisecomparison_Comparison, "_vs_"))
      #   idxcond <- DaparToolshed::design_qf(rv$dataIn)$Condition %in% split
      #   conds <- DaparToolshed::design_qf(rv$dataIn)$Condition[idxcond]
      # }
      
      rv.custom$AnaDiff_indices <- Prostar2::mod_qMetacell_FunctionFilter_Generator_server(
        id = "AnaDiff_query",
        dataIn = reactive({rv.custom$push_pval_data}),
        conds = reactive({rv.custom$cond}),
        keep_vs_remove = reactive({stats::setNames(c('Push p-value', 'Keep original p-value'), nm = c("delete", "keep"))}),
        val_vs_percent = reactive({stats::setNames(nm = c("Count", "Percentage"))}),
        operator = reactive({stats::setNames(nm = DaparToolshed::SymFilteringOperators())}),
        remoteReset = reactive({remoteReset()}),
        is.enabled = reactive({rv$steps.enabled["Finetuning"]})
      )
    })

    observeEvent(req(length(rv.custom$AnaDiff_indices()$value$ll.fun) > 0),{
      req(rv.custom$res_pval_tmp)
      
      ind <- unlist(rv.custom$AnaDiff_indices()$value$ll.indices)
      if (length(ind) > 0 && length(ind) <= nrow(rv.custom$res_pval_tmp)) {
        result <- pushPvalues(
          data = rv.custom$push_pval_data,
          ind = ind,
          command = rv.custom$AnaDiff_indices()$value$ll.widgets.value[[1]]$keep_vs_remove,
          query = rv.custom$AnaDiff_indices()$value$ll.query,
          comparison = rv.custom$comparison,
          dt = rv.custom$pushPval_SummaryDT,
          pushed = rv.custom$pushed
        )
        #browser()
        rv.custom$push_pval_data <- result$data
        #rv.custom$res_AllPairwiseComparisons <- DaparToolshed::HypothesisTest(result$data)
        rv.custom$pushPval_SummaryDT <- result$dt
        rv.custom$pushed <- result$pushed
      } 
    })
    
    #### _content -----
    # Pushed p-values DT (ui)
    output$Finetuning_pushpval_ui <- renderUI({
      req(rv$steps.status["Hypothesistest"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Contrast")
      
      req(rv.custom$pushPval_SummaryDT)
      MagellanNTK::format_DT_ui(ns("dt"))
    })
    
    # Pushed p-values DT (server)
    MagellanNTK::format_DT_server("dt",
                                  dataIn = reactive({rv.custom$pushPval_SummaryDT[, -1]}))
    
    
    ### Cluster - Clustering -----
    #### _sidebar -----
    # Widget - select profile and cluster methods
    output$Finetuning_cluster_param_ui <- renderUI({
      req(rv$steps.status["Hypothesistest"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Cluster")

      widget1 <- selectInput(ns("Finetuning_cluster_protprofile"), "Protein profile method",
                            choices = c("Mean", "Median"),
                            selected = rv.widgets$Finetuning_cluster_protprofile,
                            width = "200px")
      widget2 <- selectInput(ns("Finetuning_cluster_method"), "Clustering method", # Actually, if only 2 conditions the method used will always be the same
                           choices = c("kmeans", "affinityProp", "affinityPropReduced"),
                           selected = rv.widgets$Finetuning_cluster_method,
                           width = "200px")
      
      tagList(
        MagellanNTK::toggleWidget(widget1, rv$steps.enabled['Finetuning']),
        MagellanNTK::toggleWidget(widget2, rv$steps.enabled['Finetuning'])
      )
    })
    
    # Widget - choose number of cluster to make if KNN
    output$Finetuning_cluster_param_kmeans_ui <- renderUI({
      req(rv$steps.status["Hypothesistest"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Cluster")
      req(rv.widgets$Finetuning_cluster_method == "kmeans")
      
      widget <- shinyWidgets::autonumericInput(
        ns("Finetuning_cluster_nbclust"),
        label = "Number of clusters",
        value = isolate(rv.widgets$Finetuning_cluster_nbclust),
        width = "200px",
        minimumValue = 1,
        decimalCharacter = ".",
        decimalPlaces = 0,
        modifyValueOnWheel = TRUE,
        align = "left"
      )
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled['Finetuning'])
    })
    
    #### _content -----
    # All content for cluster scenario
    output$Finetuning_cluster_ui <- renderUI({
      req(rv$steps.status["Hypothesistest"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Cluster")
      
      plotOutput(ns("Finetuning_cluster_plot"))
    })
    
    # Plot - PCA of protein profile and clusters
    output$Finetuning_cluster_plot <- renderPlot({
      req(rv$steps.status["Hypothesistest"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Cluster")
      req(rv.widgets$Finetuning_cluster_protprofile)
      
      clusterFinetuningPlot(data = rv$dataIn,
                            conds = DaparToolshed::design_qf(rv$dataIn)$Condition,
                            profile = rv.widgets$Finetuning_cluster_protprofile,
                            clustersAll = rv.custom$res_clusters)
    })
    
    ### Aggregation - Aggregation -----
    #### _sidebar -----
    output$Finetuning_aggregation_param_ui <- renderUI({
      req(rv$steps.status["Hypothesistest"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Aggregation")
      
      widget1 <- selectInput(ns("Finetuning_aggreg_method"), "p-value agggregation method",
                             choices = c("MinPval", "MaxPval"),
                             selected = rv.widgets$Finetuning_aggreg_method,
                             width = "200px")
      
      MagellanNTK::toggleWidget(widget1, rv$steps.enabled['Finetuning'])
    })
    
    #### _content -----
    output$Finetuning_aggregation_ui <- renderUI({
      req(rv$steps.status["Hypothesistest"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Aggregation")
      
      tagList(plotOutput(ns('Finetuning_aggregation_plot')))
    })
    
    output$Finetuning_aggregation_plot <- renderPlot({
      req(rv$steps.status["Hypothesistest"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Aggregation")
      req(rv.widgets$Finetuning_aggreg_method)
      
      aggregationFinetuningPlot(pval = rv.custom$res_pval_FC_complete$P_Value,
                                method = rv.widgets$Finetuning_aggreg_method)
    })
    
    
    ### btnEvent -----
    observeEvent(req(btnEvents()), ignoreInit = TRUE, ignoreNULL = TRUE, {
      req(grepl('Finetuning', btnEvents()))
      req(rv$dataIn)
      
      if (((rv.widgets$Scenario_choice == "Cluster") && 
           (is.null(rv.widgets$Finetuning_cluster_protprofile) || is.null(rv.widgets$Finetuning_cluster_method) || 
            is.null(rv.widgets$Finetuning_cluster_nbclust) || isTRUE(rv.widgets$Finetuning_cluster_nbclust < 1) ))) {
        shinyjs::info(btnVentsMasg)
        
      } else {
        shiny::withProgress(message = paste0("Performing fine tuning", id), {
          shiny::incProgress(0.5)
          # Perform fine tuning sub-step
          #browser()
          if (rv.widgets$Scenario_choice == "Contrast"){
            result <- fineTuningPeptContrast(history = rv.custom$history,
                                             #pval = rv.custom$res_pval_tmp,
                                             #comparison = rv.widgets$Pairwisecomparison_Comparison,
                                             dt = rv.custom$Pairwisecomparison_pushPval_SummaryDT_comp,
                                             pushed = rv.custom$resAnaDiff$pushed
                                             )
            # Update values
            rv.custom$history <- result$history
            
            rv.custom$res_pval_FC$P_Value <- rv.custom$res_pval_tmp
            
            
          } else if (rv.widgets$Scenario_choice == "Cluster"){
            result <- fineTuningPeptCluster(data = rv$dataIn,
                                            history = rv.custom$history,
                                            method = rv.widgets$Finetuning_cluster_method,
                                            nbclust = rv.widgets$Finetuning_cluster_nbclust,
                                            profile = rv.widgets$Finetuning_cluster_protprofile)
            
            # Update values
            rv.custom$centered_means <- result$centered_means
            rv.custom$res_clusters <- result$res_clusters
            rv.widgets$FDRcontrol_cluster_plot_clust_fixed <- sort_clusters(unique(rv.custom$res_clusters))
            
          } else if (rv.widgets$Scenario_choice == "Aggregation") {
            result <- fineTuningPeptAggregation(history = rv.custom$history,
                                                method = rv.widgets$Finetuning_aggreg_method,
                                                resComp = rv.custom$res_pval_FC)
            
            rv.custom$res_pval_FC <- result$resAgg
            rv.custom$colidx_pvalagg <- result$colidx_pvalagg
          }
          
          rv.custom$history <- result$history
          
          # DO NOT MODIFY THE NEXT THREE LINES
          dataOut$trigger <- MagellanNTK::Timestamp()
          dataOut$value <- NULL
          rv$steps.status["Finetuning"] <- MagellanNTK::stepStatus$VALIDATED
        })
      }
    })
    
    
    ###########################################################################-
    #
    #--------------------------PVALUE CALIBRATION-------------------------------
    #
    ###########################################################################-
    output$Pvaluecalibration <- renderUI({
      shinyjs::useShinyjs()
      
      MagellanNTK::process_layout(session,
        ns = NS(id),
        sidebar = tagList(
          uiOutput(ns('Pvaluecalibration_calibrationMethod_UI')),
          uiOutput(ns("Pvaluecalibration_numericValCalibration_UI")),
          div(
            style = "margin: 10px 0px 15px 20px; font-size: 20px; font-weight: 900;",
            paste0("pi0 = ", round(as.numeric(rv.custom$pi0), digits = 2))
          ),
          div(
            style = "white-space: nowrap;",
            uiOutput(ns("Pvaluecalibration_nBins_UI"))
          )
        ),
        content = tagList(
          fluidRow(
            tags$style(HTML(".cp-container img {margin: 0 !important;}")),
            div(
              class = "cp-container", style = "display: flex; margin-top: 10px; margin-bottom: 125px;",
              imageOutput(ns("calibrationPlotAll")),
              imageOutput(ns("calibrationPlot"))
            ),
            plotly::plotlyOutput(ns("histPValue"))
          )
        )
      )
    })
    
    ### Common to all (Contrast/Cluster/Aggregation) -----
    ### _sidebar -----
    # Widget - calibration method
    output$Pvaluecalibration_calibrationMethod_UI <- renderUI({
      widget <- selectInput(ns("Pvaluecalibration_calibrationMethod"), "Calibration method",
        choices = c("None" = "None", GetCalibMethod()),
        selected = rv.widgets$Pvaluecalibration_calibrationMethod,
        width = "200px"
      )
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled["Pvaluecalibration"])
    })
    
    # Widget - numeric value
    output$Pvaluecalibration_numericValCalibration_UI <- renderUI({
      req(rv.widgets$Pvaluecalibration_calibrationMethod == "numeric value")
      
      # Use the current input value if available; otherwise, use the initial reactive value
      widget_value <- if (!is.null(input$Pvaluecalibration_numericValCalibration)) {
        input$Pvaluecalibration_numericValCalibration
      } else {
        rv.widgets$Pvaluecalibration_numericValCalibration
      }
      
      widget <- shinyWidgets::autonumericInput(
        ns("Pvaluecalibration_numericValCalibration"),
        label = "Proportion of TRUE null hypothesis",
        value = widget_value,
        width = "150px",
        minimumValue = 0,
        maximumValue = 1,
        decimalCharacter = ".",
        decimalPlaces = 2,
        modifyValueOnWheel = FALSE,
        align = "left"
      )
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled["Pvaluecalibration"])
    })
    
    # Update numeric value
    observeEvent(input$Pvaluecalibration_numericValCalibration, {
      rv.widgets$Pvaluecalibration_numericValCalibration <- input$Pvaluecalibration_numericValCalibration
    })
    
    # Debounce the reactive value ONLY for the plot (300ms delay)
    # Makes it so the plot does not flicker if changes too quickly
    debounced_numericVal <- debounce(
      reactive({
        rv.widgets$Pvaluecalibration_numericValCalibration
      }),
      300 # Adjust delay as needed
    )
    
    # Widget - nb bins
    output$Pvaluecalibration_nBins_UI <- renderUI({
      req(rv.custom$res_pval_FC)
      
      widget <- selectInput(
        ns("Pvaluecalibration_nBinsHistpval"),
        "n bins of p-value histogram",
        choices = c(1, seq(from = 10, to = 100, by = 10)),
        selected = rv.widgets$Pvaluecalibration_nBinsHistpval,
        width = "100px"
      )
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled["Pvaluecalibration"])
    })

    ### _content -----
    ###GRAPH ALL
    # Get values for all methods calibration plot
    calibrationAllData <- reactive({
      req(rv$dataIn)
      req(rv.custom$res_pval_FC)
      #req(length(rv.custom$res_pval_FC$logFC) > 0)
      
      getPValueNonPushed(rv.custom$res_pval_FC$P_Value)
    })
    
    # Plot - all methods calibration plot
    output$calibrationPlotAll <- renderImage({
        dat <- unlist(calibrationAllData())
        
        withProgress(message = "", detail = "", value = 0, {
          incProgress(0.5, detail = "Building calibration plots...")
          
          outfile <- tempfile(fileext = ".png")
          # Open the PNG device FIRST
          grDevices::png(outfile, width = 600, height = 500)
          # Run the function while the PNG device is active.
          # wrapperCalibrationPlot() draws into this device.
          ll <- tryCatch(
            catchToList(DaparToolshed::wrapperCalibrationPlot(
              dat,
              "ALL"
            )),
            error = function(e) {
              shinyjs::info(paste("Calibration plot all methods: ", conditionMessage(e)))
              NULL
            }
          )
          # Close the PNG device
          grDevices::dev.off()
          
          # Store warnings
          if (!is.null(ll)) {
            rv.custom$errMsgCalibrationPlot <- ll$warnings[grep("Warning:", ll$warnings)]
          }
          
          list(src = outfile, alt = "Calibration plot")
        })
      },
      deleteFile = TRUE
    )
    
    # Txt if error in all methods calibration plot
    output$errMsgCalibrationPlotAll <- renderUI({
      rv.custom$errMsgCalibrationPlotAll
      req(rv$dataIn)
      req(!is.null(rv.custom$errMsgCalibrationPlotAll))
      
      txt <- NULL
      for (i in seq_along(rv.custom$errMsgCalibrationPlotAll)) {
        txt <- paste(txt, "errMsgCalibrationPlotAll:",
                     rv.custom$errMsgCalibrationPlotAll[i], "<br>",
                     sep = ""
        )
      }
      
      div(
        id = ns("div_errMsgCalibrationPlotAll"),
        HTML(txt), style = "color:red"
      )
    })

    ###GRAPH METHOD CONTENT
    # Get values for selected method calibration plot
    calibrationData <- reactive({
      req(rv$dataIn)
      req(rv.custom$res_pval_FC)
      #req(length(rv.custom$res_pval_FC$logFC) > 0)
      
      pval <- getPValueNonPushed(rv.custom$res_pval_FC$P_Value)
      
      calibration_value <- get_calibration_method(
        rv.widgets$Pvaluecalibration_calibrationMethod,
        debounced_numericVal()
      )
      
      list(pval = pval, calibration_value = calibration_value)
    })
    
    # Plot - selected method calibration plot
    output$calibrationPlot <- renderImage({
        dat <- calibrationData()
        
        withProgress(message = "", detail = "", value = 0, {
          incProgress(0.5, detail = "Building calibration plots...")
          
          outfile <- tempfile(fileext = ".png")
          # Open the PNG device FIRST
          grDevices::png(outfile, width = 600, height = 500)
          # Run the function while the PNG device is active.
          # wrapperCalibrationPlot() draws into this device.
          ll <- tryCatch(
            catchToList(
              DaparToolshed::wrapperCalibrationPlot(
                dat$pval,
                dat$calibration_value
              )
            ),
            error = function(e) {
              shinyjs::info(paste("Calibration plot:", conditionMessage(e)))
              NULL
            }
          )
          # Close the PNG device
          grDevices::dev.off()
          
          # Store pi0 AFTER the calculation
          if (!is.null(ll) && !is.null(ll$value) && !is.null(ll$value$pi0)) {
            rv.custom$pi0 <- ll$value$pi0
          }
          # Store warnings
          if (!is.null(ll)) {
            rv.custom$errMsgCalibrationPlot <- ll$warnings[grep("Warning:", ll$warnings)]
          }
          
          list(src = outfile, alt = "Calibration plot")
        })
      },
      deleteFile = TRUE
    )
    
    # Txt if error in selected method calibration plot
    output$errMsgCalibrationPlot <- renderUI({
      req(rv.custom$errMsgCalibrationPlot)
      req(rv$dataIn)
      
      txt <- NULL
      
      for (i in seq_along(rv.custom$errMsgCalibrationPlot)) {
        txt <- paste(txt, "errMsgCalibrationPlot: ",
                     rv.custom$errMsgCalibrationPlot[i], "<br>",
                     sep = ""
        )
      }
      
      div(
        id = ns("div_errMsgCalibrationPlot"),
        HTML(txt), style = "color:red"
      )
    })
    
    ###GRAPH HISTO
    # Plot - histogram
    output$histPValue <- plotly::renderPlotly({
      req(rv.custom$res_pval_FC)
      req(rv.custom$pi0)
      req(rv.widgets$Pvaluecalibration_nBinsHistpval)
      
      DaparToolshed::histPValue_HC(getPValueNonPushed(rv.custom$res_pval_FC$P_Value),
                                   bins = as.numeric(rv.widgets$Pvaluecalibration_nBinsHistpval),
                                   pi0 = rv.custom$pi0
      )
    })
    
    ### btnEvent -----
    observeEvent(req(btnEvents()), ignoreInit = TRUE, ignoreNULL = TRUE, {
      req(grepl('Pvaluecalibration', btnEvents()))
      req(rv$dataIn)
      
      if (is.null(rv.widgets$Pvaluecalibration_calibrationMethod)) {
        shinyjs::info(btnVentsMasg)
        
      } else {
        shiny::withProgress(message = paste0("Performing p-value calbration", id), {
          shiny::incProgress(0.5)
          # Get calibration method
          rv.custom$GetCalibrationMethod <- get_calibration_method(
            calibration_method = rv.widgets$Pvaluecalibration_calibrationMethod,
            numeric_value = rv.widgets$Pvaluecalibration_numericValCalibration
          )
          
          # Perform p-value calibration sub-step
          result <- pvalCalibrationPept(
            history = rv.custom$history,
            calibmet = rv.custom$GetCalibrationMethod,
            pi0 = rv.custom$pi0,
            h1concent = rv.custom$calibrationRes$h1.concentration,
            unifunder = rv.custom$calibrationRes$unif.under
          )
          rv.custom$history <- result$history
          
          # DO NOT MODIFY THE NEXT THREE LINES
          dataOut$trigger <- MagellanNTK::Timestamp()
          dataOut$value <- NULL
          rv$steps.status["Pvaluecalibration"] <- MagellanNTK::stepStatus$VALIDATED
        })
      }
    })
    
    
    ###########################################################################-
    #
    #-----------------------------FDR CONTROL-----------------------------------
    #
    ###########################################################################-
    output$FDRcontrol <- renderUI({
      shinyjs::useShinyjs()
      
      MagellanNTK::process_layout(session,
        ns = NS(id),
        sidebar = tagList(
          uiOutput(ns('FDRcontrol_widgets_ui')),
          uiOutput(ns('FDRcontrol_widgets_contrast_ui'))
        ),
        content = tagList(
          uiOutput(ns('FDRcontrol_plot_contrast_ui')),
          uiOutput(ns('FDRcontrol_plot_cluster_ui')),
          uiOutput(ns('FDRcontrol_plot_aggreg_ui')),
          
          downloadButton(ns("FDRcontrol_download_SelectedItems_UI"),
                         "Selected final results (Excel file)", class = "btn-info"),
          DT::DTOutput(ns("FDR_selectedItems_UI")),
          br()
        )
      )
    })
    
    ### Contrast - Volcano plot -----
    # output$FDRcontrol_widgets_contrast_ui <- renderUI({
    #   req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
    #   req(rv.widgets$Hypothesistest_contrastchoice == "Stacked")
    #   
    #   widget <- selectInput(ns("FDRcontrol_volcanocontrast"), "Select contrast",
    #                         choices = rv.custom$Scenario_constratnames,
    #                         selected = rv.widgets$FDRcontrol_volcanocontrast,
    #                         width = "200px")
    #   
    #   MagellanNTK::toggleWidget(widget, rv$steps.enabled["FDRcontrol"])
    # })
    
    output$FDRcontrol_plot_contrast_ui <- renderUI({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Contrast")
      
      widget <- div(
        style = "display: flex; gap: 20px;",
        mod_volcanoplot_ui(ns("FDR_volcano")),
        div(uiOutput(ns("FDR_nbSelectedItems_ui")),
            br(),
            uiOutput(ns("FDRcontrol_tooltipInfo_UI")))
        )
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled["FDRcontrol"])
    })
    
    Prostar2::mod_volcanoplot_server(
      id = "FDR_volcano",
      dataIn = reactive({rv.custom$push_pval_data}), 
      comparison = reactive({rv.custom$names_condition}),
      group = reactive({rv.custom$cond}),
      thlogfc = reactive({rv.widgets$Hypothesistest_thlogFC}),
      thpval = reactive({rv.custom$FDRcontrol_thpval}),
      tooltip = reactive({rv.custom$FDRcontrol_tooltipInfo}), 
      remoteReset = reactive({remoteReset()}),
      is.enabled = reactive({rv$steps.enabled["FDRcontrol"]})
    )
    
    ### Cluster - Plot -----
    # All content for cluster scenario
    output$FDRcontrol_plot_cluster_ui <- renderUI({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Cluster")
      req(Pval_table()$isDifferential)
      
      tagList(
        fluidRow(
          column(width = 8,
            if(rv.widgets$FDRcontrol_cluster_plot_type == "Fixed"){
              plotOutput(ns('FDRcontrol_plot_cluster_plot_mult'))
            } else {
              plotly::plotlyOutput(ns("FDRcontrol_plot_cluster_plot_unique"))
            }),
          column(width = 4,
            tagList(uiOutput(ns('FDRcontrol_plot_cluster_param')),
                    uiOutput(ns("FDR_nbSelectedItems_ui")),
                    br(),
                    uiOutput(ns("FDRcontrol_tooltipInfo_UI")))
            )
        )
      )
    })
    
    # Widget - Plot choice
    output$FDRcontrol_plot_cluster_param <- renderUI({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Cluster")
      
      cl <- sort_clusters(unique(rv.custom$res_clusters))
      
      widget1 <- radioButtons(ns("FDRcontrol_cluster_plot_type"), 
                              "Type of graph",
                              choices = c("Fixed", "Interactive"),
                              selected = rv.widgets$FDRcontrol_cluster_plot_type)
      widget2 <- selectInput(ns("FDRcontrol_cluster_plot_clust"), 
                             "Cluster to plot",
                             choices = cl,
                             selected = rv.widgets$FDRcontrol_cluster_plot_clust,
                             width = "200px")
      widget3 <- selectInput(ns("FDRcontrol_cluster_plot_clust_fixed"), 
                             "Cluster to plot",
                             choices = cl,
                             selected = rv.widgets$FDRcontrol_cluster_plot_clust_fixed,
                             width = "200px",
                             multiple = TRUE)
      
      tagList(
        MagellanNTK::toggleWidget(widget1, rv$steps.enabled['FDRcontrol']),
        if (rv.widgets$FDRcontrol_cluster_plot_type == "Interactive"){
          MagellanNTK::toggleWidget(widget2, rv$steps.enabled['FDRcontrol'])
        } else {
          MagellanNTK::toggleWidget(widget3, rv$steps.enabled['FDRcontrol'])
        }
      )
    })
    
    # Plot - Cluster fixed graph
    output$FDRcontrol_plot_cluster_plot_mult <- renderPlot({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Cluster")
      req(Pval_table()$isDifferential)
      
      clusterFixedPlot(pval_table = Pval_table(),
                       centered_means = rv.custom$centered_means,
                       clustersAll = rv.custom$res_clusters,
                       clustSelect = rv.widgets$FDRcontrol_cluster_plot_clust_fixed)
    })
    
    # Plot - Cluster interactive graph
    output$FDRcontrol_plot_cluster_plot_unique <- plotly::renderPlotly({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Cluster")
      req(Pval_table()$isDifferential)

      clusterInteractivePlot(pval_table = Pval_table(),
                             centered_means = rv.custom$centered_means,
                             clustersAll = rv.custom$res_clusters,
                             clustSelect = rv.widgets$FDRcontrol_cluster_plot_clust)
    })
    
    ### Aggregation - Plot -----
    # All content for aggregation scenario
    output$FDRcontrol_plot_aggreg_ui <- renderUI({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Aggregation")
      
      tagList(
        fluidRow(
                 column(width = 8,
                        if(rv.widgets$FDRcontrol_aggreg_plot_type == "Fixed"){
                          plotOutput(ns('FDRcontrol_plot_aggreg_plot_volcano_base'), height = "600px")
                        } else {
                          plotly::plotlyOutput(ns("FDRcontrol_plot_aggreg_plot_volcano_highchart"), height = "600px")
                        }),
                 column(width = 4,
                        uiOutput(ns("FDR_nbSelectedItems_ui")),
                        br(),
                        uiOutput(ns("FDRcontrol_plot_aggreg_param")),
                        br(),
                        uiOutput(ns("FDRcontrol_tooltipInfo_UI")))
        ))
    })
    
    output$FDRcontrol_plot_aggreg_param <- renderUI({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Aggregation")
      
      widget1 <- radioButtons(ns("FDRcontrol_aggreg_plot_type"), 
                              "Type of graph",
                              choices = c("Fixed", "Interactive"),
                              selected = rv.widgets$FDRcontrol_aggreg_plot_type)
      
      widget2 <- selectInput(ns("FDRcontrol_aggreg_plot_rep"), 
                             "Representation",
                             choices = c("Associated FC", "FC interval", "Ellipse"),
                             selected = rv.widgets$FDRcontrol_aggreg_plot_rep,
                             width = "200px")
      
      tagList(
        MagellanNTK::toggleWidget(widget1, rv$steps.enabled['FDRcontrol']),
        MagellanNTK::toggleWidget(widget2, rv$steps.enabled['FDRcontrol'])
      )
    })
    
    output$FDRcontrol_plot_aggreg_plot_volcano_highchart <- plotly::renderPlotly({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Aggregation")
      req(rv.widgets$FDRcontrol_aggreg_plot_type == "Interactive")
      
      withProgress(message = "", detail = "", value = 0, {
        incProgress(0.5, detail = "Making plot")
        aggregationInteractivePlot(resComp = rv.custom$res_pval_FC_complete,
                                   resAgg = rv.custom$res_pval_FC,
                                   idxPval = rv.custom$colidx_pvalagg,
                                   thpval = rv.custom$FDRcontrol_thpval,
                                   method = rv.widgets$Finetuning_aggreg_method, 
                                   logFCrep = rv.widgets$FDRcontrol_aggreg_plot_rep)
      })
    })
    
    output$FDRcontrol_plot_aggreg_plot_volcano_base <- renderPlot({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Scenario_choice == "Aggregation")
      req(rv.widgets$FDRcontrol_aggreg_plot_type == "Fixed")
      
      aggregationFixedPlot(resComp = rv.custom$res_pval_FC_complete,
                           resAgg = rv.custom$res_pval_FC,
                           idxPval = rv.custom$colidx_pvalagg,
                           thpval = rv.custom$FDRcontrol_thpval,
                           method = rv.widgets$Finetuning_aggreg_method,
                           logFCrep = rv.widgets$FDRcontrol_aggreg_plot_rep)
    })
    
    ### Common to all (Contrast/Cluster/Aggregation) -----
    ### FDR -----
    #### _sidebar -----
    output$FDRcontrol_widgets_ui <- renderUI({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      
      widget <- tags$div(
        mod_set_pval_threshold_ui(ns("FDRcontrol_signifthreshold")),
        uiOutput(ns('showFDR_UI')),
        tags$hr(),
        uiOutput(ns('FDR_showHideDT_UI')),
        uiOutput(ns('FDRcontrol_viewAdjPval_UI')))
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled["FDRcontrol"])
    })
    
    # set p-value (server)
    logpval <- Prostar2::mod_set_pval_threshold_server(id = "FDRcontrol_signifthreshold",
                                                       pval_init = reactive({10^(-rv.custom$FDRcontrol_thpval)}),
                                                       remoteReset = reactive({remoteReset()}),
                                                       is.enabled = reactive({rv$steps.enabled["FDRcontrol"]}))
    
    # Update FDR when p-value threshold changes
    observeEvent(logpval(), {
      req(logpval())
      
      rv.custom$FDRcontrol_thpval <- as.numeric(gsub(",", ".", logpval(), fixed = TRUE))
      
      txt <- fdr_warning_text(
        Get_FDR(),
        Get_Nb_Significant()
      )
      
      if (!is.null(txt)) {
        MagellanNTK::mod_errorModal_server(
          "warn_FDR",
          title = "Warning",
          text = txt
        )
      }
    })

    # Txt FDR
    output$showFDR_UI <- renderUI({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      
      fdr <- Get_FDR()
      req(fdr)
      txt <- "FDR = NA"
      if (!is.infinite(fdr)) {
        txt <- paste0("FDR = ", round(100 * fdr, digits = 2), " %")
      }
      div(
        style = "margin: 15px 0px 15px 20px; font-size: 20px; font-weight: 900;",
        txt
      )
    })
    
    # Widget - show DT
    output$FDR_showHideDT_UI <- renderUI({
      widget <- checkboxInput(
        ns("FDRcontrol_showtable"),
        "Show table",
        value = FALSE
      )
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled["FDRcontrol"])
    })
    
    # Widget - view adjusted p-values
    output$FDRcontrol_viewAdjPval_UI <- renderUI({
      req(!is.null(rv.widgets$FDRcontrol_showtable))
      
      widget <- div(
        style = "margin-left: 10px; margin-top: -20px;",
        checkboxInput(ns("FDRcontrol_viewAdjPval"),
                      span(
                        style = "font-weight: 100 !important;",
                        "View adjusted p-value"
                      ),
                      value = rv.widgets$FDRcontrol_viewAdjPval
        )
      )
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled["FDRcontrol"] && rv.widgets$FDRcontrol_showtable)
    })
    
    
    #### _content -----
    # Widget - Tooltip selection
    output$FDRcontrol_tooltipInfo_UI <- renderUI({
      req(rv$dataIn)
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      
      widget <- tagList(
        selectInput(ns("FDRcontrol_tooltipInfo"),
                    label = "Tooltip",
                    choices = rv.custom$rowdatacolname,
                    selected = rv.widgets$FDRcontrol_tooltipInfo,
                    multiple = TRUE,
                    selectize = FALSE,
                    width = "300px", 
                    size = 5),
        actionButton(ns("Pairwisecomparison_validTooltipInfo"),  "Validate tooltip choice", 
                     class = "btn-info")
      )
      
      MagellanNTK::toggleWidget(widget, rv$steps.enabled["FDRcontrol"])
    })
    
    observeEvent(input$Pairwisecomparison_validTooltipInfo, {
      rv.custom$FDRcontrol_tooltipInfo <- rv.widgets$FDRcontrol_tooltipInfo
    })
    
    # Txt info selected proteins
    output$FDR_nbSelectedItems_ui <- renderUI({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.custom$thpval)
      req(rv$dataIn)
      req(Pval_table())
      
      if (rv.widgets$Scenario_choice == "Contrast"){
        datatmp <- rv.custom$push_pval_data
        pushed <- rv.custom$resAnaDiff$pushed
      } else {
        datatmp <- rv$dataIn[[length(rv$dataIn)]]
        pushed <- 0
      }
      
      box_selected_items(data = datatmp,
                         pval_table = Pval_table(),
                         thpval = rv.custom$FDRcontrol_thpval,
                         thlogfc = rv.widgets$Hypothesistest_thlogFC,
                         pushed = pushed)
    })
    
    # Button download DT
    output$FDRcontrol_download_SelectedItems_UI <- downloadHandler(
      
      filename = function() {paste0("anaDiff_", rv.custom$comparison, ".xlsx")},
      content = function(fname) {
        wb <- build_pairwise_comparison_workbook(
          pval_table = Pval_table(),
          comparison = rv.custom$comparison
        )
        openxlsx::saveWorkbook(wb, file = fname, overwrite = TRUE)
      }
    )
    
    # Table DT
    output$FDR_selectedItems_UI <- DT::renderDT({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$FDRcontrol_showtable)
      
      makeDTselectedProt(
        pval_table = Pval_table(),
        view_adj = rv.widgets$FDRcontrol_viewAdjPval,
        comparison = rv.custom$comparison
      )
    })
    
    # Compute FDR
    Get_FDR <- reactive({
      req(rv.custom$FDRcontrol_thpval)
      req(rv.widgets$Hypothesistest_thlogFC)
      req(Pval_table())
      
      compute_fdr(
        pval_table = Pval_table(),
        thpval = rv.custom$FDRcontrol_thpval,
        thlogfc = rv.widgets$Hypothesistest_thlogFC
      )
    })
    
    # Get number of significant proteins
    Get_Nb_Significant <- reactive({
      count_significant(
        Pval_table(),
        rv.custom$comparison
      )
    })
    
    # Create DT
    Pval_table <- reactive({
      req(rv$steps.status["Pvaluecalibration"] == MagellanNTK::stepStatus$VALIDATED)
      req(rv$steps.status["Save"] != MagellanNTK::stepStatus$VALIDATED)
      req(rv.widgets$Hypothesistest_thlogFC)
      req(rv.custom$FDRcontrol_thpval)
      req(rv$dataIn)
      req(rv.custom$GetCalibrationMethod)
      
      build_pval_table_pept(
        data = rv$dataIn[[length(rv$dataIn)]],
        pvalfc = rv.custom$res_pval_FC,
        pvalfcComp = rv.custom$res_pval_FC_complete,
        scenario = rv.widgets$Scenario_choice,
        contrasttype = rv.widgets$Hypothesistest_contrastchoice,
        contrastList = rv.custom$contrast_list,
        comparison = rv.custom$comparison,
        thlogfc = rv.widgets$Hypothesistest_thlogFC,
        thpval = rv.custom$FDRcontrol_thpval,
        calibration_method = rv.custom$GetCalibrationMethod,
        tooltip_info = rv.custom$FDRcontrol_tooltipInfo
      )
    })
    
    ### btnEvent -----
    observeEvent(req(btnEvents()), ignoreInit = TRUE, ignoreNULL = TRUE, {
      req(grepl('FDRcontrol', btnEvents()))
      req(rv$dataIn)
      
      if (is.null(rv$dataIn)) {
        shinyjs::info(btnVentsMasg)
        
      } else {
        shiny::withProgress(message = paste0("Performing fine tuning", id), {
          shiny::incProgress(0.5)
                    
          if (rv.widgets$Scenario_choice == "Contrast"){
            if (rv.widgets$Hypothesistest_contrastchoice == "Stacked"){
              pvaltable <- Pval_table()
              id <- pvaltable$id
              names(id) <- rownames(pvaltable)
              listpvaltable <- split(pvaltable,pvaltable$Contrast)
              listpvaltable <- lapply(names(listpvaltable), function(contrastname) {
                tmp <- listpvaltable[[contrastname]]
                colnames(tmp) <- gsub("stacked", contrastname, colnames(tmp))
                tmp$Contrast <- NULL
                tmp$id <- NULL
                tmp
              })
              pvaltable <- do.call(cbind, listpvaltable)
              pvaltable <- cbind(id[seq_len(nrow(pvaltable))], pvaltable)
              
              DaparToolshed::DifferentialAnalysis(rv$dataIn[[length(rv$dataIn)]]) <- pvaltable
              
            } else if (rv.widgets$Hypothesistest_contrastchoice %in% c("Unique_OvO", "Unique_OvA")){
              DaparToolshed::DifferentialAnalysis(rv$dataIn[[length(rv$dataIn)]]) <- Pval_table()
            }
            rv.custom$history <- Prostar2::Add2History(rv.custom$history, 'DifferentialAnalysis', 'FDRcontrol', 'FDR_Threshold', rv.custom$FDRcontrol_thpval)
            
          } else if (rv.widgets$Scenario_choice == "Cluster"){
            res <- FDRPeptCluster(data = rv$dataIn,
                                  history = rv.custom$history,
                                  pvalTable = Pval_table(),
                                  cluster = rv.custom$res_clusters,
                                  thpval = rv.custom$FDRcontrol_thpval)
            
          } else if (rv.widgets$Scenario_choice == "Aggregation"){
            res <- FDRPeptAggregation(data = rv$dataIn,
                                      history = rv.custom$history,
                                      pvalTable = Pval_table(),
                                      resComp = rv.custom$res_pval_FC_complete,
                                      thpval = rv.custom$FDRcontrol_thpval)
          }
          
          rv$dataIn <- res$data
          rv.custom$history <- res$history
          
          dataOut$trigger <- MagellanNTK::Timestamp()
          dataOut$value <- NULL
          rv$steps.status["FDRcontrol"] <- MagellanNTK::stepStatus$VALIDATED
        })
      }
    })
    
    ###########################################################################-
    #
    #-------------------------------------SAVE----------------------------------
    #
    ###########################################################################-
    output$Save <- renderUI({
      MagellanNTK::process_layout(session,
        ns = NS(id),
        sidebar = tagList(),
        content = tagList(
          uiOutput(ns("save_txt")),
          uiOutput(ns("dl_ui"))
        )
      )
    })
    
    #### _content -----
    # Save text (before saving)
    output$save_txt <- renderUI({
      req(rv$steps.status["Save"] != MagellanNTK::stepStatus$VALIDATED)
      req(config@mode == "process")
      
      save_txt_ui()
    })
    
    # Download (ui) (after saving)
    output$dl_ui <- renderUI({
      req(rv$steps.status["Save"] == MagellanNTK::stepStatus$VALIDATED)
      req(config@mode == "process")
      
      Prostar2::download_dataset_ui(ns(paste0(id, "_createQuickLink")))
    })
    
    ### btnEvent -----
    observeEvent(req(btnEvents()), ignoreInit = TRUE, ignoreNULL = TRUE, {
      req(grepl('Save', btnEvents()))
      
      if (isTRUE(all.equal(SummarizedExperiment::assays(rv$dataIn), SummarizedExperiment::assays(dataIn()))))
        shinyjs::info(btnVentsMasg)
      else {
        shiny::withProgress(message = paste0("Saving process", id), {
          shiny::incProgress(0.5)
          # Do some stuff
          rv$dataIn <- prepareQFsave(
            data = rv$dataIn,
            history = rv.custom$history,
            namePipeline = 'PipelinePeptide'
          )

          # DO NOT MODIFY THE NEXT THREE LINES
          dataOut$trigger <- MagellanNTK::Timestamp()
          dataOut$value <- rv$dataIn
          rv$steps.status['Save'] <- MagellanNTK::stepStatus$VALIDATED
          #browser()
          # Download (server)
          Prostar2::download_dataset_server(paste0(id, '_createQuickLink'), dataIn = reactive({dataOut$value}))
          shiny::incProgress(1)
        })
      }
    })
    
    ####### _END_ -----
    
    # DO NOT MODIFY THIS LINE
    eval(parse(text = MagellanNTK::Module_Return_Func()))
  })
}
