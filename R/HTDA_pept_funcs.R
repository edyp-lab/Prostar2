#' @title Scenario info
#'
#' @description Provides UI for information about the different scenarios
#'
#' @return The UI for the scenario information
#'
#' @examples
#' scenarioInfos()
#'
#' @export
#'
scenarioInfos <- function() {
  tagList(
    h2("Scenario choices"),
    fluidRow(
      column(4, div(class = "option-card", div(
        class = "option-panel",
        h4("Contrast", class = "option-title"),
        p("Test conditions to compute the contrasts. If 'Stacked' is selected in the Fold-change step, p-values from all contrasts are stacked together so as to make only a single FDR control."),
        p(strong("Steps:")),
        tags$ul(
          tags$li("Choose the fold-change threshold and contrast (either a single contrast or all contrasts stacked)"),
          tags$li("Push p-value"),
          tags$li("Perform p-value calibration"),
          tags$li("Apply FDR control")
        ),
        p(strong("When to use:")),
        tags$ul(
          tags$li(
            "When comparing multiple conditions",
            tags$ul(
              tags$li("If interested in a single contrast = Unique"),
              tags$li("If interested in all contrasts = Stacked")
            )
          )
        )
      ))),
      column(4, div(class = "option-card", div(
        class = "option-panel",
        h4("Cluster", class = "option-title"),
        p("Make a single omnibus test. In parallel, create of profile for each protein and cluster these profiles. This scenario focus more on the global trend of each protein."),
        p(strong("Steps:")),
        tags$ul(
          tags$li("Choose the method to create the protein profile and the clustering method"),
          tags$li("Perform p-value calibration"),
          tags$li("Apply FDR control")
        ),
        p(strong("When to use:")),
        tags$ul(
          tags$li("Conditions corresponds to a time-course"),
          tags$li("...")
        )
      ))),
      column(4, div(class = "option-card", div(
        class = "option-panel",
        h4("Aggregation", class = "option-title"),
        p("Test conditions to compute the contrasts. The resulting p-values are then aggregated into a single set."),
        p(strong("Steps:")),
        tags$ul(
          tags$li("Choose the p-value aggregation method"),
          tags$li("Perform p-value calibration"),
          tags$li("Apply FDR control")
        ),
        p(strong("When to use:")),
        tags$ul(
          tags$li("If there is more than 2 conditions"),
          tags$li("...")
        )
      )))
    ),
    tags$style(HTML(".option-card {
                            padding-right: 20px;
                            margin-bottom: 10px;
                            }

                            .option-panel {
                            background: #ffffff;
                            border: 1px solid #dddddd;
                            border-radius: 6px;
                            padding: 18px;
                            box-shadow: 0 2px 6px rgba(0,0,0,0.08);
                            }

                            .option-title {
                            margin-bottom: 12px;
                            font-weight: 600;
                            text-align: center;
                            }"))
  )
}


#' @title PipelinePeptide scenario sub-step
#'
#' @description Do what has to be done at the end of the scenario sub-step
#' of the PipelinePeptide
#'
#' @param data A `QFeatures`
#' @param scenario A `character(1)`, the chosen scenario. Either `Contrast`,
#' `Cluster` or `Aggregation`
#' @param method A `character(1)`, the chosen method. Either `ttests`, `ANOVA` 
#' or `Limma`
#' @param history The history
#'
#' @return A list containing the history and necessary values
#'
#' @examples
#' NULL
#'
#' @export
#'
scenarioPept <- function(data,
                         scenario,
                         method,
                         history) {
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class QFeatures")
  }

  scenario <- match.arg(scenario, c("Contrast", "Cluster", "Aggregation"))
  method <- match.arg(method, c("ANOVA", "Limma"))

  if (is.null(history)) {
    history <- MagellanNTK::InitializeHistory()
  }

  res_pval_FC_stacked <- NULL
  constratnames <- NULL
  clusters <- NULL
  res_pval_FC_complete <- NULL

  # For Contrast
  if (scenario == "Contrast") {
    if (method == "ANOVA") {
      anova.models <- DaparToolshed::applyAnovasOnProteins(data, length(data))
      res_pval_FC <- DaparToolshed::testAnovaModels(anova.models, test = "TukeyNoMTC")
    } else if (method == "Limma") {
      res_pval_FC <- DaparToolshed::limmaCompleteTest(SummarizedExperiment::assay(data[[length(data)]]), DaparToolshed::design_qf(data), comp.type = "OnevsOne")
    }

    res_pval_FC_stacked$logFC <- data.frame(cond1_vs_cond2_logFC = unlist(res_pval_FC$logFC, use.names = FALSE))
    res_pval_FC_stacked$P_Value <- data.frame(cond1_vs_cond2_pval = unlist(res_pval_FC$P_Value, use.names = FALSE))
    constratnames <- sub("_logFC$", "", colnames(res_pval_FC$logFC))

    # For Cluster
  } else if (scenario == "Cluster") {
    if (method == "ANOVA") {
      anova.models <- DaparToolshed::applyAnovasOnProteins(data, length(data))
      res_pval_FC <- DaparToolshed::testAnovaModels(anova.models, test = "Omnibus")
    } else if (method == "Limma") {
      res_pval_FC <- DaparToolshed::limmaCompleteTest(SummarizedExperiment::assay(data[[length(data)]]), DaparToolshed::design_qf(data), comp.type = "anova1way")
    }

    clusters <- rep("-", nrow(data[[length(data)]]))

    # For Aggregation
  } else if (scenario == "Aggregation") {
    if (method == "ANOVA") {
      anova.models <- DaparToolshed::applyAnovasOnProteins(data, length(data))
      res_pval_FC <- DaparToolshed::testAnovaModels(anova.models, test = "TukeyNoMTC")
    } else if (method == "Limma") {
      res_pval_FC <- DaparToolshed::limmaCompleteTest(SummarizedExperiment::assay(data[[length(data)]]), DaparToolshed::design_qf(data), comp.type = "OnevsOne")
    }
  }

  history <- Prostar2::Add2History(history, "DifferentialAnalysis", "Scenario", "Scenario", scenario)
  history <- Prostar2::Add2History(history, "DifferentialAnalysis", "Scenario", "Method", method)

  return(list(
    history = history,
    res_pval_FC = res_pval_FC,
    res_pval_FC_stacked = res_pval_FC_stacked,
    constratnames = constratnames,
    clusters = clusters,
    res_pval_FC_complete = res_pval_FC
  ))
}


#' @title Select columns from rowData
#'
#' @description Select columns from rowData that are not a data.frame or matrix
#'
#' @param se A `SummarizedExperiment`
#'
#' @return A `character()` with the columns names
#'
#' @examples
#' data(subR25pept, package = "DaparToolshed")
#' plainRowDataCols(subR25pept[[length(subR25pept)]])
#'
#' @export
#'
plainRowDataCols <- function(se) {
  rd <- SummarizedExperiment::rowData(se)
  is_complex <- vapply(rd, function(x) {
    is.matrix(x) || is.data.frame(x) || inherits(x, "DataFrame")
  }, logical(1))
  return(names(rd)[!is_complex])
}

#' @title xxx
#'
#' @description xxx
#'
#' @param se A `SummarizedExperiment`
#' @param conditions A `character()`, vector of conditions
#' @param contrastnames A `character()`, names of contrasts
#'
#' @return A list
#'
#' @examples
#' NULL
#'
#' @export
#'
stackContrasts <- function(se, conditions, contrastnames) {
  n_max <- max(table(conditions))
  assay_mat <- SummarizedExperiment::assay(se)
  qmeta <- SummarizedExperiment::rowData(se)$qMetacell

  pad <- function(x, idx) {
    x <- x[, idx, drop = FALSE]
    n_missing <- n_max - ncol(x)
    if (n_missing > 0) x <- cbind(x, matrix(NA, nrow(x), n_missing))
    x
  }

  per_contrast <- lapply(stats::setNames(contrastnames, contrastnames), function(cn) {
    conds <- strsplit(cn, "_vs_", fixed = TRUE)[[1]]
    a <- do.call(cbind, lapply(conds, function(k) pad(assay_mat, which(conditions == k))))
    m <- do.call(cbind, lapply(conds, function(k) pad(qmeta, which(conditions == k))))
    colnames(a) <- paste0("c", rep(seq_len(2), each = n_max), "_", rep(seq_len(n_max), times = 2))
    colnames(m) <- paste0("metacell_", colnames(a))
    list(assay = a, meta = m)
  })

  return(list(
    assay = do.call(rbind, lapply(per_contrast, `[[`, "assay")),
    meta = do.call(rbind, lapply(per_contrast, `[[`, "meta")),
    n_max = n_max
  ))
}


#' @title Swap conditions logFC
#'
#' @description Swap conditions for logFC plot
#'
#' @param logFC A `data.frame`, contains all logFC
#' @param contrastSwap A `character(1)`, the name of the condition to swap
#' @param contrastList A `vector`, contrast associated to each logFC
#'
#' @return A `list` containing the new contrast list and the logFC
#'
#' @examples
#' NULL
#'
#' @export
#'
swapConditionsStacked <- function(logFC, 
                                  contrastSwap, 
                                  contrastList) {
  idx <- which(contrastList == contrastSwap)
  
  logFC[idx, 1] <- -logFC[idx, 1]
  
  return(list(values = logFC))
}


#' @title Make test
#'
#' @description Make statistical test
#'
#' @param data A `QFeatures`
#' @param method A `character(1)`, the chosen method. Either `ttests`, `ANOVA` 
#' or `Limma`
#' @param design A `character(1)`, the type of contrast. Must choose between : 
#' `"OnevsOne"` and `"OnevsAll"`
#' @param ttest_type A `character(1)`, the type of t-test. Must choose between : 
#' `"Student"` and `"Welch"`
#' @param testANOVA A `character(1)`, the type of ANOVA test. Must choose 
#' between : `"TukeyNoMTC"` and `"Omnibus"`
#'
#' @return Result of test
#'
#' @examples
#' NULL
#'
#' @export
#'
makeTest <- function(data,
                     method = c("Limma", "ttests", "ANOVA"), 
                     design = c("OnevsOne", "OnevsAll", "anova1way"),
                     ttest_type = c("Student", "Welch"),
                     testANOVA = c("TukeyNoMTC", "Omnibus")){
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class QFeatures")
  }
  method <- match.arg(method)
  design <- match.arg(design)
  ttest_type <- match.arg(ttest_type)
  testANOVA <- match.arg(testANOVA)
  
  AllPairwiseComp <- tryCatch({
    switch(method,
           Limma = {
             DaparToolshed::limmaCompleteTest(
               qData = SummarizedExperiment::assay(data[[length(data)]]),
               sTab = DaparToolshed::design_qf(data),
               comp.type = design
             )
           },
           ttests = {
             DaparToolshed::compute_t_tests(
               obj = data,
               i = length(data),
               contrast = design,
               type = ttest_type
             )
           },
           ANOVA = {
             anova.models <- DaparToolshed::applyAnovasOnProteins(data, length(data))
             DaparToolshed::testAnovaModels(anova.models, test = testANOVA)
           }
    )
  },
  warning = function(w) {
    msg <- w
    message <- w$message
    return(NULL)
  },
  error = function(e) {
    message <- e$message
    return(NULL)
  },
  finally = {
    # cleanup-code
  }
  )
  
  return(AllPairwiseComp)
}


#' @title PipelinePeptide hypothesis test sub-step for Contrast
#'
#' @description Do what has to be done at the end of the hypothesis test 
#' sub-step of the PipelinePeptide for the Contrast scenario
#'
#' @param data A `QFeatures`
#' @param history The history
#' @param method A `character(1)`, the chosen method. Either `ttests`, `ANOVA` 
#' or `Limma`
#' @param ttest_type A `character(1)`, the type of t-test. Must choose between : 
#' `"Student"` and `"Welch"`
#' @param contrastchoice A `character(1)`, either `"Stacked"`, `"Unique_OvO"` 
#' or `"Unique_OvA"`
#' @param thlogFC A `numeric(1)`, threshold for log fold change
#' @param uniquechoice A `character(1)`, contrast name
#' @param swap A `logical()` with the same length as the number of contrasts
#'
#' @return A list containing the history and necessary values
#'
#' @examples
#' NULL
#'
#' @export
#'
hypothesisTestPeptContrast <- function(data,
                                       history,
                                       method = c("Limma", "ttests", "ANOVA"),
                                       ttest_type = c("Student", "Welch"),
                                       contrastchoice = c("Stacked", "Unique_OvO", "Unique_OvA"),
                                       thlogFC,
                                       uniquechoice = NULL,
                                       swap) {
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class QFeatures")
  }
  method <- match.arg(method)
  ttest_type <- match.arg(ttest_type)
  contrastchoice <- match.arg(contrastchoice)
  if (is.null(history)){
    history <- MagellanNTK::InitializeHistory()
  }
  
  se <- data[[length(data)]]
  conditions <- DaparToolshed::design_qf(data)$Condition
  id <- DaparToolshed::idcol(se)
  type <- DaparToolshed::typeDataset(se)
  base_cols <- plainRowDataCols(se)
  
  AllPairwiseComp_stacked <- NULL
  contrast_list <- NULL
  
  hist_args <- list("Method" = method)
  if (method == "ttests") {
    hist_args["t-test options"] <- ttest_type
  }
  
  hist_args["Contrast type"] <- contrastchoice
  if (contrastchoice == "Stacked") {
    # Make test
    AllPairwiseComp <- makeTest(data = data, method = method, design = "OnevsOne", ttest_type = ttest_type, testANOVA = "TukeyNoMTC")

    for (i in which(swap)) {
      # Reverse logFC sign
      AllPairwiseComp$logFC[[i]] <- -AllPairwiseComp$logFC[[i]]
      
      # Reverse comparison name
      old_name <- names(AllPairwiseComp$logFC)[i]
      new_name <- sub("^(.+)_vs_(.+)_logFC$", "\\2_vs_\\1_logFC", old_name)
      names(AllPairwiseComp$logFC)[i] <- new_name
      
      # Rename corresponding p-value column
      old_pval_name <- names(AllPairwiseComp$P_Value)[i]
      new_pval_name <- sub("^(.+)_vs_(.+)_pval$", "\\2_vs_\\1_pval", old_pval_name)
      names(AllPairwiseComp$P_Value)[i] <- new_pval_name
    }

    df <- cbind(
      AllPairwiseComp$logFC,
      AllPairwiseComp$P_Value
    )
    DaparToolshed::HypothesisTest(data[[length(data)]]) <- df

    # Stack p-values and logFC 
    AllPairwiseComp_stacked$logFC <- data.frame(cond1_vs_cond2_logFC = unlist(AllPairwiseComp$logFC, use.names = FALSE))
    AllPairwiseComp_stacked$P_Value <- data.frame(cond1_vs_cond2_pval = unlist(AllPairwiseComp$P_Value, use.names = FALSE))
    
    comparison <- "stacked"
    res_pval <- AllPairwiseComp_stacked
    
    contrastnames <- sub("_logFC$", "", colnames(AllPairwiseComp$logFC))
    stk <- stackContrasts(se, conditions, contrastnames)
    contrast_list <- rep(contrastnames, each = nrow(se))
    
    push_pval_data <- SummarizedExperiment::SummarizedExperiment(stk$assay)
    rd <- do.call(rbind, replicate(length(contrastnames),
                                   SummarizedExperiment::rowData(se)[, base_cols],
                                   simplify = FALSE
    ))
    SummarizedExperiment::rowData(push_pval_data) <- rd
    SummarizedExperiment::rowData(push_pval_data)$qMetacell <- stk$meta
    SummarizedExperiment::rowData(push_pval_data)$Contrast <- contrast_list
    
    cond <- rep(c("cond1", "cond2"), each = stk$n_max)
    names_condition <- unique(cond)
    rowdatacolname <- c(base_cols, "Contrast")
    
  } else { 
    # Make test
    design <- switch(contrastchoice, 
                     "Unique_OvO" = "OnevsOne", 
                     "Unique_OvA" = "OnevsAll")
    AllPairwiseComp <- makeTest(data = data, method = method, design = design, ttest_type = ttest_type, testANOVA = "TukeyNoMTC")
    
    # Swap contrast
    for (i in which(swap)) {
      # Reverse logFC sign
      AllPairwiseComp$logFC[[i]] <- -AllPairwiseComp$logFC[[i]]
      
      # Reverse comparison name
      old_name <- names(AllPairwiseComp$logFC)[i]
      new_name <- sub("^(.+)_vs_(.+)_logFC$", "\\2_vs_\\1_logFC", old_name)
      names(AllPairwiseComp$logFC)[i] <- new_name
      
      # Rename corresponding p-value column
      old_pval_name <- names(AllPairwiseComp$P_Value)[i]
      new_pval_name <- sub("^(.+)_vs_(.+)_pval$", "\\2_vs_\\1_pval", old_pval_name)
      names(AllPairwiseComp$P_Value)[i] <- new_pval_name
    }
    
    df <- cbind(
      AllPairwiseComp$logFC,
      AllPairwiseComp$P_Value
    )
    DaparToolshed::HypothesisTest(data[[length(data)]]) <- df
    
    # Select contrast
    stopifnot(!is.null(uniquechoice), length(uniquechoice) == 1)
    pval_col <- paste0(uniquechoice, "_pval")
    fc_col <- paste0(uniquechoice, "_logFC")
    if (!all(c(pval_col, fc_col) %in% c(
      colnames(AllPairwiseComp$P_Value),
      colnames(AllPairwiseComp$logFC)
    ))) {
      txt <- paste0("Unknown contrast: ", uniquechoice)
      stop(txt)
    }
    
    comparison <- uniquechoice
    res_pval <- list(
      logFC   = AllPairwiseComp$logFC[, fc_col, drop = FALSE],
      P_Value = AllPairwiseComp$P_Value[, pval_col, drop = FALSE]
    )
    
    names_condition <- strsplit(uniquechoice, "_vs_", fixed = TRUE)[[1]]
    col_cond <- which(conditions %in% names_condition)
    
    push_pval_data <- se[, col_cond]
    SummarizedExperiment::rowData(push_pval_data)$qMetacell <-
      SummarizedExperiment::rowData(se)$qMetacell[, col_cond, drop = FALSE]
    
    cond <- conditions[col_cond]
    rowdatacolname <- base_cols
    
    hist_args["Contrast choice"] <- uniquechoice
  }
  
  # Common to both branches
  DaparToolshed::idcol(push_pval_data) <- id
  DaparToolshed::typeDataset(push_pval_data) <- type
  DaparToolshed::HypothesisTest(push_pval_data) <- as.data.frame(cbind(res_pval$logFC, res_pval$P_Value))
  
  hist_args["Fold-change threshold"] <- thlogFC
  SummaryDT <- data.frame(
    comparison = "-",
    query = "-",
    nbPushed = "0",
    TotalPushed = "0",
    TotalNonPushed = nrow(res_pval$P_Value),
    stringsAsFactors = FALSE
  )
  
  
  for (nm in names(hist_args)) {
    history <- Prostar2::Add2History(
      history, "DifferentialAnalysis",
      "Hypothesistest", nm, hist_args[[nm]]
    )
  }
  
  return(list(history = history,
              data = data,
              AllPairwiseComp_stacked = AllPairwiseComp_stacked,
              res_pval_tmp = res_pval$P_Value,
              rowdatacolname = rowdatacolname,
              push_pval_data = push_pval_data,
              cond = cond,
              contrast_list = contrast_list,
              comparison = comparison,
              names_condition = names_condition,
              SummaryDT = SummaryDT,
              tooltipInfo = id))
}


#' @title PipelinePeptide hypothesis test sub-step Cluster
#'
#' @description Do what has to be done at the end of the hypothesis test 
#' sub-step of the PipelinePeptide for the Cluster scenario
#'
#' @param data A `QFeatures`
#' @param history The history
#' @param method A `character(1)`, the chosen method. Either `ttests`, `ANOVA` 
#' or `Limma`
#' @param ttest_type A `character(1)`, the type of t-test. Must choose between : 
#' `"Student"` and `"Welch"`
#'
#' @return A list containing the history and necessary values
#'
#' @examples
#' NULL
#'
#' @export
#'
hypothesisTestPeptCluster <- function(data,
                                      history,
                                      method = c("Limma", "ttests", "ANOVA"),
                                      ttest_type = c("Student", "Welch")) {
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class QFeatures")
  }
  method <- match.arg(method)
  ttest_type <- match.arg(ttest_type)
  if (is.null(history)){
    history <- MagellanNTK::InitializeHistory()
  }
  
  hist_args <- list("Method" = method)
  if (method == "ttests") {
    hist_args["t-test options"] <- ttest_type
  }
  
  AllPairwiseComp <- makeTest(data = data, method = method, design = "anova1way", ttest_type = ttest_type, testANOVA = "Omnibus")
  AllPairwiseComp <- as.data.frame(AllPairwiseComp)
  colnames(AllPairwiseComp) <- c("omnibus_cluster_logFC", "omnibus_cluster_pval")
  DaparToolshed::HypothesisTest(data[[length(data)]]) <- AllPairwiseComp
  clusters <- rep("-", nrow(data[[length(data)]]))
  comparison <- "omnibus_cluster"
  rowdatacolname <- plainRowDataCols(data[[length(data)]])
  
  for (nm in names(hist_args)) {
    history <- Prostar2::Add2History(
      history, "DifferentialAnalysis",
      "Hypothesistest", nm, hist_args[[nm]]
    )
  }
  
  return(list(history = history,
              data = data,
              comparison = comparison,
              rowdatacolname = rowdatacolname,
              clusters = clusters))
}


#' @title PipelinePeptide hypothesis test sub-step Aggregation
#'
#' @description Do what has to be done at the end of the hypothesis test 
#' sub-step of the PipelinePeptide for the Aggregation scenario
#'
#' @param data A `QFeatures`
#' @param history The history
#' @param method A `character(1)`, the chosen method. Either `ttests`, `ANOVA` 
#' or `Limma`
#' @param ttest_type A `character(1)`, the type of t-test. Must choose between : 
#' `"Student"` and `"Welch"`
#' @param design A `character(1)`, either `"OnevsOne"` or `"OnevsAll"`
#'
#' @return A list containing the history and necessary values
#'
#' @examples
#' NULL
#'
#' @export
#'
hypothesisTestPeptAggregation <- function(data,
                                          history,
                                          method = c("Limma", "ttests", "ANOVA"),
                                          ttest_type = c("Student", "Welch"),
                                          design = c("OnevsOne", "OnevsAll")) {
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class QFeatures")
  }
  method <- match.arg(method)
  ttest_type <- match.arg(ttest_type)
  design <- match.arg(design)
  if (is.null(history)){
    history <- MagellanNTK::InitializeHistory()
  }
  
  hist_args <- list("Method" = method)
  if (method == "ttests") {
    hist_args["t-test options"] <- ttest_type
  }
  
  AllPairwiseComp <- makeTest(data = data, method = method, design = design, ttest_type = ttest_type, testANOVA = "TukeyNoMTC")
  df <- cbind(
    AllPairwiseComp$logFC,
    AllPairwiseComp$P_Value
  )
  DaparToolshed::HypothesisTest(data[[length(data)]]) <- df
  comparison <- "aggregated"
  rowdatacolname <- plainRowDataCols(data[[length(data)]])
  
  for (nm in names(hist_args)) {
    history <- Prostar2::Add2History(
      history, "DifferentialAnalysis",
      "Hypothesistest", nm, hist_args[[nm]]
    )
  }
  
  return(list(history = history,
              data = data,
              rowdatacolname = rowdatacolname,
              comparison = comparison,
              AllPairwiseComp = AllPairwiseComp))
}


#' @title Protein profile for clustering
#'
#' @description Create protein profile for clustering
#'
#' @param data A `QFeatures`
#' @param profile A `character(1)`, the chosen method. Either `Mean` or `Median`
#' @param conds A `vector`, the conditions of the columns
#' 
#' @return A list containing the history and necessary values
#'
#' @examples
#' NULL
#'
#' @export
#'
protProfile <- function(data, 
                        profile = c("Mean", "Median"), 
                        conds){
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class QFeatures")
  }
  profile <- match.arg(profile)
  
  profile <- switch(profile,
                    Mean = {
                      vapply(unique(conds), function(c) {
                        rowMeans(SummarizedExperiment::assay(data[[length(data)]])[, conds == c, drop = FALSE], na.rm = TRUE)
                      }, FUN.VALUE = numeric(nrow(SummarizedExperiment::assay(data[[length(data)]]))))
                      },
                    Median = {
                      vapply(unique(conds), function(c) {
                        matrixStats::rowMedians(SummarizedExperiment::assay(data[[length(data)]])[, conds == c, drop = FALSE], na.rm = TRUE)
                      }, FUN.VALUE = numeric(nrow(SummarizedExperiment::assay(data[[length(data)]]))))})
  return(profile)
}


#' @title Plot cluster fine tuning
#'
#' @description Plot cluster in fine tuning sub-step
#'
#' @param data A `QFeatures`
#' @param profile A `character(1)`, the chosen method. Either `Mean` or `Median`
#' @param conds A `vector`, the conditions of the columns
#' @param clustersAll A `vector`, the cluster associated to each protein
#'
#' @return A plot
#'
#' @examples
#' NULL
#'
#' @export
#'
clusterFinetuningPlot <- function(data,
                                  profile,
                                  conds,
                                  clustersAll){
  prot_prof <- protProfile(data = data, 
                           profile = profile, 
                           conds = conds)
  
  datapca <- prot_prof
  pca <- stats::prcomp(datapca,  scale = TRUE)
  scores <- pca$x[, seq_len(2)]
  
  clusterspca <- as.factor(clustersAll)
  cols <- as.numeric(clusterspca)
  
  plot(scores, col = cols, pch = 19,
       xlab = "PC1", ylab = "PC2", main = "Clusters"
  )
  graphics::legend("topright", legend = levels(clusterspca),
                   col = seq_along(levels(clusterspca)), pch = 19
  )
}


#' @title Plot aggregation fine tuning
#'
#' @description Plot aggregation in fine tuning sub-step
#'
#' @param pval A `data.frame` of all p-values
#' @param method A `character(1)`, the chosen method. Either `MinPval` or 
#' `MaxPval`
#'
#' @return A plot
#'
#' @examples
#' NULL
#'
#' @export
#'
aggregationFinetuningPlot <- function(pval,
                                      method = c("MinPval", "MaxPval")) {
  method <- match.arg(method)
  
  pval <- as.matrix(pval)
  nb_contr <- ncol(pval)
  min_pvals <- apply(pval, 1, min, na.rm = TRUE)
  max_pvals <- apply(pval, 1, max, na.rm = TRUE)
  
  pval_agg <- switch(method,
                     MinPval = 1 - (1 - min_pvals)^nb_contr,
                     MaxPval = max_pvals^nb_contr)
  
  ord <- order(pval_agg)
  y   <- pval_agg[ord]
  lo  <- min_pvals[ord]
  hi  <- max_pvals[ord]
  x   <- seq_along(y)
  
  plot(x, y,
       ylim = range(lo, hi, y, na.rm = TRUE, finite = TRUE),
       pch = 16,
       xaxt = "n",
       xlab = "",
       ylab = "p-value",
       main = "Ordered aggregated p-value with interval")
  
  cap <- 0.2
  graphics::segments(x, lo, x, hi, col = "blue")
  graphics::segments(x - cap, lo, x + cap, lo, col = "blue")
  graphics::segments(x - cap, hi, x + cap, hi, col = "blue")
}


#' @title PipelinePeptide fine tuning sub-step Contrast
#'
#' @description Do what has to be done at the end of the fine tuning 
#' sub-step of the PipelinePeptide for the Contrast scenario
#'
#' @param history The history
#' @param dt A `data.frame`, the pushed p-values dt
#' @param pushed A `list` with pushed p-values in the differents comparisons
#' 
#' @return A `list` containing the history
#'
#' @examples
#' NULL
#'
#' @export
#'
fineTuningPeptContrast <- function(history,
                                   dt,
                                   pushed){
  if (is.null(history)){
    history <- MagellanNTK::InitializeHistory()
  }
  
  query_list <- unlist(dt[, "query"])
  if (length(query_list) > 1){
    query <- paste(query_list[-1], collapse = " ; ")
  } else {
    query <- "-"
  }
  
  history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Finetuning', 'Push pval query', query)
  history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Finetuning', 'Nb pushed pval', pushed)
  
  return(list(history = history))
}


#' @title PipelinePeptide fine tuning sub-step Cluster
#'
#' @description Do what has to be done at the end of the fine tuning 
#' sub-step of the PipelinePeptide for the Cluster scenario
#'
#' @param data A `QFeatures`
#' @param history The history
#' @param method A `character(1)`, the chosen method. Either `affinityProp`, 
#' `affinityPropReduced` or `kmeans`
#' @param nbclust A `numeric(1)`, the number of clusters
#' @param profile A `character(1)`, the chosen method. Either `Mean` or `Median`
#' 
#' @return A list containing the history and necessary values
#'
#' @examples
#' NULL
#'
#' @export
#'
fineTuningPeptCluster <- function(data,
                                  history,
                                  method = c("affinityProp", "affinityPropReduced", "kmeans"),
                                  nbclust,
                                  profile = c("Mean", "Median")) {
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class QFeatures")
  }
  method <- match.arg(method)
  profile <- match.arg(profile)
  if (is.null(history)){
    history <- MagellanNTK::InitializeHistory()
  }
  
  conds <- DaparToolshed::design_qf(data)$Condition
  prot_prof <- protProfile(data, profile, conds)
  
  if (length(unique(conds)) == 2) {
    means <- rowMeans(prot_prof) 
    centered_means <- prot_prof - means 
    if (nbclust == 1){
      res_clusters <- as.integer(rep_len(1, nrow(prot_prof)))
    }else{
      difference <- prot_prof[, 1] - prot_prof[, 2]
      res_clusters <- as.integer(ifelse(difference > 0, 1, 2))
    }
    
  } else if (length(unique(conds)) > 2) {
    centered_means <- prot_prof
    for (i in seq_len(nrow(centered_means))) {
      centered_means[i, ] <- (centered_means[i, ] - mean(centered_means[i, ], na.rm = TRUE))/stats::sd(centered_means[i, 
      ], na.rm = TRUE)
    }
    
    res_clusters <- switch(method,
                           affinityProp = {model <- apcluster::apcluster(apcluster::negDistMat(r = 2), 
                                                                         centered_means)
                           clust_num <- 0
                           cluster <- rep(0, nrow(centered_means))
                           for (clust in model@clusters){
                             clust_num <- clust_num + 1
                             cluster[clust] <- clust_num
                           }
                           cluster
                           },
                           affinityPropReduced = {model <- apcluster::apcluster(apcluster::negDistMat(r = 2), 
                                                                                centered_means, q = 0)
                           clust_num <- 0
                           cluster <- rep(0, nrow(centered_means))
                           for (clust in model@clusters){
                             clust_num <- clust_num + 1
                             cluster[clust] <- clust_num
                           }
                           cluster
                           },
                           kmeans = {
                             if (is.null(nbclust)) {
                               gap_cluster <- cluster::clusGap(as.matrix(centered_means), 
                                                               FUNcluster = stats::kmeans, 
                                                               nstart = 20, 
                                                               K.max = 10, 
                                                               d.power = 2, 
                                                               B = 500)
                               best_k <- cluster::maxSE(gap_cluster$Tab[, "gap"],
                                                        gap_cluster$Tab[, "SE.sim"],
                                                        method = "Tibs2001SEmax"
                               )
                               cluster <- stats::kmeans(centered_means,
                                                        centers = best_k,
                                                        nstart = 25)
                               cluster$cluster
                             } else if (nbclust > 1) {
                               best_k <- nbclust
                               cluster <- stats::kmeans(centered_means,
                                                        centers = best_k, 
                                                        nstart = 25)
                               cluster$cluster
                             } else { # corresponds to the case k = 1 so no need for clustering
                               as.integer(rep_len(1, nrow(centered_means)))
                             }
                           })
  }
  nbclust <- length(unique(res_clusters))
  
  history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Finetuning', 'Clustering_Method', method)
  history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Finetuning', 'Number_of_Clusters', nbclust)
  history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Finetuning', 'Protein_Profile_Method', profile)
  
  
  return(list(history = history,
              centered_means = centered_means,
              res_clusters = res_clusters))
}


#' @title PipelinePeptide fine tuning sub-step Aggregation
#'
#' @description Do what has to be done at the end of the fine tuning 
#' sub-step of the PipelinePeptide for the Aggregation scenario
#'
#' @param history The history
#' @param method A `character(1)`, the chosen method. Either `MinPval` or 
#' `MaxPval`
#' @param resComp A `data.frame`, the initial p-values and logFC
#' 
#' @return A list containing the history and necessary values
#'
#' @examples
#' NULL
#'
#' @export
#'
fineTuningPeptAggregation <- function(history,
                                      method = c("MinPval", "MaxPval"),
                                      resComp) {
  method <- match.arg(method)
  if (is.null(history)){
    history <- MagellanNTK::InitializeHistory()
  }
  
  nb_contr <- ncol(resComp$P_Value)
  resAgg <- NULL
  resAgg$P_Value <- switch(method,
                           MinPval = {
                             best.pval <- apply(resComp$P_Value, 1, min)
                             colidx_pvalagg <- apply(resComp$P_Value, 1, which.min)
                             #best.pval_colname <- colnames(resComp$P_Value)[colidx_pvalagg]
                            
                             sidak.pval <- 1-(1-best.pval)^nb_contr
                             sidak.pval},
                           MaxPval = {
                             worst.pval <- apply(resComp$P_Value, 1, max)
                             colidx_pvalagg <- apply(resComp$P_Value, 1, which.max)
                             #worst.pval_colname <- colnames(resComp$P_Value)[colidx_pvalagg]
                             
                             sidak.pval <- worst.pval^nb_contr
                             sidak.pval}
  )
  resAgg$logFC <- rep(NA, length(resAgg$P_Value))
  
  history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Finetuning', 'Aggregation_Method', method)
  
  return(list(history = history,
              resAgg = resAgg,
              colidx_pvalagg = colidx_pvalagg))
}


#' @title PipelinePeptide p-value calibration sub-step
#'
#' @description Do what has to be done at the end of the p-value calibration 
#' sub-step of the PipelinePeptide
#'
#' @param history The history
#' @param calibmet A `character(1)`, the calibration method
#' @param pi0 A `numeric(1)`, the pi0
#' @param h1concent The h1 concentration
#' @param unifunder The Uniformity underestimation
#' 
#' @return A `list` containing the history
#'
#' @examples
#' NULL
#'
#' @export
#'
pvalCalibrationPept <- function(history,
                                calibmet,
                                pi0,
                                h1concent,
                                unifunder){
  if (is.null(history)){
    history <- MagellanNTK::InitializeHistory()
  }
  
  if (calibmet == 1) {
    history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Pvaluecalibration', 'Calibration method', "Benjamini-Hochberg")
  } else if (is.numeric(calibmet)) {
    history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Pvaluecalibration', 'Calibration method', "numeric value")
  } else {
    history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Pvaluecalibration', 'Calibration method', calibmet)
  }
  
  if (!is.null(pi0)) {
    history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Pvaluecalibration', 'pi0', pi0)
    history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Pvaluecalibration', 'Non-DA protein proportion', round(100 * pi0, digits = 2))
  }
  if (!is.null(unifunder)) {
    history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Pvaluecalibration', 'Uniformity underestimation', unifunder)
  }
  if (!is.null(h1concent)) {
    history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'Pvaluecalibration', 'DA protein concentration', round(100 * h1concent, digits = 2))
  }
  
  return(list(history = history))
}


#' @title Build p-value table
#'
#' @description Build the table containing the p-values and important 
#' informations for PipelinePeptide
#'
#' @param data A `SummarizedExperiment`
#' @param pvalfc A `list(2)` with `logFC` and `P_Value`
#' @param pvalfcComp A `list()` with `logFC` and `P_Value` for all contrast 
#' if `scenario = "Contrast"` and `contrasttype = "Stacked"` 
#' @param scenario A `character(1)`, the selected scenario
#' @param contrasttype A `character(1)`, the type of contrast 
#' if `scenario = "Contrast"`
#' @param contrastList A `vector` of the corresponding contrast for all proteins 
#' if `scenario = "Contrast"` and `contrasttype = "Stacked"` 
#' @param comparison A `character(1)`, the name of the comparison
#' @param thlogfc A `numeric(1)`, the logFC threshold
#' @param thpval A `numeric(1)`, the p-value threshold
#' @param calibration_method A `character(1)`, the calibration method
#' @param tooltip_info A `character()`, all selected tooltips
#'
#' @return A `data.frame` containing the p-values and important informations
#'
#' @examples
#' NULL
#'
#' @export
#'
build_pval_table_pept <- function(data,
                                  pvalfc,
                                  pvalfcComp,
                                  scenario,
                                  contrasttype,
                                  contrastList,
                                  comparison,
                                  thlogfc,
                                  thpval,
                                  calibration_method,
                                  tooltip_info) {
  
  logfc <- unlist(pvalfc$logFC)
  pval <- unlist(pvalfc$P_Value)
  
  if (scenario == "Contrast" & contrasttype == "Stacked"){
    pval_table <- data.frame(
      id = rep(rownames(SummarizedExperiment::assay(data)), ncol(pvalfcComp$P_Value)),
      logFC = round(logfc, digits = 3),
      P_Value = pval,
      Log_PValue = -log10(pval),
      Adjusted_PValue = rep(NA, length(logfc)),
      isDifferential = rep(0, length(logfc)),
      Contrast = contrastList)
  }else{
    pval_table <- data.frame(
      id = rownames(SummarizedExperiment::assay(data)),
      logFC = round(logfc, digits = 3),
      P_Value = pval,
      Log_PValue = -log10(pval),
      Adjusted_PValue = rep(NA, length(logfc)),
      isDifferential = rep(0, length(logfc)))
  }
  
  # Determine significant Peptides
  if (scenario == "Contrast"){ 
    signifItems <- intersect(which(pval_table$Log_PValue >= thpval),
                             which(abs(pval_table$logFC) >= thlogfc))
    pval_table[signifItems,'isDifferential'] <- 1
    
    upItems_pval <- which(-log10(pval) >= thpval)
    #push to 1 proteins with logFC under threshold
    pval_pushfc <- pval
    upItems_logfcinf <- which(abs(logfc) < thlogfc)
    upItems_pushepval <- which(pval > 1)
    upItems_logfcinf <- setdiff(upItems_logfcinf, upItems_pushepval)
    if (length(upItems_logfcinf) != 0){
      pval_pushfc[upItems_logfcinf] <- 1
    }  
    if (length(upItems_pushepval) != 0){
      pval_pushfc <- pval_pushfc[-upItems_pushepval]
    }
    adjusted_pvalues <- DaparToolshed::diffAnaComputeAdjustedPValues(
      pval_pushfc,
      calibration_method)
    if (length(upItems_pushepval) != 0){
      pval_table[-upItems_pushepval, 'Adjusted_PValue'] <- adjusted_pvalues
    } else {
      pval_table[, 'Adjusted_PValue'] <- adjusted_pvalues
    }
    
  }else{
    signifItems <- which(pval_table$Log_PValue >= thpval)
    pval_table[signifItems,'isDifferential'] <- 1
    
    upItems_pval <- which(-log10(pval) >= thpval)
    
    adjusted_pvalues <- DaparToolshed::diffAnaComputeAdjustedPValues(
      pval,
      calibration_method)
    pval_table[, 'Adjusted_PValue'] <- adjusted_pvalues
  }
  
  # Set only significant values
  pval_table$logFC <- signif(pval_table$logFC, digits = 4)
  pval_table$P_Value <- signif(pval_table$P_Value, digits = 4)
  pval_table$Adjusted_PValue <- signif(pval_table$Adjusted_PValue, digits = 4)
  pval_table$Log_PValue <- signif(pval_table$Log_PValue, digits = 4)
  
  if (scenario == "Contrast" & contrasttype == "Stacked"){
    tmp <- as.data.frame(
      rep(SummarizedExperiment::rowData(data)[, tooltip_info], 
          ncol(pvalfcComp$P_Value))
    )
  }else{
    tmp <- as.data.frame(
      SummarizedExperiment::rowData(data)[, tooltip_info])
  }
  
  names(tmp) <- tooltip_info
  pval_table <- cbind(pval_table, tmp)
  colnames(pval_table)[2:6] <- paste0(colnames(pval_table)[2:6], " (", as.character(comparison), ")")
  
  return(pval_table)
}


#' @title Sort cluster
#'
#' @description Sort cluster in order
#'
#' @param x A `vector` with unique cluster names
#'
#' @return A `vector` with sorted cluster names
#'
#' @examples
#' NULL
#'
#' @export
#'
sort_clusters <- function(x) {
  if (is.factor(x)) return(levels(droplevels(x)))
  
  u <- unique(x)
  num <- suppressWarnings(as.numeric(as.character(u)))
  
  if (!anyNA(num)) {
    u[order(num)]           
  } else {
    u[order(as.character(u))] 
  }
}


#' @title Plot cluster fixed
#'
#' @description Plot cluster, fixed type
#'
#' @param pval_table A `data.frame` containing the p-values, adjusted p-values 
#' and logFC
#' @param centered_means A `vector`, the proteins centered profile
#' @param clustersAll A `vector`, the cluster associated to each protein
#' @param clustSelect A `character()`, the names of the selected cluster
#'
#' @return A plot
#'
#' @examples
#' NULL
#'
#' @export
#'
clusterFixedPlot <- function(pval_table,
                             centered_means,
                             clustersAll,
                             clustSelect){
  df <- as.data.frame(centered_means)
  vars <- colnames(centered_means)
  df$flag <- pval_table$isDifferential
  df$cluster <- clustersAll
  
  clusters <- sort_clusters(unique(clustersAll)) 
  clusters <- clusters[which(clusters %in% clustSelect)]
  
  n_clust <- length(clusters)
  n_col <- ceiling(sqrt(n_clust))
  n_row <- ceiling(n_clust / n_col)

  graphics::par(mfrow = c(n_row, n_col), mar = c(4,4,3,1))
  for (cl in clusters) {
    
    df_cluster <- df[df$cluster == cl, ]
    x_pos <- seq_along(vars)
    cols <- ifelse(df_cluster$flag == 1, "orange", "grey")
    
    ylim_range <- range(as.matrix(df_cluster[, vars]), na.rm = TRUE)
    
    plot(x_pos,
         as.numeric(df_cluster[1, vars]),
         type = "n",
         xaxt = "n",
         xlab = "Condition",
         ylab = "Protein profile value",
         main = paste("Cluster", cl),
         ylim = ylim_range)
    
    graphics::axis(1, at = x_pos, labels = vars)
    
    for (i in seq_len(nrow(df_cluster))) {
      graphics::lines(x_pos,
                      as.numeric(df_cluster[i, vars]),
                      col = grDevices::adjustcolor(cols[i], alpha.f = 0.7),
                      lwd = 1)
    }
    
    graphics::legend("topright",
                     legend = c("Differential", "Non differential"),
                     col = c("orange", "grey"),
                     lty = 1,
                     cex = 0.8,
                     bty = "n")
  }
  
  # Reset layout
  graphics::par(mfrow = c(1,1))
}


#' @title Plot cluster interactive
#'
#' @description Plot cluster, interactive type using plotly
#'
#' @param pval_table A `data.frame` containing the p-values, adjusted p-values 
#' and logFC
#' @param centered_means A `vector`, the proteins centered profile
#' @param clustersAll A `vector`, the cluster associated to each protein
#' @param clustSelect A `character(1)`, the name of the selected cluster
#'
#' @return A plot
#'
#' @examples
#' NULL
#'
#' @export
#'
clusterInteractivePlot <- function(pval_table,
                                   centered_means,
                                   clustersAll,
                                   clustSelect){
  df <- as.data.frame(centered_means)
  vars <- colnames(centered_means)
  df$flag <- pval_table$isDifferential
  df$cluster <- clustersAll
  
  clusters <- unique(clustersAll)
  
  df_cluster <- df[df$cluster == clustSelect, ]
  k <- length(vars)
  
  # Build one x/y/text vector for a set of proteins, with NA separators between lines
  build_lines <- function(df) {
    m <- as.matrix(df[, vars, drop = FALSE])
    list(
      x    = rep(c(vars, vars[k]), times = nrow(df)),        # last x is a dummy, its y is NA
      y    = as.vector(t(cbind(m, NA_real_))),               # row-wise, NA after each protein
      text = rep(rownames(df), each = k + 1)
    )
  }
  
  groups <- list(
    list(name = "Differential",     color = "orange", df = df_cluster[df_cluster$flag == 1, , drop = FALSE]),
    list(name = "Non differential", color = "grey",   df = df_cluster[df_cluster$flag == 0, , drop = FALSE])
  )
  
  p <- plotly::plot_ly()
  for (g in groups) {
    if (nrow(g$df) == 0) next
    ln <- build_lines(g$df)
    p <- plotly::add_trace(
      p,
      x = ln$x, y = ln$y,
      type = "scatter", mode = "lines",
      name = g$name,
      line = list(color = g$color),
      connectgaps = FALSE,
      text = ln$text,
      hovertemplate = "%{text}<br>Condition %{x}: %{y:.2f}<extra></extra>"
    )
  }
  
  p <- plotly::layout(
    p,
    title = paste0("Cluster ", clustSelect),
    xaxis = list(title = "Condition", type = "category",
                 categoryorder = "array", categoryarray = vars),
    yaxis = list(title = "Protein profile value")
  )
  
  plotly::toWebGL(p)
}


#' @title Plot aggregation fixed
#'
#' @description Plot aggregation, fixed type
#'
#' @param resComp A `data.frame`, the initial p-values and logFC
#' @param resAgg A `vector`, the aggregated p-values
#' @param idxPval A `vector`, the idex of the p-value selected by the 
#' aggregation
#' @param thpval A `numeric(1)`, the p-value threshold
#' @param method A `character(1)`, the chosen method. Either `MinPval` or 
#' `MaxPval`
#' @param logFCrep A `character(1)`, the representation of the logFC. Either 
#' `Associated FC`, `FC interval` or `Ellipse`
#'
#' @return A plot
#'
#' @examples
#' NULL
#'
#' @export
#'
aggregationFixedPlot <- function(resComp,
                                 resAgg,
                                 idxPval,
                                 thpval, 
                                 method = c("MinPval", "MaxPval"),
                                 logFCrep = c("Associated FC", "FC interval", "Ellipse")){
  method <- match.arg(method)
  logFCrep <- match.arg(logFCrep)
  
  pal <- list(diff = "orange", nondiff = "gray")
  fcunique <- resComp$logFC[
    cbind(seq(length(resAgg$logFC)),
          idxPval)
  ]
  df <- data.frame(
    x = fcunique,
    y = -log10(resAgg$P_Value),
    xmin = apply(resComp$logFC, 1, min, na.rm = TRUE),
    xmax = apply(resComp$logFC, 1, max, na.rm = TRUE),
    ymin = -log10(apply(resComp$P_Value, 1, max, na.rm = TRUE)),
    ymax = -log10(apply(resComp$P_Value, 1, min, na.rm = TRUE))
  )
  df$g <- ifelse(df$y >= thpval, "g1", "g2")
  cols <- ifelse(df$g == "g1", pal$diff, pal$nondiff)
  
  plot(
    df$x, df$y,
    pch = 16,
    col = cols,
    cex = 1,
    xlab = "logFC",
    ylab = "-log10(pValue)",
    main = paste0("Aggregated p-values (", method, ")")
  )
  
  graphics::abline(v = 0, col = "grey", lwd = 1)
  graphics::abline(h = thpval, col = "grey", lwd = 2, lty = 2)
  
  if (logFCrep == "Ellipse") {
    
    draw_ellipse <- function(x, y, rx, ry, n = 40) {
      theta <- seq(0, 2*pi, length.out = n)
      xs <- x + rx * cos(theta)
      ys <- y + ry * sin(theta)
      graphics::polygon(xs, ys, border = NA, col = grDevices::rgb(0, 0, 0, 0.05))
    }
    
    for (i in seq_len(nrow(df))) {
      rx <- (df$xmax[i] - df$xmin[i]) / 2
      ry <- (df$ymax[i] - df$ymin[i]) / 2
      
      if (is.finite(rx) && is.finite(ry) && rx > 0 && ry > 0) {
        
        col <- if (df$g[i] == "g1") {
          grDevices::rgb(1, 0.65, 0, 0.08)   # orange transparent
        } else {
          grDevices::rgb(0.5, 0.5, 0.5, 0.08)
        }
        
        theta <- seq(0, 2*pi, length.out = 40)
        xs <- df$x[i] + rx * cos(theta)
        ys <- df$y[i] + ry * sin(theta)
        
        graphics::polygon(xs, ys, border = NA, col = col)
      }
    }
    
  } else if (logFCrep == "FC interval") {
    
    for (i in seq_len(nrow(df))) {
      graphics::segments(
        x0 = df$xmin[i],
        y0 = df$y[i],
        x1 = df$xmax[i],
        y1 = df$y[i],
        col = "darkgrey",
        lwd = 1
      )
    }
  }
  
  graphics::points(
    df$x, df$y,
    pch = 21,
    bg = cols,
    col = "white",
    lwd = 1,
    cex = 1.2
  )
}


#' @title Plot aggregation interactive
#'
#' @description Plot aggregation, interactive type using plotly
#'
#' @param resComp A `data.frame`, the initial p-values and logFC
#' @param resAgg A `vector`, the aggregated p-values
#' @param idxPval A `vector`, the idex of the p-value selected by the 
#' aggregation
#' @param thpval A `numeric(1)`, the p-value threshold
#' @param method A `character(1)`, the chosen method. Either `MinPval` or 
#' `MaxPval`
#' @param logFCrep A `character(1)`, the representation of the logFC. Either 
#' `Associated FC`, `FC interval` or `Ellipse`
#'
#' @return A plot
#'
#' @examples
#' NULL
#'
#' @export
#'
aggregationInteractivePlot <- function(resComp,
                                       resAgg, 
                                       idxPval,
                                       thpval,
                                       method,
                                       logFCrep){
  pal <- list(diff = "orange", nondiff = "gray")
  
  fcunique <- resComp$logFC[
    cbind(seq(length(resAgg$logFC)), idxPval)
  ]
  
  df <- data.frame(
    x = fcunique,
    y = -log10(resAgg$P_Value),
    index = seq(length(resAgg$P_Value)),
    xmin = apply(resComp$logFC, 1, min, na.rm = TRUE),
    xmax = apply(resComp$logFC, 1, max, na.rm = TRUE),
    ymin = -log10(apply(resComp$P_Value, 1, max, na.rm = TRUE)),
    ymax = -log10(apply(resComp$P_Value, 1, min, na.rm = TRUE)),
    tooltip_ProtName = names(resAgg$P_Value)
  )
  df$g <- ifelse(df$y >= thpval, "g1", "g2")
  
  title  <- paste0("Aggregated p-values (", method, ")")
  th     <- thpval
  groups <- list(
    g1 = list(color = pal$diff,    fill = "rgba(255,165,0,0.20)",   name = "Differential"),
    g2 = list(color = pal$nondiff, fill = "rgba(128,128,128,0.20)", name = "Non differential")
  )
  
  # source id is needed to catch click events (use ns() inside a module)
  p <- plotly::plot_ly()#source = ns("aggreg_plot"))
  
  # Ellipses (one trace per group, polygons separated by NA)
  if (logFCrep == "Ellipse") {
    n <- 40
    theta <- seq(0, 2 * pi, length.out = n)
    
    for (gname in names(groups)) {
      d <- df[df$g == gname, , drop = FALSE]
      if (nrow(d) == 0) next
      rx <- (d$xmax - d$xmin) / 2
      ry <- (d$ymax - d$ymin) / 2
      
      # n x N matrices (one column per ellipse), then an NA row as separator
      ex <- rbind(sweep(outer(cos(theta), rx), 2, d$x, "+"), NA_real_)
      ey <- rbind(sweep(outer(sin(theta), ry), 2, d$y, "+"), NA_real_)
      
      p <- plotly::add_trace(
        p,
        x = as.vector(ex), y = as.vector(ey),
        type = "scatter", mode = "lines",
        fill = "toself", fillcolor = groups[[gname]]$fill,
        line = list(color = groups[[gname]]$fill, width = 1),
        hoverinfo = "skip", showlegend = FALSE
      )
    }
    
    # FC interval (one trace, segments separated by NA)
  } else if (logFCrep == "FC interval") {
    seg_x <- as.vector(rbind(df$xmin, df$xmax, NA_real_))
    seg_y <- as.vector(rbind(df$y,    df$y,    NA_real_))
    
    p <- plotly::add_trace(
      p,
      x = seg_x, y = seg_y,
      type = "scatter", mode = "lines",
      line = list(color = "darkgrey", width = 1),
      hoverinfo = "skip", showlegend = FALSE
    )
  }
  
  # Points (one trace per group)
  for (gname in names(groups)) {
    d <- df[df$g == gname, , drop = FALSE]
    if (nrow(d) == 0) next
    p <- plotly::add_trace(
      p,
      x = d$x, y = d$y,
      customdata = d$index,        # global protein index, used on click
      text = d$tooltip_ProtName,
      type = "scatter", mode = "markers",
      name = groups[[gname]]$name,
      marker = list(size = 8, color = groups[[gname]]$color,
                    line = list(color = "white", width = 1)),
      hovertemplate = "%{text}<br>logFC: %{x:.2f}<br>-log10(pVal): %{y:.2f}<extra></extra>",
      showlegend = FALSE
    )
  }
  
  # Title, axes, threshold lines
  p <- p |>
    plotly::layout(
      title = list(text = title, x = 0.5),
      dragmode = "zoom",
      xaxis = list(title = "logFC", zeroline = FALSE),
      yaxis = list(
        title = "-log10(pValue)",
        range = c(-0.1, max(c(df$y, df$ymax, th), na.rm = TRUE) * 1.05)
      ),
      shapes = list(
        # horizontal p-value threshold
        list(type = "line", xref = "paper", x0 = 0, x1 = 1,
             yref = "y", y0 = th, y1 = th,
             line = list(color = "grey", width = 3, dash = "dash")),
        # vertical line at logFC = 0
        list(type = "line", xref = "x", x0 = 0, x1 = 0,
             yref = "paper", y0 = 0, y1 = 1,
             line = list(color = "grey", width = 1))
      )
    ) #|>
  # plotly::event_register("plotly_click")
  
  plotly::toWebGL(p)
}


#' @title PipelinePeptide FDR control sub-step Cluster
#'
#' @description Do what has to be done at the end of the FDR control 
#' sub-step of the PipelinePeptide for the Cluster scenario
#'
#' @param data A `QFeatures`
#' @param history The history
#' @param pvalTable A `data.frame` containing the p-values, adjusted p-values 
#' and logFC
#' @param cluster A `vector`, the cluster associated to each protein 
#' @param thpval A `numeric(1)`, the p-value threshold
#'
#' @return A list containing the history and necessary values
#'
#' @examples
#' NULL
#'
#' @export
#'
FDRPeptCluster <- function(data,
                           history,
                           pvalTable,
                           cluster,
                           thpval) {
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class QFeatures")
  }

  if (is.null(history)){
    history <- MagellanNTK::InitializeHistory()
  }
  
  DaparToolshed::DifferentialAnalysis(data[[length(data)]]) <- pvalTable
  SummarizedExperiment::rowData(data[[length(data)]])$Clusters <- cluster
  
  history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'FDRcontrol', 'FDR_Threshold', thpval)
  
  return(list(history = history,
              data = data))
}


#' @title PipelinePeptide FDR control sub-step Aggregation
#'
#' @description Do what has to be done at the end of the FDR control 
#' sub-step of the PipelinePeptide for the Aggregation scenario
#'
#' @param data A `QFeatures`
#' @param history The history
#' @param pvalTable A `data.frame` containing the p-values, adjusted p-values 
#' and logFC
#' @param resComp A `data.frame`, the initial p-values and logFC
#' @param thpval A `numeric(1)`, the p-value threshold
#'
#' @return A list containing the history and necessary values
#'
#' @examples
#' NULL
#'
#' @export
#'
FDRPeptAggregation <- function(data,
                               history,
                               pvalTable,
                               resComp,
                               thpval) {
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class QFeatures")
  }
  
  if (is.null(history)){
    history <- MagellanNTK::InitializeHistory()
  }
  
  DaparToolshed::DifferentialAnalysis(data[[length(data)]]) <- cbind(pvalTable, resComp$logFC, resComp$P_Value)
  
  history <- Prostar2::Add2History(history, 'DifferentialAnalysis', 'FDRcontrol', 'FDR_Threshold', thpval)
  
  return(list(history = history,
              data = data))
}

