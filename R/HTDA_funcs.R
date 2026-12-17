#' @title Get logFC
#'
#' @description Computes the logFC of every contrast from the last assay of a 
#' dataset: the difference between the mean of the two conditions compared 
#' (`"OnevsOne"`), or between the mean of a condition and the mean of all the 
#' others (`"OnevsAll"`).
#'
#' @param data A `QFeatures`. `colData(data)` must contain a `Condition` 
#' column with at least two different conditions.
#' @param type A `character(1)`, the type of contrast: `"OnevsOne"` (default) 
#' or `"OnevsAll"`.
#'
#' @return A numeric `matrix` with one row per protein and one column per 
#' contrast, named `[cond1]_vs_[cond2]_logFC` (`"OnevsOne"`) or 
#' `[cond]_vs_(all-[cond])_logFC` (`"OnevsAll"`).
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' getlogFC(subR25prot)
#' getlogFC(subR25prot, type = "OnevsAll")
#'
#' @importFrom SummarizedExperiment assay colData
#'
#' @export
#'
getlogFC <- function(data, type = c("OnevsOne", "OnevsAll")){
  type <- match.arg(type)
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class `QFeatures`")
  }
  
  qData <- SummarizedExperiment::assay(data, length(data))
  sTab  <- SummarizedExperiment::colData(data)
  if (!"Condition" %in% colnames(sTab)) {
    stop("`colData(data)` must contain a 'Condition' column.")
  }
  
  groups <- sTab$Condition
  conds <- unique(groups)
  if (length(conds) < 2L) {
    stop("At least two conditions are required.")
  }
  
  switch(type,
         OnevsOne = {
    logFC_onevsone <- vapply(utils::combn(conds, 2, simplify = FALSE), function(x) {
      rowMeans(qData[, groups == x[1], drop = FALSE]) - rowMeans(qData[, groups == x[2], drop = FALSE])
    }, FUN.VALUE = numeric(nrow(qData)))
    
    pairs <- utils::combn(conds, 2, simplify = FALSE)
    colnames(logFC_onevsone) <- vapply(pairs,
      \(x) paste0(x[1], "_vs_", x[2], "_logFC"), character(1) )
    return(logFC_onevsone)
  }, 
  OnevsAll = {
    logFC_onevsall <- vapply(conds, function(cond) {
      in_group <- groups == cond
      out_group <- groups != cond
      rowMeans(qData[, in_group, drop = FALSE]) - rowMeans(qData[, out_group, drop = FALSE])
    }, FUN.VALUE = numeric(nrow(qData)))
    
    colnames(logFC_onevsall) <- paste0(conds, "_vs_(all-", conds, ")_logFC")
    return(logFC_onevsall)
  })
  
  return(NULL)
}


#' @title Check conditions for Limma
#'
#' @description Checks whether limma can be applied to a dataset, given its 
#' number of conditions and the level of its experimental design.
#'
#' @param data A `QFeatures`.
#'
#' @return A `logical(1)`, `TRUE` if limma can be applied.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' checkLimma(subR25prot)
#'
#' @importFrom SummarizedExperiment colData
#' @importFrom DaparToolshed design_qf getDesignLevel
#'
#' @export
#'
checkLimma <- function(data){
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class `QFeatures`")
  }
  
  nConds <- length(unique(DaparToolshed::design_qf(data)$Condition))
  nLevel <- DaparToolshed::getDesignLevel(SummarizedExperiment::colData(data))
  enable <- (nConds <= 26 && nLevel == 1) ||
    (nConds < 10 && (nLevel %in% c(2, 3)))
  
  return(enable)
}


#' @title Swap conditions logFC
#'
#' @description Swaps the two conditions of a contrast: the name 
#' `A_vs_B_logFC` becomes `B_vs_A_logFC` and the logFC changes sign.
#'
#' @param logFC A `matrix` or `data.frame` of logFC, with columns named 
#' `[cond1]_vs_[cond2]_logFC` (see [getlogFC()]).
#' @param i A `numeric(1)`, the index of the column (contrast) to swap.
#'
#' @return A `list` with two elements: `name`, the new contrast name, and 
#' `values`, the logFC of the swapped contrast.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' logFC <- getlogFC(subR25prot)
#' swapConditions(logFC, 1)
#'
#' @export
#'
swapConditions <- function(logFC, i) {
  if (!is.numeric(i) || length(i) != 1L || is.na(i) ||
      i < 1 || i > ncol(logFC)) {
    txt <- paste0("`i` must be a single number between 1 and ", ncol(logFC), ".")
    stop(txt)
  }
  
  current_comp <- colnames(logFC)[i]
  if (!grepl("^(.+)_vs_(.+)_logFC$", current_comp)) {
    txt <- paste0("Column '", current, "' is not named '<cond1>_vs_<cond2>_logFC'.")
    stop(txt)
  }
  
  # Remove "_logFC"
  comparison <- sub("_logFC$", "", current_comp)
  
  # Split on "_vs_"
  conds <- strsplit(comparison, "_vs_", fixed = TRUE)[[1]]
  
  cond1 <- conds[1]
  cond2 <- conds[2]
  
  new_name <- paste0(cond2, "_vs_", cond1, "_logFC")
  
  return(list(name = new_name,
              values = -logFC[, i]))
}


#' @title Hypothesis test
#'
#' @description Performs a hypothesis test on the last assay of a dataset and 
#' records the parameters used in the history. Warnings raised by the test are 
#' collected and returned, not discarded.
#'
#' @param data A `QFeatures`. The last assay must contain no missing value.
#' @param method A `character(1)`, the hypothesis test: `"Limma"` or 
#' `"ttests"`.
#' @param history A `data.frame`, the processing history. If `NULL` 
#' (default), a new history is initialised.
#' @param logFC_thr A `numeric(1)`, the logFC threshold (recorded in the 
#' history).
#' @param design A `character(1)`, the type of contrast: `"OnevsOne"` or 
#' `"OnevsAll"`.
#' @param ttest_type A `character(1)`, the type of t-test: `"Student"` or 
#' `"Welch"`. Required for `method = "ttests"`.
#' @param swap A `logical()` with one element per contrast: `TRUE` swaps the 
#' two conditions of the contrast (the logFC changes sign and the names of 
#' the logFC and p-value columns are reversed). If `NULL` (default), no 
#' contrast is swapped.
#'
#' @return A `list` with three elements: `AllPairwiseComp`, the result of the 
#' test (with the `logFC` and `P_Value` tables); `history`, the updated 
#' history; and `message`, the warnings raised during the test (one per 
#' line), or `NULL` if there were none.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' idx <- which(is.na(SummarizedExperiment::assay(subR25prot[[length(subR25prot)]])))
#' SummarizedExperiment::assay(subR25prot[[length(subR25prot)]])[idx] <- 0
#' hypothesisTestProt(subR25prot,
#'                    method = "ttests",
#'                    logFC_thr = 1,
#'                    design = "OnevsOne",
#'                    ttest_type = "Welch",
#'                    swap = c(FALSE))
#'
#' @importFrom SummarizedExperiment assay colData
#' @importFrom DaparToolshed limmaCompleteTest compute_t_tests
#'
#' @export
#'
hypothesisTestProt <- function(data,
                               method = c("Limma", "ttests"),
                               history = NULL,
                               logFC_thr,
                               design,
                               ttest_type,
                               swap) {
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class `QFeatures`")
  }
  method <- match.arg(method)
  if (!is.character(design) || length(design) != 1L || is.na(design) || 
      !design %in% c("OnevsOne", "OnevsAll")) {
    stop("`design` must be one of: 'OnevsOne', 'OnevsAll'.")
  }
  if (method == "ttests") {
    if (!is.character(ttest_type) || length(ttest_type) != 1L || is.na(ttest_type) || 
        !ttest_type %in% c("Student", "Welch")) {
      stop("`ttest_type` must be one of: 'Student', 'Welch'.")
    }
  }
  if (!is.numeric(logFC_thr) || length(logFC_thr) != 1L || is.na(logFC_thr) || logFC_thr < 0) {
    stop("`logFC_thr` must be a single positive number.")
  }

  idx <- which(is.na(SummarizedExperiment::assay(data[[length(data)]])))
  if (length(idx) != 0) {
    stop("The last assay contains missing values. Please impute it before proceeding.")
  }
  
  if (is.null(history)){
    history <- Prostar2::InitializeHistory()
  }
  
  message <- NULL
  AllPairwiseComp <- tryCatch({
      switch(method,
             Limma = {
               DaparToolshed::limmaCompleteTest(
                 qData = SummarizedExperiment::assay(data, length(data)),
                 sTab = SummarizedExperiment::colData(data),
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
  
  # Swap conditions
  for (i in which(swap)) {
    # Reverse logFC sign & comparison name
    AllPairwiseComp$logFC[[i]] <- -AllPairwiseComp$logFC[[i]]
    old_name <- names(AllPairwiseComp$logFC)[i]
    new_name <- sub("^(.+)_vs_(.+)_logFC$", "\\2_vs_\\1_logFC", old_name)
    names(AllPairwiseComp$logFC)[i] <- new_name
    
    # Rename corresponding p-value column
    old_pval_name <- names(AllPairwiseComp$P_Value)[i]
    new_pval_name <- sub("^(.+)_vs_(.+)_pval$", "\\2_vs_\\1_pval", old_pval_name)
    names(AllPairwiseComp$P_Value)[i] <- new_pval_name
  }
  
  # History
  params <- list(method = method,
                 design = design,
                 "Fold-change threshold" = logFC_thr)
  if (method == "ttests") {
    params$ttestOptions <- ttest_type
  }
  for (nm in names(params)) {
    history <- Prostar2::Add2History(history, "HypothesisTest", "HypothesisTest", nm, params[[nm]])
  }
  
  return(list(AllPairwiseComp = AllPairwiseComp, 
              history = history,
              message = message))
}


#' @title Get data to analyse
#'
#' @description Gets the last assay of a dataset restricted to the conditions 
#' of interest of a comparison. For a `"OnevsAll"` comparison, the whole assay 
#' is returned.
#'
#' @param data A `QFeatures`.
#' @param comparison A `character(1)`, the name of the comparison 
#' (`[cond1]_vs_[cond2]` or `[cond]_vs_(all-[cond])`).
#'
#' @return A `SummarizedExperiment`.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' comp <- Get_Pairwisecomparison_Names(getlogFC(subR25prot))[1]
#' GetdatasetToAnalyze(subR25prot, comp)
#' 
#' @importFrom SummarizedExperiment rowData
#' @importFrom DaparToolshed design_qf
#'
#' @export
#'
GetdatasetToAnalyze <- function(data,
                                comparison){
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class `QFeatures`")
  }
  if (!is.character(comparison) || length(comparison) != 1L || is.na(comparison)) {
    stop("`comparison` must be a single character string.")
  }
  
  if (grepl("_vs_(all-", comparison, fixed = TRUE)) {
    datasetToAnalyze <- data[[length(data)]]
    
  } else {
    split <- strsplit(comparison, "_vs_", fixed = TRUE)[[1]]
    cond <- DaparToolshed::design_qf(data)$Condition %in% split
    datasetToAnalyze <- data[[length(data)]][, cond]
    SummarizedExperiment::rowData(datasetToAnalyze)$qMetacell <- SummarizedExperiment::rowData(datasetToAnalyze)$qMetacell[, cond]
  }
  
  return(datasetToAnalyze)
}


#' @title Pushed p-values
#'
#' @description Pushes p-values: the p-values of the selected proteins 
#' (`command = "delete"`) or of all the other proteins (`command = "keep"`) 
#' are set to a value slightly above 1, which marks them as pushed. The table 
#' and the list of pushed proteins are updated accordingly.
#'
#' @param data A `SummarizedExperiment` containing the hypothesis test 
#' results (see [DaparToolshed::HypothesisTest()]).
#' @param ind A `numeric()`, the row indices of the selected proteins.
#' @param command A `character(1)`: `"delete"` pushes the selected proteins, 
#' `"keep"` pushes all the others.
#' @param query A `character(1)`, the query used to select the proteins.
#' @param comparison A `character(1)`, the name of the comparison.
#' @param dt A `data.frame`, the table of the pushed p-values operations.
#' @param pushed A `list` of the row indices of the proteins pushed so far, 
#' named by comparison.
#'
#' @return A `list` with three elements: `data` (updated), `dt` (with one more 
#' row: comparison, query, number pushed, total pushed and total non pushed) 
#' and `pushed` (updated).
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' idx <- which(is.na(SummarizedExperiment::assay(subR25prot[[length(subR25prot)]])))
#' SummarizedExperiment::assay(subR25prot[[length(subR25prot)]])[idx] <- 0
#' res <- hypothesisTestProt(subR25prot,
#'                           method = "ttests",
#'                           logFC_thr = 1,
#'                           design = "OnevsOne",
#'                           ttest_type = "Welch",
#'                           swap = c(FALSE))
#' df <- cbind(res$AllPairwiseComp$logFC, res$AllPairwiseComp$P_Value)
#' DaparToolshed::HypothesisTest(subR25prot[[length(subR25prot)]]) <- as.data.frame(df)
#' last_se <- subR25prot[[length(subR25prot)]]
#' dt <- data.frame(comparison = "-", query = "-", nbPushed = "0", 
#'                  TotalPushed = "0", TotalNonPushed = nrow(last_se), 
#'                  stringsAsFactors = FALSE)
#' pushPvalues(last_se, ind = c(1, 4), command = "delete", query = "my query", 
#'             comparison = "A_vs_B", dt = dt, pushed = list())
#'
#' @importFrom DaparToolshed HypothesisTest
#' 
#' @export
#'
pushPvalues <- function(data,
                        ind,
                        command,
                        query,
                        comparison,
                        dt,
                        pushed){
  if (!inherits(data, "SummarizedExperiment")) {
    stop("`data` must be a SummarizedExperiment.")
  }
  if (!is.character(command) || length(command) != 1L || is.na(command) || 
      !command %in% c("delete", "keep")) {
    stop("`command` must be one of: 'delete', 'keep'.")
  }
  if (!is.character(comparison) || length(comparison) != 1L || is.na(comparison)) {
    stop("`comparison` must be a single character string.")
  }
  if (!is.data.frame(dt)) {
    stop("`dt` must be a data.frame.")
  }
  n <- nrow(data)
  if (!is.numeric(ind) || anyNA(ind) || any(ind < 1 | ind > n)) {
    txt <- paste0("`ind` must contain row indices between 1 and ", n, ".")
    stop(txt)
  }

  indices_to_push <- switch(command,
         delete = ind,
         keep = seq_len(nrow(data))[-(ind)])
  
  .pval <- paste0(comparison, '_pval')
  
  DaparToolshed::HypothesisTest(data)[indices_to_push, .pval] <- 1.00000000001
  
  comppushed <- unlist(pushed[comparison])
  comppushed <- unique(c(comppushed, indices_to_push))
  pushed[comparison] <- list(comppushed)
  
  nbpushed <- length(indices_to_push)
  totalpushed <- length(comppushed)
  totalnonpushed <- nrow(data) - totalpushed
  dt <- rbind(dt,
              c(comparison, query, nbpushed, totalpushed, totalnonpushed))
  
  
  return(list(data = data,
              dt = dt,
              pushed = pushed))
}


#' @title Update pushed DT
#'
#' @description Filters the table of pushed p-values operations on a 
#' comparison. The first row of `dt` is always kept, and, if it exists, the 
#' `comparison` column is removed from the resulting `data.frame`.
#'
#' @param dt A `data.frame`.
#' @param comparison A `character(1)`, the name of the comparison.
#'
#' @return A `data.frame`.
#'
#' @examples
#' dt <- data.frame(comparison = "-", query = "-", nbPushed = "0", 
#'                  TotalPushed = "0", TotalNonPushed = nrow(last_se), 
#'                  stringsAsFactors = FALSE)
#' updatePushedDT(dt, "A_vs_B")
#'
#' @export
#'
updatePushedDT <- function(dt,
                           comparison){
  if (!is.data.frame(dt)) {
    stop("`dt` must be a data.frame.")
  }
  
  dt <- rbind(dt[1, ], dt[which(dt$comparison == comparison), ])
  idx <- which(names(dt) == "comparison")
  if (length(idx) != 0) {
    dt <- dt[, -idx]
  }
  
  return(dt)
}


#' @title Comparison names
#'
#' @description Gets the names of the comparisons from the names of the 
#' columns of the tests results.
#'
#' @param data A `data.frame` or `matrix` of tests results, with columns named 
#' `[comparison]_logFC` and/or `[comparison]_pval`.
#'
#' @return A `character()` containing the unique names of the comparisons.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' Get_Pairwisecomparison_Names(getlogFC(subR25prot))
#'
#' @export
#'
Get_Pairwisecomparison_Names <- function(data){
  .names <- colnames(data)
  .names <- gsub('_logFC', '', .names, fixed = TRUE)
  .names <- gsub('_pval', '', .names, fixed = TRUE)
  
  return(unique(.names))
}


#' @title PipelineProtein pairwise comparison sub-step
#'
#' @description Does what has to be done at the end of the pairwise comparison 
#' sub-step of the PipelineProtein: records the comparison, the push queries 
#' and the number of pushed p-values in the history.
#'
#' @param history A `data.frame`, the processing history. If `NULL`, a new 
#' history is initialised.
#' @param comparison A `character(1)`, the name of the comparison.
#' @param dt A `data.frame` with a `query` column, the table of the pushed 
#' p-values operations. Its first row is a placeholder and is ignored.
#' @param pushed A `numeric(1)`, the number of the proteins pushed.
#' 
#' @return A `list` containing the updated history.
#'
#' @examples
#' dt <- data.frame(comparison = "-", query = "this is a query", 
#'                  nbPushed = "0", TotalPushed = "0", TotalNonPushed = 100, 
#'                  stringsAsFactors = FALSE)
#' history <- Prostar2::InitializeHistory()
#' pairwiseComparisonProt(history, "A_vs_B", dt, 10)
#'
#' @export
#'
pairwiseComparisonProt <- function(history,
                                   comparison,
                                   dt,
                                   pushed){
  if (!is.data.frame(dt) || !"query" %in% colnames(dt)) {
    stop("`dt` must be a data.frame with a 'query' column.")
  }
  if (!is.numeric(pushed) || length(pushed) != 1L || is.na(pushed) || logFC_thr < 0) {
    stop("`pushed` must be a single positive number.")
  }
  if (is.null(history)){
    history <- Prostar2::InitializeHistory()
  }
  
  query_list <- unlist(dt[, "query"])
  if (length(query_list) > 1){
    query <- paste(query_list[-1], collapse = " ; ")
  } else {
    query <- "-"
  }
  
  # History
  params <- list(Comparison = comparison,
                 "Push pval query" = query,
                 "Nb pushed pval" = nbPushed)
  for (nm in names(params)) {
    history <- Prostar2::Add2History(history, "DA", "Pairwisecomparison", nm, params[[nm]])
  }
  
  return(list(history = history))
}


#' @title Calibration methods
#' 
#' @description Gets the available calibration methods.
#' 
#' @return A named `character` vector, the names are the labels to display and 
#'  the values are the method identifiers.
#' 
#' @examples 
#' GetCalibMethod()
#' 
#' @export
#' 
GetCalibMethod <- function(){
  calibMethod_Choices <- c(
    "Benjamini-Hochberg",
    "st.boot", "st.spline",
    "langaas", "jiang", "histo",
    "pounds", "abh", "slim",
    "numeric value"
  )
  names(calibMethod_Choices) <- calibMethod_Choices
  
  return(calibMethod_Choices)
}


#' @title Clean p-values
#' 
#' @description Removes the pushed p-values. Pushed p-values are the ones
#' strictly greater than 1 (see [pushPvalues()]). Missing values are kept.
#'
#' @param pval A `numeric()`, a vector of p-values.
#'
#' @return A `numeric()`, the p-values that were not pushed.
#'
#' @examples
#' getPValueNonPushed(c(0.01, 1.00000000001, 0.5, NA))
#' 
#' @export
#' 
getPValueNonPushed <- function(pval){
  pval <- pval[is.na(pval) | pval <= 1]
  return(pval)
}


#' @title Get calibration method
#'
#' @description Converts a calibration method chosen by the user into the
#' value expected by the computation of the adjusted p-values.
#'
#' @param calibration_method A `character(1)`, the calibration method.
#' @param numeric_value A `numeric(1)` between 0 and 1, the pi0 value. Required 
#' for `calibration_method = "numeric value"`.
#'
#' @return `1` for `"Benjamini-Hochberg"`, `numeric_value` for 
#' `"numeric value"`, and the method name (a `character(1)`) otherwise.
#'
#' @examples
#' get_calibration_method("Benjamini-Hochberg")
#' get_calibration_method("numeric value", 0.8)
#' get_calibration_method("abh")
#'
#' @export
#'
get_calibration_method <- function(calibration_method, 
                                   numeric_value = NULL){
  if (!is.character(calibration_method) || length(calibration_method) != 1L || is.na(calibration_method)) {
    stop("`calibration_method` must be a single character string.")
  }
  
  if (calibration_method == "Benjamini-Hochberg") {
    calibMethod <- 1
    
  } else if (calibration_method == "numeric value") {
    if (!is.numeric(numeric_value) || length(numeric_value) != 1L || 
        is.na(numeric_value) || numeric_value < 0 || numeric_value > 1) {
      stop("`numeric_value` must be a single number between 0 and 1.")
    }
    calibMethod <- numeric_value
    
  } else {
    calibMethod <- calibration_method
  }
  return(calibMethod)
}


#' @title PipelineProtein p-value calibration sub-step
#'
#' @description Does what has to be done at the end of the p-value calibration 
#' sub-step of the PipelineProtein: records the calibration parameters in the 
#' history.
#'
#' @param history A `data.frame`, the processing history. If `NULL` 
#' (default), a new history is initialised.
#' @param calibmet The calibration method, as returned by 
#' [get_calibration_method()]: `1` (Benjamini-Hochberg), another number 
#' (user-defined pi0) or a method name. 
#' @param pi0 A `numeric(1)` between 0 and 1, the proportion of non-DA 
#' proteins. `NULL` to skip.
#' @param h1concent A `numeric(1)` between 0 and 1, the concentration of DA 
#' proteins. `NULL` to skip.
#' @param unifunder A `numeric(1)`, the uniformity underestimation. `NULL` 
#' to skip.
#'
#' @return A `list` containing the updated history.
#'
#' @examples
#' pvalCalibrationProt(NULL, "abh", pi0 = 0.8, h1concent = 0.2,
#'                     unifunder = 0.1)
#'
#' @importFrom cp4p calibration.plot
#'
#' @export
#'
pvalCalibrationProt <- function(history,
                    calibmet,
                    pi0,
                    h1concent,
                    unifunder){
  if (is.null(calibmet) || length(calibmet) != 1L || is.na(calibmet)) {
    stop("`calibmet` must be a single, non-missing value.")
  }
  if (!is.null(pi0)) {
    if (!is.numeric(pi0) || length(pi0) != 1L || is.na(pi0) || pi0 < 0 || pi0 > 1) {
      stop("`pi0` must be a single number between 0 and 1.")
    }
  }
  if (!is.null(h1concent)) {
    if (!is.numeric(h1concent) || length(h1concent) != 1L || is.na(h1concent) || h1concent < 0 || h1concent > 1) {
      stop("`h1concent` must be a single number between 0 and 1.")
    }
  }
  
  if (is.null(history)){
    history <- Prostar2::InitializeHistory()
  }
  
  if (calibmet == 1) {
    method <- "Benjamini-Hochberg"
  } else if (is.numeric(calibmet)) {
    method <- "numeric value"
  } else {
    method <- calibmet
  }
  
  params <- list("Calibration method" = method)
  
  if (!is.null(pi0)) {
    params[["pi0"]] <- pi0
    params[["Non-DA protein proportion"]] <- round(100 * pi0, digits = 2)
  }
  if (!is.null(unifunder)) {
    params[["Uniformity underestimation"]] <- unifunder
  }
  if (!is.null(h1concent)) {
    params[["DA protein concentration"]] <- round(100 * h1concent, digits = 2)
  }
  
  # History
  for (nm in names(params)) {
    history <- Prostar2::Add2History(history, "DA", "Pairwisecomparison", nm, params[[nm]])
  }
  
  return(list(history = history))
}


#' @title Warning text FDR
#'
#' @description Builds a warning text in case the number of selected proteins 
#' is too low compared to the FDR (less than one false discovery expected).
#'
#' @param fdr A `numeric(1)` between 0 and 1, the FDR.
#' @param n_significant A `numeric(1)`, the number of selected proteins.
#'
#' @return `NULL` if at least one false discovery is expected, otherwise a 
#' `character(1)` with the warning.
#'
#' @examples
#' fdr_warning_text(0.01, 20)
#' fdr_warning_text(0.05, 100)
#'
#' @export
#'
fdr_warning_text <- function(fdr, 
                             n_significant) {
  if (!is.numeric(fdr) || length(fdr) != 1L || is.na(fdr) || fdr < 0 || fdr > 1) {
    stop("`fdr` must be a single number between 0 and 1.")
  }
  if (!is.numeric(n_significant) || length(n_significant) != 1L || is.na(n_significant) || n_significant < 0) {
    stop("`n_significant` must be a single positive number.")
  }
  
  expected_false <- fdr * n_significant
  
  if (expected_false < 1) {
    paste0(
      "With such a dataset size (", n_significant,
      " selected discoveries), an FDR of ",
      round(100 * fdr, 2),
      "% should be cautiously interpreted as strictly less than one ",
      "discovery (", round(expected_false, 2),
      ") is expected to be false"
    )
  } else {
    NULL
  }
}


#' @title Count selected proteins
#'
#' @description Counts the proteins that pass the p-value and logFC 
#' thresholds. A threshold set to `NULL` is not applied.
#'
#' @param pval_table A `data.frame` with (at least) the columns `P_Value` and 
#' `logFC`.
#' @param thpval A `numeric(1)`, the p-value threshold on the `-log10` scale 
#' (a protein is selected if `-log10(P_Value) >= thpval`), or `NULL`.
#' @param thlogfc A `numeric(1)`, the logFC threshold (a protein is selected 
#' if `abs(logFC) >= thlogfc`), or `NULL`.
#'
#' @return A `numeric(1)`, the number of selected proteins.
#'
#' @examples
#' tab <- data.frame(P_Value = c(0.001, 0.2, 0.04), logFC = c(2, 3, 0.2))
#' count_selected_prot(tab, thpval = 1.3, thlogfc = 1)
#'
#' @export
#'
count_selected_prot <- function(pval_table, 
                                thpval, 
                                thlogfc) {
  keep <- rep(TRUE, nrow(pval_table))
  
  if (!is.null(thpval)) {
    keep <- keep & (-log10(pval_table$P_Value) >= thpval)
  }
  if (!is.null(thlogfc)) {
    keep <- keep & (abs(pval_table$logFC) >= thlogfc)
  }
  keep <- sum(keep, na.rm = TRUE)
  
  return(keep)
}


#' @title Selected items box
#'
#' @description Builds the UI box summarising the number of proteins 
#' selected.
#'
#' @param data A `SummarizedExperiment`.
#' @param pval_table A `data.frame` with (at least) the columns `P_Value` and 
#' `logFC` (see [count_selected_prot()]).
#' @param thpval A `numeric(1)`, the p-value threshold on the `-log10` scale.
#' @param thlogfc A `numeric(1)`, the logFC threshold.
#' @param pushed A `numeric(1)`, the number of pushed proteins.
#'
#' @return A `shiny.tag.list`, the UI of the box.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' tab <- data.frame(P_Value = c(0.001, 0.2), logFC = c(2, 3))
#' box_selected_items(subR25prot[[1]], tab, thpval = 1.3, thlogfc = 1, pushed = 0)
#'
#' @importFrom DaparToolshed typeDataset
#'
#' @export
#'
box_selected_items <- function(data,
                               pval_table,
                               thpval,
                               thlogfc,
                               pushed) {
  if (!inherits(data, "SummarizedExperiment")) {
    stop("`data` must be a SummarizedExperiment.")
  }
  if (!is.numeric(thpval) || length(thpval) != 1L || is.na(thpval) || thpval < 0) {
    stop("`thpval` must be a single positive number.")
  }
  if (!is.numeric(thlogfc) || length(thlogfc) != 1L || is.na(thlogfc) || thlogfc < 0) {
    stop("`thlogfc` must be a single positive number.")
  }
  if (!is.numeric(pushed) || length(pushed) != 1L || is.na(pushed) || logFC_thr < 0) {
    stop("`pushed` must be a single positive number.")
  }
  
  A <- nrow(data)
  B <- A - pushed
  C <- count_selected_prot(pval_table = pval_table,
                           thpval = thpval,
                           thlogfc = thlogfc)
  D <- A - C
  datatype <- DaparToolshed::typeDataset(data)
  
  shiny::tagList(
    shiny::div(
      class = "bloc_page",
      shiny::p(paste0("Total number of ", datatype, "(s) = ", A)),
      shiny::tags$em(shiny::p(
        style = "padding:0 0 0 20px;",
        paste0("Total remaining after push p-values = ", B)
      )),
      shiny::p(paste0("Number of selected ", datatype, "(s) = ", C)),
      shiny::p(paste0("Number of non selected ", datatype, "(s) = ", D))
    ),
    shiny::tags$style(shiny::HTML(".bloc_page {
                          max-width: 400px;
                          background: #ffffff;
                          border: 1px solid #dddddd;
                          border-radius: 6px;
                          padding: 18px;
                          box-shadow: 0 2px 6px rgba(0,0,0,0.08);
                          margin-top: 20px;
                          }"))
  )
}

#' @title Count significant proteins
#'
#' @description Counts the proteins flagged as differentially abundant in a 
#' comparison.
#'
#' @param pval_table A `data.frame` with a column 
#' `isDifferential ([comparison])` (see [build_pval_table()]).
#' @param comparison A `character(1)`, the name of the comparison.
#'
#' @return A `numeric(1)`, the number of significant proteins.
#'
#' @examples
#' tab <- data.frame("isDifferential (A_vs_B)" = c(0, 1, 1),
#'                   check.names = FALSE)
#' count_significant(tab, "A_vs_B")
#'
#' @export
#'
count_significant <- function(pval_table, 
                              comparison) {
  column <- paste0("isDifferential (", comparison, ")")
  if (!column %in% colnames(pval_table)) {
    txt <- paste0("Column '", column, "' not found in `pval_table`.")
    stop(txt)
  }
  return(sum(pval_table[[column]] == 1))
}


#' @title Compute FDR
#'
#' @description Computes the FDR: the largest adjusted p-value among the 
#' selected proteins (those passing both the p-value and the logFC 
#' thresholds). If no protein is selected, the FDR is 1.
#'
#' @param pval_table A `data.frame` with the columns `Adjusted_PValue`, 
#' `Log_PValue` and `logFC`.
#' @param thpval A `numeric(1)`, the p-value threshold on the `-log10` scale.
#' @param thlogfc A `numeric(1)`, the logFC threshold.
#'
#' @return A `numeric(1)`, the FDR.
#'
#' @examples
#' tab <- data.frame(Adjusted_PValue = c(0.01, 0.04, 0.5),
#'                   Log_PValue = c(3, 2, 0.2),
#'                   logFC = c(2, 1.5, 0.1))
#' compute_fdr(tab, thpval = 1.3, thlogfc = 1)
#'
#' @export
#'
compute_fdr <- function(pval_table, 
                        thpval, 
                        thlogfc) {
  if (!is.numeric(thpval) || length(thpval) != 1L || is.na(thpval)) {
    stop("`thpval` must be a single number.")
  }
  if (!is.numeric(thlogfc) || length(thlogfc) != 1L || is.na(thlogfc) || thlogfc < 0) {
    stop("`thlogfc` must be a single positive number.")
  }
  
  selected <- which(pval_table$Log_PValue >= thpval)
  excluded <- which(abs(pval_table$logFC) < thlogfc)
  selected <- setdiff(selected, excluded)
  
  adj <- pval_table$Adjusted_PValue[selected]
  adj <- adj[!is.na(adj)]
  
  if (length(adj) > 0) {
    fdr <- as.numeric(max(adj))
  } else {
    fdr <- 1
  }
  
  return(fdr)
}


#' @title Build p-value table
#'
#' @description Builds the table of the p-values and other information 
#' (logFC, adjusted p-values, differential status and tooltips) of a 
#' comparison. Pushed p-values (see [pushPvalues()]) are excluded from the 
#' computation of the adjusted p-values, and the p-values of the proteins whose 
#' logFC is under the threshold are set to 1 before adjustment. The thresholds 
#' are applied to the unrounded logFC.
#'
#' @param data A `SummarizedExperiment` containing the hypothesis test results.
#' @param comparison A `character(1)`, the name of the comparison.
#' @param thlogfc A `numeric(1)`, the logFC threshold.
#' @param thpval A `numeric(1)`, the p-value threshold on the `-log10` scale.
#' @param calibration_method The calibration method, as returned by 
#' [get_calibration_method()].
#' @param tooltip_info A `character()`, the names of the `rowData` columns to 
#' add to the table as tooltips.
#'
#' @return A `data.frame` with the columns `id`, `logFC`, `P_Value`, 
#' `Log_PValue`, `Adjusted_PValue` and `isDifferential` (all but `id` 
#' suffixed with ` ([comparison])`), followed by the tooltip columns.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' idx <- which(is.na(SummarizedExperiment::assay(subR25prot[[length(subR25prot)]])))
#' SummarizedExperiment::assay(subR25prot[[length(subR25prot)]])[idx] <- 0
#' res <- hypothesisTestProt(subR25prot, method = "ttests", logFC_thr = 1,
#'                           design = "OnevsOne", ttest_type = "Welch",
#'                           swap = c(FALSE))
#' df <- cbind(res$AllPairwiseComp$logFC, res$AllPairwiseComp$P_Value)
#' DaparToolshed::HypothesisTest(subR25prot[[length(subR25prot)]]) <- as.data.frame(df)
#' build_pval_table(subR25prot[[length(subR25prot)]], "25fmol_vs_10fmol", 
#'                  thlogfc = 1, thpval = 1.3, calibration_method = 1)
#'
#' @importFrom SummarizedExperiment rowData
#' @importFrom DaparToolshed HypothesisTest diffAnaComputeAdjustedPValues
#'
#' @export
#'
build_pval_table <- function(data,
                             comparison,
                             thlogfc,
                             thpval,
                             calibration_method,
                             tooltip_info = NULL) {
  ht <- DaparToolshed::HypothesisTest(data)
  
  cols <- paste0(comparison, c("_logFC", "_pval"))
  if (!all(cols %in% colnames(ht))) {
    stop("Column(s) not found in the hypothesis test results: ",
         paste(setdiff(cols, colnames(ht)), collapse = ", "), ".",
         call. = FALSE)
  }
  logfc <- ht[, cols[1]]
  pval  <- ht[, cols[2]]
  
  isPushed <- !is.na(pval) & pval > 1
  lowFC    <- !is.na(logfc) & abs(logfc) < thlogfc
  
  pval_table <- data.frame(
    id = rownames(data),
    logFC = logfc,
    P_Value = pval,
    Log_PValue = -log10(pval),
    Adjusted_PValue = NA_real_,
    isDifferential = 0
  )
  
  # Significant proteins
  signif_items <- which(pval_table$Log_PValue >= thpval &
                          abs(logfc) >= thlogfc)
  pval_table$isDifferential[signif_items] <- 1
  
  # Push to 1 the p-values of the proteins with a logFC under the threshold,
  # and leave out the pushed p-values
  pval_pushfc <- pval
  pval_pushfc[lowFC & !isPushed] <- 1
  
  adjusted <- DaparToolshed::diffAnaComputeAdjustedPValues(
    pval_pushfc[!isPushed],
    calibration_method
  )
  pval_table$Adjusted_PValue[!isPushed] <- adjusted
  
  pval_table$logFC           <- signif(round(pval_table$logFC, digits = 3), 4)
  pval_table$P_Value         <- signif(pval_table$P_Value, 4)
  pval_table$Adjusted_PValue <- signif(pval_table$Adjusted_PValue, 4)
  pval_table$Log_PValue      <- signif(pval_table$Log_PValue, 4)
  
  if (length(tooltip_info) > 0L) {
    rd <- SummarizedExperiment::rowData(data)
    missingCols <- setdiff(tooltip_info, colnames(rd))
    if (length(missingCols) > 0L) {
      stop("Tooltip column(s) not found in the rowData: ",
           paste(missingCols, collapse = ", "), ".", call. = FALSE)
    }
    tmp <- as.data.frame(rd[, tooltip_info, drop = FALSE], optional = TRUE)
    pval_table <- cbind(pval_table, tmp)
  }
  
  colnames(pval_table)[2:6] <- paste0(colnames(pval_table)[2:6],
                                      " (", comparison, ")")
  rownames(pval_table) <- rownames(data)
  
  return(pval_table)
}


#' @title Make DT selected proteins
#'
#' @description Makes the interactive table of the selected proteins. 
#' Differential proteins are highlighted.
#'
#' @param pval_table A `data.frame`, as returned by [build_pval_table()].
#' @param view_adj A `logical(1)`. If `TRUE`, the adjusted p-values are shown 
#' and the table is sorted by increasing adjusted p-value. If `FALSE`, the 
#' `-log10` p-values and adjusted p-values are hidden and the table can be 
#' sorted by the user.
#' @param comparison A `character(1)`, the name of the comparison.
#'
#' @return A `datatable`.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' idx <- which(is.na(SummarizedExperiment::assay(subR25prot[[length(subR25prot)]])))
#' SummarizedExperiment::assay(subR25prot[[length(subR25prot)]])[idx] <- 0
#' res <- hypothesisTestProt(subR25prot, method = "ttests", logFC_thr = 1,
#'                           design = "OnevsOne", ttest_type = "Welch",
#'                           swap = c(FALSE))
#' df <- cbind(res$AllPairwiseComp$logFC, res$AllPairwiseComp$P_Value)
#' DaparToolshed::HypothesisTest(subR25prot[[length(subR25prot)]]) <- as.data.frame(df)
#' tab <- build_pval_table(subR25prot[[length(subR25prot)]], "25fmol_vs_10fmol", 
#'                         thlogfc = 1, thpval = 1.3, calibration_method = 1)
#' makeDTselectedProt(tab, view_adj = TRUE, comparison = "25fmol_vs_10fmol")
#'
#' @export
#'
makeDTselectedProt <- function(pval_table,
                               view_adj,
                               comparison){
  if (!is.logical(view_adj) || length(view_adj) != 1L || is.na(view_adj)) {
    stop("`view_adj` must be TRUE or FALSE.")
  }
  
  if (view_adj){
    pval_table <- pval_table[order(pval_table$isDifferential, decreasing = TRUE), ]
    pval_table <- pval_table[order(pval_table$Adjusted_PValue, decreasing = FALSE), ]
    coldefs <- list(list(width = "200px", targets = "_all"))
  } else {
    name <- paste0(c('Log_PValue (', 'Adjusted_PValue ('),
                   as.character(comparison), ")")
    coldefs <- list(
      list(width = "200px", targets = "_all"),
      list(targets = (match(name, colnames(pval_table)) - 1), visible = FALSE))
  }
  
  DT::datatable(pval_table,
                escape = FALSE,
                rownames = FALSE,
                selection = 'none',
                options = list(initComplete = MagellanNTK::initComplete(),
                               dom = "frtip",
                               pageLength = 100,
                               scrollY = 500,
                               scrollX = TRUE,
                               scroller = TRUE,
                               server = FALSE,
                               columnDefs = coldefs,
                               ordering = !view_adj
                )
  ) |>
    DT::formatStyle(
      paste0("isDifferential (",
             as.character(comparison), ")"),
      target = "row",
      backgroundColor = DT::styleEqual(c(0, 1), c("white", "#E97D5E"))
    )
}


#' @title Create downloadable table
#'
#' @description Creates an Excel workbook with the table of a comparison. The 
#' cells flagging the differential proteins are colored.
#'
#' @param pval_table A `data.frame`, as returned by [build_pval_table()].
#' @param comparison A `character(1)`, the name of the comparison.
#'
#' @return An `openxlsx` workbook, to be saved with 
#' [openxlsx::saveWorkbook()].
#'
#' @examples
#' tab <- data.frame(id = c("a", "b"),
#'                   "isDifferential (A_vs_B)" = c(0, 1),
#'                   check.names = FALSE)
#' build_pairwise_comparison_workbook(tab, "A_vs_B")
#'
#' @export
#'
build_pairwise_comparison_workbook <- function(pval_table,
                                               comparison){
  .txt <- paste0("isDifferential (", as.character(comparison), ")")
  if (!.txt %in% colnames(pval_table)) {
    txt <- paste0("Column '", .txt, "' not found in `pval_table`.")
    stop(txt)
  }
  
  DA_Style <- openxlsx::createStyle(fgFill = "#E97D5E")
  hs1 <- openxlsx::createStyle(fgFill = "#DCE6F1",
                               halign = "CENTER",
                               textDecoration = "italic",
                               border = "Bottom")
  
  wb <- openxlsx::createWorkbook() # Create wb in R
  openxlsx::addWorksheet(wb, sheetName = "DA result") # create sheet
  openxlsx::writeData(wb,
                      sheet = 1,
                      as.character(comparison),
                      colNames = TRUE,
                      headerStyle = hs1
  )
  openxlsx::writeData(wb,
                      sheet = 1,
                      startRow = 3,
                      pval_table,
  )
  
  ll.DA.row <- which(pval_table[, .txt] == 1)
  ll.DA.col <- rep(which(colnames(pval_table) == .txt),
                   length(ll.DA.row) )
  
  openxlsx::addStyle(wb,
                     sheet = 1, 
                     cols = ll.DA.col,
                     rows = 3 + ll.DA.row, 
                     style = DA_Style
  )
  
  return(wb)
}


#' @title PipelineProtein FDR sub-step
#'
#' @description Does what has to be done at the end of the FDR sub-step of 
#' the PipelineProtein: records the parameters in the history and stores the 
#' p-value table in the last assay.
#'
#' @param data A `QFeatures`.
#' @param history A `data.frame`, the processing history. If `NULL` 
#' (default), a new history is initialised.
#' @param thpval A `numeric(1)`, the p-value threshold.
#' @param FDR A `numeric(1)` between 0 and 1, the FDR.
#' @param nbSignif A `numeric(1)`, the number of significant proteins.
#' @param pvalTable A `data.frame`, the p-value table to store (see 
#' [build_pval_table()]).
#'
#' @return A `list` with two elements: 
#' \item{data}{The `QFeatures` whose last assay contains the differential 
#' analysis}
#' \item{history}{The updated history.}
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' history <- Prostar2::InitializeHistory()
#' tab <- data.frame("Col" = rep(NA, nrow(subR25prot[[length(subR25prot)]])))
#' fdrProt(subR25prot, history, thpval = 1.3, FDR = 0.05,
#'         nbSignif = 42, pvalTable = tab)
#'
#' @export
#'
fdrProt <- function(data, 
                    history = NULL,
                    thpval,
                    FDR,
                    nbSignif,
                    pvalTable){
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class QFeatures")
  }
  if (!is.numeric(FDR) || length(FDR) != 1L || is.na(FDR) || FDR < 0 || FDR > 1) {
    stop("`FDR` must be a single positive number.")
  }
  if (is.null(history)){
    history <- Prostar2::InitializeHistory()
  }
  
  DaparToolshed::DifferentialAnalysis(data[[length(data)]]) <- pvalTable  
  
  params <- list("P-value threshold" = thpval,
                 "% FDR" = round(100 * FDR, digits = 2),
                 "Nb significant" = nbSignif)
  for (nm in names(params)) {
    history <- Prostar2::Add2History(history, "DA", "FDR", nm, params[[nm]])
  }
  
  return(list(history = history, data = data))
}
