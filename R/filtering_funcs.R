#' @title Cell metadata filtering
#'
#' @description Applies a cell metadata filter to the last assay of a 
#' `QFeatures` object, keeps only the newly filtered assay (renamed 
#' `"Cellmetadatafiltering"`) and updates the processing history.
#'
#' @param data A `QFeatures`.
#' @param filters A `list` of filters, as accepted by 
#' [DaparToolshed::filterFeaturesOneSE()].
#' @param query A `character(1)`, the query describing the filtering.
#' @param history A `data.frame`, the processing history.
#' @param original_length A `numeric(1)`, the number of assays in the dataset 
#' before filtering.
#'
#' @return A `list` with three elements: 
#' \item{data}{The filtered `QFeatures`.}
#' \item{summary}{The query, the number of deleted rows and the number of 
#'                remaining rows.}
#' \item{history}{The updated history.}
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' filter <- DaparToolshed::FunctionFilter('qMetacellOnConditions',
#'                                         cmd = 'delete',
#'                                         mode = 'AtLeastOneCond',
#'                                         pattern = 'Missing POV',
#'                                         conds = SummarizedExperiment::colData(subR25prot)$Condition,
#'                                         percent = TRUE,
#'                                         th = 0.65,
#'                                         operator = '<')
#' query <- "Remove 'Missing POV' >0.65 in at least one cond"
#' history <- InitializeHistory()
#' 
#' cellmetadataFiltering(subR25prot, list(filter), query, history, original_length = length(subR25prot))
#'
#' @export
#'
cellmetadataFiltering <- function(data,
                                  filters,
                                  query,
                                  history = NULL,
                                  original_length) {
  if (!inherits(data, "QFeatures")) {
    stop("`data` must be of class 'QFeatures'.")
  }
  if (is.null(filters) || !is.list(filters) || length(filters) == 0L) {
    stop("`filters` must be a list containing at least one filter.")
  } 
  if (!is.character(query) || length(query) != 1L || is.na(query)) {
    stop("`query` must be a single character string.")
  }
  if (!is.numeric(original_length) || length(original_length) != 1L ||
      is.na(original_length)) {
    stop("`original_length` must be a single number.")
  }
  
  if (is.null(history)){
    history <- Prostar2::InitializeHistory()
  }
  
  # Apply filter
  res <- filterLastAssay(
    data = data,
    filters = filters,
    finalName = "Cellmetadatafiltering",
    original_length = original_length
  )
  
  # Update history
  history <- Prostar2::Add2History(history, "Filtering", "Cellmetadatafiltering", "query", query)
  
  return(list(data = res$data,
              summary = c(query, res$nbDeleted, res$nbRemaining),
              history = history))
}


#' @title Variable filtering
#'
#' @description Builds a variable filter from the widget values, applies it to 
#' the last assay of a `QFeatures` object, keeps only the newly filtered assay 
#' (renamed `"Variablefiltering"`) and updates the processing history.
#'
#' @param data A `QFeatures`.
#' @param widgets A named `list`, all widget values. Must contain 
#' `Variablefiltering_value`, `Variablefiltering_operator`, 
#' `Variablefiltering_cname` and `Variablefiltering_keep_vs_remove`.
#' @param history A `data.frame`, the processing history.
#' @param original_length A `numeric(1)`, the number of assays in the dataset 
#' before filtering.
#'
#' @return A `list` with three elements: 
#' \item{data}{The filtered `QFeatures`.}
#' \item{summary}{The query, the number of deleted rows and the number of 
#'                remaining rows.}
#' \item{history}{The updated history.}
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' widgets <- list(Variablefiltering_value = 2,
#'                 Variablefiltering_operator = "<",
#'                 Variablefiltering_cname = "Unique_peptides",
#'                 Variablefiltering_keep_vs_remove = "delete")
#'  history <- InitializeHistory()
#' 
#' variableFiltering(subR25prot, widgets, history, original_length = length(subR25prot))
#'
#' @export
#'
variableFiltering <- function(data,
                              widgets,
                              history,
                              original_length){
  if (!inherits(data, "QFeatures")) {
    stop("`data` must be of class 'QFeatures'.")
  }
  required <- paste0("Variablefiltering_",
                     c("value", "operator", "cname", "keep_vs_remove"))
  missingW <- setdiff(required, names(widgets))
  if (length(missingW) > 0L) {
    txt <- paste0("Missing widget value(s): ", paste(missingW, collapse = ", "))
    stop(txt)
  }
  if (!is.numeric(original_length) || length(original_length) != 1L ||
      is.na(original_length)) {
    stop("`original_length` must be a single number.")
  }
  
  if (is.null(history)){
    history <- Prostar2::InitializeHistory()
  }
  
  # Build filter and query
  args <- list(
    value = widgets$Variablefiltering_value,
    operator = widgets$Variablefiltering_operator,
    cname = widgets$Variablefiltering_cname,
    keep_vs_remove = widgets$Variablefiltering_keep_vs_remove,
    data = data
  )
  
  filters <- do.call(Variablefiltering_BuildVariableFilter, args)
  query  <- do.call(Variablefiltering_WriteQuery, args)

  if (!is.character(query) || length(query) != 1L || is.na(query)) {
    stop("`query` must be a single character string.")
  }

  # Apply filter
  res <- filterLastAssay(
    data = data,
    filters = list(filters),
    finalName = "Variablefiltering",
    original_length = original_length
  )
  
  # Update history
  history <- Prostar2::Add2History(history, "Filtering", "Variablefiltering", "query", query)
  
  return(list(data = res$data,
              summary = unlist(c(query, res$nbDeleted, res$nbRemaining)),
              history = history))
}


#' @title Create filter
#'
#' @description Create filter for variable filtering
#'
#' @param value A `character(1)` or `numeric(1)` the value to apply.
#' @param operator A `character(1)` of the operator used in the filter.
#' @param cname A `character(1)` of the column name.
#' @param keep_vs_remove A `character(1)`, either `"keep"` or `"delete"`: 
#' whether the filter is used to keep or to delete matching rows.
#' @param data A `QFeatures` corresponding to the dataset to which filters 
#' are applied.
#' @param i A `numeric(1)` or `character(1)` identifying the 
#' `SummarizedExperiment` to use. Defaults to the last assay.
#'
#' @return A `VariableFilter` (numeric or character) to apply on the dataset
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' 
#' Variablefiltering_BuildVariableFilter(value = 2,
#'                              operator = "<",
#'                              cname = "Unique_peptides",
#'                              keep_vs_remove = "delete",
#'                              data = subR25prot,
#'                              i = 1)
#'
#' @importFrom QFeatures VariableFilter
#'
#' @export
#'
Variablefiltering_BuildVariableFilter <- function(value,
                                                  operator,
                                                  cname,
                                                  keep_vs_remove,
                                                  data,
                                                  i = NULL){
  p <- prepareVariableFilter(value, operator, cname, keep_vs_remove, data, i)
  
  return(QFeatures::VariableFilter(field = p$cname,
                                   value = p$value,
                                   condition = p$operator,
                                   not = (p$keep_vs_remove == "delete")
    )
  )
}


#' @title Write query filtering
#'
#' @description Write query for variable filtering
#'
#' @inheritParams Variablefiltering_BuildVariableFilter
#'
#' @return A `character(1)`, the query of the filter
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' 
#' Variablefiltering_WriteQuery(value = 2,
#'                              operator = "<",
#'                              cname = "Unique_peptides",
#'                              keep_vs_remove = "delete",
#'                              data = subR25prot,
#'                              i = 1)
#'
#' @export
#'
Variablefiltering_WriteQuery <- function(value,
                                         operator,
                                         cname,
                                         keep_vs_remove,
                                         data,
                                         i = NULL){
  p <- prepareVariableFilter(value, operator, cname, keep_vs_remove, data, i)
  
  query <- paste0(
    p$keep_vs_remove, " values for which ",
    p$cname, " ", p$operator, " ", p$value)
  
  return(query)
}


#' @title Cell metadata filtering
#'
#' @description Validates the filter widgets and parses the value according to 
#' the type of the target column. Shared by the filter builder and the query 
#' writer.
#'
#' @inheritParams Variablefiltering_BuildVariableFilter
#'
#' @return A `list` with the verified variables (`value`, `operator`, `cname` 
#' and `keep_vs_remove`)
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' 
#' prepareVariableFilter(value = 2, operator = "<", cname = "Unique_peptides", 
#'                       keep_vs_remove = "delete", data = subR25prot)
# 
#' @importFrom SummarizedExperiment rowData
#' 
#' @export
#'
prepareVariableFilter <- function(value, 
                                  operator, 
                                  cname,
                                  keep_vs_remove, 
                                  data, 
                                  i = NULL) {
  if (is.null(value) || length(value) != 1L || is.na(value) || identical(as.character(value), "Enter value...")) {
    stop("`value` must be a single, non-missing value.")
  }
  if (is.null(operator) || length(operator) != 1L || is.na(operator) || identical(as.character(operator), "None")) {
    stop("`operator` must be a single, non-missing string.")
  }
  if (is.null(cname) || length(cname) != 1L || is.na(cname) || identical(as.character(cname), "None")) {
    stop("`cname` must be a single, non-missing string.")
  }
  if (is.null(keep_vs_remove) || length(keep_vs_remove) != 1L || is.na(keep_vs_remove) || !(keep_vs_remove %in% c("keep", "delete"))) {
    stop("`keep_vs_remove` must be either 'keep' or 'delete'.")
  }
  if (!inherits(data, "QFeatures")) {
    stop("`data` must be of class 'QFeatures'.")
  }
  
  if (is.null(i)) {
    i <- length(data)
  }
  if (length(i) != 1L ||
      (is.numeric(i) && (i < 1 || i > length(data))) ||
      (is.character(i) && !(i %in% names(data)))) {
    stop("`i` must identify a single assay of `data`.")
  }
  
  rowdata <- SummarizedExperiment::rowData(data[[i]])
  if (!(cname %in% colnames(rowdata))) {
    txt <- paste0("Column '", cname, "' not found in the rowData of the selected assay.")
    stop(txt)
  }
  
  if (is.numeric(rowdata[[cname]])) {
    expected_type <- "numeric"
  } else {
    expected_type <- "character"
  }
  
  val <- tryCatch(
    Extract_Value(value, expected_type),
    warning = function(w) NULL,
    error   = function(e) NULL
  )
  # Note: `0` and `FALSE` are valid values, so test for NULL/NA explicitly
  if (is.null(val) || length(val) != 1L || is.na(val)) {
    txt <- paste0("Cannot interpret `value` ('", value, "') as ", expected_type,
                  " for column '", cname, "'.")
    stop(txt)
  }
  
  return(list(value = val, 
              operator = operator, 
              cname = cname,
              keep_vs_remove = keep_vs_remove))
}


#' @title Cell metadata filtering
#'
#' @description Applies `filters` to the last assay of `data`, drops every 
#' assay created after `original_length` except the new filtered one, and 
#' renames it.
#'
#' @param data A `QFeatures`.
#' @param filters A filter, or a `list` of filters, as accepted by
#'   [DaparToolshed::filterFeaturesOneSE()].
#' @param finalName A `character(1)`, the name of the filtered assay.
#' @param original_length A `numeric(1)`, the number of assays in the dataset
#'   before filtering.
#'
#' @return A `list` with three elements: 
#' \item{data}{The filtered `QFeatures`.}
#' \item{nbDeleted}{The number of deleted row.}
#' \item{nbRemaining}{The number of remaining row.}
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' filter <- DaparToolshed::FunctionFilter('qMetacellOnConditions',
#'                                         cmd = 'delete',
#'                                         mode = 'AtLeastOneCond',
#'                                         pattern = 'Missing POV',
#'                                         conds = SummarizedExperiment::colData(subR25prot)$Condition,
#'                                         percent = TRUE,
#'                                         th = 0.65,
#'                                         operator = '<')
#' 
#' filterLastAssay(data = subR25prot, filters = list(filter), 
#'   finalName = "Cellmetadatafiltering", original_length = length(subR25prot))
# 
#' @importFrom SummarizedExperiment assay
#' @importFrom DaparToolshed filterFeaturesOneSE
#' @importFrom MagellanNTK Timestamp
#'
#' @export
#'
filterLastAssay <- function(data, 
                            filters, 
                            finalName,
                            original_length) {
  if (!inherits(data, "QFeatures")) {
    stop("`data` must be of class 'QFeatures'.")
  }
  if (is.null(filters) || length(filters) == 0L) {
    stop("`filters` must contain at least one filter.")
  } 
  if (!is.character(finalName) || length(finalName) != 1L || is.na(finalName) || !nzchar(finalName)) {
    stop("`finalName` must be a single non-empty character string.")
  }
  if (!is.numeric(original_length) || length(original_length) != 1L ||
      is.na(original_length)) {
    stop("`original_length` must be a single number.")
  }
  n0 <- length(data)
  if (n0 < 1L) {
    stop("`data` contains no assay.")
  }

  # Apply filter
  tmp <- DaparToolshed::filterFeaturesOneSE(object = data,
                                            i = n0,
                                            name = paste0("filtered", 
                                                          MagellanNTK::Timestamp()),
                                            filters = filters)
  new_length <- length(tmp)

  # Information about filtering
  nBefore <- nrow(data[[n0]])
  nAfter  <- nrow(tmp[[new_length]])
  
  nbDeleted  <- nBefore - nAfter
  nbRemaining <- nrow(SummarizedExperiment::assay(tmp[[new_length]]))

  # Keep only the newly filtered assay
  len_diff <- new_length - original_length
  if (len_diff == 0) {
    stop("Filtering did not create a new assay.")
  }

  dataOut <- keepDatasets(tmp, c(seq_len(original_length), new_length))

  # Rename filtered dataset
  names(dataOut)[length(dataOut)] <- finalName
  
  return(list(data = dataOut,
              nbDeleted   = nBefore - nAfter,
              nbRemaining = nAfter))
}

