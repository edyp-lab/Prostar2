#' @title Protein normalization
#'
#' @description Performs normalization on the last assay of a `QFeatures` and 
#' records the parameters used in the history.
#'
#' @param data A `QFeatures`.
#' @param method A `character(1)`, the normalization method. One of 
#' `"GlobalQuantileAlignment"`, `"SumByColumns"`, `"QuantileCentering"`, 
#' `"MeanCentering"`, `"LOESS"` or `"vsn"`.
#' @param history A `data.frame`, the processing history. If `NULL` 
#' (default), a new history is initialised.
#' @param quantile A `numeric(1)` between 0 and 1, the quantile of the 
#' intensity distribution used as reference. Used by `"QuantileCentering"` 
#' only; if `NULL`, `NA` is passed to the method and recorded in the history.
#' @param type A `character(1)`: `"overall"` to normalize the entire dataset at 
#' once, or `"within conditions"` to normalize each condition independently. 
#' Required by all methods except `"GlobalQuantileAlignment"`.
#' @param scaling A `logical(1)`, whether variance reduction is performed. 
#' Required for `"MeanCentering"`.
#' @param subset.norm Optional selection of the proteins/peptides used to 
#' compute the normalization (in the form expected by DaparToolshed, e.g. row 
#' indices). If `NULL`, all proteins/peptides are used. Used by 
#' `"QuantileCentering"`, `"MeanCentering"` and `"SumByColumns"`.
#' @param span A `numeric(1)` between 0 and 1, the proportion of the other 
#' analytes considered to perform the regression. Required for `"LOESS"`.
#'
#' @return A `list` with two elements: 
#' \item{data}{The normalized data (a numeric matrix) as returned by the 
#' `DaparToolshed` normalization function.}
#' \item{history}{The updated history.}
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' normalizationProt(subR25prot, method = "GlobalQuantileAlignment")
#'
#' @export
#'
normalizationProt <- function(data,
                              method,
                              history = NULL,
                              quantile = NULL,
                              type = NULL,
                              scaling = NULL,
                              subset.norm = NULL,
                              span = NULL) {
  if (!inherits(data, "QFeatures")) {
    stop("`data` must be of class 'QFeatures'.")
  }
  if (length(data) < 1L) {
    stop("`data` contains no assay.")
  }
  choices <- c("GlobalQuantileAlignment", "QuantileCentering", "MeanCentering", "SumByColumns", "LOESS", "vsn")
  if (!is.character(method) || length(method) != 1L || is.na(method) || !(method %in% choices)) {
    txt <- paste0("`method` must be one of: ", paste(choices, collapse = ", "), ".")
    stop(txt)
  }
  
  if (!method != "GlobalQuantileAlignment") {
    choices <- c("overall", "within conditions")
    if (!is.character(type) || length(type) != 1L || is.na(type) || !(type %in% choices)) {
      txt <- paste0("`type` must be one of: ", paste0("'", choices, "'", collapse = ", "), ".")
      stop(txt)
    }
  }
  
  if (is.null(history)){
    history <- Prostar2::InitializeHistory()
  }
  
  design <- SummarizedExperiment::colData(data)
  if (!("Condition" %in% colnames(design))) {
    stop("`colData(data)` must contain a 'Condition' column.")
  }

  conds <- design[, "Condition"]
  qdata <- SummarizedExperiment::assay(data, length(data))
  
  params <- list(method = method)
  
  
  
  tmp <- switch(
    method,
    GlobalQuantileAlignment = DaparToolshed::GlobalQuantileAlignment(qdata),
    QuantileCentering = {
      if (!is.null(quantile)) {
        if (!is.numeric(quantile) || length(quantile) != 1L || is.na(quantile) || quantile < 0 || quantile > 1) {
          stop("`quantile` must be a single number between 0 and 1.")
        }
      }
      params <- c(params, list(quantile = quantile, type = type, subset.norm = subset.norm))
      
      DaparToolshed::QuantileCentering(qData = qdata,
                                       conds = conds,
                                       type = type,
                                       subset.norm = subset.norm,   
                                       quantile = quantile)
    },
    MeanCentering = {
      if (!is.logical(scaling) || length(scaling) != 1L || is.na(scaling)) {
        stop("`scaling` must be TRUE or FALSE.")
      }
      params <- c(params, list(varReduction = scaling, type = type, subset.norm = subset.norm))
      
      DaparToolshed::MeanCentering(qData = qdata,
                                   conds = conds,
                                   type = type,
                                   scaling = scaling,
                                   subset.norm = subset.norm)
    },
    SumByColumns = {
      params <- c(params, list(type = type, subset.norm = subset.norm))
      
      DaparToolshed::SumByColumns(qData = qdata,
                                  conds = conds,
                                  type = type,
                                  subset.norm = subset.norm)
    },
    LOESS = {
      if (!is.numeric(span) || length(span) != 1L || is.na(span) || span < 0 || span > 1) {
        stop("`span` must be a single number between 0 and 1.")
      }
      params <- c(params, list(type = type, spanLOESS = span))
      
      DaparToolshed::LOESS(qData = qdata,
                           conds = conds,
                           type = type,
                           span = span)
    },
    vsn = {
      params <- c(params, list(type = type))
      
      DaparToolshed::vsn(qData = qdata,
                         conds = conds,
                         type = type)
    }
  )

  for (nm in names(params)) {
    history <- Prostar2::Add2History(history, "Normalization", "Normalization", nm, params[[nm]])
  }
  
  return(list(data = tmp, 
              history = history))
}


#' @title Peptide normalization
#'
#' @description Performs normalization on the last assay of a `QFeatures` and 
#' records the parameters used in the history.
#'
#' @inheritParams normalizationProt
#'
#' @return A `list` with two elements: 
#' \item{data}{The normalized data (a numeric matrix) as returned by the 
#' `DaparToolshed` normalization function.}
#' \item{history}{The updated history.}
#'
#' @examples
#' data(subR25pept, package = "DaparToolshed")
#' normalizationPept(subR25pept,
#'                   method = "GlobalQuantileAlignment")
#'
#' @export
#'
normalizationPept <- function(data,
                              method,
                              history = NULL,
                              quantile = NULL,
                              type = NULL,
                              scaling = NULL,
                              subset.norm = NULL,
                              span = NULL) {
  res <- normalizationProt(
          data = data,
          method = method,
          quantile = quantile,
          type = type,
          scaling = scaling,
          subset.norm = subset.norm,
          span = span,
          history = history
        )
  
  return(res)
}
