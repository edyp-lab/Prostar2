#' @title Protein POV imputation methods
#' 
#' @description Get imputation methods for proteins for missing POV
#' (Partially Observed Values).
#'
#' @return A named `character` vector. The names are the labels to display and 
#' the values are the method identifiers expected by [imputationProtPOV()].
#' 
#' @examples 
#' GetPOVimputMet()
#' 
#' @export
#' 
GetPOVimputMet <- function(){
  met <- list("slsa" = "slsa", "Det quantile" = "detQuantile", "KNN" = "KNN")
  return(met)
}


#' @title Protein MEC imputation methods
#' 
#' @description Get imputation methods for proteins for missing MEC
#' (Missing in the Entire Condition).
#'
#' @return A named `character` vector. The names are the labels to display and 
#' the values are the method identifiers expected by [imputationProtMEC()].
#' 
#' @examples 
#' GetMECimputMet()
#' 
#' @export
#' 
GetMECimputMet <- function(){
  met <- list("Det quantile" = "detQuantile", "Fixed value" = "fixedValue")
  return(met)
}


#' @title Protein POV imputation
#'
#' @description Performs imputation of missing POV on the last assay of a 
#' `QFeatures` and records the parameters used in the history.
#'
#' @param data A `QFeatures`.
#' @param method A `character(1)`, the imputation method. One of `"slsa"`, 
#' `"detQuantile"` or `"KNN"` (see [GetPOVimputMet()]).
#' @param history A `data.frame`, the processing history. If `NULL` 
#' (default), a new history is initialised.
#' @param quantile A `numeric(1)` between 0 and 100, the quantile used as the 
#' reference value. Required for `method = "detQuantile"`.
#' @param factor A `numeric(1)`, the multiplying factor applied to the chosen 
#' quantile value. Required for `method = "detQuantile"`.
#' @param n A `numeric(1)`, the number of neighbors. Required for 
#' `method = "KNN"`.
#'
#' @return A `list` with two elements: 
#' \item{data}{The imputed `SummarizedExperiment` as returned by the 
#' `DaparToolshed` imputation wrapper.}
#' \item{history}{The updated history.}
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' 
#' imputationProtPOV(subR25prot, method = "slsa")
#' 
#' imputationProtPOV(subR25prot, method = "detQuantile",
#'                           quantile = 2.5, factor = 1)
#' 
#' @importFrom DaparToolshed wrapperImputeSLSA wrapperImputeDetQuant wrapperImputeKNN design_qf
#'
#' @export
#'
imputationProtPOV <- function(data,
                              method,
                              history = NULL,
                              quantile = NULL,
                              factor = NULL,
                              n = NULL) {
  if (!inherits(data, "QFeatures")) {
    stop("`data` must be of class 'QFeatures'.")
  }
  if (length(data) < 1L) {
    stop("`data` contains no assay.")
  }
  choices <- unname(GetPOVimputMet())
  if (!is.character(method) || length(method) != 1L || is.na(method) || !(method %in% choices)) {
    txt <- paste0("`method` must be one of: ", paste(choices, collapse = ", "), ".")
    stop(txt)
  }
  
  if (is.null(history)){
    history <- Prostar2::InitializeHistory()
  }
  
  se <- data[[length(data)]]
  params <- list(algorithm = method)
  
  tmp <- switch(method,
    slsa = {
      DaparToolshed::wrapperImputeSLSA(obj = se,
                                       design = DaparToolshed::design_qf(data))
    },
    detQuantile = {
      if (!is.numeric(quantile) || length(quantile) != 1L || is.na(quantile) || quantile < 0 || quantile > 100) {
        stop("`quantile` must be a single number between 0 and 100.")
      }
      if (!is.numeric(factor) || length(factor) != 1L || is.na(factor)) {
        stop("`factor` must be a single number.")
      }
      
      params <- c(params, 
                  list(quantile = quantile, factor = factor))
      
      DaparToolshed::wrapperImputeDetQuant(obj = se,
                                           qval = quantile / 100,
                                           factor = factor,
                                           na.type = "Missing POV")
    },
    KNN = {
      if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 0) {
        stop("`n` must be a single strictly positive number.")
      }
      params <- c(params, list(K = n))
      DaparToolshed::wrapperImputeKNN(obj = se,
                                      grp = DaparToolshed::design_qf(data)$Condition,
                                      K = n)
    }
  )
  
  for (nm in names(params)) {
    history <- Prostar2::Add2History(history, "Imputation", "POVImputation", nm, params[[nm]])
  }
  
  return(list(data = tmp, history = history))
}


#' @title Protein MEC imputation
#'
#' @description Performs imputation of missing MEC on the last assay of a
#' `QFeatures` and records the parameters used in the history.
#'
#' @param data A `QFeatures`.
#' @param method A `character(1)`, the imputation method. One of 
#' `"detQuantile"` or `"fixedValue"` (see [GetMECimputMet()]).
#' @param history A `data.frame`, the processing history. If `NULL` 
#' (default), a new history is initialised.
#' @param quantile A `numeric(1)` between 0 and 100, the quantile used as the 
#' reference value. Required for `method = "detQuantile"`.
#' @param factor A `numeric(1)`, the multiplying factor applied to the chosen 
#' quantile value. Required for `method = "detQuantile"`.
#' @param fixVal A `numeric(1)`, the value used to impute all MEC. Required 
#' for `method = "fixedValue"`.
#'
#' @return A `list` with two elements: 
#' \item{data}{The imputed `SummarizedExperiment` as returned by the 
#' `DaparToolshed` imputation wrapper.}
#' \item{history}{The updated history.}
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' imputationProtMEC(subR25prot, method = "fixedValue", fixVal = 3)
#'
#' @importFrom DaparToolshed wrapperImputeDetQuant wrapperImputeFixedValue
#'
#' @export
#'
imputationProtMEC <- function(data,
                              method,
                              history = NULL,
                              quantile = NULL,
                              factor = NULL,
                              fixVal = NULL) {
  if (!inherits(data, "QFeatures")) {
    stop("`data` must be of class 'QFeatures'.")
  }
  if (length(data) < 1L) {
    stop("`data` contains no assay.")
  }
  choices <- unname(GetMECimputMet())
  if (!is.character(method) || length(method) != 1L || is.na(method) || !(method %in% choices)) {
    txt <- paste0("`method` must be one of: ", paste(choices, collapse = ", "), ".")
    stop(txt)
  }
  
  if (is.null(history)){
    history <- Prostar2::InitializeHistory()
  }
  
  se <- data[[length(data)]]
  params <- list(algorithm = method)
  
  tmp <- switch(method,
    detQuantile = {
      if (!is.numeric(quantile) || length(quantile) != 1L || is.na(quantile) || quantile < 0 || quantile > 100) {
        stop("`quantile` must be a single number between 0 and 100.")
      }
      if (!is.numeric(factor) || length(factor) != 1L || is.na(factor)) {
        stop("`factor` must be a single number.")
      }
      params <- c(params, list(quantile = quantile, factor = factor))
      
      DaparToolshed::wrapperImputeDetQuant(obj = se,
                                           qval = quantile / 100,
                                           factor = factor,
                                           na.type = "Missing MEC")
    },
    fixedValue = {
      if (!is.numeric(fixVal) || length(fixVal) != 1L || is.na(fixVal)) {
        stop("`fixVal` must be a single number.")
      }
      params <- c(params, list(fixVal = fixVal))
      
      DaparToolshed::wrapperImputeFixedValue(obj = se,
                                             fixVal = fixVal,
                                             na.type = "Missing MEC")
    }
  )
  
  for (nm in names(params)) {
    history <- Prostar2::Add2History(history, "Imputation", "MECImputation", nm, params[[nm]])
  }
  
  return(list(data = tmp, history = history))
}


#' @title Pirat missingness mechanism plot
#'
#' @description Plots the log of the (smoothed) missing value rate against the 
#' mean observed abundance of the peptides, with the linear regression line and 
#' its R-squared. Peptides are sorted by mean abundance and the missing rate is 
#' averaged over a sliding window of kernel_size=10 peptides.
#'
#' @param data A `list` in a Pirat compliant format, with a `peptides_ab` 
#' matrix (one column per peptide).
#'
#' @return Draws the plot and invisibly returns the fitted `lm` object.
#'
#' @examples
#' data(subbouyssie, package = "Pirat")
#' missmechPiratPlot(subbouyssie)
#'
#' @importFrom graphics par plot abline text
#' @importFrom stats lm
#'
#' @export
#'
missmechPiratPlot <- function(data){
  if (!is.list(data) || is.null(data$peptides_ab)) {
    stop("`data` must be a Pirat-compliant list with a `peptides_ab` element.")
  }
  
  graphics::par(mar = c(4,4,1,1))
  
  mv_rates <- colMeans(is.na(data$peptides_ab))
  mean_abund <- colMeans(data$peptides_ab, na.rm = TRUE)
  mean_abund_sorted <- sort(mean_abund, index.return = TRUE)
  mv_rates_sorted <- mv_rates[mean_abund_sorted$ix]
  
  kernel_size <- 10
  probs <- rep(0, length(mean_abund) - kernel_size + 1)
  for (i in seq_along(probs)) {
    probs[i] <- mean(mv_rates_sorted[i:(i + kernel_size - 1)])
  }
  not0 <- probs != 0
  m_ab_sorted <- mean_abund_sorted$x[not0]
  probs <- probs[not0]
  
  res.reg <- stats::lm(log(probs) ~ m_ab_sorted[seq_along(probs)])
  sum.reg.reg <- summary(res.reg)
  
  graphics::plot(m_ab_sorted[seq_along(probs)], 
                 log(probs),
                 ylab="log(p_mis)", 
                 xlab="observed mean")
  graphics::abline(res.reg, col="red")
  
  mylabel <- bquote(italic(R)^2 == .(format(summary(res.reg)$r.squared, digits = 3)))
  graphics::text(x = m_ab_sorted[1]+1, 
                 y = (log(probs)[1]+log(probs)[length(log(probs))])/2, 
                 labels = mylabel)
}


#' @title Peptide imputation
#'
#' @description Performs imputation on the last assay of a `QFeatures` with 
#' Pirat, impSeq or BPCA, and records the parameters used in the history.
#'
#' @param data A `QFeatures`.
#' @param method A `character(1)`, the imputation method. One of `"Pirat"`, 
#' `"impSeq"` or `"BPCA"`.
#' @param history A `data.frame`, the processing history. If `NULL` 
#' (default), a new history is initialised.
#' @param dataPirat The dataset in a Pirat compliant format. Required for 
#' `method = "Pirat"`.
#' @param extension A `character(1)`, the extension for Pirat. Required for 
#' `method = "Pirat"`.
#' @param alpha.factor A `numeric(1)`, the alpha factor for Pirat. By default 2.
#' @param nPcs A `numeric(1)`, the number of principal components for BPCA. 
#' It is rounded to the nearest integer. By default 2.
#'
#' @return A `list` with two elements: 
#' \item{data}{The imputed `SummarizedExperiment`.}
#' \item{history}{The updated history.}
#'
#' @examples
#' data(subR25pept, package = "DaparToolshed")
#' imputationPept(subR25pept,
#'                method = "impSeq")
#'                
#' @importFrom SummarizedExperiment assay
#' @importFrom Pirat my_pipeline_llkimpute
#' @importFrom rrcovNA impSeq
#' @importFrom pcaMethods pca
#'
#' @export
#'
imputationPept <- function(data,
                           method,
                           history = NULL,
                           dataPirat = NULL,
                           extension = NULL,
                           alpha.factor = 2,
                           nPcs = 2) {
  if (!inherits(data, "QFeatures")) {
    stop("`data` must be of class 'QFeatures'.")
  }
  if (length(data) < 1L) {
    stop("`data` contains no assay.")
  }
  choices <- c("Pirat", "impSeq", "BPCA")
  if (!is.character(method) || length(method) != 1L || is.na(method) || !(method %in% choices)) {
    txt <- paste0("`method` must be one of: ", paste(choices, collapse = ", "), ".")
    stop(txt)
  }
  
  if (is.null(history)){
    history <- Prostar2::InitializeHistory()
  }

  se <- data[[length(data)]]
  params <- list(algorithm = method)
  
  switch(
    method,
    Pirat = {
      if (is.null(dataPirat)) {
        stop("`dataPirat` is required for method 'Pirat'."=)
      }
      if (!is.character(extension) || length(extension) != 1L || is.na(extension) || !(extension %in% c("base", "2", "T", "S"))) {
        stop("`extension` must be one of: 'base', '2', 'T', 'S'.")
      }
      if (!is.numeric(alpha.factor) || length(alpha.factor) != 1L || is.na(alpha.factor)) {
        stop("`alpha.factor` must be a single number.")
      }
      
      Pirat_dataimput <- NULL
      show_log_console(prefix = "PIRAT", id_notif = "notif_message", console_message = FALSE, {
          Pirat_dataimput <- Pirat::my_pipeline_llkimpute(
            dataPirat,
            alpha.factor = alpha.factor,
            extension = extension,
            verbose = TRUE
          )
        }
      )
      if (is.null(Pirat_dataimput$data.imputed)) {
        stop("Error when imputing with Pirat.")
      }
      
      params <- c(params, list(extension = extension, alpha.factor = alpha.factor))
      SummarizedExperiment::assay(se, withDimnames = FALSE) <- t(Pirat_dataimput$data.imputed)
    },
    impSeq = {
      imputed <- rrcovNA::impSeq(SummarizedExperiment::assay(se))
      SummarizedExperiment::assay(se, withDimnames = FALSE) <- imputed
    },
    BPCA = {
      if (!is.numeric(nPcs) || length(nPcs) != 1L || is.na(nPcs) || nPcs < 0) {
        stop("`nPcs` must be a single strictly positive number.")
      }
      
      imputed <- pcaMethods::pca(SummarizedExperiment::assay(se),
                                 method = "bpca",
                                 nPcs = round(nPcs, 0))
      params <- c(params, list(nPcs = nPcs))
      SummarizedExperiment::assay(se, withDimnames = FALSE) <- imputed@completeObs
    }
  )
  
  for (nm in names(params)) {
    history <- Prostar2::Add2History(history, "Imputation", "Imputation", nm, params[[nm]])
  }
  
  return(list(data = se, history = history))
}
