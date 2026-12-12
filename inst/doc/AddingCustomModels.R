## ----echo = FALSE, message = FALSE, warning = FALSE---------------------------
library(PatientLevelPrediction)

## ----tidy=FALSE,eval=FALSE----------------------------------------------------
# setMadeUp <- function(a = c(1, 4, 10), b = 2, seed = NULL) {
#   # add input checks here...
#   if (is.null(seed)) {
#     seed <- sample(100000, 1)
#   }
# 
#   param <- list(
#     a = a,
#     b = b
#   )
# 
#   settings <- list(
#     modelName = "Made Up",
#     modelType = "binary",
#     seed = seed,
#     prepareData = "toSparseM",
#     train = "myPackage::fitMadeUp",
#     predict = "myPackage::predictMadeUp",
#     variableImportance = "myPackage::varImpMadeUp",
#     saveType = "myPackage::saveLoadMadeUp"
#   )
# 
#   result <- list(
#     param = param,
#     settings = settings
#   )
#   class(result) <- "modelSettings"
# 
#   return(result)
# }

## ----tidy=FALSE,eval=FALSE----------------------------------------------------
# fitMadeUp <- function(dataMatrix, labels, hyperParameters, settings) {
#   # set the seed for reproducibility
#   set.seed(settings$seed)
# 
#   model <- madeUpModel(
#     X = dataMatrix,
#     Y = labels$outcomeCount,
#     a = hyperParameters$a,
#     b = hyperParameters$b
#   )
# 
#   return(model)
# }

## ----tidy=FALSE,eval=FALSE----------------------------------------------------
# fitMadeUp <- function(dataMatrix, labels, hyperParameters, settings) {
#   model <- tryCatch(
#     madeUpModel(X = dataMatrix, Y = labels$outcomeCount, a = hyperParameters$a),
#     madeUpOutOfMemory = function(e) stopCandidate("out of memory")
#   )
#   return(model)
# }

## ----tidy=FALSE,eval=FALSE----------------------------------------------------
# predictMadeUp <- function(plpModel, data, cohort) {
#   if (inherits(data, "plpData")) {
#     matrixObjects <- toSparseM(
#       plpData = data,
#       cohort = cohort,
#       map = plpModel$covariateImportance %>%
#         dplyr::select("columnId", "covariateId")
#     )
#     newData <- matrixObjects$dataMatrix
#     cohort <- matrixObjects$labels
#   } else {
#     newData <- data
#   }
# 
#   if (inherits(plpModel, "plpModel")) {
#     model <- plpModel$model
#   } else {
#     model <- plpModel
#   }
# 
#   prediction <- cohort
#   prediction$value <- stats::predict(model, newData)
# 
#   # give back the original rowIds
#   prediction <- prediction %>%
#     dplyr::select(-"rowId") %>%
#     dplyr::rename(rowId = "originalRowId")
# 
#   attr(prediction, "metaData") <- list(modelType = attr(plpModel, "modelType"))
#   return(prediction)
# }

## ----tidy=FALSE,eval=FALSE----------------------------------------------------
# varImpMadeUp <- function(model, covariateMap) {
#   covariateMap$covariateValue <- madeUpImportance(model)[covariateMap$columnId]
#   covariateMap$included <- as.numeric(covariateMap$covariateValue != 0)
#   return(covariateMap[, c("covariateId", "covariateValue", "included")])
# }

## ----tidy=FALSE,eval=FALSE----------------------------------------------------
# saveLoadMadeUp <- function() {
#   list(
#     fileName = "model.rds",
#     save = function(model, file) saveRDS(model, file),
#     load = function(file) readRDS(file)
#   )
# }

## ----tidy=TRUE,eval=TRUE------------------------------------------------------
citation("PatientLevelPrediction")

