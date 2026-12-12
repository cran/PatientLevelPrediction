## ----echo = FALSE, message = FALSE, warning = FALSE---------------------------
library(PatientLevelPrediction)

## ----echo = TRUE, eval=FALSE--------------------------------------------------
# createCapCovariate <- function(covariateId, quantile = 0.99) {
#   # create list of inputs to implement function
#   featureEngineeringSettings <- list(
#     covariateId = covariateId,
#     quantile = quantile
#   )
# 
#   # specify the function that will implement the feature engineering
#   attr(featureEngineeringSettings, "fun") <- "implementCapCovariate"
# 
#   # make sure the object returned is of class "featureEngineeringSettings"
#   class(featureEngineeringSettings) <- "featureEngineeringSettings"
#   return(featureEngineeringSettings)
# }

## ----tidy=FALSE,eval=FALSE----------------------------------------------------
# implementCapCovariate <- function(trainData, featureEngineeringSettings, cap = NULL) {
#   covariateId <- featureEngineeringSettings$covariateId
# 
#   # during training, learn the cap from the training data
#   if (is.null(cap)) {
#     cap <- trainData$covariateData$covariates |>
#       dplyr::filter(.data$covariateId == !!covariateId) |>
#       dplyr::pull(.data$covariateValue) |>
#       stats::quantile(featureEngineeringSettings$quantile, names = FALSE)
#   }
# 
#   # change the data in place
#   trainData$covariateData$covariates <- trainData$covariateData$covariates |>
#     dplyr::mutate(covariateValue = dplyr::if_else(
#       .data$covariateId == !!covariateId & .data$covariateValue > !!cap,
#       !!cap,
#       .data$covariateValue
#     ))
# 
#   # record how to repeat this step when the model is applied to new data
#   trainData <- recordFeatureEngineeringStep(
#     trainData,
#     funct = "implementCapCovariate",
#     settings = list(
#       featureEngineeringSettings = featureEngineeringSettings,
#       cap = cap
#     )
#   )
# 
#   return(trainData)
# }

## ----tidy=FALSE,eval=FALSE----------------------------------------------------
# capAge <- createCapCovariate(covariateId = 1002, quantile = 0.99)
# 
# plpResult <- runPlp(
#   plpData = plpData,
#   outcomeId = 3,
#   featureEngineeringSettings = capAge,
#   executeSettings = createExecuteSettings(
#     runSplitData = TRUE,
#     runFeatureEngineering = TRUE,
#     runModelDevelopment = TRUE
#   ),
#   saveDirectory = file.path(tempdir(), "capAge")
# )

## ----tidy=TRUE,eval=TRUE------------------------------------------------------
citation("PatientLevelPrediction")

