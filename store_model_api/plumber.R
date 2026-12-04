#
# This is a Plumber API. You can run the API by clicking
# the 'Run API' button above.
#
# Find out more about building APIs with Plumber here:
#
#    https://www.rplumber.io/
#

library(plumber)
library(tidymodels)
library(ranger)
library(bundle)

rf_best_model_fit <- unbundle(readRDS("../data/rf_bundle.rds"))

api_defaults     <- readRDS("../data/api_defaults.rds")
defaults         <- api_defaults$defaults
factor_levels    <- api_defaults$levels
num_vars     <- api_defaults$num_vars
cat_vars <- api_defaults$categorical_vars
#* @apiTitle SuperStore Data Set Predictive Modeling


#* Predict with default values for any predictor not supplied
#* @param sales Numeric.
#* @param discount Numeric.
#* @param category Categorical.
#* @param segment Categorical.
#* @get /pred
function(req, res, sales = NULL, discount = NULL, category = NULL, segment = NULL) {
  
  newdata <- defaults
  
  # Numeric inputs
  if (!is.null(sales)){
    newdata$sales    <- as.numeric(sales)
    }
  if (!is.null(discount)){
    newdata$discount <- as.numeric(discount)
    }
  
  if (anyNA(c(newdata$sales, newdata$discount))) {
    res$status <- 400
    return(list(error = "sales and discount must be numeric"))
  }
  
  # Categorical inputs
  if (!is.null(category)) newdata$category <- category
  if (!is.null(segment))  newdata$segment  <- segment
  
  for (v in cat_vars) {
    if (!newdata[[v]] %in% factor_levels[[v]]) {
      res$status <- 400
      return(list(error = paste0("Invalid value for '", v, "'"),
                  valid_values = factor_levels[[v]]))
    }
    newdata[[v]] <- factor(newdata[[v]], levels = factor_levels[[v]])
  }
  
  newdata <- tibble::as_tibble(newdata)
  pred    <- predict(rf_best_model_fit, newdata)[[1]]
  
  list(
    inputs     = as.list(newdata),
    prediction = if (is.factor(pred)) as.character(pred) else pred
  )
}

# Example calls
# 1) All default values (mean sales, mean discount, most frequent category and segment):
#    http://127.0.0.1:12307/pred
#
# 2) Override the numeric predictors only:
#    http://127.0.0.1:12307/pred?sales=250&discount=0.2
#
# 3) Override numeric and categorical predictors:
#    http://127.0.0.1:12307/pred?sales=500&discount=0.1&category=Technology&segment=Corporate
#

#Info endpoint
#* @get /info
#* @serializer text

function() {
  "Yefrid Cordoba. More info: https://yefridc09.github.io/ST558_Final_Project/ST558_final_project.html"
}