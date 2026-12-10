## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(fig.width = 6, fig.height = 3.5)

## ----prepare-data-------------------------------------------------------------
library(degradr)

data("filter_train", package = "degradr")
data("filter_test", package = "degradr")

prepare_filters <- function(data) {
  signal <- data.frame(
    unit = data$Data_No,
    t = data$Time,
    x = data$Differential_pressure
  )
  signal[order(signal$unit, signal$t), ]
}

train <- prepare_filters(filter_train)
test <- prepare_filters(filter_test)
test <- test[test$unit %in% head(unique(test$unit), 3), ]
threshold <- 600

plot_degradr(train, D = threshold) +
  ggplot2::labs(x = "Elapsed time (hours)", y = "Differential pressure (Pa)")

## ----fit-model----------------------------------------------------------------
model <- fit_model(train, type = "linear", degree = 2)

## ----predict-rul--------------------------------------------------------------
predict_rul(test, model, D = threshold)

## ----failure-probability------------------------------------------------------
prul(t = 28.172471, data = test, model = model, D = threshold)

## ----lower-quantile-----------------------------------------------------------
qrul(prob = 0.1, data = test, model = model, D = threshold)

