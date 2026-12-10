## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(fig.width = 6, fig.height = 3.5)

## ----prepare-data-------------------------------------------------------------
library(degradr)

data("train_FD001", package = "degradr")
data("test_FD001", package = "degradr")
data("RUL_FD001", package = "degradr")

sensors <- c("T24", "T50", "P30", "Nf", "Ps30", "phi", "NRf",
             "BPR", "htBleed", "W31", "W32")
decreasing <- c("P30", "phi", "W31", "W32")

prepare_fd001 <- function(data) {
  readings <- data[, c("unit", "t", sensors)]
  readings[decreasing] <- lapply(readings[decreasing], function(x) -x)
  readings[order(readings$unit, readings$t), ]
}

train <- prepare_fd001(train_FD001)
test <- prepare_fd001(test_FD001)
test <- test[test$unit %in% head(unique(test$unit), 3), ]

## ----fit-and-plot-------------------------------------------------------------
model <- fit_healthindex(train, type = "exponential", degree = 2, r = 0.8)
test_index <- compute_healthindex(model, test)

plot_degradr(test_index) +
  ggplot2::aes(colour = factor(unit)) +
  ggplot2::labs(x = "Cycle", y = "Health index", colour = "Engine")

## ----predict-rul--------------------------------------------------------------
predicted <- predict_rul(test, model)
names(predicted)[names(predicted) == "RUL"] <- "predicted_RUL"
observed <- data.frame(
  unit = seq_len(nrow(RUL_FD001)),
  observed_RUL = RUL_FD001$RUL
)
merge(predicted, observed, by = "unit")

