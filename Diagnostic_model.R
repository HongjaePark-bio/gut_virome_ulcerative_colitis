#a cross-cohort machine-learning classifier of UC

library(caret)
library(ranger)
library(pROC)
set.seed(42)

#model training with a training set
training_set #a dataframe. 80% of the discovery dataset

train_control <- trainControl(
  method = "repeatedcv",
  number = 5,
  repeats = 3,
  classProbs = TRUE,
  summaryFunction = twoClassSummary, 
  savePredictions = "final",
  sampling = "smote"                 
)

mtry_grid=c(20,30,40)

tune_grid <- expand.grid(
  mtry = mtry_grid,
  splitrule = c("hellinger"),
  min.node.size = c(40,60,80,90,100,110)
)


model_final <- train(
  response ~ .,
  data = training_set,
  method = "ranger",
  metric = "ROC",
  trControl = train_control,
  tuneGrid = tune_grid,
  num.trees = 1500,
  importance = "permutation",
)


preds <- model_final$pred
best <- model_final$bestTune
preds_best <- subset(preds,
                     mtry == best$mtry &
                       splitrule == best$splitrule &
                       min.node.size == best$min.node.size
)

# ROC & optimal threshold (Youden’s J)
roc_obj <- roc(preds_best$obs, preds_best$UC, levels = c("NC","UC"), direction = "<")
ci.auc(roc_obj)
plot(roc_obj, main = "ROC Curve")

best_coords <- coords(roc_obj, "best", best.method = "youden", transpose = TRUE)
best_coords
best_thresh <- as.numeric(best_coords["threshold"])
best_auc <- as.numeric(auc(roc_obj))
best_thresh; best_auc

#model performance on the validation set

test_set #a dataframe. 20% of the discovery dataset

probs <- predict(model_final, newdata = test_set, type = "prob")

pred_class <- ifelse(probs$UC >= best_thresh, "UC", "NC")
pred_class <- factor(pred_class, levels = c("UC","NC"))

confusionMatrix(pred_class, test_set$response, positive = "UC")

roc_test <- roc(test_set$response, probs$UC, levels = c("NC","UC"), direction = "<")
auc(roc_test)
ci.auc(roc_test)
plot(roc_test, print.thres = TRUE, main = "ROC on Test Set")
