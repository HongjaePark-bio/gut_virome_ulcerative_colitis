#SHAP computation

library(dplyr)
library(iml)
library(doParallel)
library(foreach)

predict_fun <- function(model, newdata) {
  predict(model, newdata = newdata, type = "prob")
}

# remove response column from features
X <- training_set[, setdiff(names(training_set), "response")]

# turn response into factor (if it isn't already)
y <- training_set$response
y=factor(y, levels=c("UC","NC"))

# Create Predictor for the positive class "case" (change to your actual level)
pred_obj <- Predictor$new(
  model = model_final,
  data  = X,
  y     = y,
  predict.function = predict_fun,
  class = "UC"   # use your positive class label here
)

set.seed(123)

## 1. Choose subset of instances for SHAP
n_explain   <- min(200, nrow(X))
idx_explain <- sample(seq_len(nrow(X)), n_explain)
X_sub       <- X[idx_explain, , drop = FALSE]
dim(X_sub)
## 2. Set up parallel cluster
n_cores <- 20  # or set manually, e.g. 8
cl <- parallel::makeCluster(n_cores)
doParallel::registerDoParallel(cl)

parallel::clusterExport(cl, c("pred_obj", "X_sub"), envir = environment())
parallel::clusterEvalQ(cl, {
  library(iml)
})

## 3. Parallel SHAP computation
all_shap <- foreach(
  i = seq_len(nrow(X_sub)),
  .packages = c("iml")
) %dopar% {
   shap_i <- Shapley$new(
    predictor  = pred_obj,
    x.interest = X_sub[i, , drop = FALSE]
  )
    res_i <- shap_i$results
  res_i$instance_id <- i
  res_i
}

## 4. Shut down cluster
parallel::stopCluster(cl)

## 5. Combine to a single data.frame
shap_df <- dplyr::bind_rows(all_shap)

## 3. Global importance = mean(|phi|) per feature
shap_importance <- shap_df %>%
  group_by(feature) %>%
  summarise(
    mean_abs_phi = mean(abs(phi), na.rm = TRUE),
    sd_abs_phi   = sd(abs(phi),  na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_abs_phi))

############################
###A SHAP-based feature contribution plot (beeswarm plot)

# Full feature matrix (unchanged)
X_full <- training_set[, setdiff(names(training_set), "response")]

# Top K features
top_k    <- 50
top_feats <- shap_importance$feature[1:50]

# X for SHAP (only top K)
X <- X_full[, colnames(X_full) %in% top_feats, drop = FALSE]

pred_uc <- function(object, newdata) {
  newdata <- as.data.frame(newdata)
    # Start from a full DF with all original columns, cloned from row 1
  full_df <- X_full[rep(1, nrow(newdata)), , drop = FALSE]
    # Replace only the columns we’re varying (top features)
  common <- intersect(colnames(newdata), colnames(full_df))
  full_df[, common] <- newdata[, common]
  # Predict UC probability
  predict(object, newdata = full_df, type = "prob")[, "UC"]
}
set.seed(123)
n_explain <- min(200, nrow(X))  # how many samples to explain
bg_n      <- min(100, nrow(X))  # background size

idx_explain <- sample(seq_len(nrow(X)), n_explain)
X_explain   <- X[idx_explain, , drop = FALSE]

bg_idx <- sample(seq_len(nrow(X)), bg_n)
bg_X   <- X[bg_idx, , drop = FALSE]

ks_uc <- kernelshap(
  object   = model_final2,
  X        = X_explain,  # only top 50 features
  bg_X     = bg_X,
  pred_fun = pred_uc,
  parallel = FALSE       # keep FALSE until this works stably
)

# SHAP values from kernelshap object
S <- ks_uc$S

# If S is 3D (n_explain × p × 1), drop the last dimension
if (length(dim(S)) == 3) {
  shap_mat <- S[, , 1, drop = FALSE]
} else {
  shap_mat <- S
}

# Convert to data frame and restore column names
shap_mat <- as.data.frame(shap_mat)
colnames(shap_mat) <- colnames(X_explain)

library(dplyr)
library(tidyr)

# SHAP long
shap_long <- shap_mat %>%
  mutate(sample_id = seq_len(nrow(.))) %>%
  pivot_longer(
    cols = -sample_id,
    names_to = "feature",
    values_to = "phi"
  )

# Original feature values for the same samples
feat_long <- X_explain %>%
  as.data.frame() %>%
  mutate(sample_id = seq_len(nrow(.))) %>%
  pivot_longer(
    cols = -sample_id,
    names_to = "feature",
    values_to = "feature_value"
  )

# Merge SHAP + feature values
shap_df <- shap_long %>%
  left_join(feat_long, by = c("sample_id", "feature"))

feat_rank <- shap_df %>%
  group_by(feature) %>%
  summarize(mean_abs_phi = mean(abs(phi), na.rm = TRUE)) %>%
  arrange(desc(mean_abs_phi))

plot_df <- shap_df %>%
  filter(feature %in% top_feats) %>%
  mutate(feature = factor(feature, levels = rev(top_feats)))

#log2 feature values
plot_df$feature_value2=plot_df$feature_value
plot_df$feature_value2[plot_df$feature_value2<1]=1
plot_df$feature_value2=log2(plot_df$feature_value2)

library(ggplot2)
ggplot(plot_df, aes(x = phi, y = feature, color = feature_value2)) +
  geom_vline(xintercept = 0, linetype = "dashed", alpha = 0.6) +
  geom_point(
    alpha = 0.7,
    size = 1.5,
    position = position_jitter(height = 0.2, width = 0)  # beeswarm jitter
  ) +
  scale_color_viridis_c(option = "C", name = "Feature value") +
  labs(
    x = "SHAP value (impact on prediction)",
    y = NULL,
    title = "SHAP Beeswarm Plot (Top Features)"
  ) +
  theme_bw() +
  theme(
    axis.text.y = element_text(size = 6),
    plot.title = element_text(hjust = 0.5)
  )

