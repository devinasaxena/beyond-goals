# Beyond Goals
# Author: Devina Saxena
# 05 - Expected Goals Model

library(dplyr)
library(ggplot2)
library(pROC)
library(broom)

shots <- readRDS("data/shots_clean.rds")

# Training and testing split

set.seed(42)

match_ids <- unique(shots$match_id)

train_ids <- sample(
  match_ids,
  size = floor(0.8 * length(match_ids))
)

train <- shots |>
  filter(match_id %in% train_ids)

test <- shots |>
  filter(!match_id %in% train_ids)

# Validate split

dim(train)
dim(test)

n_distinct(train$match_id)
n_distinct(test$match_id)

intersect(train$match_id, test$match_id)

mean(train$goal)
mean(test$goal)

# Model 1: Geometric baseline

model1 <- glm(
  goal ~ distance + angle,
  data = train,
  family = binomial(link = "logit")
)

summary(model1)

# Model 2: Geometry and shot characteristics

model2 <- glm(
  goal ~ distance + angle +
    body_group + shot_type,
  data = train,
  family = binomial(link = "logit")
)

summary(model2)

# Compare model fit on training data

AIC(model1, model2)

# Interpret coefficients as odds ratios

tidy(
  model2,
  exponentiate = TRUE
)

# Predict scoring probabilities

test <- test |>
  mutate(
    xg_model1 = predict(
      model1,
      newdata = test,
      type = "response"
    ),
    xg_model2 = predict(
      model2,
      newdata = test,
      type = "response"
    )
  )

test |>
  select(
    player_name,
    goal,
    statsbomb_xg,
    xg_model1,
    xg_model2
  ) |>
  head(10)

# Evaluate predictive performance

evaluate_model <- function(actual, predicted) {

  predicted <- pmin(
    pmax(predicted, 1e-15),
    1 - 1e-15
  )

  tibble(
    auc = as.numeric(
      pROC::auc(
        pROC::roc(
          actual,
          predicted,
          levels = c(0, 1),
          direction = "<",
          quiet = TRUE
        )
      )
    ),

    brier_score = mean(
      (actual - predicted)^2
    ),

    log_loss = -mean(
      actual * log(predicted) +
      (1 - actual) * log(1 - predicted)
    )
  )
}

# Benchmark models on held-out matches

model_comparison <- bind_rows(

  evaluate_model(
    test$goal,
    rep(mean(train$goal), nrow(test))
  ) |>
    mutate(model = "Constant baseline"),

  evaluate_model(
    test$goal,
    test$xg_model1
  ) |>
    mutate(model = "Model 1"),

  evaluate_model(
    test$goal,
    test$xg_model2
  ) |>
    mutate(model = "Model 2"),

  evaluate_model(
    test$goal,
    test$statsbomb_xg
  ) |>
    mutate(model = "StatsBomb")

) |>
  select(model, everything())

model_comparison

# Construct ROC curves

roc1 <- roc(
  test$goal, test$xg_model1,
  direction = "<", quiet = TRUE
)

roc2 <- roc(
  test$goal, test$xg_model2,
  direction = "<", quiet = TRUE
)

roc_sb <- roc(
  test$goal, test$statsbomb_xg,
  direction = "<", quiet = TRUE
)

p_roc <- ggroc(
  list(
    "Model 1" = roc1,
    "Model 2" = roc2,
    "StatsBomb" = roc_sb
  ),
  legacy.axes = TRUE,
  linewidth = 1.2
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "grey60"
  ) +
  scale_color_manual(
    values = c(
      "Model 1" = "#142D4E",
      "Model 2" = "#159D91",
      "StatsBomb" = "#E9B44C"
    )
  ) +
  labs(
    title = "How Well Can We Predict Goals?",
    subtitle = "Out-of-sample comparison across 76 matches",
    x = "False Positive Rate",
    y = "True Positive Rate",
    color = NULL,
    caption = "Source: StatsBomb Open Data"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p_roc

ggsave(
  "figures/03_roc_comparison.png",
  plot = p_roc,
  width = 8,
  height = 6,
  dpi = 300
)


library(tidyr)

# Assess probability calibration

calibration_data <- test |>
  select(goal, xg_model1, xg_model2, statsbomb_xg) |>
  pivot_longer(
    cols = -goal,
    names_to = "model",
    values_to = "predicted"
  ) |>
  group_by(model) |>
  mutate(bin = ntile(predicted, 10)) |>
  group_by(model, bin) |>
  summarise(
    predicted_probability = mean(predicted),
    observed_probability = mean(goal),
    shots = n(),
    .groups = "drop"
  ) |>
  mutate(
    model = recode(
      model,
      xg_model1 = "Model 1",
      xg_model2 = "Model 2",
      statsbomb_xg = "StatsBomb"
    )
  )

p_calibration <- ggplot(
  calibration_data,
  aes(
    x = predicted_probability,
    y = observed_probability,
    color = model
  )
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "grey60"
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_color_manual(
    values = c(
      "Model 1" = "#142D4E",
      "Model 2" = "#159D91",
      "StatsBomb" = "#E9B44C"
    )
  ) +
  scale_x_continuous(labels = scales::percent) +
  scale_y_continuous(labels = scales::percent) +
  coord_equal() +
  labs(
    title = "Can We Trust Our Expected Goals?",
    subtitle = "Predicted probabilities vs. observed scoring rates",
    x = "Predicted scoring probability",
    y = "Observed scoring probability",
    color = NULL,
    caption = "Source: StatsBomb Open Data"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

p_calibration

ggsave(
  "figures/04_calibration.png",
  plot = p_calibration,
  width = 8,
  height = 6,
  dpi = 300
)

saveRDS(model2, "data/xg_model.rds")

saveRDS(test, "data/test_predictions.rds")

write.csv(
  model_comparison,
  "data/model_comparison.csv",
  row.names = FALSE
)