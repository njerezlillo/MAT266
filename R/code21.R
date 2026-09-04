library(dplyr)
library(caret)
library(pROC)
set.seed(2026)

df <- read.table("code/datos_clase19.txt", header = T)

### Bondad de ajuste

fit_0 <- glm(factor(Coupon) ~ 1, family = binomial, data = train)
fit_1 <- glm(factor(Coupon) ~ Card, family = binomial, data = train)
fit_2 <- glm(factor(Coupon) ~ Spending, family = binomial, data = train)
fit_c <- glm(factor(Coupon) ~ Spending + Card, family = binomial, data = train)

modelos <- list(fit_0, fit_1, fit_2, fit_c)
nombres <- c(paste0("fit_", 0:2), "fit_c")

resultados <- data.frame(
  Modelo  = nombres,
  LogLik  = sapply(modelos, function(m) as.numeric(logLik(m))),
  AIC     = sapply(modelos, AIC),
  BIC     = sapply(modelos, BIC)
)

print(resultados)

### train-test splip

train_id <- df %>%
  slice_sample(prop = 0.70) %>%
  row.names()

train <- df %>%
  slice(as.numeric(train_id))

test <- df %>%
  slice(-as.numeric(train_id))

fit <- glm(factor(Coupon) ~ Spending + Card, family = binomial, data = train)

### Predicción

p_hat <- predict(fit, newdata = test, type = "response")

pred_05 <- factor(
  ifelse(p_hat >= 0.5, "Si", "No"),
  levels = c("Si", "No")
)

real <- factor(
  test$Coupon,
  levels = c(1, 0),
  labels = c("Si", "No")
)

confusionMatrix(
  data = pred_05,
  reference = real,
  positive = "Si"
)

roc_logit <- roc(test$Coupon, p_hat)

coord_opt <- coords(
  roc_logit,
  x = "best",
  best.method = "youden",
  ret = c("threshold", "specificity", "sensitivity")
)

umbral_opt <- as.numeric(coord_opt["threshold"])

roc_df <- data.frame(
  FPR = 1 - roc_logit$specificities,
  TPR = roc_logit$sensitivities) %>% 
  arrange(FPR, TPR)

punto_opt <- data.frame(
  FPR = 1 - as.numeric(coord_opt["specificity"]),
  TPR = as.numeric(coord_opt["sensitivity"])
)

ggplot(roc_df, aes(x = FPR, y = TPR)) +
  geom_line(linewidth = 1.2) +
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed"
  ) +
  geom_point(
    data = punto_opt,
    size = 4
  ) +
  annotate(
    "text",
    x = punto_opt$FPR - 0.15,
    y = punto_opt$TPR,
    label = bquote(
      p[th] == .(round(umbral_opt, 2))
    ),
    size = 5
  ) +
  labs(
    title = "Curva ROC",
    x = "Tasa de falsos positivos (1 - especificidad)",
    y = "Sensibilidad"
  ) +
  theme_minimal(base_size = 15)

ggsave(
  filename = "fig/clase21_fig01.pdf",
  width = 7,
  height = 5
)

umbral_opt

pred_opt <- factor(ifelse(p_hat >= umbral_opt, "Si", "No"), levels = c("No", "Si"))

confusionMatrix(
  data = pred_opt,
  reference = real,
  positive = "Si"
)

auc(roc_logit)
