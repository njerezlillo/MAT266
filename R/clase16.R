### Fuente: https://rpubs.com/Joaquin_AR/242707

library(faraway) # datos
library(skimr) # skim
library(corrplot) # corrplot
library(tidyverse)
library(glmnet)

data("meatspec")
datos <- meatspec

# Train-Test split --------------------------------------------------------

set.seed(1235)

datos_train <- datos %>% slice_sample(prop = 0.7)

datos_test <- datos %>% anti_join(datos_train)

datos %>% nrow
datos_train %>% nrow
datos_test %>% nrow

# Modelo lineal -----------------------------------------------------------

fit_lm <- lm(fat ~ ., data = datos_train)
summary(fit_lm)

df_coeficientes <- fit_lm$coefficients %>%
  enframe(name = "predictor", value = "coeficiente")

df_coeficientes %>%
  filter(predictor != "(Intercept)") %>%
  ggplot(aes(x = predictor, y = coeficiente)) +
  geom_col() +
  labs(title = "Coeficientes del modelo OLS") +
  theme_bw() +
  theme(axis.text.x = element_text(size = 5, angle = 45))

predicciones_train <- predict(fit_lm, newdata = datos_train)
training_mse <- mean((predicciones_train - datos_train$fat)^2)
paste("Error de predición (train):", round(training_mse, 3))

predicciones_test <- predict(fit_lm, newdata = datos_test)
test_mse_ols <- mean((predicciones_test - datos_test$fat)^2)
paste("Error de predición (test):", round(test_mse_ols, 3))

# Rigde -------------------------------------------------------------------

x_train <- model.matrix(fat~., data = datos_train)[, -1]
y_train <- datos_train$fat

x_test <- model.matrix(fat~., data = datos_test)[, -1]
y_test <- datos_test$fat

init_rigde <- glmnet(
  x           = x_train,
  y           = y_train,
  alpha       = 0, #rigde
  nlambda     = 100,
  standardize = TRUE
)

plot(init_rigde)

set.seed(123)
cv_error <- cv.glmnet(
  x      = x_train,
  y      = y_train,
  alpha  = 0,
  nfolds = 10,
  type.measure = "mse",
  standardize  = TRUE
)

plot(cv_error)
paste("Mejor valor de lambda encontrado:", cv_error$lambda.min)

### Modelo Rigde (lambda óptimo)

fit_rigde <- glmnet(
  x           = x_train,
  y           = y_train,
  alpha       = 0,
  lambda      = cv_error$lambda.min,
  standardize = TRUE
)

df_coeficientes <- coef(fit_rigde) %>%
  as.matrix() %>%
  as_tibble(rownames = "predictor") %>%
  rename(coeficiente = s0)

df_coeficientes %>%
  filter(predictor != "(Intercept)") %>%
  ggplot(aes(x = predictor, y = coeficiente)) +
  geom_col() +
  labs(title = "Coeficientes del modelo Ridge") +
  theme_bw() +
  theme(axis.text.x = element_text(size = 6, angle = 45))

predicciones_train <- predict(fit_rigde, newx = x_train)
training_mse <- mean((predicciones_train - y_train)^2)
paste("Error de predición (train):", training_mse)

predicciones_test <- predict(fit_rigde, newx = x_test)
test_mse_ridge <- mean((predicciones_test - y_test)^2)
paste("Error de predición (test):", test_mse_ridge)

# Lasso -------------------------------------------------------------------

init_lasso <- glmnet(
  x           = x_train,
  y           = y_train,
  alpha       = 1, #lasso
  nlambda     = 100,
  standardize = TRUE
)

plot(init_lasso)

set.seed(123)
cv_error <- cv.glmnet(
  x      = x_train,
  y      = y_train,
  alpha  = 1,
  nfolds = 10,
  type.measure = "mse",
  standardize  = TRUE
)

plot(cv_error)
paste("Mejor valor de lambda encontrado:", cv_error$lambda.min)

### Modelo Lasso (lambda óptimo)

fit_lasso <- glmnet(
  x           = x_train,
  y           = y_train,
  alpha       = 1,
  lambda      = cv_error$lambda.min,
  standardize = TRUE
)

df_coeficientes <- coef(fit_lasso) %>%
  as.matrix() %>%
  as_tibble(rownames = "predictor") %>%
  rename(coeficiente = s0)

df_coeficientes %>%
  filter(predictor != "(Intercept)") %>%
  ggplot(aes(x = predictor, y = coeficiente)) +
  geom_col() +
  labs(title = "Coeficientes del modelo Lasso") +
  theme_bw() +
  theme(axis.text.x = element_text(size = 6, angle = 45))

predicciones_train <- predict(fit_lasso, newx = x_train)
training_mse <- mean((predicciones_train - y_train)^2)
paste("Error de predición (train):", training_mse)

predicciones_test <- predict(fit_lasso, newx = x_test)
test_mse_lasso <- mean((predicciones_test - y_test)^2)
paste("Error de predición (test):", test_mse_lasso)


df_comparacion <- data.frame(
  modelo = c("ols", "Ridge", "Lasso"),
  mse = c(
    test_mse_ols,
    test_mse_ridge,
    test_mse_lasso
  )
)

ggplot(data = df_comparacion, aes(x = modelo, y = mse, fill = modelo)) +
  geom_col(width = 0.5) +
  geom_text(aes(label = round(mse, 2)), vjust = -0.1) +
  scale_fill_manual(values = c(
    "#A8DADC",  # celeste suave
    "#F4A261",  # naranja pastel
    "#CDB4DB"   # lila pastel
  )) +
  labs(
    x = "Modelo",
    y = "Error de predicción (MSE))"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  )
