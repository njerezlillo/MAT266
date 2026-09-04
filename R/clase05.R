library(ggplot2)
library(dplyr)

data(diamonds)

# Filtramos solo diamantes con corte de baja calidad
datos <- diamonds %>% filter(cut == "Fair")

# Relación entre quilates (peso del diamante) y precio.

ggplot(datos, aes(x = carat, y = price)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  labs(
    title = "Precio de diamantes según peso",
    subtitle = "Solo diamantes con corte de baja calidad",
    x = "Peso del diamante (quilates)",
    y = "Precio (USD)"
  ) +
  theme_minimal()

# Modelo teórico:
# price_i = beta0 + beta1 * carat_i + error_i

modelo <- lm(price ~ carat, data = datos)

summary(modelo)

# Agregamos la recta estimada sobre el diagrama de dispersión.

ggplot(datos, aes(x = carat, y = price)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "lm", se = F, color = "red", linewidth = 1.2) +
  labs(
    title = "Regresión lineal: Precio vs Quilates",
    subtitle = "La línea roja corresponde a la recta estimada",
    x = "Peso del diamante (quilates)",
    y = "Precio (USD)"
  ) +
  theme_minimal()

# Predecimos el precio esperado de un diamante de 1.5 quilates.

predict(modelo, newdata = data.frame(carat = 1.5))

# Test T y F

summary(modelo)


