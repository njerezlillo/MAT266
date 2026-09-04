df <- read.table("code/datos_clase19.txt", header = T)

str(df)
summary(df)

### Ajuste

fit <- glm(factor(Coupon) ~ Spending + Card,
           family = binomial,
           data = df)

fit

### Predicción

newdf <- data.frame(Spending = c(1, 2), Card = c(1, 1))
predict(fit, newdata = newdf, type = "response")

### Interpretación

coef(fit)
exp(coef(fit))

### Figura

newdf2 <- data.frame(
  Spending = seq(min(df$Spending),
                 max(df$Spending),
                 length.out = 300),
  Card = 0
)

newdf2$p_hat <- predict(
  fit,
  newdata = newdf2,
  type = "response"
)

newdf3 <- data.frame(
  Spending = seq(min(df$Spending),
                 max(df$Spending),
                 length.out = 300),
  Card = 1
)

newdf3$p_hat <- predict(
  fit,
  newdata = newdf3,
  type = "response"
)

par(
  mar = c(4.2, 4.2, 1.2, 1),
  family = "sans",
  las = 1
)

plot(
  newdf2$Spending,
  newdf2$p_hat,
  type = "n",
  ylim = c(0, 1),
  xlab = "Gasto anual (millones de pesos)",
  ylab = "Probabilidad de usar cupón",
  xaxt = "n",
  yaxt = "n",
  bty = "n"
)

axis(1, cex.axis = 0.9)
axis(2, at = seq(0, 1, by = 0.2), cex.axis = 0.9)

grid(
  nx = NULL,
  ny = NULL,
  lty = 1,
  lwd = 0.8,
  col = "grey90"
)

lines(
  newdf2$Spending,
  newdf2$p_hat,
  lwd = 3
)

lines(
  newdf3$Spending,
  newdf3$p_hat,
  lwd = 3,
  lty = 2
)

legend(
  "topleft",
  legend = c("Sin tarjeta CMR", "Con tarjeta CMR"),
  lwd = 3,
  lty = c(1, 2),
  bty = "n",
  cex = 0.9
)
