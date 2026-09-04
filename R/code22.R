library(dplyr)
library(survival)
library(flexsurv)

df <- lung %>% 
  mutate(
    status = as.factor(status - 1),
    sex = as.factor(sex)
  )

glm(status ~ sex, family = binomial, data = df)

fit <- survfit(Surv(time, status == 2) ~ sex, data = lung)

pdf("fig/clase22_fig01.pdf", width = 7, height = 4)
par(mar = c(5, 4, 1, 2))

plot(
  fit,
  xlab = "Tiempo (días)",
  ylab = "Función de supervivencia",
  col = c(1, 2),
  lwd = 2
)

legend(
  "topright",
  legend = c("Hombre", "Mujer"),
  col = c(1, 2),
  lty = 1,
  lwd = 2,
  bty = "n"
)

medianas <- summary(fit)$table[, "median"]

segments(x0 = 0, y0 = 0.5, x1 = medianas[2], y1 = 0.5, lty = 2, col = "gray50")

for(i in 1:2){
  segments(
    x0 = medianas[i],
    y0 = 0,
    x1 = medianas[i],
    y1 = 0.5,
    lty = 2,
    col = i
  )
  
  text(
    x = medianas[i],
    y = 0.01,
    labels = round(medianas[i], 0),
    col = i,
    pos = 4,
    cex = 0.9
  )
}

dev.off()


# -------------------------------------------------------------------------

t <- seq(0, 8, length.out = 1000)

lambda <- c(0.5, 1, 1.5)

cols <- c("#1B9E77", "#D95F02", "#7570B3")

pdf("fig/clase22_fig02.pdf", width = 12, height = 4)

par(
  mfrow = c(1, 3),
  mar = c(4.5, 4.5, 3, 1),
  cex.main = 2,
  cex.lab  = 2,
  cex.axis = 2,
  family = "sans"
)

### ---------------------------
### Densidad
### ---------------------------

plot(
  t,
  dexp(t, rate = lambda[1]),
  type = "l",
  lwd = 3,
  col = cols[1],
  ylim = c(0, max(dexp(t, max(lambda))) * 1.1),
  xlab = "Tiempo",
  ylab = "f(t)",
  main = "Densidad"
)

for(i in 2:length(lambda)){
  lines(
    t,
    dexp(t, rate = lambda[i]),
    lwd = 3,
    col = cols[i]
  )
}

legend(
  "topright",
  legend = c(
    expression(lambda == 0.5),
    expression(lambda == 1),
    expression(lambda == 1.5)
  ),
  col = cols,
  lwd = 3,
  bty = "n",
  cex = 2
)

grid(col = "gray85")

### ---------------------------
### Supervivencia
### ---------------------------

plot(
  t,
  pexp(t, rate = lambda[1], lower.tail = FALSE),
  type = "l",
  lwd = 3,
  col = cols[1],
  ylim = c(0, 1),
  xlab = "Tiempo",
  ylab = "S(t)",
  main = "Supervivencia"
)

for(i in 2:length(lambda)){
  lines(
    t,
    pexp(t, rate = lambda[i], lower.tail = FALSE),
    lwd = 3,
    col = cols[i]
  )
}

grid(col = "gray85")

### ---------------------------
### Riesgo
### ---------------------------

plot(
  t,
  rep(lambda[1], length(t)),
  type = "l",
  lwd = 3,
  col = cols[1],
  ylim = c(0, max(lambda) * 1.2),
  xlab = "Tiempo",
  ylab = "h(t)",
  main = "Riesgo"
)

for(i in 2:length(lambda)){
  lines(
    t,
    rep(lambda[i], length(t)),
    lwd = 3,
    col = cols[i]
  )
}

grid(col = "gray85")

dev.off()

# -------------------------------------------------------------------------

t <- seq(0.001, 4, length.out = 1000)

alpha <- c(0.7, 1, 2)
eta <- 2

cols <- c("#1B9E77", "#D95F02", "#7570B3")

pdf("fig/clase22_fig03.pdf", width = 15, height = 6)

par(
  mfrow = c(1, 3),
  mar = c(4.5, 4.5, 3, 1),
  cex.main = 2,
  cex.lab  = 2,
  cex.axis = 2,
  family = "sans"
)

plot(
  t,
  dweibull(t, shape = alpha[1], scale = eta),
  type = "l", lwd = 3, col = cols[1],
  ylim = c(0, 1.6),
  xlab = "Tiempo", ylab = "f(t)", main = "Densidad"
)

for(i in 2:length(alpha)){
  lines(t, dweibull(t, shape = alpha[i], scale = eta),
        lwd = 3, col = cols[i])
}

legend(
  "topright",
  legend = c(
    expression(alpha == 0.7),
    expression(alpha == 1),
    expression(alpha == 2)
  ),
  col = cols, lwd = 3, bty = "n", cex = 2
)

grid(col = "gray85")

plot(
  t,
  pweibull(t, shape = alpha[1], scale = eta, lower.tail = FALSE),
  type = "l", lwd = 3, col = cols[1],
  ylim = c(0, 1),
  xlab = "Tiempo", ylab = "S(t)", main = "Supervivencia"
)

for(i in 2:length(alpha)){
  lines(t, pweibull(t, shape = alpha[i], scale = eta, lower.tail = FALSE),
        lwd = 3, col = cols[i])
}

grid(col = "gray85")

plot(
  t,
  dweibull(t, shape = alpha[1], scale = eta) /
    pweibull(t, shape = alpha[1], scale = eta, lower.tail = FALSE),
  type = "l", lwd = 3, col = cols[1],
  ylim = c(0, 2.5),
  xlab = "Tiempo", ylab = "h(t)", main = "Riesgo"
)

for(i in 2:length(alpha)){
  lines(
    t,
    dweibull(t, shape = alpha[i], scale = eta) /
      pweibull(t, shape = alpha[i], scale = eta, lower.tail = FALSE),
    lwd = 3, col = cols[i]
  )
}

grid(col = "gray85")

dev.off()

# -------------------------------------------------------------------------

t <- seq(0.001, 4, length.out = 1000)

mu <- 0
sigma <- c(0.7, 1.1, 1.5)

cols <- c("#1B9E77", "#D95F02", "#7570B3")

pdf("fig/clase22_fig04.pdf", width = 15, height = 6)

par(
  mfrow = c(1, 3),
  mar = c(4.5, 4.5, 3, 1),
  cex.main = 2,
  cex.lab  = 2,
  cex.axis = 2,
  family = "sans"
)

plot(
  t,
  dlnorm(t, meanlog = mu, sdlog = sigma[1]),
  type = "l", lwd = 3, col = cols[1],
  ylim = c(0, 1.8),
  xlab = "Tiempo", ylab = "f(t)", main = "Densidad"
)

for(i in 2:length(sigma)){
  lines(t, dlnorm(t, meanlog = mu, sdlog = sigma[i]),
        lwd = 3, col = cols[i])
}

legend(
  "topright",
  legend = c(
    expression(sigma == 0.4),
    expression(sigma == 0.8),
    expression(sigma == 1.2)
  ),
  col = cols, lwd = 3, bty = "n", cex = 2
)

grid(col = "gray85")

plot(
  t,
  plnorm(t, meanlog = mu, sdlog = sigma[1], lower.tail = FALSE),
  type = "l", lwd = 3, col = cols[1],
  ylim = c(0, 1),
  xlab = "Tiempo", ylab = "S(t)", main = "Supervivencia"
)

for(i in 2:length(sigma)){
  lines(t, plnorm(t, meanlog = mu, sdlog = sigma[i], lower.tail = FALSE),
        lwd = 3, col = cols[i])
}

grid(col = "gray85")

plot(
  t,
  dlnorm(t, meanlog = mu, sdlog = sigma[1]) /
    plnorm(t, meanlog = mu, sdlog = sigma[1], lower.tail = FALSE),
  type = "l", lwd = 3, col = cols[1],
  ylim = c(0, 1.2),
  xlab = "Tiempo", ylab = "h(t)", main = "Riesgo"
)

for(i in 2:length(sigma)){
  lines(
    t,
    dlnorm(t, meanlog = mu, sdlog = sigma[i]) /
      plnorm(t, meanlog = mu, sdlog = sigma[i], lower.tail = FALSE),
    lwd = 3, col = cols[i]
  )
}

grid(col = "gray85")

dev.off()
