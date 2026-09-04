library(MASS)
library(dplyr)

datos <- airquality %>%
  select(Ozone, Temp) %>%
  filter(!is.na(Ozone), !is.na(Temp))

# =========================
# 1. MODELO ORIGINAL
# =========================
m1 <- lm(Ozone ~ Temp, data = datos)

pdf("fig/clase14_fig01.pdf", width = 10, height = 4)

par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))

# Gráfico 1: dispersión + recta ajustada
plot(
  datos$Temp, datos$Ozone,
  pch = 16,
  xlab = expression(Temperatura~(degree*F)),
  ylab = "Ozono (ppb)"
)
abline(m1, lwd = 2)

# Gráfico 2: residuos studentizados vs ajustados
plot(
  fitted(m1), rstudent(m1),
  pch = 16,
  xlab = expression("Valores ajustados (" * hat(y)[i] * ")"),
  ylab = expression("Residuos studentizados (" ~ t[i] ~ ")")
)
abline(h = 0, lty = 2, lwd = 2, col = "red")

dev.off()


# =========================
# 2. TRANSFORMACIÓN LOGARÍTMICA
# =========================
datos$log_Ozone <- log(datos$Ozone)

m2 <- lm(log_Ozone ~ Temp, data = datos)

pdf("fig/clase14_fig02.pdf", width = 10, height = 4)

par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))

# Gráfico 1: dispersión + recta ajustada
plot(
  datos$Temp, datos$log_Ozone,
  pch = 16,
  xlab = expression(Temperatura~(degree*F)),
  ylab = "log(Ozono)"
)
abline(m2, lwd = 2)

# Gráfico 2: residuos studentizados vs ajustados
plot(
  fitted(m2), rstudent(m2),
  pch = 16,
  xlab = expression("Valores ajustados (" * hat(y)[i] * ")"),
  ylab = expression("Residuos studentizados (" ~ t[i] ~ ")")
)
abline(h = 0, lty = 2, lwd = 2, col = "red")

dev.off()


# =========================
# 3. TRANSFORMACIÓN INVERSA
# =========================
datos$inv_Ozone <- 1 / datos$Ozone

m3 <- lm(inv_Ozone ~ Temp, data = datos)

pdf("fig/clase14_fig03.pdf", width = 10, height = 4)

par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))

# Gráfico 1: dispersión + recta ajustada
plot(
  datos$Temp, datos$inv_Ozone,
  pch = 16,
  xlab = expression(Temperatura~(degree*F)),
  ylab = expression(Ozono^{-1})
)
abline(m3, lwd = 2)

# Gráfico 2: residuos studentizados vs ajustados
plot(
  fitted(m3), rstudent(m3),
  pch = 16,
  xlab = expression("Valores ajustados (" * hat(y)[i] * ")"),
  ylab = expression("Residuos studentizados (" ~ t[i] ~ ")")
)
abline(h = 0, lty = 2, lwd = 2, col = "red")

dev.off()


# =========================
# 4. BOX-COX
# =========================
pdf("fig/clase14_fig05.pdf", width = 6, height = 4)
par(
  mar = c(3, 3, 1, 1),   # abajo, izquierda, arriba, derecha
  mgp = c(2, 0.7, 0),    # posición de labels
  tcl = -0.3             # tamaño de ticks
)
bc <- boxcox(m1, lambda = seq(-2, 2, by = 0.1))
dev.off()

bc <- boxcox(m1, lambda = seq(-2, 2, by = 0.1), plotit = FALSE)
lambda_hat <- bc$x[which.max(bc$y)]
lambda_hat

datos$boxcox_Ozone <- if (abs(lambda_hat) < 1e-8) {
  log(datos$Ozone)
} else {
  (datos$Ozone^lambda_hat - 1) / lambda_hat
}

m4 <- lm(boxcox_Ozone ~ Temp, data = datos)

pdf("fig/clase14_fig04.pdf", width = 10, height = 4)

par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))

# Gráfico 1: dispersión + recta ajustada
plot(
  datos$Temp, datos$boxcox_Ozone,
  pch = 16,
  xlab = expression(Temperatura~(degree*F)),
  ylab = "Transformación Box-Cox"
)
abline(m4, lwd = 2)

# Gráfico 2: residuos studentizados vs ajustados
plot(
  fitted(m4), rstudent(m4),
  pch = 16,
  xlab = expression("Valores ajustados (" * hat(y)[i] * ")"),
  ylab = expression("Residuos studentizados (" ~ t[i] ~ ")")
)
abline(h = 0, lty = 2, lwd = 2, col = "red")

dev.off()

