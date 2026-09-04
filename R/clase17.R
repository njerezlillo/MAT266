library(dplyr)

datos <- mtcars %>%
  arrange(hp) %>%
  select(mpg, hp)

m1 <- lm(mpg ~ hp, data = datos)

pdf("fig/clase17_fig01.pdf", width = 10, height = 4)

par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))

plot(
  datos$hp, datos$mpg,
  pch = 16,
  xlab = "Potencia (hp)",
  ylab = "Rendimiento (mpg)"
)
abline(m1, lwd = 2)

plot(
  fitted(m1), rstudent(m1),
  pch = 16,
  xlab = expression("Valores ajustados (" * hat(y)[i] * ")"),
  ylab = expression("Residuos studentizados (" ~ t[i] ~ ")")
)
abline(h = 0, lty = 2, lwd = 2, col = "red")

dev.off()

m2 <- lm(mpg ~ hp + I(hp^2), data = datos)

pdf("fig/clase17_fig02.pdf", width = 10, height = 4)

par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))

plot(
  datos$hp, datos$mpg,
  pch  = 16,
  xlab = "Potencia (hp)",
  ylab = "Rendimiento (mpg)"
)

x0 <- seq(min(datos$hp), max(datos$hp), length = 500)

lines(
  x0,
  predict(m2, newdata = data.frame(hp = x0)),
  col = "blue",
  lwd = 2
)

plot(
  fitted(m2), rstudent(m2),
  pch = 16,
  xlab = expression("Valores ajustados (" * hat(y)[i] * ")"),
  ylab = expression("Residuos studentizados (" ~ t[i] ~ ")")
)
abline(h = 0, lty = 2, lwd = 2, col = "red")

dev.off()

###################################################3

pdf("fig/clase17_fig03.pdf", width = 8, height = 5)

par(mfrow = c(1, 1), mar = c(4.5, 4.5, 2, 1))

f <- function(x){
  40.4091172 - 0.2133083*x + 0.0004208*x^2
}

x <- seq(min(datos$hp), 335, length = 500)

plot(
  x, f(x),
  type = "l",
  xlim = c(min(datos$hp), 500),
  lwd  = 2,
  xlab = expression(x),
  ylab = expression(E(Y ~ "|" ~ X == x)),
  ylim = c(13.4, 39),
  las  = 1
)

abline(v = c(min(datos$hp),max(datos$hp)), lty = 2)

points(datos$hp, datos$mpg, pch = 16, col = "gray50")

arrows(
  60, 30, 330, 30,
  length = 0.1,
  angle  = 20,
  code   = 3,
  col    = "firebrick",
  lwd    = 2
)

text(
  (330 + 60)/2, 32,
  "Región de\n datos originales",
  col = "firebrick",
  cex = 1
)

dev.off()

pdf("fig/clase17_fig04.pdf", width = 8, height = 5)

par(mfrow = c(1, 1), mar = c(4.5, 4.5, 2, 1))

f <- function(x){
  40.4091172 - 0.2133083*x + 0.0004208*x^2
}

x <- seq(min(datos$hp), 500, length = 500)

plot(
  x, f(x),
  type = "l",
  lwd  = 2,
  lty  = 2,
  xlab = expression(x),
  ylab = expression(E(Y ~ "|" ~ X == x)),
  ylim = c(13.4, 39),
  las  = 1
)

lines(x[1:315], f(x[1:315]), lwd = 2)

abline(v = c(min(datos$hp),max(datos$hp)), lty = 2)

points(datos$hp, datos$mpg, pch = 16, col = "gray50")

arrows(
  60, 30, 330, 30,
  length = 0.1,
  angle  = 20,
  code   = 3,
  col    = "firebrick",
  lwd    = 2
)

text(
  (330 + 60)/2, 32,
  "Región de\n datos originales",
  col = "firebrick",
  cex = 1
)

arrows(
  340, 35, 470, 35,
  length = 0.1,
  angle  = 20,
  code   = 3,
  col    = "steelblue",
  lwd    = 2
)

text(
  (340 + 470)/2, 33,
  "Extrapolación",
  col = "steelblue",
  cex = 1
)

dev.off()

###############################################3333

pdf("fig/clase17_fig05.pdf", width = 10, height = 4)

par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2, 1))

plot(
  datos$hp, datos$mpg,
  pch  = 16,
  xlab = "Potencia (hp)",
  ylab = "Rendimiento (mpg)"
)

x0 <- seq(min(datos$hp), max(datos$hp), length = 500)

lines(
  x0,
  predict(m2, newdata = data.frame(hp = x0)),
  col = "blue",
  lwd = 2
)

m2_i <- lm(mpg ~ hp + I(hp^2), data = datos[-nrow(datos),])
lines(
  x0,
  predict(m2_i, newdata = data.frame(hp = x0)),
  col = "gray70",
  lwd = 2
)

legend(
  "topright",
  legend = c("Pol. 2 Completo", "Pol. 2 Sin última obs."),
  col    = c("blue", "gray70"),
  lwd    = 2,
  bty    = "n",
  cex    = 0.8
)

plot(
  cooks.distance(m2),
  pch = 16,
  ylab = "Distancia de Cook",
  xlab = "Observación"
)

abline(
  h = 4 / nrow(datos),
  col = "red",
  lty = 2,
  lwd = 2
)

dev.off()

###################################################3

m2 <- lm(mpg ~ hp + I(hp^2), data = datos)
m3 <- lm(mpg ~ hp + I(hp^2) + I(hp^3), data = datos)
m4 <- lm(mpg ~ hp + I(hp^2) + I(hp^3) + I(hp^4), data = datos)
m5 <- lm(mpg ~ hp + I(hp^2) + I(hp^3) + I(hp^4) + I(hp^5), data = datos)

pdf("fig/clase17_fig06.pdf", width = 6, height = 4)

par(mfrow = c(1, 1), mar = c(4.5, 4.5, 2, 1))

plot(
  datos$hp, datos$mpg,
  pch  = 16,
  col  = "grey35",
  xlab = "Potencia (hp)",
  ylab = "Rendimiento (mpg)"
)

x0 <- seq(min(datos$hp), max(datos$hp), length = 500)

cols <- c(
  "#000000", # negro
  "#0072B2", # azul
  "#D55E00", # rojo/naranjo
  "#009E73", # verde
  "#CC79A7"  # magenta
)

lines(
  x0,
  predict(m1, newdata = data.frame(hp = x0)),
  col = cols[1],
  lwd = 2.5
)

lines(
  x0,
  predict(m2, newdata = data.frame(hp = x0)),
  col = cols[2],
  lwd = 2.5
)

lines(
  x0,
  predict(m3, newdata = data.frame(hp = x0)),
  col = cols[3],
  lwd = 2.5
)

lines(
  x0,
  predict(m4, newdata = data.frame(hp = x0)),
  col = cols[4],
  lwd = 2.5
)

lines(
  x0,
  predict(m5, newdata = data.frame(hp = x0)),
  col = cols[5],
  lwd = 2.5
)

legend(
  "topright",
  legend = c(
    "Polinomio grado 1",
    "Polinomio grado 2",
    "Polinomio grado 3",
    "Polinomio grado 4",
    "Polinomio grado 5"
  ),
  col = cols,
  lwd = 2.5,
  bty = "n",
  cex = 0.9
)

dev.off()


modelos <- list(
  "Grado 1" = m1,
  "Grado 2" = m2,
  "Grado 3" = m3,
  "Grado 4" = m4,
  "Grado 5" = m5
)

criterios <- data.frame(
  Modelo = names(modelos),
  AIC = sapply(modelos, AIC),
  BIC = sapply(modelos, BIC)
)

criterios

############### quitando la última

m1 <- lm(mpg ~ hp, data = datos[-nrow(datos),])
m2 <- lm(mpg ~ hp + I(hp^2), data = datos[-nrow(datos),])
m3 <- lm(mpg ~ hp + I(hp^2) + I(hp^3), data = datos[-nrow(datos),])
m4 <- lm(mpg ~ hp + I(hp^2) + I(hp^3) + I(hp^4), data = datos[-nrow(datos),])
m5 <- lm(mpg ~ hp + I(hp^2) + I(hp^3) + I(hp^4) + I(hp^5), data = datos[-nrow(datos),])

modelos <- list(
  "Grado 1" = m1,
  "Grado 2" = m2,
  "Grado 3" = m3,
  "Grado 4" = m4,
  "Grado 5" = m5
)

criterios <- data.frame(
  Modelo = names(modelos),
  AIC = sapply(modelos, AIC),
  BIC = sapply(modelos, BIC)
)

criterios


# Ajustar modelo polinomial de grado 5
m5 <- lm(
  mpg ~ hp + I(hp^2) + I(hp^3) + I(hp^4) + I(hp^5),
  data = datos[-nrow(datos), ]
)

summary(m5)

# Matriz de diseño
X <- model.matrix(m5)

# Ver primeras filas
head(X)

# Correlación entre columnas de la matriz de diseño
cor(X[, -1])  # se elimina el intercepto

m5 <- lm(mpg ~ poly(hp, 5), data = datos)

pdf("fig/clase17_fig07.pdf", width = 6, height = 4)

par(mfrow = c(1, 1), mar = c(4.5, 4.5, 2, 1))

plot(
  datos$hp, datos$mpg,
  pch  = 16,
  xlab = "Potencia (hp)",
  ylab = "Rendimiento (mpg)"
)

x0 <- seq(min(datos$hp), max(datos$hp), length = 500)

lines(
  x0,
  predict(m2, newdata = data.frame(hp = x0)),
  col = "blue",
  lwd = 2
)

dev.off()