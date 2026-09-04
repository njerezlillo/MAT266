library(dplyr)
library(survival)
library(flexsurv)

df <- lung %>% 
  mutate(
    status = status - 1,
    sex = factor(sex, levels = c(1, 2), labels = c("Hombre", "Mujer"))
  )

fit_km <- survfit(Surv(time, status) ~ sex, data = df)

fit_wei <- flexsurvreg(
  Surv(time, status) ~ sex,
  data = df,
  dist = "weibullPH"
)

t_grid <- seq(0, max(df$time), length.out = 500)

new_hombre <- data.frame(sex = factor("Hombre", levels = levels(df$sex)))
new_mujer  <- data.frame(sex = factor("Mujer", levels = levels(df$sex)))

S_hombre <- summary(fit_wei, newdata = new_hombre, type = "survival", t = t_grid)[[1]]$est
S_mujer  <- summary(fit_wei, newdata = new_mujer, type = "survival", t = t_grid)[[1]]$est

pdf("fig/clase23_fig01.pdf", width = 7, height = 4)

par(mar = c(5, 5, 1, 2))

plot(
  fit_km,
  col = c(1, 2),
  lwd = 2,
  lty = 1,
  xlab = "Tiempo (días)",
  ylab = "Función de supervivencia",
  mark.time = FALSE,
  conf.int = FALSE
)

lines(t_grid, S_hombre, col = 1, lwd = 3)
lines(t_grid, S_mujer, col = 2, lwd = 3)

legend(
  "topright",
  legend = c("Hombre", "Mujer"),
  col = c(1, 2),
  lwd = c(2, 2),
  bty = "n",
  cex = 0.9
)

dev.off()

# -------------------------------------------------------------------------

fit_global <- survfit(Surv(time, status) ~ 1, data = df)

fit_wei_global <- flexsurvreg(
  Surv(time, status) ~ 1,
  data = df,
  dist = "weibullPH"
)

fit_wei_fallo <- flexsurvreg(
  Surv(time, rep(1, nrow(df))) ~ 1,
  data = df,
  dist = "weibullPH"
)

S_global <- summary(fit_wei_global, type = "survival", t = t_grid)[[1]]$est
S_fallo  <- summary(fit_wei_fallo, type = "survival", t = t_grid)[[1]]$est

pdf("fig/clase23_fig02.pdf", width = 7, height = 4)

par(mar = c(5, 5, 1, 2))

plot(
  fit_global,
  lwd = 2,
  conf.int = TRUE,
  mark.time = FALSE,
  ylim = c(0, 1),
  xlab = "Tiempo (días)",
  ylab = "Función de supervivencia",
  col = "gray40"
)

lines(t_grid, S_global, lwd = 3, lty = 1, col = "steelblue")
lines(t_grid, S_fallo,  lwd = 3, lty = 2, col = "red")

legend(
  "topright",
  legend = c(
    "Kaplan-Meier (todos los datos)",
    "Weibull",
    "Weibull (ignorando censura)"
  ),
  col = c("gray40", "steelblue", "red"),
  lty = c(1, 1, 2),
  lwd = c(2, 3, 3),
  bty = "n",
  cex = 0.9
)

dev.off()


# -------------------------------------------------------------------------

alpha_hat <- fit_wei$res["shape", "est"]

beta0_hat <- log(fit_wei$res["scale", "est"])
beta1_hat <- fit_wei$res["sexMujer", "est"]

lambda_hat <- exp(beta0_hat + beta1_hat * (df$sex == "Mujer"))

df <- df %>% 
  mutate(
    r_cs = lambda_hat * time^alpha_hat
  )

fit_cs <- survfit(
  Surv(r_cs, status) ~ 1,
  data = df
)

pdf("fig/clase23_fig03.pdf", width = 7, height = 4)

par(mar = c(5, 5, 1, 2))

plot(
  fit_cs,
  conf.int = FALSE,
  mark.time = FALSE,
  lwd = 3,
  xlab = "Tiempo",
  ylab = "Estimador de Kaplan-Meier",
  ylim = c(0, 1)
)

curve(pexp(x, 1, lower.tail = F), 0, 6, add = T, col = "steelblue", lwd = 3)

legend(
  "topright",
  legend = c(
    "KM de los residuos",
    expression(S(r) == e^{-r})
  ),
  col = c("black", "steelblue"),
  lty = 1,
  lwd = 3,
  bty = "n"
)

dev.off()


