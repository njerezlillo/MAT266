library(dplyr)
library(survival)
library(flexsurv)

alpha  <- 1.8
lambda <- 0.002

t <- seq(0, 500, length.out = 500)

S0 <- exp(-lambda * t^alpha)

betas  <- c(-1, -0.5, 0, 0.5, 1)
colores <- c("#1565C0", "#64B5F6", "#555555", "#EF9A9A", "#C62828")
ltypes  <- c(1, 1, 2, 1, 1)

pdf("fig/clase24_fig01.pdf", width = 6, height = 4)

par(mar = c(4, 4.2, 1, 5), mgp = c(2.2, 0.6, 0), las = 1)

plot(NULL, xlim = c(0, 80), ylim = c(0, 1),
     xlab = "time",
     ylab = expression(S(t~"|"~bold(x))),
     xaxs = "i", yaxs = "i", cex.axis = 0.85, cex.lab = 1)

for (i in seq_along(betas)) {
  S <- S0^exp(betas[i])
  lines(t, S, col = colores[i], lwd = 1.8, lty = ltypes[i])
}

leyenda <- c(
  expression(beta == -1),
  expression(beta == -0.5),
  expression(beta == 0 ~~ (basal)),
  expression(beta == 0.5),
  expression(beta == 1)
)

legend("topright",
       legend  = leyenda,
       col     = colores,
       lwd     = 1.8,
       lty     = ltypes,
       bty     = "n",
       cex     = 1,
       xpd     = TRUE)

dev.off()


# -------------------------------------------------------------------------

df <- lung %>% 
  mutate(
    status = status - 1,
    sex = factor(sex, levels = c(1, 2), labels = c("Hombre", "Mujer"))
  )

fit_cox <- coxph(Surv(time, status) ~ sex, data = df)
fit_km <- survfit(Surv(time, status) ~ sex, data = df)
beta_mujer <- coef(fit_cox)["sexMujer"]
fit_km <- survfit(Surv(time, status) ~ sex, data = df)

km_data <- data.frame(
  time  = fit_km$time,
  surv  = fit_km$surv,
  group = rep(names(fit_km$strata), fit_km$strata)
) %>%
  mutate(group = gsub("sex=", "", group))

km_hombre <- km_data %>% filter(group == "Hombre")
km_mujer  <- km_data %>% filter(group == "Mujer")

S0_aprox <- stepfun(km_hombre$time, c(1, km_hombre$surv))
t_mujer  <- km_mujer$time

surv_cox_mujer <- S0_aprox(t_mujer)^exp(beta_mujer)

pdf("fig/clase24_fig02.pdf", width = 7, height = 4)
par(mar = c(5, 4, 1, 2))

plot(
  NA,
  xlim = c(0, max(km_data$time)),
  ylim = c(0, 1),
  xlab = "Tiempo (días)",
  ylab = "Función de supervivencia",
  main = "",
  las = 1
)

lines(km_hombre$time, km_hombre$surv,
      type = "s", col = "black", lwd = 2, lty = 1)

lines(km_mujer$time, km_mujer$surv,
      type = "s", col = "firebrick", lwd = 2, lty = 1)

lines(t_mujer, surv_cox_mujer,
      type = "s", col = "firebrick", lwd = 2, lty = 2)

legend(
  "topright",
  legend = c(
    expression("KM Hombre " * hat(S)[0](t)),
    "KM Mujer",
    expression(hat(S)[0](t)^{exp(hat(beta))} * "  Mujer (Cox)")
  ),
  col = c("steelblue", "firebrick", "firebrick"),
  lwd = 2,
  lty = c(1, 1, 2),
  bty = "n"
)
dev.off()

# -------------------------------------------------------------------------

zph <- cox.zph(fit_cox)

pdf("fig/clase24_fig03.pdf", width = 7, height = 4)
par(mar = c(5, 4, 2, 2))

plot(
  zph,
  col    = "steelblue",
  lwd    = 2,
  xlab   = "Tiempo (días)",
  ylab   = expression("Residuo de Schoenfeld escalado  " * beta[sex](t)),
  main   = ""
)

abline(h = coef(fit_cox)["sex2"], lty = 2, col = "firebrick", lwd = 1.5)

legend(
  "topright",
  legend = c("Spline ajustada", expression(hat(beta)[sex])),
  col    = c("steelblue", "firebrick"),
  lty    = c(1, 2),
  lwd    = c(2, 1.5),
  bty    = "n"
)

dev.off()

# -------------------------------------------------------------------------

dev_res <- residuals(fit_cox, type = "deviance")

pdf("fig/clase24_fig03.pdf", width = 7, height = 4)
par(mar = c(5, 4, 1, 2))

plot(
  seq_along(dev_res),
  dev_res,
  xlab = "Índice",
  ylab = "Residuo de desvianza",
  pch  = 16,
  col  = ifelse(abs(dev_res) > 2, "firebrick", "steelblue"),
  cex  = 0.8
)

abline(h =  2, lty = 2, col = "gray40")
abline(h = -2, lty = 2, col = "gray40")
abline(h =  0, lty = 1, col = "gray70")

legend(
  "topright",
  legend = expression(abs(d[i]) > 2),
  col    = "firebrick",
  pch    = 16,
  bty    = "n"
)

dev.off()

idx_max <- which.max(dev_res)
idx_min <- which.min(dev_res)

df_extremos <- lung[c(idx_min, idx_max), ]
df_extremos$residuo <- dev_res[c(idx_min, idx_max)]
df_extremos$indice  <- c(idx_min, idx_max)

print(df_extremos)
