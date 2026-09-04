library(dplyr)
library(pscl)

df <- read.table("code/datos_clase19.txt", header = T) %>% 
  mutate(Coupon = factor(Coupon))

### Ajuste

fit <- glm(Coupon ~ Spending + Card, family = binomial, data = df)

### Intervalos de confianza

confint.default(fit)

### Pruebas de significancia individual

summary(fit)

### Pruebas de significancia global

M0 <- glm(Coupon ~ 1, family = binomial, data = df)
Mc <- glm(Coupon ~ Spending + Card, family = binomial, data = df)

anova(M0, Mc, test = "Chisq")

### Desviance

Mc$deviance
pchisq(Mc$deviance, 100 - 2 - 1, lower.tail = F)

### pseudo R2

pR2(Mc)

### Residuos

rp <- residuals(Mc, type = "pearson")
df$outlier <- abs(rp) > 2

newdf <- expand.grid(
  Spending = seq(min(df$Spending), max(df$Spending), length.out = 200),
  Card = c(0, 1)
)

newdf$phat <- predict(Mc, newdata = newdf, type = "response")

pdf("fig/clase20_fig01.pdf", width = 7, height = 5)

par(mar = c(5, 4, 1, 2))

plot(
  df$Spending, df$Coupon,
  pch = 19,
  col = ifelse(df$outlier, "red", "gray40"),
  xlab = "Spending",
  ylab = "",
  yaxt = "n",
  ylim = c(-0.05, 1.05)
)

abline(h = 0.5, lty = 2, col = "gray")

axis(2, at = c(0, 1), labels = c("No usa cupón", "Usa cupón"))

lines(
  newdf$Spending[newdf$Card == 0],
  newdf$phat[newdf$Card == 0],
  lwd = 2,
  col = "blue"
)

lines(
  newdf$Spending[newdf$Card == 1],
  newdf$phat[newdf$Card == 1],
  lwd = 2,
  col = "darkgreen"
)

legend(
  "topleft",
  legend = c("Card = 0", "Card = 1", "Punto atípico"),
  col = c("blue", "darkgreen", "red"),
  lwd = c(2, 2, NA),
  pch = c(NA, NA, 19),
  bty = "n"
)

dev.off()

