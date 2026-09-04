# Datos
df <- pressure
names(df) <- c("BP", "PR")

pdf("fig/clase18_fig01.pdf", width = 6, height = 4)

plot(df$BP, df$PR,
     pch = 19,
     xlab = "Punto de ebullición (°C)",
     ylab = "Presión (mmHg)",
     main = "Datos de Forbes")

dev.off()

f_modelo <- function(BP, alpha, gamma1) {
  exp(alpha + gamma1 / (BP + 273.15))
}

x_aux <- 1 / (459.7 + df$BP)
y_aux <- log(df$PR)

ajuste_ini <- lm(y_aux ~ x_aux)

alpha_ini  <- coef(ajuste_ini)[1]
gamma1_ini <- coef(ajuste_ini)[2]

theta_inicial <- c(alpha_ini, gamma1_ini)

# =========================
# Algoritmo de Gauss-Newton
# =========================

gauss_newton_forbes <- function(BP, PR, theta0, tol = 1e-8, max_iter = 200) {
  
  theta <- as.numeric(theta0)
  historial <- matrix(NA, nrow = max_iter + 1, ncol = 2)
  historial[1, ] <- theta
  
  sse <- function(theta) {
    mu <- f_modelo(BP, theta[1], theta[2])
    sum((PR - mu)^2)
  }
  
  for (t in 1:max_iter) {
    
    alpha  <- theta[1]
    gamma1 <- theta[2]
    
    mu <- f_modelo(BP, alpha, gamma1)
    
    r <- PR - mu
    
    J <- cbind(
      mu,
      mu / (BP + 273.15)
    )
    
    A <- t(J) %*% J + 1e-8 * diag(2)
    b <- t(J) %*% r
    
    paso <- solve(A, b)
    
    lambda <- 1
    sse_actual <- sse(theta)
    
    repeat {
      theta_nuevo <- theta + lambda * as.numeric(paso)
      sse_nuevo <- sse(theta_nuevo)
      
      if (sse_nuevo < sse_actual || lambda < 1e-8) {
        break
      }
      
      lambda <- lambda / 2
    }
    
    historial[t + 1, ] <- theta_nuevo
    
    # Criterio de detención
    if (sqrt(sum((theta_nuevo - theta)^2)) < tol) {
      historial <- historial[1:(t + 1), , drop = FALSE]
      colnames(historial) <- c("alpha", "gamma1")
      return(list(
        coeficientes = theta_nuevo,
        gamma0 = exp(theta_nuevo[1]),
        gamma1 = theta_nuevo[2],
        iteraciones = t,
        historial = historial,
        convergio = TRUE
      ))
    }
    
    theta <- theta_nuevo
  }
  
  colnames(historial) <- c("alpha", "gamma1")
  return(list(
    coeficientes = theta,
    gamma0 = exp(theta[1]),
    gamma1 = theta[2],
    iteraciones = max_iter,
    historial = historial,
    convergio = FALSE
  ))
}

ajuste_gn <- gauss_newton_forbes(
  BP = df$BP,
  PR = df$PR,
  theta0 = theta_inicial,
  tol = 1e-3,
  max_iter = 500
)

ajuste_gn$gamma0
ajuste_gn$gamma1
ajuste_gn$iteraciones
ajuste_gn$convergio

pdf("fig/clase18_fig02.pdf", width = 6, height = 4)

plot(df$BP, df$PR,
     pch = 19,
     xlab = "Punto de ebullición (°C)",
     ylab = "Presión (mmHg)",
     main = "Datos de Forbes")

BP_grid <- seq(min(df$BP), max(df$BP), length.out = 300)
PR_hat <- f_modelo(BP_grid, ajuste_gn$coeficientes[1], ajuste_gn$coeficientes[2])

lines(BP_grid, PR_hat, lwd = 2, col = "steelblue")

dev.off()




