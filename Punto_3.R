# PUNTO 3: Probabilidad de Ruina (Monte Carlo)

set.seed(1128442504) 

n_polizas <- 200
q_frecuencia <- 0.015
lambda <- n_polizas * q_frecuencia  # E[N] = 3

media_sev <- 8500
sd_sev <- 38600

U_0 <- 10000        # Capital inicial
retencion <- 25000  # Límite M de reaseguro
theta <- 0.05       # Cargo de seguridad

# Conversión a parámetros Log-Normal
var_sev <- sd_sev^2
sigma2 <- log(1 + (var_sev / media_sev^2))
sigma_ln <- sqrt(sigma2)
mu_ln <- log(media_sev) - (sigma2 / 2)

cat(sprintf("Parámetros Lognormal -> Mu: %.4f, Sigma: %.4f\n", mu_ln, sigma_ln))

# Estimación empírica de la Prima Neta
sim_X_gran_escala <- rlnorm(1000000, meanlog = mu_ln, sdlog = sigma_ln)
sim_Y_gran_escala <- pmin(sim_X_gran_escala, retencion)

E_Y <- mean(sim_Y_gran_escala)
Prima_Riesgo_Neta <- lambda * E_Y
Prima_Cobrada <- Prima_Riesgo_Neta * (1 + theta)

cat(sprintf("Esperanza del Reclamo Retenido E[Y]: $%.2f\n", E_Y))
cat(sprintf("Prima Neta Cobrada (con 5%% recargo): $%.2f\n", Prima_Cobrada))

# Experimento de Simulación de Ruina
n_simulaciones <- 100000
ruinas <- 0
perdidas_agregadas <- numeric(n_simulaciones)

for (i in 1:n_simulaciones) {
  # Simular N (número de siniestros en el año i)
  N <- rpois(1, lambda)
  
  if (N > 0) {
    # Simular X (severidad de cada siniestro)
    X <- rlnorm(N, meanlog = mu_ln, sdlog = sigma_ln)
    # Aplicar retención (Y)
    Y <- pmin(X, retencion)
    # Pérdida agregada
    S <- sum(Y)
  } else {
    S <- 0
  }
  
  perdidas_agregadas[i] <- S
  
  # Condición de ruina
  if (S > (U_0 + Prima_Cobrada)) {
    ruinas <- ruinas + 1
  }
}

# Resultados de la Simulación
prob_ruina <- ruinas / n_simulaciones

cat("==============================================================\n")
cat(sprintf(" EXPERIMENTO DE SIMULACIÓN (%d iteraciones)\n", n_simulaciones))
cat("==============================================================\n")
cat(sprintf("Fondo Disponible (U0 + Prima): $%.2f\n", U_0 + Prima_Cobrada))
cat(sprintf("Pérdida Agregada Promedio (S): $%.2f\n", mean(perdidas_agregadas)))
cat(sprintf("Número de escenarios en Ruina: %d\n", ruinas))
cat(sprintf("--> PROBABILIDAD DE RUINA EST: %.4f (%.2f%%)\n", prob_ruina, prob_ruina * 100))
cat("==============================================================\n")