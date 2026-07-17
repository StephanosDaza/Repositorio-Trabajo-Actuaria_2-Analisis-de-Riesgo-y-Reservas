# Sistema NCD (Descuento por No Reclamos)

analizar_ncd <- function(lambda, poblacion_inicial = 10000) {
  
  cat("\n======================================================\n")
  cat(sprintf(" ANÁLISIS PARA LAMBDA = %.1f\n", lambda))
  cat("======================================================\n")
  
  # PARÁMETROS BASE Y MATRIZ DE TRANSICIÓN ---
  p <- exp(-lambda)   # Probabilidad de 0 siniestros
  q <- 1 - p          # Probabilidad de >=1 siniestro
  
  cat(sprintf("Probabilidad de 0 siniestros (p): %.4f\n", p))
  cat(sprintf("Probabilidad de >=1 siniestro (q): %.4f\n", q))
  
  P <- matrix(c(q, p, 0,
                q, 0, p,
                q, 0, p), 
              nrow = 3, byrow = TRUE)
  
  rownames(P) <- c("Estado 0 (0%)", "Estado 1 (30%)", "Estado 2 (50%)")
  colnames(P) <- c("A Estado 0", "A Estado 1", "A Estado 2")
  
  
  # Ecuaciones de Estabilidad y Valores Numéricos
 
  cat("\n---Distribución en Estabilidad ---\n")
  
  pi_0 <- q
  pi_1 <- p * q
  pi_2 <- p^2
  
  cat("Proporciones Teóricas (pi_0, pi_1, pi_2):\n")
  cat(sprintf("0%%  : %.4f\n", pi_0))
  cat(sprintf("30%% : %.4f\n", pi_1))
  cat(sprintf("50%% : %.4f\n", pi_2))
  
  cat("\nNúmero de Asegurados Esperados:\n")
  cat(sprintf("0%%  : %7.0f\n", pi_0 * poblacion_inicial))
  cat(sprintf("30%% : %7.0f\n", pi_1 * poblacion_inicial))
  cat(sprintf("50%% : %7.0f\n", pi_2 * poblacion_inicial))
  
  # ------------------------------------------------------------------
  # Capacidad para distinguir riesgos
  # ------------------------------------------------------------------
  cat("\n---Análisis de Sensibilidad ---\n")
  cat("Conclusión analítica: Al evaluar las proporciones del inciso A,\n")
  cat("se observa cómo la población en el máximo descuento (50%)\n")
  cat("varía drásticamente en función del lambda, demostrando \n")
  cat("la alta capacidad punitiva y de discriminación de este diseño NCD.\n")
  
 
  # Evolución Temporal (t=1 a t=5)
  
  cat("\n---Evolución Temporal (t=0 a t=5) ---\n")
  
    V <- matrix(c(poblacion_inicial, 0, 0), nrow = 1)
  colnames(V) <- c("0%", "30%", "50%")
  
  cat(sprintf("t = 0 : %7.0f %7.0f %7.0f \n", V[1,1], V[1,2], V[1,3]))
  
  for (t in 1:5) {
    V <- V %*% P  
    cat(sprintf("t = %d : %7.0f %7.0f %7.0f \n", t, V[1,1], V[1,2], V[1,3]))
  }
  cat("\n")
}

analizar_ncd(lambda = 0.1)
analizar_ncd(lambda = 0.2)