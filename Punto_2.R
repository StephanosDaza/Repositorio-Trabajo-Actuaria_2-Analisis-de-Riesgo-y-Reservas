library(ChainLadder)

# Matriz original
pagos_incrementales <- matrix(c(
  192, 251, 153, 145,  98,   0,
  205, 280, 195, 150, 102,  NA,
  230, 345, 230, 212,  NA,  NA,
  288, 410, 275,  NA,  NA,  NA,
  398, 563,  NA,  NA,  NA,  NA,
  530,  NA,  NA,  NA,  NA,  NA
), nrow = 6, byrow = TRUE)

rownames(pagos_incrementales) <- 1993:1998
colnames(pagos_incrementales) <- paste0("Dev_", 0:5)

coordenadas <- matrix(c(
  1, 5,  # 1993, Dev_4 (Valor 98)
  2, 4,  # 1994, Dev_3 (Valor 150)
  3, 3,  # 1995, Dev_2 (Valor 230)
  4, 2   # 1996, Dev_1 (Valor 410)
), ncol = 2, byrow = TRUE)

pagos_perturbados <- pagos_incrementales
set.seed(1128442504)

for(i in 1:nrow(coordenadas)) {
  f <- coordenadas[i, 1]
  c <- coordenadas[i, 2]
  M <- pagos_perturbados[f, c]
  
  ruido <- round(rnorm(1, mean = 0, sd = 2 * sqrt(M)))
  pagos_perturbados[f, c] <- M + ruido
}

cat("\n--- MATRIZ INCREMENTAL PERTURBADA ---\n")
print(pagos_perturbados)

triangulo_inc <- as.triangle(pagos_perturbados)
triangulo_acu <- incr2cum(triangulo_inc)

cat("\n--- TRIÁNGULO ACUMULADO ---\n")
print(triangulo_acu)

modelo_CL <- MackChainLadder(triangulo_acu, est.sigma="Mack")

cat("\n--- FACTORES m_{k+1/k} ---\n")
print(round(modelo_CL$f, 4))

cat("\n--- RESERVA FINAL ---\n")
print(summary(modelo_CL)$Totals["IBNR", ])