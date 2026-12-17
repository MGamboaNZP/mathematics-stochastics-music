# ==============================================================================
# R/workshop3_markov.R
# Funciones para Cadenas de Márkov en Tiempo Discreto (CMTD) aplicadas a la música
# Taller 3 · Stochastic Models for Algorithmic Music Composition (UCM)
# ==============================================================================

#' Simula una trayectoria de una CMTD homogénea
#' @param P Matriz de transición estocástica por filas (k x k)
#' @param estados Vector de nombres o números MIDI de los estados (longitud k)
#' @param n_pasos Número de notas a generar
#' @param estado_inicial Índice (1..k) o valor del estado inicial (NULL = aleatorio)
#' @return Vector con la secuencia de estados generada
simular_cmtd <- function(P, estados, n_pasos = 32, estado_inicial = NULL) {
  k <- nrow(P)
  # Verificación básica de que las filas suman 1
  if (any(abs(rowSums(P) - 1) > 1e-6)) {
    stop("Todas las filas de la matriz de transición P deben sumar 1.")
  }
  
  trayectoria <- integer(n_pasos)
  
  if (is.null(estado_inicial)) {
    trayectoria[1] <- sample(1:k, size = 1)
  } else if (is.character(estado_inicial) || estado_inicial %in% estados) {
    trayectoria[1] <- which(estados == estado_inicial)[1]
  } else {
    trayectoria[1] <- as.integer(estado_inicial)
  }
  
  for (t in 2:n_pasos) {
    estado_actual <- trayectoria[t - 1]
    trayectoria[t] <- sample(1:k, size = 1, prob = P[estado_actual, ])
  }
  
  return(estados[trayectoria])
}

#' Calcula la distribución estacionaria teórica de una CMTD irreducible y aperiódica
#' @param P Matriz de transición (k x k)
#' @return Vector numérico pi tal que pi %*% P = pi y sum(pi) = 1
calcular_estacionaria <- function(P) {
  autovectores <- eigen(t(P))
  idx <- which.min(abs(autovectores$values - 1))
  pi_vec <- Re(autovectores$vectors[, idx])
  pi_vec <- pi_vec / sum(pi_vec)
  if (!is.null(rownames(P))) names(pi_vec) <- rownames(P)
  return(pi_vec)
}

#' Estima la matriz de transición empírica P_hat por máxima verosimilitud
#' @param secuencia Vector observado de notas/estados
#' @param estados Espacio de estados completo S (si NULL, usa unique ordenado)
#' @param suavizado Parámetro opcional de Laplace (ej. 0 para MLE puro)
#' @return Lista con la matriz de conteos N y la matriz de probabilidades P_hat
estimar_matriz_transicion <- function(secuencia, estados = NULL, suavizado = 0) {
  if (is.null(estados)) estados <- sort(unique(secuencia))
  k <- length(estados)
  
  conteos <- matrix(0, nrow = k, ncol = k, dimnames = list(estados, estados))
  
  for (t in 1:(length(secuencia) - 1)) {
    i <- which(estados == secuencia[t])
    j <- which(estados == secuencia[t + 1])
    if (length(i) == 1 && length(j) == 1) {
      conteos[i, j] <- conteos[i, j] + 1
    }
  }
  
  conteos_suav <- conteos + suavizado
  sumas_fila <- rowSums(conteos_suav)
  
  P_hat <- conteos_suav
  for (i in 1:k) {
    if (sumas_fila[i] > 0) {
      P_hat[i, ] <- conteos_suav[i, ] / sumas_fila[i]
    } else {
      # Si un estado nunca tuvo salida en la muestra, se asigna bucle absorbente o uniforme
      P_hat[i, ] <- rep(1 / k, k)
    }
  }
  
  return(list(conteos = conteos, P_hat = P_hat))
}

#' Construye una matriz con preferencia por grados conjuntos (|i - j| = 1)
#' @param estados Vector de estados ordenados de grave a agudo
#' @param peso_vecino Peso para notas adyacentes
#' @param peso_repetir Peso para repetir la misma nota
#' @param peso_salto Peso para saltos de 2 o más grados
matriz_grados_conjuntos <- function(estados, peso_vecino = 0.40,
                                    peso_repetir = 0.10, peso_salto = 0.02) {
  k <- length(estados)
  P <- matrix(0, nrow = k, ncol = k, dimnames = list(estados, estados))
  
  for (i in 1:k) {
    for (j in 1:k) {
      dist <- abs(i - j)
      if (dist == 0) {
        P[i, j] <- peso_repetir
      } else if (dist == 1) {
        P[i, j] <- peso_vecino
      } else {
        P[i, j] <- peso_salto
      }
    }
    P[i, ] <- P[i, ] / sum(P[i, ])
  }
  return(P)
}

#' Visualiza una matriz de transición P como mapa de calor en R base
graficar_matriz_P <- function(P, titulo = "Matriz de transición P") {
  k <- nrow(P)
  colores <- colorRampPalette(c("#F7FBFF", "#6BAED6", "#08519C"))(50)
  
  # Invertir filas para que la primera fila quede arriba
  M <- t(P[k:1, ])
  
  op <- par(mar = c(3, 4, 3, 2))
  image(1:k, 1:k, M, col = colores, zlim = c(0, 1),
        axes = FALSE, xlab = "Siguiente estado (j)", ylab = "Estado actual (i)",
        main = titulo)
  axis(1, at = 1:k, labels = colnames(P))
  axis(2, at = 1:k, labels = rev(rownames(P)), las = 1)
  
  for (i in 1:k) {
    for (j in 1:k) {
      val <- P[i, j]
      txt_col <- if (val > 0.5) "white" else "black"
      text(j, k - i + 1, sprintf("%.2f", val), col = txt_col, cex = 0.8)
    }
  }
  par(op)
}