# ==============================================================================
# TALLER 3: CADENAS DE MÁRKOV EN TIEMPO DISCRETO (CMTD)
# Profesora: María Gamboa Pérez
# Repositorio: https://github.com/MGamboaNZP/mathematics-stochastics-music
# Zenodo DOI:  https://doi.org/10.5281/zenodo.24368448
# ==============================================================================

# 1. Cargar la librería del curso
# install.packages("remotes")
# remotes::install_github("MGamboaNZP/mathematics-stochastics-music")
library(stochasticmusic)

set.seed(2026)

# Espacio de estados: escala de Do mayor (C4 a B4)
nombres_notas <- c("C4", "D4", "E4", "F4", "G4", "A4", "B4")
midi_do_mayor <- c(60, 62, 64, 65, 67, 69, 71)
names(midi_do_mayor) <- nombres_notas
k <- length(nombres_notas)

# Duración estándar en negras para escuchar las alturas sin interferencia rítmica
bpm <- 120

# ==============================================================================
# EXPERIMENTO 1: Matriz Uniforme (Taller 1) vs. Grados Conjuntos
# ==============================================================================
cat("\n=== EXPERIMENTO 1: UNIFORME vs. GRADOS CONJUNTOS ===\n")

# Caso A: Uniforme (equivalente a variables i.i.d. del Taller 1)
P_unif <- matrix(1 / k, nrow = k, ncol = k,
                 dimnames = list(nombres_notas, nombres_notas))
melodia_unif <- simular_cmtd(P_unif, nombres_notas, n_pasos = 32, estado_inicial = "C4")

# Caso B: Conducción melódica por grados conjuntos (|i - j| = 1)
P_grados <- matriz_grados_conjuntos(nombres_notas,
                                    peso_vecino = 0.42,
                                    peso_repetir = 0.08,
                                    peso_salto = 0.015)
melodia_grados <- simular_cmtd(P_grados, nombres_notas, n_pasos = 32, estado_inicial = "C4")

par(mfrow = c(1, 2))
graficar_matriz_P(P_unif, "Caso A: Uniforme (i.i.d.)")
graficar_matriz_P(P_grados, "Caso B: Grados conjuntos")
par(mfrow = c(1, 1))

cat("Melodía uniforme:        ", paste(melodia_unif[1:16], collapse = " - "), "...\n")
cat("Melodía grados conjuntos:", paste(melodia_grados[1:16], collapse = " - "), "...\n")

# Escuchar en R (Caso A y Caso B)
inicios_32 <- seq(0, 31)
dur_32     <- rep(1, 32)
reproducir_secuencia(as.integer(midi_do_mayor[melodia_unif]), inicios_32, dur_32, bpm = bpm)
reproducir_secuencia(as.integer(midi_do_mayor[melodia_grados]), inicios_32, dur_32, bpm = bpm)

# ==============================================================================
# EXPERIMENTO 2: Clasificación de estados (Absorbente y Periódica)
# ==============================================================================
cat("\n=== EXPERIMENTO 2: ESTADO ABSORBENTE Y CADENA PERIÓDICA ===\n")

# 2A: Estado absorbente en la tónica C4 (p_11 = 1) -> Efecto "pedal infinito"
P_abs <- P_grados
P_abs["C4", ] <- c(1, 0, 0, 0, 0, 0, 0)
melodia_abs <- simular_cmtd(P_abs, nombres_notas, n_pasos = 32, estado_inicial = "G4")
cat("Cadena absorbente (pedal en C4): ", paste(melodia_abs[1:20], collapse = " - "), "...\n")
reproducir_secuencia(as.integer(midi_do_mayor[melodia_abs]), inicios_32, dur_32, bpm = bpm)

# 2B: Cadena periódica de periodo d = 2 (alternancia estricta S1 <-> S2)
estados_triada <- c("C4", "E4", "G4", "D4", "F4", "A4", "B4")
P_per <- matrix(0, nrow = 7, ncol = 7,
                dimnames = list(estados_triada, estados_triada))
P_per[1:3, 4:7] <- 1 / 4  # Desde S1 (tónica) salta a S2 (tensión)
P_per[4:7, 1:3] <- 1 / 3  # Desde S2 (tensión) vuelve a S1 (tónica)

melodia_per <- simular_cmtd(P_per, estados_triada, n_pasos = 16, estado_inicial = "C4")
cat("Cadena periódica (d = 2):        ", paste(melodia_per, collapse = " - "), "\n")
reproducir_secuencia(as.integer(midi_do_mayor[melodia_per]), seq(0, 15), rep(1, 16), bpm = bpm)

# ==============================================================================
# EXPERIMENTO 3: Distribución estacionaria (pi) y convergencia empírica
# ==============================================================================
cat("\n=== EXPERIMENTO 3: DISTRIBUCIÓN ESTACIONARIA ===\n")

pi_teorica <- calcular_estacionaria(P_grados)

N_largo <- 5000
trayectoria_larga <- simular_cmtd(P_grados, nombres_notas, n_pasos = N_largo)
pi_empirica <- as.numeric(table(factor(trayectoria_larga, levels = nombres_notas)) / N_largo)
names(pi_empirica) <- nombres_notas

comparativa <- data.frame(
  Nota               = nombres_notas,
  Pi_Teorica         = round(pi_teorica, 4),
  Freq_Empirica_5000 = round(pi_empirica, 4),
  Diferencia         = round(abs(pi_teorica - pi_empirica), 4)
)
print(comparativa, row.names = FALSE)

# ==============================================================================
# EXPERIMENTO 4: Estimación empírica P_hat, audio en R y exportación a MIDI
# ==============================================================================
cat("\n=== EXPERIMENTO 4: ESTIMACIÓN DE P_hat, AUDIO Y EXPORTACIÓN MIDI ===\n")

# Secuencia de referencia (motivo popular en Do mayor)
melodia_ref <- c(
  "C4", "C4", "G4", "G4", "A4", "A4", "G4",
  "F4", "F4", "E4", "E4", "D4", "D4", "C4",
  "G4", "G4", "F4", "F4", "E4", "E4", "D4",
  "G4", "G4", "F4", "F4", "E4", "E4", "D4",
  "C4", "C4", "G4", "G4", "A4", "A4", "G4",
  "F4", "F4", "E4", "E4", "D4", "D4", "C4"
)
reproducir_secuencia(
  notas_midi = as.integer(midi_do_mayor[melodia_ref]),
  inicios    = seq(0, length(melodia_ref) - 1),
  duraciones = rep(1, length(melodia_ref)),
  bpm        = bpm
)
est <- estimar_matriz_transicion(melodia_ref, estados = nombres_notas, suavizado = 0)
P_hat <- est$P_hat

graficar_matriz_P(P_hat, "Matriz empírica P_hat estimada")

variacion_ia <- simular_cmtd(P_hat, nombres_notas, n_pasos = 32, estado_inicial = "C4")
cat("Variación generada con P_hat:    ", paste(variacion_ia[1:16], collapse = " - "), "...\n")

# Integración con el ritmo del Taller 2 (duraciones aleatorias en negras)
notas_midi_final <- as.integer(midi_do_mayor[variacion_ia])
duraciones_final <- sample(c(2, 1, 0.5), size = length(notas_midi_final),
                           replace = TRUE, prob = c(0.2, 0.5, 0.3))
inicios_final    <- c(0, cumsum(duraciones_final[-length(duraciones_final)]))

# Escuchar directamente en R la variación generada
reproducir_secuencia(notas_midi_final, inicios_final, duraciones_final, bpm = bpm)

# Exportar los archivos .mid listos para Ableton Live / BandLab / Waveform
crear_midi_ritmico(
  notas_midi = as.integer(midi_do_mayor[melodia_grados]),
  inicios    = inicios_32,
  duraciones = dur_32,
  archivo    = "taller3_exp1_grados_conjuntos.mid",
  bpm        = bpm
)

crear_midi_ritmico(
  notas_midi = notas_midi_final,
  inicios    = inicios_final,
  duraciones = duraciones_final,
  archivo    = "taller3_exp4_variacion_P_hat.mid",
  bpm        = bpm
)