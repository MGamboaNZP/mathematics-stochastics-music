# ============================================================
# DEL AZAR A LA COMPOSICIÓN:
# GENERACIÓN DE RITMOS MEDIANTE PROCESOS ESTOCÁSTICOS
#
# PARTE 2.
#
# Objetivo:
# Explorar cómo diferentes modelos probabilísticos pueden
# generar estructuras rítmicas y cómo podemos introducir
# leyes probabilísticas para obtener comportamientos
# musicales más estructurados.
#
# Modelos:
# 1. Duraciones aleatorias independientes (uniformes).
# 2. Distribuciones de probabilidad no uniformes.
# 3. Ley de los grandes números aplicada al ritmo.
# 4. Proceso de Poisson homogéneo.
#
# Dos enfoques de simulación:
# A. Número de eventos fijo.
# B. Horizonte temporal fijo.
# ============================================================


# ============================================================
# 0. INSTALACIÓN Y CARGA DE LA LIBRERÍA DEL TALLER
# ============================================================

if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes")
}

remotes::install_github("MGamboaNZP/mathematics-stochastics-music")
library(stochasticmusic)


# ============================================================
# 1. CONFIGURACIÓN GENERAL
# ============================================================

# ------------------------------------------------------------
# 1.1. Directorio de trabajo
# ------------------------------------------------------------

getwd()

carpeta_midi <- "MIDI_Parte_2"

dir.create(
  carpeta_midi,
  showWarnings = FALSE,
  recursive = TRUE
)


# ------------------------------------------------------------
# 1.2. Semilla de reproducibilidad
# ------------------------------------------------------------

set.seed(2026)


# ------------------------------------------------------------
# 1.3. Parámetros musicales
# ------------------------------------------------------------

notas <- c("C", "D", "E", "F", "G", "A", "B")
midi_notas <- c(60, 62, 64, 65, 67, 69, 71)

n_eventos <- 32
bpm <- 120
ppq <- 480


# ------------------------------------------------------------
# 1.4. Espacio de duraciones rítmicas
# ------------------------------------------------------------

figuras <- c(
  "Redonda",
  "Blanca",
  "Negra",
  "Corchea",
  "Semicorchea"
)

duraciones_figuras <- c(4, 2, 1, 0.5, 0.25)

tabla_figuras <- data.frame(
  Figura = figuras,
  Duracion_en_negras = duraciones_figuras,
  Ticks_MIDI = duraciones_figuras * ppq,
  Segundos_a_120bpm = duraciones_figuras * (60 / bpm)
)

cat("\nDICCIONARIO DE FIGURAS RÍTMICAS:\n")
print(tabla_figuras, row.names = FALSE)


# ============================================================
# 3. ¿CÓMO SUENAN LAS MATEMÁTICAS?
# DURACIONES ALEATORIAS INDEPENDIENTES
# ============================================================

# 3.1. Experimento 1: distribución uniforme discreta
prob_uniforme <- rep(1 / length(figuras), length(figuras))
names(prob_uniforme) <- figuras

cat("\nPROBABILIDADES UNIFORMES:\n")
print(prob_uniforme)

# 3.2. Versión A: número de eventos fijo (32 notas)
ritmo_uniforme_n <- sample(
  duraciones_figuras,
  size = n_eventos,
  replace = TRUE,
  prob = prob_uniforme
)

inicios_uniforme_n <- c(0, head(cumsum(ritmo_uniforme_n), -1))
alturas_uniforme_n <- generar_alturas(n_eventos, notas = notas, midi_notas = midi_notas)
tiempo_total_uniforme_n <- sum(ritmo_uniforme_n)

tabla_uniforme_n <- analizar_secuencia(
  alturas = alturas_uniforme_n,
  inicios = inicios_uniforme_n,
  duraciones = ritmo_uniforme_n,
  titulo = "Experimento 1.1: 32 eventos con duraciones uniformes",
  sonar = TRUE,
  bpm = bpm,
  figuras = figuras,
  duraciones_figuras = duraciones_figuras,
  notas = notas,
  midi_notas = midi_notas
)

crear_midi_ritmico(
  notas_midi = alturas_uniforme_n,
  inicios = inicios_uniforme_n,
  duraciones = ritmo_uniforme_n,
  archivo = file.path(carpeta_midi, "experimento_1_1_uniforme_32_eventos.mid"),
  bpm = bpm,
  ppq = ppq
)

# 3.3. Versión B: horizonte temporal fijo (64 negras = 16 compases)
horizonte <- 64
ritmo_uniforme_T <- numeric()
tiempo_acumulado <- 0

while (TRUE) {
  nueva_duracion <- sample(duraciones_figuras, size = 1, prob = prob_uniforme)
  if (tiempo_acumulado + nueva_duracion > horizonte) break
  ritmo_uniforme_T <- c(ritmo_uniforme_T, nueva_duracion)
  tiempo_acumulado <- tiempo_acumulado + nueva_duracion
}

n_uniforme_T <- length(ritmo_uniforme_T)
inicios_uniforme_T <- c(0, head(cumsum(ritmo_uniforme_T), -1))
alturas_uniforme_T <- generar_alturas(n_uniforme_T, notas = notas, midi_notas = midi_notas)

tabla_uniforme_T <- analizar_secuencia(
  alturas = alturas_uniforme_T,
  inicios = inicios_uniforme_T,
  duraciones = ritmo_uniforme_T,
  titulo = "Experimento 1.2: duraciones uniformes en horizonte fijo (64 negras)",
  horizonte = horizonte,
  sonar = TRUE,
  bpm = bpm,
  figuras = figuras,
  duraciones_figuras = duraciones_figuras,
  notas = notas,
  midi_notas = midi_notas
)

crear_midi_ritmico(
  notas_midi = alturas_uniforme_T,
  inicios = inicios_uniforme_T,
  duraciones = ritmo_uniforme_T,
  archivo = file.path(carpeta_midi, "experimento_1_2_uniforme_horizonte_fijo.mid"),
  bpm = bpm,
  ppq = ppq
)

# 3.4. Comparación de las dos versiones
cat("\n============================================================\n")
cat("COMPARACIÓN DE LOS DOS ENFOQUES (UNIFORME)\n")
cat("============================================================\n")
cat("Versión A (número de eventos fijo):", n_eventos, "eventos ->", tiempo_total_uniforme_n, "negras\n")
cat("Versión B (horizonte temporal fijo):", horizonte, "negras ->", n_uniforme_T, "eventos (ocupadas:", sum(ritmo_uniforme_T), "negras)\n\n")


# ============================================================
# 4. ¿PODEMOS MODIFICAR LAS PROBABILIDADES?
# DISTRIBUCIONES NO UNIFORMES
# ============================================================

prob_notas <- rep(1 / length(midi_notas), length(midi_notas))
names(prob_notas) <- notas

# 4.2. Experimento 2.1: melodía con ritmo lento
prob_ritmo_lento <- c(0.15, 0.30, 0.35, 0.15, 0.05)
names(prob_ritmo_lento) <- figuras

abrir_ventana(7, 4.5)
par(mar = c(4.5, 4.5, 3.5, 1.5))
barplot(
  prob_ritmo_lento,
  names.arg = figuras,
  col = "steelblue",
  ylim = c(0, 0.5),
  main = "Experimento 2.1\nDistribución teórica del ritmo lento",
  xlab = "Figura rítmica",
  ylab = "Probabilidad",
  las = 1
)

ritmo_lento <- sample(duraciones_figuras, size = n_eventos, replace = TRUE, prob = prob_ritmo_lento)
inicios_lento <- c(0, head(cumsum(ritmo_lento), -1))
alturas_lento <- sample(midi_notas, size = n_eventos, replace = TRUE, prob = prob_notas)

tabla_lento <- analizar_secuencia(
  alturas = alturas_lento,
  inicios = inicios_lento,
  duraciones = ritmo_lento,
  titulo = "Experimento 2.1: melodía con ritmo lento",
  sonar = TRUE,
  bpm = bpm,
  figuras = figuras,
  duraciones_figuras = duraciones_figuras,
  notas = notas,
  midi_notas = midi_notas
)

crear_midi_ritmico(
  notas_midi = alturas_lento,
  inicios = inicios_lento,
  duraciones = ritmo_lento,
  archivo = file.path(carpeta_midi, "experimento_2_1_ritmo_lento.mid"),
  bpm = bpm,
  ppq = ppq
)

# 4.3. Experimento 2.2: melodía con ritmo rápido
prob_ritmo_rapido <- c(0.02, 0.08, 0.20, 0.35, 0.35)
names(prob_ritmo_rapido) <- figuras

abrir_ventana(7, 4.5)
par(mar = c(4.5, 4.5, 3.5, 1.5))
barplot(
  prob_ritmo_rapido,
  names.arg = figuras,
  col = "darkorange",
  ylim = c(0, 0.5),
  main = "Experimento 2.2\nDistribución teórica del ritmo rápido",
  xlab = "Figura rítmica",
  ylab = "Probabilidad",
  las = 1
)

ritmo_rapido <- sample(duraciones_figuras, size = n_eventos, replace = TRUE, prob = prob_ritmo_rapido)
inicios_rapido <- c(0, head(cumsum(ritmo_rapido), -1))
alturas_rapido <- sample(midi_notas, size = n_eventos, replace = TRUE, prob = prob_notas)

tabla_rapido <- analizar_secuencia(
  alturas = alturas_rapido,
  inicios = inicios_rapido,
  duraciones = ritmo_rapido,
  titulo = "Experimento 2.2: melodía con ritmo rápido",
  sonar = TRUE,
  bpm = bpm,
  figuras = figuras,
  duraciones_figuras = duraciones_figuras,
  notas = notas,
  midi_notas = midi_notas
)

crear_midi_ritmico(
  notas_midi = alturas_rapido,
  inicios = inicios_rapido,
  duraciones = ritmo_rapido,
  archivo = file.path(carpeta_midi, "experimento_2_2_ritmo_rapido.mid"),
  bpm = bpm,
  ppq = ppq
)

# 4.4. Experimento 2.3: melodía larga y Ley de los Grandes Números
n_grande <- 5000
ritmo_largo <- sample(duraciones_figuras, size = n_grande, replace = TRUE, prob = prob_ritmo_lento)

tamanos <- c(32, 500, 5000)
frecuencias_tamanos <- sapply(
  tamanos,
  function(n) {
    frecuencias <- table(
      factor(match(ritmo_largo[1:n], duraciones_figuras), levels = seq_along(figuras), labels = figuras)
    )
    as.numeric(frecuencias) / n
  }
)

rownames(frecuencias_tamanos) <- figuras
colnames(frecuencias_tamanos) <- paste(tamanos, "eventos")

cat("\n============================================================\n")
cat("EXPERIMENTO 2.3: LEY DE LOS GRANDES NÚMEROS\n")
cat("============================================================\n")
print(round(cbind(Probabilidad_teorica = prob_ritmo_lento, frecuencias_tamanos), 4))

n_musica_larga <- 500
ritmo_lento_largo <- ritmo_largo[1:n_musica_larga]
inicios_lento_largo <- c(0, head(cumsum(ritmo_lento_largo), -1))
alturas_lento_largo <- sample(midi_notas, size = n_musica_larga, replace = TRUE, prob = prob_notas)

abrir_ventana(10, 4.5)
par(mar = c(4.5, 4.5, 3.5, 1.5))
representar_ritmo(
  inicios = inicios_lento_largo,
  duraciones = ritmo_lento_largo,
  alturas = alturas_lento_largo,
  titulo = "Experimento 2.3: melodía larga de 500 notas\nPiano Roll",
  notas = notas,
  midi_notas = midi_notas
)

abrir_ventana(10, 4.5)
par(mar = c(4.5, 4.5, 3.5, 1.5))
representar_partitura(
  inicios = inicios_lento_largo,
  duraciones = ritmo_lento_largo,
  alturas = alturas_lento_largo,
  titulo = "Experimento 2.3: primeros 8 compases (32 negras)\nPartitura",
  max_negras = 32
)

crear_midi_ritmico(
  notas_midi = alturas_lento_largo,
  inicios = inicios_lento_largo,
  duraciones = ritmo_lento_largo,
  archivo = file.path(carpeta_midi, "experimento_2_3_ritmo_lento_500_eventos.mid"),
  bpm = bpm,
  ppq = ppq
)

reproducir_secuencia(
  notas_midi = alturas_lento_largo[1:16],
  inicios = inicios_lento_largo[1:16],
  duraciones = ritmo_lento_largo[1:16],
  bpm = bpm
)


# ============================================================
# 5. ¿CÓMO SUENA UN PROCESO DE POISSON?
# ============================================================

lambda_poisson <- 1.5
T_poisson <- 64
gate_poisson <- 0.25

cat("\n============================================================\n")
cat("PARÁMETROS DEL PROCESO DE POISSON HOMOGÉNEO\n")
cat("============================================================\n")
cat("Intensidad (lambda):", lambda_poisson, "eventos/negra\n")
cat("Horizonte temporal (T):", T_poisson, "negras (16 compases)\n")
cat("Eventos esperados E[N(T)] = lambda * T:", lambda_poisson * T_poisson, "eventos\n\n")

# 5.2. Experimento 3.1 (Método 1): tiempos entre llegadas exponenciales
tiempos_entre_llegadas <- numeric()
tiempo_actual <- 0

while (TRUE) {
  nuevo_tiempo <- rexp(1, rate = lambda_poisson)
  tiempo_actual <- tiempo_actual + nuevo_tiempo
  if (tiempo_actual > T_poisson) break
  tiempos_entre_llegadas <- c(tiempos_entre_llegadas, nuevo_tiempo)
}

llegadas_poisson_1 <- cumsum(tiempos_entre_llegadas)
n_poisson_1 <- length(llegadas_poisson_1)
alturas_poisson_1 <- generar_alturas(n_poisson_1, notas = notas, midi_notas = midi_notas)
duraciones_poisson_1 <- rep(gate_poisson, n_poisson_1)

tabla_poisson_1 <- analizar_secuencia(
  alturas = alturas_poisson_1,
  inicios = llegadas_poisson_1,
  duraciones = duraciones_poisson_1,
  titulo = "Experimento 3.1: Proceso de Poisson (tiempos entre llegadas)",
  horizonte = T_poisson,
  sonar = TRUE,
  bpm = bpm,
  figuras = figuras,
  duraciones_figuras = duraciones_figuras,
  notas = notas,
  midi_notas = midi_notas
)

crear_midi_ritmico(
  notas_midi = alturas_poisson_1,
  inicios = llegadas_poisson_1,
  duraciones = duraciones_poisson_1,
  archivo = file.path(carpeta_midi, "experimento_3_1_poisson_tiempos_llegada.mid"),
  bpm = bpm,
  ppq = ppq
)

# 5.3. Experimento 3.2 (Método 2): propiedad de uniformidad condicional
n_poisson_2 <- rpois(1, lambda = lambda_poisson * T_poisson)
llegadas_poisson_2 <- sort(runif(n = n_poisson_2, min = 0, max = T_poisson))
alturas_poisson_2 <- generar_alturas(n_poisson_2, notas = notas, midi_notas = midi_notas)
duraciones_poisson_2 <- rep(gate_poisson, n_poisson_2)

tabla_poisson_2 <- analizar_secuencia(
  alturas = alturas_poisson_2,
  inicios = llegadas_poisson_2,
  duraciones = duraciones_poisson_2,
  titulo = "Experimento 3.2: Proceso de Poisson (uniformidad condicional)",
  horizonte = T_poisson,
  sonar = TRUE,
  bpm = bpm,
  figuras = figuras,
  duraciones_figuras = duraciones_figuras,
  notas = notas,
  midi_notas = midi_notas
)

crear_midi_ritmico(
  notas_midi = alturas_poisson_2,
  inicios = llegadas_poisson_2,
  duraciones = duraciones_poisson_2,
  archivo = file.path(carpeta_midi, "experimento_3_2_poisson_uniformidad.mid"),
  bpm = bpm,
  ppq = ppq
)

# 5.4. Comparación de ambos métodos de simulación
cat("\n============================================================\n")
cat("COMPARACIÓN DE LOS DOS MÉTODOS DE POISSON (T =", T_poisson, "negras)\n")
cat("============================================================\n")
cat("Valor esperado teórico (lambda * T):", lambda_poisson * T_poisson, "eventos\n")
cat("Método 1 (tiempos entre llegadas):", n_poisson_1, "eventos observados\n")
cat("Método 2 (uniformidad condicional):", n_poisson_2, "eventos observados\n\n")
