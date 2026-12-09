# ============================================================
# 2. FUNCIONES AUXILIARES: MOTOR MIDI, AUDIO Y GRÁFICOS
# ============================================================


# ------------------------------------------------------------
# 2.1. Función para generar alturas musicales
# ------------------------------------------------------------

# Genera alturas MIDI aleatorias dentro de la escala indicada.
#
# Argumentos:
# n: número de alturas que queremos generar.
# notas: nombres de las notas de la escala.
# midi_notas: valores MIDI correspondientes.
#
# Las alturas se generan con reemplazamiento, de modo que
# una misma nota puede aparecer varias veces.
generar_alturas <- function(
    n,
    notas = c("C", "D", "E", "F", "G", "A", "B"),
    midi_notas = c(60, 62, 64, 65, 67, 69, 71)) {
  
  if (length(n) != 1 || is.na(n) ||
      !is.finite(n) || n < 0 ||
      n != as.integer(n)) {
    stop("'n' debe ser un entero no negativo.")
  }
  
  if (length(notas) == 0 ||
      length(notas) != length(midi_notas)) {
    stop("'notas' y 'midi_notas' deben tener la misma longitud y no estar vacíos.")
  }
  
  if (!is.numeric(midi_notas) ||
      anyNA(midi_notas) ||
      any(!is.finite(midi_notas)) ||
      any(midi_notas != as.integer(midi_notas)) ||
      any(midi_notas < 0 | midi_notas > 127)) {
    stop("'midi_notas' debe contener valores MIDI enteros entre 0 y 127.")
  }
  
  if (n == 0) {
    return(numeric(0))
  }
  
  sample(
    midi_notas,
    size = n,
    replace = TRUE
  )
}


# ------------------------------------------------------------
# 2.2. Función auxiliar: escribir números enteros (Big-Endian)
# ------------------------------------------------------------

# Empaqueta un entero x en un vector de bytes de longitud fija.
# Se utiliza el orden Big-Endian, habitual en la cabecera MIDI.
escribir_entero <- function(x, bytes) {
  
  if (length(x) != 1 || is.na(x) ||
      !is.finite(x) || x < 0 ||
      x != as.integer(x)) {
    stop("'x' debe ser un entero no negativo.")
  }
  
  if (length(bytes) != 1 || is.na(bytes) ||
      !is.finite(bytes) || bytes < 1 ||
      bytes != as.integer(bytes)) {
    stop("'bytes' debe ser un entero positivo.")
  }
  
  if (x >= 256^bytes) {
    stop("El número no cabe en el número de bytes especificado.")
  }
  
  resultado <- raw(bytes)
  
  for (i in seq(bytes, 1)) {
    resultado[bytes - i + 1] <- as.raw(
      (x %/% 256^(i - 1)) %% 256
    )
  }
  
  resultado
}


# ------------------------------------------------------------
# 2.3. Función auxiliar: escribir tiempos delta MIDI (VLQ)
# ------------------------------------------------------------

# Codifica un intervalo de tiempo en formato VLQ
# (Variable Length Quantity).
#
# Cada byte almacena 7 bits de información.
# El bit más significativo indica si continúa el siguiente byte.
#
# El formato MIDI admite valores de hasta 0x0FFFFFFF.
escribir_variable <- function(x) {
  
  if (length(x) != 1 || is.na(x) ||
      !is.finite(x) || x < 0 ||
      x != as.integer(x) ||
      x > 0x0FFFFFFF) {
    stop("'x' debe ser un entero no negativo dentro del límite VLQ MIDI.")
  }
  
  x <- as.integer(x)
  
  resultado <- as.raw(x %% 128)
  
  x <- x %/% 128
  
  while (x > 0) {
    resultado <- c(
      as.raw((x %% 128) + 128),
      resultado
    )
    
    x <- x %/% 128
  }
  
  resultado
}


# ------------------------------------------------------------
# 2.4. Función principal para crear un archivo MIDI (.mid)
# ------------------------------------------------------------

# Construye un archivo MIDI estándar:
# Formato 0, una pista.
#
# Argumentos:
# notas_midi: alturas MIDI de los eventos.
# inicios: instantes de inicio expresados en negras.
# duraciones: duraciones expresadas en negras.
# archivo: nombre y ruta del archivo MIDI.
# bpm: tempo musical.
# ppq: resolución temporal del archivo MIDI.
#
# Los tiempos musicales se convierten en ticks MIDI enteros.
# Por tanto, su precisión depende de la resolución PPQ.
crear_midi_ritmico <- function(
    notas_midi,
    inicios,
    duraciones,
    archivo,
    bpm = 120,
    ppq = 480) {
  
  # Validamos que los vectores tengan la misma longitud.
  if (length(notas_midi) != length(inicios) ||
      length(notas_midi) != length(duraciones)) {
    stop("Los vectores deben tener la misma longitud.")
  }
  
  # Validamos las alturas MIDI.
  if (!is.numeric(notas_midi) ||
      anyNA(notas_midi) ||
      any(!is.finite(notas_midi)) ||
      any(notas_midi != as.integer(notas_midi)) ||
      any(notas_midi < 0 | notas_midi > 127)) {
    stop("Las alturas MIDI deben ser enteros entre 0 y 127.")
  }
  
  # Validamos los instantes de inicio.
  if (!is.numeric(inicios) ||
      anyNA(inicios) ||
      any(!is.finite(inicios)) ||
      any(inicios < 0)) {
    stop("Los instantes de inicio deben ser finitos y no negativos.")
  }
  
  # Validamos las duraciones.
  if (!is.numeric(duraciones) ||
      anyNA(duraciones) ||
      any(!is.finite(duraciones)) ||
      any(duraciones <= 0)) {
    stop("Las duraciones deben ser finitas y positivas.")
  }
  
  # Validamos el tempo.
  if (length(bpm) != 1 || is.na(bpm) ||
      !is.finite(bpm) || bpm <= 0) {
    stop("'bpm' debe ser un número positivo y finito.")
  }
  
  # Validamos la resolución MIDI.
  if (length(ppq) != 1 || is.na(ppq) ||
      !is.finite(ppq) || ppq < 1 ||
      ppq != as.integer(ppq) || ppq > 32767) {
    stop("'ppq' debe ser un entero entre 1 y 32767.")
  }
  
  # Validamos el nombre del archivo.
  if (!is.character(archivo) ||
      length(archivo) != 1 ||
      is.na(archivo) ||
      !nzchar(archivo)) {
    stop("'archivo' debe ser una ruta válida.")
  }
  
  # Convertimos el tempo a microsegundos por negra.
  microsegundos <- round(60000000 / bpm)
  
  if (microsegundos < 1 || microsegundos > 16777215) {
    stop("El tempo especificado no puede representarse en el formato MIDI.")
  }
  
  # Convertimos los tiempos musicales en ticks MIDI enteros.
  ticks_inicio <- round(inicios * ppq)
  ticks_final <- round((inicios + duraciones) * ppq)
  
  # Comprobamos que la cuantización no produzca duraciones nulas.
  if (length(ticks_inicio) > 0 &&
      any(ticks_final <= ticks_inicio)) {
    stop("La resolución PPQ es insuficiente para representar alguna duración.")
  }
  
  # Creamos los eventos NOTE ON y NOTE OFF.
  #
  # Prioridad:
  # 1. NOTE OFF.
  # 2. NOTE ON.
  #
  # Si ambos eventos coinciden en el mismo tick, se escribe
  # primero el NOTE OFF para evitar cortes entre notas consecutivas.
  eventos <- data.frame(
    tick = c(ticks_inicio, ticks_final),
    prioridad = c(
      rep(2, length(notas_midi)),
      rep(1, length(notas_midi))
    ),
    nota = c(notas_midi, notas_midi),
    velocidad = c(
      rep(80, length(notas_midi)),
      rep(0, length(notas_midi))
    ),
    tipo = c(
      rep(0x90, length(notas_midi)),
      rep(0x80, length(notas_midi))
    )
  )
  
  # Ordenamos cronológicamente los eventos.
  if (nrow(eventos) > 0) {
    eventos <- eventos[
      order(eventos$tick, eventos$prioridad),
      ,
      drop = FALSE
    ]
  }
  
  # Inicializamos el contenido de la pista.
  contenido <- raw()
  
  # Añadimos el metaevento de tempo.
  tempo_bytes <- c(
    as.raw(c(0x00, 0xFF, 0x51, 0x03)),
    as.raw(c(
      (microsegundos %/% 65536) %% 256,
      (microsegundos %/% 256) %% 256,
      microsegundos %% 256
    ))
  )
  
  contenido <- c(contenido, tempo_bytes)
  
  # Escribimos cada evento precedido de su tiempo delta.
  tiempo_anterior <- 0
  
  if (nrow(eventos) > 0) {
    
    for (i in seq_len(nrow(eventos))) {
      
      tiempo_actual <- eventos$tick[i]
      delta <- tiempo_actual - tiempo_anterior
      
      contenido <- c(
        contenido,
        escribir_variable(delta),
        as.raw(c(
          eventos$tipo[i],
          eventos$nota[i],
          eventos$velocidad[i]
        ))
      )
      
      tiempo_anterior <- tiempo_actual
    }
  }
  
  # Marcador de fin de pista (End of Track).
  contenido <- c(
    contenido,
    as.raw(c(0x00, 0xFF, 0x2F, 0x00))
  )
  
  # Ensamblamos la cabecera MIDI (MThd).
  cabecera <- c(
    charToRaw("MThd"),
    escribir_entero(6, 4),
    escribir_entero(0, 2),
    escribir_entero(1, 2),
    escribir_entero(ppq, 2)
  )
  
  # Ensamblamos la pista MIDI (MTrk).
  pista <- c(
    charToRaw("MTrk"),
    escribir_entero(length(contenido), 4),
    contenido
  )
  
  # Escribimos el archivo binario.
  writeBin(
    c(cabecera, pista),
    archivo
  )
  
  message("Archivo MIDI creado: ", archivo)
  
  invisible(archivo)
}


# ------------------------------------------------------------
# 2.5. Función auxiliar: reproducción directa de audio en R
# ------------------------------------------------------------

# Sintetiza una onda WAV temporal en R base, sin paquetes externos,
# y la reproduce mediante el motor nativo del sistema operativo:
#
# Mac: afplay.
# Windows: SoundPlayer mediante PowerShell.
# Linux: aplay.
#
# Se genera un tono sintético con una envolvente de decaimiento
# exponencial. No se pretende reproducir el timbre real de un piano.
reproducir_secuencia <- function(
    notas_midi,
    inicios,
    duraciones,
    bpm = 120,
    sample_rate = 22050) {
  
  # Validamos las longitudes.
  if (length(notas_midi) != length(inicios) ||
      length(notas_midi) != length(duraciones)) {
    stop("Los vectores deben tener la misma longitud.")
  }
  
  # Validamos las alturas.
  if (!is.numeric(notas_midi) ||
      anyNA(notas_midi) ||
      any(!is.finite(notas_midi)) ||
      any(notas_midi < 0 | notas_midi > 127)) {
    stop("Las alturas MIDI deben estar entre 0 y 127.")
  }
  
  # Validamos los inicios.
  if (!is.numeric(inicios) ||
      anyNA(inicios) ||
      any(!is.finite(inicios)) ||
      any(inicios < 0)) {
    stop("Los instantes de inicio deben ser no negativos.")
  }
  
  # Validamos las duraciones.
  if (!is.numeric(duraciones) ||
      anyNA(duraciones) ||
      any(!is.finite(duraciones)) ||
      any(duraciones <= 0)) {
    stop("Las duraciones deben ser positivas.")
  }
  
  # Validamos el tempo.
  if (length(bpm) != 1 || is.na(bpm) ||
      !is.finite(bpm) || bpm <= 0) {
    stop("'bpm' debe ser un número positivo.")
  }
  
  # Validamos la frecuencia de muestreo.
  if (length(sample_rate) != 1 ||
      is.na(sample_rate) ||
      !is.finite(sample_rate) ||
      sample_rate < 1 ||
      sample_rate != as.integer(sample_rate)) {
    stop("'sample_rate' debe ser un entero positivo.")
  }
  
  # Si no hay eventos, no hay audio que reproducir.
  if (length(notas_midi) == 0) {
    message("La secuencia está vacía. No hay audio que reproducir.")
    return(invisible(NULL))
  }
  
  seg_por_negra <- 60 / bpm
  
  # Duración total del audio, con una pequeña cola de silencio.
  duracion_total <- max(inicios + duraciones) *
    seg_por_negra + 0.1
  
  n_total <- ceiling(duracion_total * sample_rate)
  
  if (n_total > .Machine$integer.max) {
    stop("La secuencia es demasiado larga para generar el archivo de audio.")
  }
  
  audio <- numeric(n_total)
  
  # Generamos cada nota.
  for (i in seq_along(notas_midi)) {
    
    # Conversión de número MIDI a frecuencia en Hz.
    # A4 = MIDI 69 = 440 Hz.
    frec <- 440 * 2^((notas_midi[i] - 69) / 12)
    
    t_ini <- inicios[i] * seg_por_negra
    dur_seg <- duraciones[i] * seg_por_negra
    
    idx_ini <- floor(t_ini * sample_rate) + 1
    
    n_muestras <- max(
      1,
      floor(dur_seg * sample_rate)
    )
    
    idx_fin <- idx_ini + n_muestras - 1
    
    # Evitamos acceder a posiciones fuera del vector de audio.
    if (idx_ini > length(audio)) {
      next
    }
    
    idx_fin <- min(idx_fin, length(audio))
    
    n_validas <- idx_fin - idx_ini + 1
    
    t_vec <- seq(
      0,
      by = 1 / sample_rate,
      length.out = n_validas
    )
    
    # Onda senoidal con envolvente de decaimiento exponencial.
    onda <- sin(2 * pi * frec * t_vec) *
      exp(-3 * t_vec / dur_seg) * 0.3
    
    # Sumamos las ondas para permitir notas simultáneas.
    audio[idx_ini:idx_fin] <- audio[idx_ini:idx_fin] + onda
  }
  
  # Evitamos saturación de la señal.
  audio <- pmax(-1, pmin(1, audio))
  
  archivo_wav <- tempfile(fileext = ".wav")
  
  # Escribimos la cabecera binaria WAV PCM de 16 bits.
  con <- file(archivo_wav, "wb")
  
  writeBin(charToRaw("RIFF"), con)
  
  writeBin(
    as.integer(36 + length(audio) * 2),
    con,
    size = 4,
    endian = "little"
  )
  
  writeBin(charToRaw("WAVEfmt "), con)
  
  writeBin(
    as.integer(16),
    con,
    size = 4,
    endian = "little"
  )
  
  # Audio PCM.
  writeBin(
    as.integer(1),
    con,
    size = 2,
    endian = "little"
  )
  
  # Un canal (mono).
  writeBin(
    as.integer(1),
    con,
    size = 2,
    endian = "little"
  )
  
  # Frecuencia de muestreo.
  writeBin(
    as.integer(sample_rate),
    con,
    size = 4,
    endian = "little"
  )
  
  # Bytes por segundo.
  writeBin(
    as.integer(sample_rate * 2),
    con,
    size = 4,
    endian = "little"
  )
  
  # Bloque de alineación.
  writeBin(
    as.integer(2),
    con,
    size = 2,
    endian = "little"
  )
  
  # Profundidad de bits.
  writeBin(
    as.integer(16),
    con,
    size = 2,
    endian = "little"
  )
  
  writeBin(charToRaw("data"), con)
  
  # Tamaño de los datos de audio.
  writeBin(
    as.integer(length(audio) * 2),
    con,
    size = 4,
    endian = "little"
  )
  
  # Señal convertida a PCM de 16 bits.
  writeBin(
    as.integer(round(audio * 32767)),
    con,
    size = 2,
    endian = "little"
  )
  
  close(con)
  
  # Reproducimos el archivo mediante el reproductor del sistema.
  so <- Sys.info()[["sysname"]]
  
  if (so == "Darwin") {
    
    system2(
      "afplay",
      shQuote(archivo_wav),
      wait = FALSE
    )
    
  } else if (so == "Windows") {
    
    ruta_wav <- normalizePath(
      archivo_wav,
      winslash = "\\",
      mustWork = TRUE
    )
    
    ruta_wav <- gsub("'", "''", ruta_wav, fixed = TRUE)
    
    cmd <- sprintf(
      "(New-Object Media.SoundPlayer '%s').PlaySync()",
      ruta_wav
    )
    
    system2(
      "powershell",
      c("-NoProfile", "-Command", cmd),
      wait = FALSE
    )
    
  } else {
    
    system2(
      "aplay",
      shQuote(archivo_wav),
      wait = FALSE
    )
  }
  
  invisible(archivo_wav)
}


# ------------------------------------------------------------
# 2.6. Utilidad para abrir ventanas gráficas
# ------------------------------------------------------------

# Intenta abrir una ventana gráfica independiente.
# Si el dispositivo no está disponible, se conserva el
# dispositivo gráfico actual, sin cerrar otras ventanas.
abrir_ventana <- function(ancho = 10, alto = 4.5) {
  
  tryCatch(
    dev.new(
      width = ancho,
      height = alto,
      noRStudioGD = TRUE
    ),
    error = function(e) {
      message(
        "No se ha podido abrir una ventana gráfica independiente. ",
        "Se utilizará el dispositivo gráfico disponible."
      )
      invisible(NULL)
    }
  )
}


# ------------------------------------------------------------
# 2.7. Función auxiliar: representación tipo Piano Roll
# ------------------------------------------------------------

# Representa cada nota como un rectángulo:
# eje X: instante de inicio y duración.
# eje Y: altura MIDI.
#
# Los argumentos notas y midi_notas permiten identificar
# las alturas sin depender de objetos del entorno global.
representar_ritmo <- function(
    inicios,
    duraciones,
    alturas,
    titulo = "Secuencia musical\nPiano Roll",
    horizonte = NULL,
    notas = c("C", "D", "E", "F", "G", "A", "B"),
    midi_notas = c(60, 62, 64, 65, 67, 69, 71)) {
  
  if (length(inicios) != length(duraciones) ||
      length(inicios) != length(alturas)) {
    stop("Los vectores deben tener la misma longitud.")
  }
  
  if (length(notas) != length(midi_notas)) {
    stop("'notas' y 'midi_notas' deben tener la misma longitud.")
  }
  
  if (length(inicios) > 0) {
    
    if (any(!is.finite(inicios)) ||
        any(inicios < 0) ||
        any(!is.finite(duraciones)) ||
        any(duraciones <= 0) ||
        any(!is.finite(alturas))) {
      stop("Los vectores contienen valores no válidos.")
    }
  }
  
  finales <- inicios + duraciones
  
  # Determinamos el horizonte de representación.
  if (is.null(horizonte)) {
    
    limite_bruto <- if (length(finales) > 0) {
      max(finales)
    } else {
      4
    }
    
  } else {
    
    if (length(horizonte) != 1 ||
        is.na(horizonte) ||
        !is.finite(horizonte) ||
        horizonte < 0) {
      stop("'horizonte' debe ser un número no negativo.")
    }
    
    limite_bruto <- horizonte
  }
  
  # Redondeamos al siguiente compás completo.
  limite_x <- max(4, ceiling(limite_bruto / 4) * 4)
  
  # Si no hay eventos, representamos los ejes vacíos.
  if (length(inicios) == 0) {
    
    plot(
      NA,
      xlim = c(0, limite_x),
      ylim = c(59, 72),
      xlab = "Tiempo (negras) — Compás 4/4",
      ylab = "Altura musical",
      main = titulo,
      xaxt = "n",
      yaxt = "n",
      xaxs = "i"
    )
    
    axis(1, at = seq(0, limite_x, by = 4))
    
    abline(
      v = seq(0, limite_x, by = 4),
      col = "grey85",
      lty = 2
    )
    
    return(invisible(NULL))
  }
  
  # Límites verticales.
  limite_y <- range(alturas)
  
  if (diff(limite_y) == 0) {
    limite_y <- limite_y + c(-1.5, 1.5)
  } else {
    limite_y <- limite_y + c(-1.5, 1.5)
  }
  
  plot(
    NA,
    xlim = c(0, limite_x),
    ylim = limite_y,
    xlab = "Tiempo (negras) — Compás 4/4",
    ylab = "Altura musical",
    main = titulo,
    xaxt = "n",
    yaxt = "n",
    xaxs = "i"
  )
  
  # Eje X: marcas cada compás.
  axis(
    1,
    at = seq(0, limite_x, by = 4)
  )
  
  # Etiquetas de las alturas.
  alturas_unicas <- sort(unique(alturas))
  
  etiquetas_alturas <- notas[
    match(alturas_unicas, midi_notas)
  ]
  
  # Para alturas que no estén en el diccionario,
  # mostramos directamente su número MIDI.
  etiquetas_alturas[is.na(etiquetas_alturas)] <-
    as.character(alturas_unicas[is.na(etiquetas_alturas)])
  
  axis(
    2,
    at = alturas_unicas,
    labels = etiquetas_alturas,
    las = 1
  )
  
  # Cuadrícula vertical cada 4 negras.
  abline(
    v = seq(0, limite_x, by = 4),
    col = "grey85",
    lty = 2
  )
  
  # Dibujamos cada evento.
  for (i in seq_along(inicios)) {
    
    rect(
      xleft = inicios[i],
      ybottom = alturas[i] - 0.35,
      xright = finales[i],
      ytop = alturas[i] + 0.35,
      col = "steelblue",
      border = "white"
    )
  }
  
  invisible(NULL)
}


# ------------------------------------------------------------
# 2.8. Función auxiliar: representación en modo Partitura
# ------------------------------------------------------------

# Representación simplificada de una partitura en clave de Sol.
# Las alturas se colocan sobre las líneas y espacios del
# pentagrama mediante una escala diatónica.
representar_partitura <- function(
    inicios,
    duraciones,
    alturas,
    titulo = "Partitura generada",
    horizonte = NULL,
    max_negras = Inf) {
  
  if (length(inicios) != length(duraciones) ||
      length(inicios) != length(alturas)) {
    stop("Los vectores deben tener la misma longitud.")
  }
  
  if (length(inicios) > 0) {
    
    if (any(!is.finite(inicios)) ||
        any(inicios < 0) ||
        any(!is.finite(duraciones)) ||
        any(duraciones <= 0) ||
        any(!is.finite(alturas))) {
      stop("Los vectores contienen valores no válidos.")
    }
  }
  
  if (length(max_negras) != 1 ||
      is.na(max_negras) ||
      max_negras <= 0) {
    stop("'max_negras' debe ser positivo.")
  }
  
  finales <- inicios + duraciones
  
  # Determinamos el horizonte temporal.
  if (is.null(horizonte)) {
    
    limite_bruto <- if (length(finales) > 0) {
      max(finales)
    } else {
      4
    }
    
  } else {
    
    if (length(horizonte) != 1 ||
        is.na(horizonte) ||
        !is.finite(horizonte) ||
        horizonte < 0) {
      stop("'horizonte' debe ser un número no negativo.")
    }
    
    limite_bruto <- horizonte
  }
  
  limite_x <- max(4, ceiling(limite_bruto / 4) * 4)
  
  # Horizonte que se mostrará en la partitura.
  limite_visible <- min(limite_x, max_negras)
  
  if (!is.finite(limite_visible)) {
    limite_visible <- limite_x
  }
  
  # Seleccionamos los eventos que comienzan dentro
  # del intervalo que se va a representar.
  idx_visibles <- which(inicios < limite_visible)
  
  # Conversión de alturas MIDI a posiciones diatónicas.
  #
  # C4 = 0, D4 = 1, E4 = 2, F4 = 3, G4 = 4,
  # A4 = 5, B4 = 6, C5 = 7, etc.
  #
  # Las notas cromáticas se sitúan en el espacio diatónico
  # correspondiente a su posición en la escala.
  pos_diatonica <- function(midi) {
    
    grados <- c(
      0, 1, 1, 2, 2, 3,
      3, 4, 4, 5, 5, 6
    )
    
    grado <- grados[(midi %% 12) + 1]
    
    octava <- (midi %/% 12) - 5
    
    octava * 7 + grado
  }
  
  y_notas <- pos_diatonica(alturas[idx_visibles])
  
  plot(
    NA,
    xlim = c(0, limite_visible),
    ylim = c(-2.5, 10.5),
    xlab = "Tiempo (negras) — Compás 4/4",
    ylab = "Nota (Clave de Sol)",
    main = titulo,
    xaxt = "n",
    yaxt = "n",
    xaxs = "i",
    bty = "n"
  )
  
  # Eje X: marcas cada compás.
  axis(
    1,
    at = seq(0, limite_visible, by = 4)
  )
  
  # Etiquetas de notas en el eje Y.
  axis(
    2,
    at = c(0, 2, 4, 6),
    labels = c("C4", "E4", "G4", "B4"),
    las = 1,
    tick = FALSE
  )
  
  # 1. Líneas del pentagrama (E4, G4, B4, D5, F5).
  lineas_pentagrama <- c(2, 4, 6, 8, 10)
  
  abline(
    h = lineas_pentagrama,
    col = "grey35",
    lwd = 1.1
  )
  
  # 2. Barras divisorias de compás cada 4 negras.
  compases <- seq(0, limite_visible, by = 4)
  
  segments(
    x0 = compases,
    y0 = 2,
    x1 = compases,
    y1 = 10,
    col = "grey65",
    lwd = 1
  )
  
  # 3. Representación de las figuras.
  t_ang <- seq(
    0,
    2 * pi,
    length.out = 40
  )
  
  rx_max <- min(0.35, limite_visible * 0.008)
  ry <- 0.42
  
  for (k in seq_along(idx_visibles)) {
    
    i <- idx_visibles[k]
    
    dur <- duraciones[i]
    
    rx <- min(rx_max, dur * 0.42)
    
    x0 <- inicios[i] + rx + 0.02
    y0 <- y_notas[k]
    
    # Franja tenue que indica la duración exacta.
    rect(
      xleft = inicios[i],
      ybottom = y0 - 0.15,
      xright = min(finales[i], limite_visible),
      ytop = y0 + 0.15,
      col = adjustcolor("steelblue", alpha.f = 0.18),
      border = NA
    )
    
    # Línea adicional para Do central (C4).
    if (abs(y0) < 0.1) {
      
      segments(
        x0 - rx * 1.8,
        0,
        x0 + rx * 1.8,
        0,
        col = "black",
        lwd = 1.2
      )
    }
    
    # Cabeza de la nota.
    es_hueca <- dur >= 2
    
    polygon(
      x0 + rx * cos(t_ang),
      y0 + ry * sin(t_ang),
      col = if (es_hueca) "white" else "steelblue4",
      border = "steelblue4",
      lwd = 1.6
    )
    
    # Plica y corchetes.
    if (dur < 4) {
      
      hacia_arriba <- y0 < 6
      
      x_plica <- if (hacia_arriba) {
        x0 + rx
      } else {
        x0 - rx
      }
      
      y_fin_plica <- if (hacia_arriba) {
        y0 + 2.8
      } else {
        y0 - 2.8
      }
      
      segments(
        x_plica,
        y0,
        x_plica,
        y_fin_plica,
        col = "steelblue4",
        lwd = 1.5
      )
      
      dir <- if (hacia_arriba) -1 else 1
      
      # Corchea.
      if (dur <= 0.5) {
        
        segments(
          x_plica,
          y_fin_plica,
          x_plica + max(rx, 0.12) * 1.2,
          y_fin_plica + dir * 0.9,
          col = "steelblue4",
          lwd = 1.6
        )
      }
      
      # Semicorchea.
      if (dur <= 0.25) {
        
        segments(
          x_plica,
          y_fin_plica + dir * 0.65,
          x_plica + max(rx, 0.12) * 1.2,
          y_fin_plica + dir * 1.55,
          col = "steelblue4",
          lwd = 1.6
        )
      }
    }
  }
  
  invisible(NULL)
}


# ------------------------------------------------------------
# 2.9. Función integradora: tabla resumen + gráficos + audio
# ------------------------------------------------------------

# Muestra por pantalla:
# 1. Tabla completa de eventos.
# 2. Representación Piano Roll.
# 3. Representación simplificada de Partitura.
# 4. Audio, si sonar = TRUE.
#
# Todos los diccionarios musicales se reciben como argumentos.
# Así, la función no depende de objetos del entorno global.
analizar_secuencia <- function(
    alturas,
    inicios,
    duraciones,
    titulo = "Secuencia generada",
    horizonte = NULL,
    max_negras_partitura = Inf,
    sonar = FALSE,
    bpm = 120,
    figuras = c(
      "Redonda",
      "Blanca",
      "Negra",
      "Corchea",
      "Semicorchea"
    ),
    duraciones_figuras = c(4, 2, 1, 0.5, 0.25),
    notas = c("C", "D", "E", "F", "G", "A", "B"),
    midi_notas = c(60, 62, 64, 65, 67, 69, 71)) {
  
  # Validamos las longitudes.
  if (length(alturas) != length(inicios) ||
      length(alturas) != length(duraciones)) {
    stop("Los vectores deben tener la misma longitud.")
  }
  
  # Validamos los diccionarios.
  if (length(figuras) != length(duraciones_figuras)) {
    stop("'figuras' y 'duraciones_figuras' deben tener la misma longitud.")
  }
  
  if (length(notas) != length(midi_notas)) {
    stop("'notas' y 'midi_notas' deben tener la misma longitud.")
  }
  
  # Validamos los datos.
  if (length(alturas) > 0) {
    
    if (!is.numeric(alturas) ||
        anyNA(alturas) ||
        any(!is.finite(alturas)) ||
        any(alturas != as.integer(alturas)) ||
        any(alturas < 0 | alturas > 127)) {
      stop("Las alturas deben ser valores MIDI enteros entre 0 y 127.")
    }
    
    if (!is.numeric(inicios) ||
        anyNA(inicios) ||
        any(!is.finite(inicios)) ||
        any(inicios < 0)) {
      stop("Los instantes de inicio deben ser no negativos.")
    }
    
    if (!is.numeric(duraciones) ||
        anyNA(duraciones) ||
        any(!is.finite(duraciones)) ||
        any(duraciones <= 0)) {
      stop("Las duraciones deben ser positivas.")
    }
  }
  
  # Identificamos las figuras musicales.
  nombres_figuras <- figuras[
    match(duraciones, duraciones_figuras)
  ]
  
  # Las duraciones que no pertenecen al diccionario
  # se etiquetan como "No catalogada".
  nombres_figuras[is.na(nombres_figuras)] <- "No catalogada"
  
  # Identificamos las notas.
  nombres_notas <- notas[
    match(alturas, midi_notas)
  ]
  
  # Para alturas que no pertenezcan al diccionario,
  # mostramos su número MIDI.
  nombres_notas[is.na(nombres_notas)] <-
    paste0("MIDI ", alturas[is.na(nombres_notas)])
  
  # Construimos la tabla resumen.
  tabla <- data.frame(
    Evento = seq_along(alturas),
    Nota = nombres_notas,
    MIDI = alturas,
    Figura = nombres_figuras,
    Duracion_negras = round(duraciones, 3),
    Inicio = round(inicios, 3),
    Fin = round(inicios + duraciones, 3)
  )
  
  cat("\n============================================================\n")
  cat(titulo, "\n")
  cat("============================================================\n")
  
  print(
    tabla,
    row.names = FALSE
  )
  
  cat("\nNúmero total de eventos:", nrow(tabla), "\n")
  
  cat(
    "Duración total de las notas:",
    round(sum(duraciones), 2),
    "negras\n\n"
  )
  
  # ----------------------------------------------------------
  # Ventana 1: Piano Roll
  # ----------------------------------------------------------
  
  abrir_ventana(10, 4.5)
  
  par(
    mar = c(4.5, 4.5, 3.5, 1.5),
    cex.main = 1
  )
  
  representar_ritmo(
    inicios = inicios,
    duraciones = duraciones,
    alturas = alturas,
    titulo = paste0(titulo, "\nPiano Roll"),
    horizonte = horizonte,
    notas = notas,
    midi_notas = midi_notas
  )
  
  if (!is.null(horizonte)) {
    abline(
      v = horizonte,
      col = "red",
      lwd = 2,
      lty = 2
    )
  }
  
  # ----------------------------------------------------------
  # Ventana 2: Partitura
  # ----------------------------------------------------------
  
  abrir_ventana(10, 4.5)
  
  par(
    mar = c(4.5, 4.5, 3.5, 1.5),
    cex.main = 1
  )
  
  subtitulo_partitura <- if (is.finite(max_negras_partitura)) {
    
    paste0(
      "\nPartitura (primeras ",
      max_negras_partitura,
      " negras)"
    )
    
  } else {
    
    "\nPartitura completa"
  }
  
  representar_partitura(
    inicios = inicios,
    duraciones = duraciones,
    alturas = alturas,
    titulo = paste0(titulo, subtitulo_partitura),
    horizonte = horizonte,
    max_negras = max_negras_partitura
  )
  
  if (!is.null(horizonte) &&
      horizonte <= max_negras_partitura) {
    
    abline(
      v = horizonte,
      col = "red",
      lwd = 2,
      lty = 2
    )
  }
  
  # ----------------------------------------------------------
  # Reproducción de audio
  # ----------------------------------------------------------
  
  if (sonar) {
    
    reproducir_secuencia(
      notas_midi = alturas,
      inicios = inicios,
      duraciones = duraciones,
      bpm = bpm
    )
  }
  
  invisible(tabla)
}

