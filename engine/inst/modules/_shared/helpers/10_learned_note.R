# Regla 16: los pasos de procesado que aprenden de todas las muestras lo anotan en el bloque; los ml_* lo avisan.
oa_note_learned <- function(b, what) {
  b$learned <- unique(c(b$learned, what))
  b
}

oa_warn_learned <- function(b, ctx) {
  if (length(b$learned)) {
    ctx$warn(paste0("Fuga posible (regla 16): antes del ML hay pasos aprendidos con todas las muestras (",
                    paste(b$learned, collapse = "; "), "). La CV anidada no los reajusta en cada pliegue: para una ",
                    "estimación sin fuga, quita features con faltantes en vez de imputar y deja la normalización ",
                    "por muestra (log, mediana) sin escalado entre muestras."))
  }
  invisible(TRUE)
}
