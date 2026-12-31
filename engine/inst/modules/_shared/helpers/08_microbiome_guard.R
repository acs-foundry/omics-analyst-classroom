# ------------------------------------------------------------------ microbioma (T30)

# Regla 15 ampliada: limma/t-test/ANOVA sobre microbioma solo tras CLR (los da_* son los adecuados para conteos).
oa_guard_microbiome_de <- function(b) {
  if (identical(b$layer, "microbioma") && !identical(b$transform, "clr")) {
    stop("Microbioma: usa ANCOM-BC2, MaAsLin 3, ALDEx2 o LEfSe, o normaliza antes con CLR (regla 15).", call. = FALSE)
  }
  invisible(TRUE)
}

