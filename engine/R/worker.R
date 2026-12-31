#' Versión del protocolo JSON entre el orquestador (Python) y los workers R
#' @export
OA_PROTOCOL_VERSION <- 1L

OA_PROTOCOL_MARK <- "@@OA@@ "

#' Atiende una petición del protocolo (una línea JSON) y devuelve la respuesta como lista
#'
#' Petición: `{"v": 1, "id": "...", "fn": "oa_*", "args": {...}}`. Respuesta: `{"v", "id", "ok", "value"}` o
#' `{"v", "id", "ok": false, "error"}`. Solo se pueden llamar funciones exportadas cuyo nombre empieza por `oa_`.
#'
#' @param line Texto JSON de la petición.
#' @return Lista con la respuesta.
#' @export
oa_worker_handle <- function(line) {
  msg <- tryCatch(jsonlite::fromJSON(line, simplifyVector = TRUE), error = function(e) NULL)
  if (!is.list(msg)) {
    return(list(v = OA_PROTOCOL_VERSION, id = NULL, ok = FALSE, error = "Petici\u00f3n JSON no v\u00e1lida."))
  }
  id <- msg$id
  fail <- function(text) list(v = OA_PROTOCOL_VERSION, id = id, ok = FALSE, error = text)
  if (!identical(as.integer(msg$v), OA_PROTOCOL_VERSION)) {
    return(fail(paste0("Versi\u00f3n de protocolo no admitida: ", msg$v, " (el motor habla la ", OA_PROTOCOL_VERSION,
                       ").")))
  }
  fn <- msg$fn %||% ""
  if (!grepl("^oa_[a-z0-9_]+$", fn) || !fn %in% getNamespaceExports("omicsanalyst")) {
    return(fail(paste0("Funci\u00f3n no permitida: ", fn)))
  }
  args <- msg$args %||% list()
  tryCatch(
    list(v = OA_PROTOCOL_VERSION, id = id, ok = TRUE, value = do.call(getExportedValue("omicsanalyst", fn), args)),
    error = function(e) fail(conditionMessage(e))
  )
}

#' Bucle de un worker persistente: lee peticiones por stdin y responde por stdout
#'
#' Cada línea de protocolo va precedida de una marca para distinguirla de cualquier otra salida de R. Al arrancar
#' carga los paquetes pesados y emite `{"event": "ready"}`. Durante `oa_run_recipe()` emite eventos de progreso.
#'
#' @param preload Paquetes que se cargan al arrancar.
#' @return No vuelve hasta que se cierra stdin.
#' @export
oa_worker_loop <- function(preload = c("limma", "SummarizedExperiment", "MultiAssayExperiment", "ggplot2")) {
  emit <- function(x) {
    cat(OA_PROTOCOL_MARK, jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA), "\n", sep = "")
    flush(stdout())
  }
  for (p in preload) suppressPackageStartupMessages(requireNamespace(p, quietly = TRUE))
  emit(list(v = OA_PROTOCOL_VERSION, event = "ready", pid = Sys.getpid(),
            engine = as.character(utils::packageVersion("omicsanalyst"))))
  con <- file("stdin", open = "r")
  on.exit(close(con))
  repeat {
    line <- readLines(con, n = 1L, warn = FALSE)
    if (!length(line)) break
    if (!nzchar(trimws(line))) next
    id <- tryCatch(jsonlite::fromJSON(line)$id, error = function(e) NULL)
    options(omicsanalyst.progress = function(ev) emit(c(list(v = OA_PROTOCOL_VERSION, id = id), ev)))
    emit(oa_worker_handle(line))
    options(omicsanalyst.progress = NULL)
  }
  invisible(NULL)
}

#' Acciones de prueba para el pool de workers (no forman parte del análisis)
#'
#' @param action `sleep`, `sleep_steps`, `crash`, `noise` (escribe basura en stdout) o `alloc` (reserva `amount` GB).
#' @param amount Segundos (`sleep` / `sleep_steps`) o gigabytes (`alloc`).
#' @return `"ok"` o el pid.
#' @keywords internal
#' @export
oa_worker_selftest <- function(action = c("pid", "sleep", "sleep_steps", "crash", "noise", "alloc"), amount = 1) {
  action <- match.arg(action)
  switch(action,
    pid = Sys.getpid(),
    sleep = {
      Sys.sleep(amount)
      "ok"
    },
    sleep_steps = {
      n <- max(1L, as.integer(amount))
      for (i in seq_len(n)) {
        Sys.sleep(1)
        notify_progress(event = "step_done", step = paste0("s", i))
      }
      "ok"
    },
    crash = quit(save = "no", status = 3L),
    noise = {
      cat("ruido en stdout que no es protocolo\n")
      "ok"
    },
    alloc = {
      x <- numeric(amount * 1024^3 / 8)
      length(x)
    }
  )
}

notify_progress <- function(...) {
  f <- getOption("omicsanalyst.progress")
  if (is.function(f)) f(list(...))
}
