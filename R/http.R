# http.R: consultas corteses al SNIIM ---------------------------------------
#
# Reglas (ver ?sniimR):
#   * pausa mínima entre dos consultas reales (no las que salen de la caché);
#   * reintentos espaciados (30, 60, 90 s) ante errores del servidor (5xx),
#     tiempos agotados o fallas de conexión;
#   * descanso largo (120 s) cuando una consulta falla en todos sus intentos;
#   * alto total tras `max_errores` errores del servidor seguidos;
#   * un error 4xx no se reintenta: suele indicar que la ruta cambió.
# ---------------------------------------------------------------------------

.estado <- new.env(parent = emptyenv())
.estado$ultima <- NULL
.estado$errores_seguidos <- 0L

#' User-Agent del paquete
#' @noRd
user_agent <- function() {
  ua <- opcion("user_agent")
  if (!is.null(ua) && nzchar(ua)) return(ua)
  sprintf("sniimR/%s (paquete de R para datos publicos del SNIIM; R %s; curl %s)",
          utils::packageVersion("sniimR"), getRversion(), utils::packageVersion("curl"))
}

#' Espera (aparte para poder simularla en las pruebas)
#' @noRd
esperar <- function(segundos) {
  if (segundos > 0) Sys.sleep(segundos)
  invisible()
}

#' Una sola petición GET; devuelve estado, bytes y URL final
#' @noRd
peticion_http <- function(url) {
  h <- curl::new_handle()
  curl::handle_setheaders(h, `User-Agent` = user_agent(),
                          `Accept-Language` = "es-MX,es;q=0.9")
  curl::handle_setopt(h, timeout = opcion("timeout"), connecttimeout = 60,
                      followlocation = TRUE)
  r <- curl::curl_fetch_memory(url, handle = h)
  list(estado = r$status_code, contenido = r$content, url = r$url)
}

#' Respeta la pausa mínima desde la consulta anterior
#' @noRd
respeta_pausa <- function() {
  pausa <- opcion("pausa")
  if (!is.null(.estado$ultima) && pausa > 0) {
    falta <- pausa - as.numeric(difftime(Sys.time(), .estado$ultima, units = "secs"))
    if (falta > 0) esperar(falta)
  }
  invisible()
}

#' Descarga una URL del SNIIM con pausas, reintentos y alto por saturación
#'
#' Devuelve el HTML como texto UTF-8. Lanza `sniim_error_consulta` si la
#' consulta falló en todos sus intentos (tras el descanso largo),
#' `sniim_error_saturado` si se acumularon demasiados errores del servidor
#' seguidos y `sniim_error_ruta` ante un 4xx.
#' @noRd
sniim_get <- function(url) {
  esperas <- c(0, opcion("reintentos"))
  ultimo <- NULL
  for (i in seq_along(esperas)) {
    if (esperas[i] > 0) {
      avisa("SNIIM: ", ultimo, "; reintento ", i - 1L, " de ", length(esperas) - 1L,
            " en ", esperas[i], " s.")
      esperar(esperas[i])
    }
    respeta_pausa()
    r <- tryCatch(peticion_http(url), error = function(e) {
      list(estado = NA_integer_, mensaje = conditionMessage(e))
    })
    .estado$ultima <- Sys.time()

    if (identical(as.integer(r$estado), 200L)) {
      .estado$errores_seguidos <- 0L
      return(a_utf8(r$contenido))
    }
    if (!is.na(r$estado) && r$estado >= 400 && r$estado < 500 && r$estado != 429) {
      stop(error_sniim(sprintf(paste0(
        "El SNIIM respondi\u00f3 %d a %s.\n  La ruta pudo haber cambiado; ",
        "revisa el sitio o actualiza sniimR."), r$estado, url), "sniim_error_ruta"))
    }
    .estado$errores_seguidos <- .estado$errores_seguidos + 1L
    ultimo <- if (is.na(r$estado)) paste("falla de conexi\u00f3n:", r$mensaje) else paste("error", r$estado)
    if (.estado$errores_seguidos >= opcion("max_errores")) {
      .estado$errores_seguidos <- 0L
      stop(error_sniim(sprintf(paste0(
        "El SNIIM acumul\u00f3 %d errores seguidos (el \u00faltimo: %s). Me detengo para no ",
        "saturarlo.\n  Lo ya descargado qued\u00f3 en la cach\u00e9: vuelve a correr la ",
        "consulta m\u00e1s tarde y seguir\u00e1 donde se qued\u00f3."),
        opcion("max_errores"), ultimo), "sniim_error_saturado"))
    }
  }
  descanso <- opcion("descanso")
  avisa("SNIIM: la consulta fall\u00f3 (", ultimo, "); descanso de ", descanso, " s.")
  esperar(descanso)
  stop(error_sniim(sprintf("No pude descargar %s (%s).", url, ultimo), "sniim_error_consulta"))
}

#' Arma una URL con parámetros (sin codificar "/" de las fechas, como el sitio)
#' @noRd
arma_url <- function(base, parametros) {
  val <- vapply(parametros, function(v) {
    v <- as.character(v)
    v <- utils::URLencode(enc2utf8(v), reserved = TRUE)
    gsub("%2F", "/", v, fixed = TRUE)
  }, "")
  paste0(base, "?", paste0(names(parametros), "=", val, collapse = "&"))
}
