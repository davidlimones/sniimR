# cache.R: caché local por mes -----------------------------------------------
#
# Cada consulta mensual se guarda como un .rds con el HTML de sus páginas (no
# el resultado interpretado: si el sitio cambia de formato o se corrige el
# intérprete, no hace falta volver a descargar). Un mes se considera cerrado
# cuando se descargó al menos `sniimR.dias_cierre` días (7) después de su
# último día; los meses no cerrados se vuelven a pedir en la siguiente consulta.
# ---------------------------------------------------------------------------

#' Carpeta de la caché de sniimR
#'
#' Por omisión, `tools::R_user_dir("sniimR", "cache")`. Se cambia con
#' `options(sniimR.cache_dir = "otra/carpeta")`.
#'
#' @return Ruta de la carpeta (se crea al guardar la primera consulta).
#' @examples
#' sniim_cache_dir()
#' @export
sniim_cache_dir <- function() {
  d <- opcion("cache_dir")
  if (is.null(d)) d <- tools::R_user_dir("sniimR", which = "cache")
  d
}

#' Borra la caché de sniimR
#'
#' @param tipo `NULL` para borrar todo, o una subcarpeta: `"frutas"`,
#'   `"huevo"`, `"pollo"`, `"res"`, `"cerdo"` o `"catalogos"`.
#' @param antes_de Opcional: borra solo los meses anteriores a esta fecha.
#' @return Invisible, el número de archivos borrados.
#' @examples
#' \dontrun{
#' sniim_cache_borrar("frutas")
#' }
#' @export
sniim_cache_borrar <- function(tipo = NULL, antes_de = NULL) {
  base <- sniim_cache_dir()
  dir <- if (is.null(tipo)) base else file.path(base, tipo)
  fs <- list.files(dir, "\\.rds$", recursive = TRUE, full.names = TRUE)
  if (!is.null(antes_de)) {
    lim <- como_fecha(antes_de, "antes_de")
    mes <- regmatches(basename(fs), regexpr("[0-9]{4}-[0-9]{2}", basename(fs)))
    ok <- grepl("[0-9]{4}-[0-9]{2}", basename(fs))
    fs <- fs[ok][as.Date(paste0(mes, "-01")) < lim]
  }
  n <- sum(file.remove(fs))
  avisa("sniimR: ", n, " archivos borrados de la cach\u00e9.")
  invisible(n)
}

#' Lista lo que hay en la caché
#'
#' @return data.frame con tipo, archivo, mes, fecha de descarga y tamaño (KB).
#' @examples
#' sniim_cache_info()
#' @export
sniim_cache_info <- function() {
  fs <- list.files(sniim_cache_dir(), "\\.rds$", recursive = TRUE, full.names = TRUE)
  if (!length(fs)) {
    return(data.frame(tipo = character(), archivo = character(), mes = as.Date(character()),
                      descargado = as.POSIXct(character()), kb = numeric()))
  }
  info <- lapply(fs, function(f) tryCatch(readRDS(f), error = function(e) NULL))
  data.frame(
    tipo = basename(dirname(fs)),
    archivo = basename(fs),
    mes = as.Date(vapply(info, function(x) if (is.null(x$mes)) NA_character_ else format(x$mes), "")),
    descargado = as.POSIXct(vapply(info, function(x) if (is.null(x$descargado)) NA_real_ else as.numeric(x$descargado), 1),
                            origin = "1970-01-01"),
    kb = round(file.size(fs) / 1024, 1),
    stringsAsFactors = FALSE
  )
}

#' Ruta del archivo de caché de una consulta
#' @noRd
ruta_cache <- function(tipo, clave, mes = NULL) {
  nombre <- if (is.null(mes)) paste0(clave, ".rds") else paste0(clave, "_", format(mes, "%Y-%m"), ".rds")
  file.path(sniim_cache_dir(), tipo, gsub("[^A-Za-z0-9_.-]", "_", nombre))
}

#' ¿El mes ya estaba cerrado cuando se descargó?
#' @noRd
mes_cerrado <- function(mes, descargado) {
  as.Date(descargado) >= fin_de_mes(mes) + opcion("dias_cierre")
}

#' Lee de la caché; NULL si no está o no vale
#' @noRd
lee_cache <- function(ruta, mes = NULL, max_dias = Inf) {
  if (!isTRUE(opcion("cache")) || !file.exists(ruta)) return(NULL)
  x <- tryCatch(readRDS(ruta), error = function(e) NULL)
  if (is.null(x) || is.null(x$paginas)) return(NULL)
  if (!is.null(mes) && !mes_cerrado(mes, x$descargado)) return(NULL)
  if (is.finite(max_dias) && difftime(Sys.time(), x$descargado, units = "days") > max_dias) return(NULL)
  x
}

#' Guarda en la caché
#' @noRd
guarda_cache <- function(ruta, paginas, urls, mes = NULL) {
  if (!isTRUE(opcion("cache"))) return(invisible())
  x <- list(paginas = paginas, urls = urls, mes = mes, descargado = Sys.time(),
            version = as.character(utils::packageVersion("sniimR")))
  tmp <- paste0(ruta, ".tmp")
  # una caché que no se puede escribir no debe tirar una consulta ya hecha
  tryCatch({
    dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
    saveRDS(x, tmp, compress = "xz")
    file.rename(tmp, ruta)
  }, error = function(e) {
    warning("No pude guardar en la cach\u00e9 (", dirname(ruta), "): ", conditionMessage(e), call. = FALSE)
  }, warning = function(w) {
    warning("No pude guardar en la cach\u00e9 (", dirname(ruta), "): ", conditionMessage(w), call. = FALSE)
  })
  invisible()
}
