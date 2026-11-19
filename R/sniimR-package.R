#' sniimR: precios al mayoreo del SNIIM
#'
#' Cliente en R para la consulta pública del Sistema Nacional de Información
#' e Integración de Mercados (SNIIM) de la Secretaría de Economía
#' (<http://www.economia-sniim.gob.mx>), que no tiene API.
#'
#' Funciones principales:
#' * [sniim_catalogo()]: productos, orígenes y destinos con su ID.
#' * [sniim_frutas()]: precios diarios de frutas y hortalizas (desde 1998).
#' * [sniim_pecuarios()]: huevo, pollo y carne en canal de res y de cerdo
#'   (desde 2000).
#' * [sniim_indice()]: índice mensual encadenado de Jevons y dato parcial.
#'
#' @section Cortesía con el servidor:
#' El sitio del SNIIM es lento y se satura. El paquete
#' * espera `sniimR.pausa` segundos (4 por omisión) entre consultas;
#' * reintenta una consulta fallida a los 30, 60 y 90 s
#'   (`sniimR.reintentos`);
#' * descansa `sniimR.descanso` segundos (120) tras una consulta que falló
#'   en todos sus intentos y sigue con la siguiente;
#' * se detiene tras `sniimR.max_errores` errores del servidor seguidos (6);
#' * guarda cada mes consultado en una caché local ([sniim_cache_dir()]) y no
#'   lo vuelve a pedir;
#' * se identifica con un User-Agent propio (`sniimR.user_agent`).
#'
#' Todas las opciones se cambian con [options()], por ejemplo
#' `options(sniimR.pausa = 6)`.
#'
#' @keywords internal
"_PACKAGE"

SNIIM_BASE <- "http://www.economia-sniim.gob.mx"
URL_FRUTAS <- paste0(SNIIM_BASE, "/nuevo/Consultas/MercadosNacionales/PreciosDeMercado/Agricolas/")
URL_PECUARIOS <- paste0(SNIIM_BASE, "/SNIIM-Pecuarios-Nacionales/")

# Páginas de cada producto pecuario: formulario, resultados (GET) y parámetros
# fijos. Desde noviembre de 2026 el sitio atiende las consultas en
# e_<pagina>.asp por GET (el POST a <pagina>.asp solo redirige ahí).
PECUARIOS <- list(
  huevo = list(formulario = "e_SelHue.asp", resultados = "e_Hue.asp",
               extra = character(), clave = "H01", diario = FALSE,
               nombre = "Huevo"),
  pollo = list(formulario = "e_SelEnt.asp", resultados = "e_Ent.asp",
               extra = character(), clave = "P01", diario = TRUE,
               nombre = "Pollo entero"),
  res   = list(formulario = "e_SelCan.asp?var=Bov", resultados = "e_Can.asp",
               extra = c(Var = "Bov"), clave = NA_character_, diario = TRUE,
               nombre = "Bovinos: carne en canal"),
  cerdo = list(formulario = "e_SelCan.asp?var=Por", resultados = "e_Can.asp",
               extra = c(Var = "Por"), clave = NA_character_, diario = TRUE,
               nombre = "Porcinos: carne en canal")
)

OPCIONES_SNIIMR <- list(
  sniimR.pausa = 4,
  sniimR.reintentos = c(30, 60, 90),
  sniimR.descanso = 120,
  sniimR.max_errores = 6,
  sniimR.timeout = 240,
  sniimR.cache = TRUE,
  sniimR.cache_dir = NULL,
  sniimR.dias_cierre = 7,
  sniimR.verbose = TRUE,
  sniimR.user_agent = NULL
)

.onLoad <- function(libname, pkgname) {
  op <- options()
  faltan <- !(names(OPCIONES_SNIIMR) %in% names(op))
  if (any(faltan)) options(OPCIONES_SNIIMR[faltan])
  invisible()
}

#' @noRd
opcion <- function(nombre) {
  getOption(paste0("sniimR.", nombre), OPCIONES_SNIIMR[[paste0("sniimR.", nombre)]])
}
