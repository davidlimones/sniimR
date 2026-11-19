# catalogo.R: catálogos de productos, orígenes y destinos ---------------------

TIPOS <- c("frutas", "huevo", "pollo", "res", "cerdo")

# Nombre de cada <select> del formulario y el campo que representa
SELECTS <- list(
  frutas = c(ddlProducto = "producto", ddlOrigen = "origen", ddlDestino = "destino"),
  pecuarios = c(prod = "producto", origen = "origen", destino = "destino")
)

#' Catálogo de productos, orígenes y destinos del SNIIM
#'
#' Lee los `<select>` del formulario de consulta del SNIIM y devuelve sus
#' opciones con el ID que usa el sitio. El resultado se guarda en la caché
#' durante 30 días.
#'
#' @param tipo Uno de `"frutas"`, `"huevo"`, `"pollo"`, `"res"` o `"cerdo"`.
#' @param actualizar Si `TRUE`, ignora la caché y vuelve a leer el sitio.
#'
#' @return data.frame con las columnas
#'   * `tipo`: el tipo consultado;
#'   * `campo`: `"producto"`, `"origen"` o `"destino"`;
#'   * `id`: el ID del sitio (texto: en pollo los destinos tienen claves como
#'     `"DFCDB"`);
#'   * `nombre`: el texto de la opción. En frutas y hortalizas los productos
#'     vienen como `"Producto - Calidad"`.
#'
#'   La opción "Todos" (ID `-1` en frutas, `0` en pecuarios) se incluye.
#'
#' @examples
#' \dontrun{
#' cat_fyh <- sniim_catalogo("frutas")
#' subset(cat_fyh, campo == "destino")
#' sniim_catalogo("res")
#' }
#' @export
sniim_catalogo <- function(tipo = c("frutas", "huevo", "pollo", "res", "cerdo"),
                           actualizar = FALSE) {
  tipo <- match.arg(tipo)
  url <- if (tipo == "frutas") {
    paste0(URL_FRUTAS, "ConsultaFrutasYHortalizas.aspx")
  } else {
    paste0(URL_PECUARIOS, PECUARIOS[[tipo]]$formulario)
  }
  ruta <- ruta_cache("catalogos", tipo)
  x <- if (isTRUE(actualizar)) NULL else lee_cache(ruta, max_dias = 30)
  if (is.null(x)) {
    html <- sniim_get(url)
    guarda_cache(ruta, html, url)
  } else {
    html <- x$paginas
  }
  interpreta_catalogo(html, tipo)
}

#' Interpreta el HTML de un formulario
#' @noRd
interpreta_catalogo <- function(html, tipo) {
  doc <- lee_html(html)
  campos <- if (tipo == "frutas") SELECTS$frutas else SELECTS$pecuarios
  partes <- list()
  for (nm in names(campos)) {
    s <- xml2::xml_find_first(doc, sprintf("//select[@name='%s']", nm))
    if (inherits(s, "xml_missing")) next
    o <- xml2::xml_find_all(s, ".//option")
    if (!length(o)) next
    partes[[nm]] <- data.frame(
      tipo = tipo, campo = unname(campos[nm]),
      id = limpia(xml2::xml_attr(o, "value")),
      nombre = limpia(xml2::xml_text(o)),
      stringsAsFactors = FALSE
    )
  }
  if (!length(partes) || !any(vapply(partes, function(p) p$campo[1] == "destino", TRUE))) {
    stop(error_sniim(sprintf(paste0(
      "El formulario de '%s' ya no tiene los <select> esperados (%s).\n  ",
      "El SNIIM pudo haber cambiado su p\u00e1gina; actualiza sniimR."),
      tipo, paste(names(campos), collapse = ", ")), "sniim_error_estructura"))
  }
  out <- do.call(rbind, partes)
  rownames(out) <- NULL
  out
}

#' Resuelve un valor (ID o nombre) contra un catálogo
#'
#' Acepta IDs exactos o nombres (sin distinguir mayúsculas ni acentos; primero
#' coincidencia exacta y, si no hay, los nombres que contienen el texto).
#' @return vector de nombres del catálogo.
#' @noRd
resuelve <- function(valor, catalogo, campo) {
  cat_c <- catalogo[catalogo$campo == campo, ]
  out <- character()
  for (v in as.character(valor)) {
    if (v %in% cat_c$id) {
      out <- c(out, cat_c$nombre[cat_c$id == v])
      next
    }
    n <- normaliza(cat_c$nombre)
    k <- which(n == normaliza(v))
    if (!length(k)) k <- grep(normaliza(v), n, fixed = TRUE)
    if (!length(k)) {
      stop(sprintf("No encuentro '%s' entre los %ss del cat\u00e1logo. Consulta sniim_catalogo().", v, campo),
           call. = FALSE)
    }
    out <- c(out, cat_c$nombre[k])
  }
  unique(out)
}
