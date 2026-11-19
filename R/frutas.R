# frutas.R: precios de frutas y hortalizas ----------------------------------

ENCABEZADO_FRUTAS <- c("fecha", "producto", "calidad", "presentacion", "origen",
                       "precio min", "precio max", "precio frec", "obs.")

#' Precios al mayoreo de frutas y hortalizas
#'
#' Descarga los precios diarios de frutas y hortalizas de la consulta por
#' fechas del SNIIM (Mercados Nacionales > Agrícolas), disponibles desde enero
#' de 1998. Se hace una consulta por destino y mes, con todos los productos y
#' orígenes; los filtros de `producto` y `origen` se aplican después, así que
#' la caché de un mes sirve para cualquier producto.
#'
#' @param desde,hasta Fechas (`Date`) o texto `"AAAA-MM"` / `"AAAA-MM-DD"`.
#'   Un mes `"AAAA-MM"` en `hasta` cuenta completo. Por omisión `hasta = desde`.
#' @param producto `NULL` (todos) o vector de nombres o IDs del catálogo
#'   ([sniim_catalogo()]). Un nombre se busca sin distinguir mayúsculas ni
#'   acentos en "Producto - Calidad", así que `"aguacate hass"` trae todas sus
#'   calidades. Un ID trae exactamente ese producto y calidad.
#' @param destino IDs o nombres de centrales de abasto. Por omisión `100`,
#'   la Central de Abasto de Iztapalapa (Ciudad de México).
#' @param origen `NULL` (todos) o nombres o IDs de estados de origen.
#' @param precio `"kg"` para el precio por kilogramo calculado por el SNIIM o
#'   `"presentacion"` para el precio de la presentación comercial encuestada.
#' @param actualizar Si `TRUE`, vuelve a descargar aunque el mes esté en la
#'   caché.
#'
#' @return data.frame con una fila por fecha, producto, calidad, presentación
#'   y origen:
#'   * `fecha` (`Date`), `destino_id`, `destino`;
#'   * `producto`, `calidad`, `presentacion`, `origen`;
#'   * `precio_min`, `precio_max`, `precio_frec` (numéricos, en pesos);
#'   * `obs`: observaciones del SNIIM;
#'   * `unidad`: `"pesos por kg"` o `"pesos por presentación"`.
#'
#'   Si algún mes no se pudo descargar, el resultado lleva el atributo
#'   `meses_fallidos` y se emite un aviso.
#'
#' @examples
#' \dontrun{
#' # Todo lo de Iztapalapa en octubre de 2026
#' oct <- sniim_frutas("2026-10")
#'
#' # Jitomate saladette, enero a marzo de 2024
#' jit <- sniim_frutas("2024-01", "2024-03", producto = "jitomate saladette")
#' }
#' @export
sniim_frutas <- function(desde, hasta = desde, producto = NULL, destino = 100,
                         origen = NULL, precio = c("kg", "presentacion"),
                         actualizar = FALSE) {
  precio <- match.arg(precio)
  hasta <- como_fecha(hasta, "hasta", fin = TRUE)   # antes de convertir 'desde' (hasta = desde)
  desde <- como_fecha(desde, "desde")
  if (hasta < desde) stop("'hasta' es anterior a 'desde'.", call. = FALSE)
  if (desde < as.Date("1998-01-01")) {
    warning("El SNIIM tiene frutas y hortalizas desde enero de 1998; ajusto 'desde'.", call. = FALSE)
    desde <- as.Date("1998-01-01")
  }
  hasta <- min(hasta, Sys.Date())

  catalogo <- sniim_catalogo("frutas")
  destinos <- catalogo[catalogo$campo == "destino" & catalogo$id != "-1", ]
  id_dest <- unique(destinos$id[destinos$nombre %in% resuelve(destino, destinos, "destino")])

  partes <- list()
  fallidos <- character()
  for (d in id_dest) {
    nom_dest <- destinos$nombre[destinos$id == d][1]
    for (m in as.list(meses_entre(desde, hasta))) {
      res <- tryCatch(
        frutas_mes(m, d, precio, actualizar),
        sniim_error_consulta = function(e) {
          warning(conditionMessage(e), call. = FALSE)
          NULL
        },
        sniim_error_saturado = function(e) e
      )
      if (inherits(res, "sniim_error_saturado")) {
        warning(conditionMessage(res), call. = FALSE)
        fallidos <- c(fallidos, paste(d, format(m, "%Y-%m")))
        break
      }
      if (is.null(res)) {
        fallidos <- c(fallidos, paste(d, format(m, "%Y-%m")))
        next
      }
      if (nrow(res)) {
        res$destino_id <- d
        res$destino <- nom_dest
        partes[[length(partes) + 1L]] <- res
      }
    }
  }
  out <- if (length(partes)) do.call(rbind, partes) else frutas_vacio()
  out <- out[out$fecha >= desde & out$fecha <= hasta, , drop = FALSE]

  if (!is.null(producto)) out <- filtra_frutas(out, producto, catalogo, "producto")
  if (!is.null(origen)) out <- filtra_frutas(out, origen, catalogo, "origen")

  out <- out[, c("fecha", "destino_id", "destino", "producto", "calidad", "presentacion",
                 "origen", "precio_min", "precio_max", "precio_frec", "obs", "unidad")]
  out <- out[order(out$destino_id, out$fecha, out$producto, out$calidad, out$origen), , drop = FALSE]
  rownames(out) <- NULL
  if (length(fallidos)) {
    attr(out, "meses_fallidos") <- fallidos
    warning("No se descargaron: ", paste(fallidos, collapse = ", "),
            ". Vuelve a correr la consulta m\u00e1s tarde.", call. = FALSE)
  }
  out
}

#' Filtro local por producto u origen
#' @noRd
filtra_frutas <- function(out, valor, catalogo, campo) {
  cat_c <- catalogo[catalogo$campo == campo, ]
  texto <- if (campo == "producto") paste(out$producto, out$calidad, sep = " - ") else out$origen
  tn <- normaliza(texto)
  keep <- rep(FALSE, nrow(out))
  for (v in as.character(valor)) {
    if (v %in% cat_c$id) {
      keep <- keep | tn == normaliza(cat_c$nombre[cat_c$id == v][1])
    } else {
      keep <- keep | grepl(normaliza(v), tn, fixed = TRUE)
    }
  }
  if (!any(keep) && nrow(out)) {
    warning(sprintf("Ning\u00fan registro coincide con %s = %s.", campo,
                    paste(valor, collapse = ", ")), call. = FALSE)
  }
  out[keep, , drop = FALSE]
}

#' Un mes de un destino: caché o descarga (partiendo el rango si no cabe)
#' @noRd
frutas_mes <- function(mes, destino, precio, actualizar = FALSE) {
  clave <- sprintf("d%s_%s", destino, precio)
  ruta <- ruta_cache("frutas", clave, mes)
  x <- if (isTRUE(actualizar)) NULL else lee_cache(ruta, mes)
  if (is.null(x)) {
    avisa("SNIIM frutas y hortalizas: destino ", destino, ", ", format(mes, "%Y-%m"))
    x <- descarga_rango_frutas(mes, fin_de_mes(mes), destino, precio)
    guarda_cache(ruta, x$paginas, x$urls, mes)
  }
  partes <- lapply(x$paginas, interpreta_frutas)
  out <- do.call(rbind, partes)
  out <- unique(out)
  out$unidad <- if (precio == "kg") "pesos por kg" else "pesos por presentaci\u00f3n"
  out
}

#' URL de la consulta de frutas
#' @noRd
url_frutas <- function(ini, fin, destino, precio) {
  arma_url(paste0(URL_FRUTAS, "ResultadosConsultaFechaFrutasYHortalizas.aspx"), list(
    fechaInicio = f_dmy(ini), fechaFinal = f_dmy(fin),
    ProductoId = -1, OrigenId = -1, Origen = "Todos",
    DestinoId = destino, Destino = "Todos",
    PreciosPorId = if (precio == "kg") 2 else 1,
    RegistrosPorPagina = 5000
  ))
}

#' Descarga un rango; si el resultado tiene más de una página, lo parte en dos
#' @noRd
descarga_rango_frutas <- function(ini, fin, destino, precio) {
  url <- url_frutas(ini, fin, destino, precio)
  html <- sniim_get(url)
  np <- paginas_resultado(lee_html(html))
  if (!is.na(np) && np > 1) {
    if (ini >= fin) {
      warning(sprintf("El %s tiene m\u00e1s de 5000 registros; solo se lee la primera p\u00e1gina.", ini),
              call. = FALSE)
    } else {
      medio <- ini + floor(as.numeric(fin - ini) / 2)
      a <- descarga_rango_frutas(ini, medio, destino, precio)
      b <- descarga_rango_frutas(medio + 1, fin, destino, precio)
      return(list(paginas = c(a$paginas, b$paginas), urls = c(a$urls, b$urls)))
    }
  }
  list(paginas = html, urls = url)
}

#' data.frame vacío con las columnas de frutas
#' @noRd
frutas_vacio <- function() {
  data.frame(fecha = as.Date(character()), destino_id = character(), destino = character(),
             producto = character(), calidad = character(), presentacion = character(),
             origen = character(), precio_min = numeric(), precio_max = numeric(),
             precio_frec = numeric(), obs = character(), unidad = character(),
             stringsAsFactors = FALSE)
}

#' Interpreta una página de resultados de frutas y hortalizas
#'
#' Busca el renglón de encabezado (Fecha, Producto, Calidad, Presentación,
#' Origen, Precio Mín, Precio Max, Precio Frec, Obs.) y toma los renglones de
#' 9 celdas que empiezan con una fecha. Si hay datos pero no el encabezado
#' esperado, el sitio cambió: error `sniim_error_estructura`.
#' @noRd
interpreta_frutas <- function(html) {
  doc <- lee_html(html)
  cel <- renglones(doc)
  es_fecha <- vapply(cel, function(v) length(v) >= 1 && grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$", v[1]), TRUE)
  enc <- which(vapply(cel, function(v) length(v) >= 2 && normaliza(v[1]) == "fecha" &&
                        normaliza(v[2]) == "producto", TRUE))
  if (!length(enc)) {
    if (any(es_fecha)) {
      stop(error_sniim(paste0("La tabla de frutas y hortalizas ya no tiene el encabezado esperado.\n  ",
                              "El SNIIM cambi\u00f3 su p\u00e1gina; actualiza sniimR."), "sniim_error_estructura"))
    }
    verifica_pagina_resultados(doc, "Frutas y Hortalizas")
    v <- frutas_vacio()
    return(v[, setdiff(names(v), c("destino_id", "destino", "unidad"))])
  }
  h <- normaliza(cel[[enc[1]]])
  if (!identical(h, ENCABEZADO_FRUTAS)) {
    stop(error_sniim(sprintf(paste0("Las columnas de frutas y hortalizas cambiaron.\n  Esperaba: %s\n  ",
                                    "Encontr\u00e9: %s"), paste(ENCABEZADO_FRUTAS, collapse = " | "),
                             paste(h, collapse = " | ")), "sniim_error_estructura"))
  }
  k <- es_fecha & lengths(cel) == length(ENCABEZADO_FRUTAS)
  if (!any(k)) {
    v <- frutas_vacio()
    return(v[, setdiff(names(v), c("destino_id", "destino", "unidad"))])
  }
  m <- do.call(rbind, cel[k])
  data.frame(
    fecha = as.Date(m[, 1], "%d/%m/%Y"),
    producto = m[, 2], calidad = m[, 3], presentacion = m[, 4], origen = m[, 5],
    precio_min = a_numero(m[, 6]), precio_max = a_numero(m[, 7]), precio_frec = a_numero(m[, 8]),
    obs = m[, 9], stringsAsFactors = FALSE
  )
}

#' Una página sin datos debe al menos parecer una página de resultados
#' @noRd
verifica_pagina_resultados <- function(doc, titulo) {
  txt <- normaliza(xml2::xml_text(doc))
  if (!grepl(normaliza(titulo), txt, fixed = TRUE) && !grepl("pagina", txt, fixed = TRUE)) {
    stop(error_sniim(sprintf(paste0("La respuesta no parece una p\u00e1gina de resultados de '%s'.\n  ",
                                    "El SNIIM pudo haber cambiado la ruta o el formato."), titulo),
                     "sniim_error_estructura"))
  }
  invisible(TRUE)
}
