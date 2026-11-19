# pecuarios.R: huevo, pollo y carne en canal de res y de cerdo --------------

# Encabezados del SNIIM (normalizados: minúsculas, sin acentos ni signos) y la
# columna del paquete a la que corresponden.
MAPA_PECUARIOS <- c(
  fecha = "fecha", producto = "producto_sniim", presentacion = "variedad",
  marca = "variedad", tipo = "variedad", origen = "origen",
  pesoenpiekg = "peso_pie_kg", pesoencanalkg = "peso_canal_kg",
  pesopromediokg = "peso_promedio_kg", numcanalesdesacrificio = "canales",
  preciofrecuentekg = "precio_frec", preciominimokg = "precio_min",
  preciomaximokg = "precio_max", preciokg = "precio_frec",
  preciocanalminimokg = "precio_min", preciocanalmaximokg = "precio_max",
  preciocapoteminimokg = "capote_min", preciocapotemaximokg = "capote_max"
)

# Encabezados vigentes (noviembre de 2026; iguales desde 2000)
ENCABEZADOS_PECUARIOS <- list(
  huevo = c("fecha", "producto", "presentacion", "preciofrecuentekg", "preciominimokg", "preciomaximokg"),
  pollo = c("fecha", "producto", "marca", "origen", "pesoenpiekg", "pesoencanalkg", "preciokg"),
  res = c("tipo", "pesopromediokg", "numcanalesdesacrificio", "preciocanalminimokg", "preciocanalmaximokg"),
  cerdo = c("fecha", "tipo", "pesopromediokg", "preciocanalminimokg", "preciocanalmaximokg",
            "preciocapoteminimokg", "preciocapotemaximokg")
)

# Palabra que debe aparecer en el título de la página de resultados
TITULOS_PECUARIOS <- c(huevo = "huevo", pollo = "precios de", res = "bovinos", cerdo = "porcinos")

COLUMNAS_PECUARIOS <- c("fecha", "producto", "producto_sniim", "variedad", "destino", "origen",
                        "precio_frec", "precio_min", "precio_max", "precio", "unidad",
                        "peso_pie_kg", "peso_canal_kg", "peso_promedio_kg", "canales",
                        "capote_min", "capote_max")

#' Precios al mayoreo de productos pecuarios
#'
#' Descarga los precios de la consulta de Mercados Nacionales Pecuarios del
#' SNIIM, disponibles desde 2000:
#' * `"huevo"`: huevo en centrales de abasto, semanal (los miércoles), de
#'   mayoreo y de menudeo;
#' * `"pollo"`: pollo entero en centros de distribución, diario, por marca y
#'   origen;
#' * `"res"`: carne en canal de bovinos en rastros y frigoríficos, diario, por
#'   tipo (toros, vaca, ...), con precio mínimo y máximo;
#' * `"cerdo"`: carne en canal de porcinos, diario, por tipo, con precio
#'   mínimo y máximo de canal y de capote.
#'
#' Se hace una consulta por producto y mes con todos los destinos; el filtro
#' de `destino` se aplica después, así que la caché de un mes sirve para
#' cualquier destino.
#'
#' @param producto Uno o varios de `"huevo"`, `"pollo"`, `"res"`, `"cerdo"`.
#'   Por omisión, los cuatro.
#' @param desde,hasta Fechas (`Date`) o texto `"AAAA-MM"` / `"AAAA-MM-DD"`.
#' @param destino `NULL` (todos) o nombres o IDs de destino del catálogo
#'   ([sniim_catalogo()]); los nombres se buscan sin distinguir mayúsculas ni
#'   acentos. Por ejemplo `"Iztapalapa"` para el huevo o `"Becerra"` para el
#'   pollo.
#' @param clave Clave de producto del SNIIM para huevo y pollo. Por omisión
#'   `"H01"` (huevo blanco) y `"P01"` (pollo entero); `"0"` pide todas
#'   (huevo rojo, gallina, pollo rosticero...). Se ignora en res y cerdo.
#' @param actualizar Si `TRUE`, vuelve a descargar aunque el mes esté en la
#'   caché.
#'
#' @return data.frame con una fila por fecha, destino y variedad:
#'   * `fecha` (`Date`); en huevo, el miércoles de la semana;
#'   * `producto` (`"huevo"`, `"pollo"`, `"res"`, `"cerdo"`) y
#'     `producto_sniim` (el nombre del sitio, p. ej. `"Huevo blanco"`);
#'   * `variedad`: presentación (huevo: Mayoreo o Menudeo), marca (pollo) o
#'     tipo (res y cerdo);
#'   * `destino`, `origen` (solo pollo);
#'   * `precio_frec`, `precio_min`, `precio_max`: pesos por kg;
#'   * `precio`: el precio frecuente o, si no hay, el punto medio de mínimo y
#'     máximo (en res y cerdo, de la canal);
#'   * `unidad`: `"pesos por kg"`;
#'   * `peso_pie_kg`, `peso_canal_kg` (pollo), `peso_promedio_kg`, `canales`
#'     (res: número de canales de sacrificio), `capote_min`, `capote_max`
#'     (cerdo).
#'
#' @examples
#' \dontrun{
#' huevo <- sniim_pecuarios("huevo", "2026-01", "2026-10", destino = "Iztapalapa")
#' subset(huevo, variedad == "Mayoreo")
#'
#' canal <- sniim_pecuarios(c("res", "cerdo"), "2026-10")
#' }
#' @export
sniim_pecuarios <- function(producto = c("huevo", "pollo", "res", "cerdo"), desde,
                            hasta = desde, destino = NULL, clave = NULL,
                            actualizar = FALSE) {
  producto <- match.arg(producto, several.ok = TRUE)
  hasta <- como_fecha(hasta, "hasta", fin = TRUE)   # antes de convertir 'desde' (hasta = desde)
  desde <- como_fecha(desde, "desde")
  if (hasta < desde) stop("'hasta' es anterior a 'desde'.", call. = FALSE)
  if (desde < as.Date("2000-01-01")) {
    warning("El SNIIM tiene precios pecuarios desde enero de 2000; ajusto 'desde'.", call. = FALSE)
    desde <- as.Date("2000-01-01")
  }
  hasta <- min(hasta, Sys.Date())

  partes <- list()
  fallidos <- character()
  parar <- FALSE
  for (m in as.list(meses_entre(desde, hasta))) {
    for (p in producto) {
      cl <- if (p %in% c("huevo", "pollo")) (if (is.null(clave)) PECUARIOS[[p]]$clave else clave) else NA_character_
      res <- tryCatch(
        pecuario_mes(p, m, cl, actualizar),
        sniim_error_consulta = function(e) {
          warning(conditionMessage(e), call. = FALSE)
          NULL
        },
        sniim_error_saturado = function(e) e
      )
      if (inherits(res, "sniim_error_saturado")) {
        warning(conditionMessage(res), call. = FALSE)
        fallidos <- c(fallidos, paste(p, format(m, "%Y-%m")))
        parar <- TRUE
        break
      }
      if (is.null(res)) {
        fallidos <- c(fallidos, paste(p, format(m, "%Y-%m")))
        next
      }
      if (nrow(res)) partes[[length(partes) + 1L]] <- res
    }
    if (parar) break
  }
  out <- if (length(partes)) do.call(rbind, partes) else pecuarios_vacio()
  out <- out[!is.na(out$fecha) & out$fecha >= desde & out$fecha <= hasta, , drop = FALSE]

  if (!is.null(destino)) {
    keep <- rep(FALSE, nrow(out))
    dn <- normaliza(out$destino)
    for (v in as.character(destino)) {
      nombres <- v
      if (grepl("^[0-9A-Z]+$", v)) {
        # parece un ID: buscarlo en los catálogos de los productos pedidos
        cats <- do.call(rbind, lapply(producto, function(p) sniim_catalogo(p)))
        hit <- cats$nombre[cats$campo == "destino" & cats$id == v]
        if (length(hit)) nombres <- hit
      }
      for (nm in nombres) keep <- keep | grepl(normaliza(nm), dn, fixed = TRUE) |
        dn == normaliza(nm)
    }
    if (!any(keep) && nrow(out)) {
      warning(sprintf("Ning\u00fan registro coincide con destino = %s.", paste(destino, collapse = ", ")),
              call. = FALSE)
    }
    out <- out[keep, , drop = FALSE]
  }
  out <- out[order(out$producto, out$fecha, out$destino, out$variedad), COLUMNAS_PECUARIOS, drop = FALSE]
  rownames(out) <- NULL
  if (length(fallidos)) {
    attr(out, "meses_fallidos") <- fallidos
    warning("No se descargaron: ", paste(fallidos, collapse = ", "),
            ". Vuelve a correr la consulta m\u00e1s tarde.", call. = FALSE)
  }
  out
}

#' Un producto y mes: caché o descarga
#' @noRd
pecuario_mes <- function(producto, mes, clave, actualizar = FALSE) {
  clave_cache <- if (is.na(clave)) "todos" else paste0("c", clave)
  ruta <- ruta_cache(producto, clave_cache, mes)
  x <- if (isTRUE(actualizar)) NULL else lee_cache(ruta, mes)
  if (is.null(x)) {
    avisa("SNIIM pecuarios: ", producto, ", ", format(mes, "%Y-%m"))
    x <- descarga_pecuario(producto, mes, clave)
    guarda_cache(ruta, x$paginas, x$urls, mes)
  }
  out <- do.call(rbind, lapply(x$paginas, interpreta_pecuarios, producto = producto))
  unique(out)
}

#' URL de una consulta pecuaria (rutas e_*.asp por GET)
#' @noRd
url_pecuario <- function(producto, mes, clave, del = 1L, al = NULL, sem = 0L) {
  info <- PECUARIOS[[producto]]
  if (is.null(al)) al <- as.integer(format(fin_de_mes(mes), "%d"))
  p <- switch(producto,
    huevo = list(prod = clave, destino = 0, sem = sem),
    pollo = list(prod = clave, origen = 0, destino = 0, del = del, al = al),
    list(destino = 0, del = del, al = al)
  )
  p <- c(p, list(mes = as.integer(format(mes, "%m")), anio = format(mes, "%Y"), RegPag = 5000),
         as.list(info$extra))
  arma_url(paste0(URL_PECUARIOS, info$resultados), p)
}

#' Descarga un mes; si no cabe en una página, lo parte (días o semanas)
#' @noRd
descarga_pecuario <- function(producto, mes, clave) {
  url <- url_pecuario(producto, mes, clave)
  html <- sniim_get(url)
  np <- paginas_resultado(lee_html(html))
  if (is.na(np) || np <= 1) return(list(paginas = html, urls = url))
  avisa("SNIIM: el mes no cabe en una p\u00e1gina; lo parto.")
  urls <- if (producto == "huevo") {
    vapply(1:5, function(s) url_pecuario(producto, mes, clave, sem = s), "")
  } else {
    ult <- as.integer(format(fin_de_mes(mes), "%d"))
    cortes <- split(seq_len(ult), ceiling(seq_len(ult) / 4))
    vapply(cortes, function(d) url_pecuario(producto, mes, clave, del = min(d), al = max(d)), "")
  }
  paginas <- vapply(urls, function(u) {
    h <- sniim_get(u)
    n <- paginas_resultado(lee_html(h))
    if (!is.na(n) && n > 1) warning("Una consulta parcial sigue teniendo m\u00e1s de una p\u00e1gina: ", u, call. = FALSE)
    h
  }, "")
  list(paginas = unname(paginas), urls = unname(urls))
}

#' data.frame vacío con las columnas de pecuarios
#' @noRd
pecuarios_vacio <- function() {
  out <- as.data.frame(stats::setNames(rep(list(character()), length(COLUMNAS_PECUARIOS)), COLUMNAS_PECUARIOS),
                       stringsAsFactors = FALSE)
  out$fecha <- as.Date(character())
  for (k in c("precio_frec", "precio_min", "precio_max", "precio", "peso_pie_kg", "peso_canal_kg",
              "peso_promedio_kg", "canales", "capote_min", "capote_max")) out[[k]] <- numeric()
  out
}

#' Interpreta una página de resultados pecuarios
#'
#' Usa el renglón de encabezado para saber qué es cada columna; los renglones
#' de una sola celda con ":" son el destino vigente y, en res, los renglones
#' "Fecha:dd/mm/aaaa" fijan la fecha de los que siguen.
#' @noRd
interpreta_pecuarios <- function(html, producto) {
  doc <- lee_html(html)
  cel <- renglones(doc)
  verifica_titulo_pecuario(doc, producto)

  norm_enc <- function(v) gsub("[^a-z0-9]", "", normaliza(v))
  es_enc <- vapply(cel, function(v) length(v) >= 4 && any(grepl("^precio", norm_enc(v))) &&
                     norm_enc(v[1]) %in% c("fecha", "tipo"), TRUE)
  if (!any(es_enc)) {
    hay_datos <- any(vapply(cel, function(v) length(v) >= 4 && any(grepl("^\\$?[0-9]+\\.[0-9]{2}$", v)), TRUE))
    if (hay_datos) {
      stop(error_sniim(sprintf(paste0("La tabla de %s ya no tiene el encabezado esperado.\n  ",
                                      "El SNIIM cambi\u00f3 su p\u00e1gina; actualiza sniimR."), producto),
                       "sniim_error_estructura"))
    }
    return(pecuarios_vacio())
  }
  i0 <- which(es_enc)[1]
  enc <- norm_enc(cel[[i0]])
  desconocidas <- setdiff(enc, names(MAPA_PECUARIOS))
  if (length(desconocidas)) {
    stop(error_sniim(sprintf(paste0("Columnas nuevas en la tabla de %s: %s.\n  El SNIIM cambi\u00f3 su ",
                                    "p\u00e1gina; actualiza sniimR."), producto, paste(desconocidas, collapse = ", ")),
                     "sniim_error_estructura"))
  }
  if (!identical(enc, ENCABEZADOS_PECUARIOS[[producto]])) {
    warning(sprintf("Las columnas de %s no son las de siempre (%s); las interpreto por su nombre.",
                    producto, paste(enc, collapse = ", ")), call. = FALSE)
  }
  k <- length(enc)
  destino <- NA_character_
  fecha <- NA_character_
  filas <- list()
  for (v in cel[-seq_len(i0)]) {
    v_ok <- v[nzchar(v)]
    if (!length(v_ok)) next
    if (grepl("^Fecha\\s*:", v_ok[1])) {
      fecha <- regmatches(v_ok[1], regexpr("[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}", v_ok[1]))
      next
    }
    if (length(v_ok) == 1L && grepl(":", v_ok) && nchar(v_ok) < 150) {
      destino <- v_ok
      next
    }
    if (length(v) != k) next
    fila <- stats::setNames(as.list(v), unname(MAPA_PECUARIOS[enc]))
    if (is.null(fila$fecha)) fila$fecha <- fecha
    if (!grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$", fila$fecha %||% "")) next
    fila$destino <- destino
    filas[[length(filas) + 1L]] <- fila
  }
  if (!length(filas)) return(pecuarios_vacio())
  out <- pecuarios_vacio()[rep(NA_integer_, length(filas)), , drop = FALSE]
  for (col in intersect(names(out), unique(unlist(lapply(filas, names))))) {
    val <- vapply(filas, function(f) if (is.null(f[[col]])) NA_character_ else f[[col]], "")
    out[[col]] <- if (col == "fecha") as.Date(val, "%d/%m/%Y") else if (is.numeric(out[[col]])) a_numero(val) else val
  }
  out$producto <- producto
  if (all(is.na(out$producto_sniim))) out$producto_sniim <- PECUARIOS[[producto]]$nombre
  out$precio <- ifelse(is.na(out$precio_frec), (out$precio_min + out$precio_max) / 2, out$precio_frec)
  out$unidad <- "pesos por kg"
  rownames(out) <- NULL
  out
}

#' El título de la página debe corresponder al producto pedido
#' @noRd
verifica_titulo_pecuario <- function(doc, producto) {
  txt <- normaliza(xml2::xml_text(doc))
  if (!grepl("pecuarios", txt, fixed = TRUE) || !grepl(TITULOS_PECUARIOS[[producto]], txt, fixed = TRUE)) {
    stop(error_sniim(sprintf(paste0("La respuesta no parece una p\u00e1gina de resultados de %s.\n  ",
                                    "El SNIIM pudo haber cambiado la ruta o el formato."), producto),
                     "sniim_error_estructura"))
  }
  invisible(TRUE)
}

#' @noRd
`%||%` <- function(a, b) if (is.null(a)) b else a
