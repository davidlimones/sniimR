# utils.R: fechas, números, texto y mensajes -------------------------------

#' @noRd
avisa <- function(...) {
  if (isTRUE(opcion("verbose"))) message(...)
}

#' Convierte "AAAA-MM", "AAAA-MM-DD" o Date a Date
#' @noRd
como_fecha <- function(x, nombre, fin = FALSE) {
  if (inherits(x, "Date")) {
    if (length(x) != 1L || is.na(x)) stop("'", nombre, "' debe ser una sola fecha.", call. = FALSE)
    return(x)
  }
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    stop("'", nombre, "' debe ser una fecha (Date) o texto 'AAAA-MM' o 'AAAA-MM-DD'.", call. = FALSE)
  }
  x <- trimws(x)
  if (grepl("^[0-9]{4}-[0-9]{1,2}$", x)) {
    d <- as.Date(paste0(x, "-01"))
    if (fin) d <- fin_de_mes(d)
    return(d)
  }
  d <- suppressWarnings(as.Date(x, optional = TRUE))
  if (is.na(d)) stop("No entiendo la fecha '", x, "' en '", nombre, "'. Usa 'AAAA-MM' o 'AAAA-MM-DD'.", call. = FALSE)
  d
}

#' @noRd
inicio_de_mes <- function(d) as.Date(format(d, "%Y-%m-01"))

#' @noRd
fin_de_mes <- function(d) {
  m <- inicio_de_mes(d)
  as.Date(vapply(m, function(z) as.numeric(seq(as.Date(z, origin = "1970-01-01"), by = "month", length.out = 2)[2] - 1), 1),
          origin = "1970-01-01")
}

#' @noRd
meses_entre <- function(desde, hasta) {
  seq(inicio_de_mes(desde), inicio_de_mes(hasta), by = "month")
}

#' @noRd
f_dmy <- function(d) format(d, "%d/%m/%Y")

#' Texto a número: quita "$", comas y espacios; "-" o vacío dan NA
#' @noRd
a_numero <- function(x) {
  x <- gsub("[$,[:space:]]", "", x)
  x[x %in% c("", "-", "--", "N/D", "n.d.")] <- NA
  suppressWarnings(as.numeric(x))
}

#' Texto de fecha "d/m/aaaa" a Date
#' @noRd
a_fecha <- function(x) {
  x <- regmatches(x, regexpr("[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}", x))
  as.Date(x, format = "%d/%m/%Y")
}

#' Minúsculas, sin acentos ni espacios extra (para comparar nombres)
#' @noRd
normaliza <- function(x) {
  x <- tolower(enc2utf8(as.character(x)))
  x <- chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1", "aeiouun", x)
  x <- iconv(x, "UTF-8", "ASCII//TRANSLIT", sub = "")
  trimws(gsub("\\s+", " ", x))
}

#' Limpia el texto de una celda
#' @noRd
limpia <- function(x) {
  x <- gsub("\u00a0", " ", x)
  trimws(gsub("\\s+", " ", x))
}

#' Bytes de una respuesta a texto UTF-8 (el sitio mezcla UTF-8 y latin1)
#' @noRd
a_utf8 <- function(bytes) {
  txt <- if (is.raw(bytes)) rawToChar(bytes) else bytes
  Encoding(txt) <- "unknown"
  if (validUTF8(txt)) {
    Encoding(txt) <- "UTF-8"
    return(txt)
  }
  iconv(txt, "CP1252", "UTF-8", sub = "?")
}

#' Lee HTML ya convertido a UTF-8
#' @noRd
lee_html <- function(txt) {
  # el sitio declara a veces iso-8859-1 en <meta>; el texto ya es UTF-8
  txt <- gsub("charset=[\"']?[A-Za-z0-9_-]+", "charset=utf-8", txt, ignore.case = TRUE)
  xml2::read_html(txt, encoding = "UTF-8")
}

#' Renglones hoja (<tr> sin tablas dentro) como lista de vectores de celdas
#' @noRd
renglones <- function(doc) {
  tr <- xml2::xml_find_all(doc, "//tr[not(.//tr)]")
  lapply(tr, function(r) limpia(xml2::xml_text(xml2::xml_find_all(r, "./td|./th"))))
}

#' Número de páginas que anuncia el resultado ("Página 1 de N")
#' @noRd
paginas_resultado <- function(doc) {
  txt <- limpia(xml2::xml_text(doc))
  m <- regmatches(txt, regexpr("P\u00e1gina\\s*[0-9]+\\s*de\\s*[0-9]+", txt))
  if (!length(m)) return(NA_integer_)
  as.integer(sub(".*de\\s*", "", m))
}

#' Error con clase propia
#' @noRd
error_sniim <- function(mensaje, clase) {
  structure(class = c(clase, "sniim_error", "error", "condition"),
            list(message = mensaje, call = NULL))
}
