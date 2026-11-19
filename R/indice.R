# indice.R: índice mensual encadenado de Jevons y dato parcial --------------

#' Índice mensual de precios y dato parcial del mes
#'
#' Construye un índice mensual encadenado de Jevons a partir de precios
#' diarios de [sniim_frutas()] o [sniim_pecuarios()], y un dato parcial con
#' los primeros días de cada mes.
#'
#' El cálculo:
#' 1. Un producto es la combinación de las columnas `por` (por omisión,
#'    producto y calidad en frutas y hortalizas; producto en pecuarios).
#' 2. Precio diario del producto: media de `precio` sobre orígenes,
#'    presentaciones, destinos y variedades (`media_diaria = "aritmetica"`) o
#'    media de sus logaritmos (`"geometrica"`). Luego `ln p` mensual = media de
#'    los `ln p` diarios del mes.
#' 3. Entran los productos con precio en al menos `cobertura` de los meses
#'    (contando desde `cobertura_desde`).
#' 4. Cambio mensual: `dln_t` = media de `ln p_t - ln p_{t-1}` sobre los
#'    productos con precio en ambos meses; `ln_t` es la suma acumulada (0 en el
#'    primer mes; un mes sin productos comparables suma 0).
#' 5. Dato parcial: lo mismo, pero con `ln p` del mes `t` calculado solo con
#'    los días 1 a `dia_parcial` y comparado con el mes `t-1` completo:
#'    `parcial_t` = media de `ln p_t(días 1-dia_parcial) - ln p_{t-1}`. Es lo
#'    que ya se conoce cuando el INEGI publica el INPC del mes anterior.
#'
#' Si el último mes de `datos` está incompleto, su `dln` usa solo los días
#' disponibles (ver la columna `dias`).
#'
#' @param datos data.frame de [sniim_frutas()] o [sniim_pecuarios()] (o
#'   cualquiera con `fecha`, las columnas de `por` y la de `precio`).
#' @param precio Columna de precio. Por omisión `"precio"` si existe (pecuarios)
#'   y si no `"precio_frec"` (frutas y hortalizas).
#' @param por Columnas que definen un producto. Por omisión
#'   `c("producto", "calidad")` si existen ambas y si no `"producto"`.
#' @param cobertura Fracción mínima de meses con precio para que un producto
#'   entre al índice (0.8).
#' @param cobertura_desde Primer mes que cuenta para la cobertura (`NULL`: el
#'   primero de los datos).
#' @param dia_parcial Último día del mes que entra al dato parcial (8).
#' @param media_diaria `"aritmetica"` o `"geometrica"`.
#'
#' @return data.frame con una fila por mes:
#'   * `mes` (`Date`, día 1);
#'   * `ln`: logaritmo del índice (0 en el primer mes);
#'   * `dln`: cambio mensual del logaritmo;
#'   * `parcial`: dato parcial con los días 1 a `dia_parcial`;
#'   * `n`: productos con precio en el mes; `n_parcial`: productos en el dato
#'     parcial; `dias`: días con algún precio en el mes.
#'
#'   El atributo `productos` lista los productos que entraron.
#'
#' @examples
#' # Datos de juguete: dos productos, tres meses
#' d <- data.frame(
#'   fecha = as.Date(c("2026-01-05", "2026-02-05", "2026-03-05",
#'                     "2026-01-05", "2026-02-05", "2026-03-05")),
#'   producto = rep(c("Jitomate", "Papa"), each = 3),
#'   calidad = "Primera",
#'   precio_frec = c(20, 22, 24.2, 10, 10, 11)
#' )
#' sniim_indice(d)
#' @export
sniim_indice <- function(datos, precio = NULL, por = NULL, cobertura = 0.8,
                         cobertura_desde = NULL, dia_parcial = 8,
                         media_diaria = c("aritmetica", "geometrica")) {
  media_diaria <- match.arg(media_diaria)
  if (!is.data.frame(datos) || !"fecha" %in% names(datos)) {
    stop("'datos' debe ser un data.frame con la columna 'fecha'.", call. = FALSE)
  }
  if (is.null(precio)) precio <- if ("precio" %in% names(datos)) "precio" else "precio_frec"
  if (is.null(por)) por <- if (all(c("producto", "calidad") %in% names(datos))) c("producto", "calidad") else "producto"
  faltan <- setdiff(c(precio, por), names(datos))
  if (length(faltan)) stop("Faltan columnas en 'datos': ", paste(faltan, collapse = ", "), call. = FALSE)

  d <- data.frame(fecha = as.Date(datos$fecha), p = as.numeric(datos[[precio]]),
                  prod = do.call(paste, c(unname(as.list(datos[por])), sep = " | ")),
                  stringsAsFactors = FALSE)
  d <- d[!is.na(d$fecha) & is.finite(d$p) & d$p > 0, ]
  if (!nrow(d)) stop("No hay precios positivos en 'datos'.", call. = FALSE)
  d$mes <- inicio_de_mes(d$fecha)

  # precio diario por producto
  if (media_diaria == "aritmetica") {
    dia <- stats::aggregate(p ~ fecha + mes + prod, d, mean)
    dia$lp <- log(dia$p)
  } else {
    d$lp <- log(d$p)
    dia <- stats::aggregate(lp ~ fecha + mes + prod, d, mean)
  }
  meses <- seq(min(dia$mes), max(dia$mes), by = "month")
  P <- matriz_mensual(dia, meses)
  Q <- matriz_mensual(dia[as.integer(format(dia$fecha, "%d")) <= dia_parcial, ], meses, colnames(P))

  # cobertura
  usa <- if (is.null(cobertura_desde)) rep(TRUE, length(meses)) else meses >= como_fecha(cobertura_desde, "cobertura_desde")
  cob <- colMeans(is.finite(P[usa, , drop = FALSE]))
  keep <- names(cob)[cob >= cobertura]
  if (!length(keep)) stop("Ning\u00fan producto alcanza la cobertura pedida.", call. = FALSE)
  P <- P[, keep, drop = FALSE]
  Q <- Q[, keep, drop = FALSE]

  media_fila <- function(M) apply(M, 1, function(v) if (any(is.finite(v))) mean(v[is.finite(v)]) else NA_real_)
  dP <- rbind(NA, diff(P))
  dln <- media_fila(dP)
  dln[1] <- 0
  ln <- cumsum(ifelse(is.finite(dln), dln, 0))
  Z <- Q - rbind(NA, P[-nrow(P), , drop = FALSE])
  parcial <- media_fila(Z)

  dias <- tapply(dia$fecha, dia$mes, function(x) length(unique(x)))
  out <- data.frame(
    mes = meses, ln = ln, dln = dln, parcial = parcial,
    n = rowSums(is.finite(P)), n_parcial = rowSums(is.finite(Z)),
    dias = as.integer(dias[format(meses)]),
    stringsAsFactors = FALSE
  )
  out$dias[is.na(out$dias)] <- 0L
  attr(out, "productos") <- keep
  out
}

#' Matriz meses x productos del ln precio mensual (media de los ln diarios)
#' @noRd
matriz_mensual <- function(dia, meses, productos = NULL) {
  if (is.null(productos)) productos <- sort(unique(dia$prod))
  M <- matrix(NA_real_, length(meses), length(productos), dimnames = list(NULL, productos))
  dia <- dia[dia$prod %in% productos, ]
  if (!nrow(dia)) return(M)
  a <- stats::aggregate(lp ~ mes + prod, dia, mean)
  M[cbind(match(a$mes, meses), match(a$prod, productos))] <- a$lp
  M
}
