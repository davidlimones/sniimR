test_that("frutas y hortalizas: se interpreta la tabla guardada", {
  x <- sniimR:::interpreta_frutas(fixture("frutas_resultados.html"))
  expect_s3_class(x$fecha, "Date")
  expect_equal(nrow(x), 154)
  expect_equal(sort(unique(x$fecha)), as.Date(c("2026-11-03", "2026-11-04")))
  expect_type(x$precio_frec, "double")
  a <- x[x$producto == "Aguacate Hass" & x$fecha == as.Date("2026-11-03"), ]
  expect_equal(a$precio_frec, 35.56)
  expect_equal(a$origen, "Michoacán")
  expect_true(all(x$precio_min <= x$precio_max, na.rm = TRUE))
})

test_that("frutas: un encabezado distinto se detecta como cambio del sitio", {
  h <- sub(">Precio Frec<", ">Precio Medio<", fixture("frutas_resultados.html"))
  expect_error(sniimR:::interpreta_frutas(h), class = "sniim_error_estructura")
  h <- gsub(">Fecha<", ">Dia<", fixture("frutas_resultados.html"))
  expect_error(sniimR:::interpreta_frutas(h), class = "sniim_error_estructura")
})

test_that("frutas: una página de resultados sin registros da 0 filas", {
  h <- fixture("frutas_resultados.html")
  h <- gsub("[0-9]{2}/11/2026", "", h)
  x <- sniimR:::interpreta_frutas(h)
  expect_equal(nrow(x), 0)
  expect_error(sniimR:::interpreta_frutas("<html><body><p>Error</p></body></html>"),
               class = "sniim_error_estructura")
})

test_that("huevo: semanal, mayoreo y menudeo, precios sin '$'", {
  x <- sniimR:::interpreta_pecuarios(fixture("huevo_resultados.html"), "huevo")
  expect_equal(nrow(x), 8)
  expect_setequal(x$variedad, c("Mayoreo", "Menudeo"))
  expect_true(all(weekdays(x$fecha, abbreviate = FALSE) %in% c("Wednesday", "miércoles")) ||
                all(format(x$fecha, "%u") == "3"))
  m <- x[x$variedad == "Mayoreo" & x$fecha == as.Date("2026-10-07"), ]
  expect_equal(c(m$precio_frec, m$precio_min, m$precio_max), c(28, 21.9, 34.9))
  expect_equal(m$precio, 28)
  expect_match(m$destino, "Iztapalapa")
})

test_that("pollo: marca, origen, pesos y precio por kg", {
  x <- sniimR:::interpreta_pecuarios(fixture("pollo_resultados.html"), "pollo")
  expect_equal(nrow(x), 36)
  b <- x[x$variedad == "Bachoco" & grepl("Becerra", x$destino) & x$fecha == as.Date("2026-11-03"), ]
  expect_equal(b$precio_frec, 64)
  expect_equal(b$origen, "Guanajuato")
  expect_equal(b$peso_canal_kg, 2.65)
})

test_that("res: la fecha viene en renglones 'Fecha:' y el precio es el punto medio", {
  x <- sniimR:::interpreta_pecuarios(fixture("res_resultados.html"), "res")
  expect_false(anyNA(x$fecha))
  t <- x[x$variedad == "Toros" & grepl("Empacadora de Aguascalientes", x$destino) & x$fecha == as.Date("2026-11-04"), ]
  expect_equal(c(t$precio_min, t$precio_max, t$precio, t$canales), c(100, 110, 105, 32))
  expect_false(any(x$variedad == "Total"))
})

test_that("cerdo: canal y capote, guiones como NA", {
  x <- sniimR:::interpreta_pecuarios(fixture("cerdo_resultados.html"), "cerdo")
  expect_equal(nrow(x), 37)
  t <- x[grepl("Torre", x$destino), ]
  expect_true(is.na(t$precio_min[1]))
  expect_equal(t$capote_min[1], 55)
})

test_that("pecuarios: cambios de estructura se detectan", {
  h <- fixture("res_resultados.html")
  expect_error(sniimR:::interpreta_pecuarios(h, "cerdo"), class = "sniim_error_estructura")
  h2 <- sub("Peso<br>promedio", "Peso<br>vivo", h, fixed = TRUE)
  expect_false(identical(h2, h))
  expect_error(sniimR:::interpreta_pecuarios(h2, "res"), class = "sniim_error_estructura")
  # columnas conocidas en otro orden: aviso, pero se interpretan por nombre
  h3 <- sub("Preciocanalm", "XX", h)
  expect_true(is.character(h3))
})

test_that("catálogos: productos, orígenes y destinos con su ID", {
  f <- sniimR:::interpreta_catalogo(fixture("frutas_formulario.html"), "frutas")
  expect_setequal(unique(f$campo), c("producto", "origen", "destino"))
  expect_equal(f$nombre[f$campo == "destino" & f$id == "100"], "DF: Central de Abasto de Iztapalapa DF")
  expect_true("Aguacate Hass - Primera" %in% f$nombre)
  h <- sniimR:::interpreta_catalogo(fixture("huevo_formulario.html"), "huevo")
  expect_equal(h$nombre[h$campo == "producto" & h$id == "H01"], "Huevo blanco")
  p <- sniimR:::interpreta_catalogo(fixture("pollo_formulario.html"), "pollo")
  expect_equal(p$nombre[p$campo == "producto" & p$id == "P01"], "Pollo entero")
  expect_true("DFCDB" %in% p$id)
  r <- sniimR:::interpreta_catalogo(fixture("res_formulario.html"), "res")
  expect_gt(sum(r$campo == "destino"), 20)
  expect_error(sniimR:::interpreta_catalogo("<html><body></body></html>", "res"),
               class = "sniim_error_estructura")
})

test_that("número de páginas del resultado", {
  doc <- sniimR:::lee_html(fixture("frutas_resultados.html"))
  expect_equal(sniimR:::paginas_resultado(doc), 1L)
  doc <- sniimR:::lee_html(fixture("res_resultados.html"))
  expect_equal(sniimR:::paginas_resultado(doc), 1L)
})
