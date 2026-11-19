# Pruebas contra el sitio real: avisan si el SNIIM cambió sus páginas.
# Se saltan en CRAN, sin conexión o si el servidor está saturado (5xx).

consulta_real <- function(url) {
  skip_on_cran()
  skip_if_offline("www.economia-sniim.gob.mx")
  withr::local_options(sniimR.reintentos = numeric(), sniimR.descanso = 0,
                       sniimR.verbose = FALSE)
  tryCatch(sniimR:::sniim_get(url), sniim_error_consulta = function(e) {
    skip(paste("SNIIM no disponible:", conditionMessage(e)))
  }, sniim_error_saturado = function(e) skip("SNIIM saturado"))
}

test_that("sitio: el formulario de frutas conserva sus catálogos", {
  h <- consulta_real(paste0(sniimR:::URL_FRUTAS, "ConsultaFrutasYHortalizas.aspx"))
  cat <- sniimR:::interpreta_catalogo(h, "frutas")
  expect_true("100" %in% cat$id[cat$campo == "destino"])
  expect_gt(sum(cat$campo == "producto"), 100)
})

test_that("sitio: la tabla de frutas conserva sus columnas", {
  ini <- as.Date(format(Sys.Date() - 40, "%Y-%m-01"))
  h <- consulta_real(sniimR:::url_frutas(ini, ini + 6, "100", "kg"))
  x <- sniimR:::interpreta_frutas(h)
  expect_gt(nrow(x), 50)
  expect_true(all(is.finite(x$precio_frec) | is.na(x$precio_frec)))
})

test_that("sitio: las tablas pecuarias conservan sus columnas", {
  mes <- as.Date(format(Sys.Date() - 40, "%Y-%m-01"))
  for (p in c("huevo", "pollo", "res", "cerdo")) {
    u <- if (p == "huevo") sniimR:::url_pecuario(p, mes, "H01")
         else sniimR:::url_pecuario(p, mes, sniimR:::PECUARIOS[[p]]$clave, del = 1, al = 3)
    h <- consulta_real(u)
    doc <- sniimR:::lee_html(h)
    cel <- sniimR:::renglones(doc)
    enc <- Filter(function(v) length(v) >= 4 && any(grepl("^Precio", v)), cel)
    expect_true(length(enc) > 0, label = paste("encabezado de", p))
    norm <- gsub("[^a-z0-9]", "", sniimR:::normaliza(enc[[1]]))
    expect_equal(norm, sniimR:::ENCABEZADOS_PECUARIOS[[p]], label = paste("columnas de", p))
    expect_gt(nrow(sniimR:::interpreta_pecuarios(h, p)), 0)
  }
})
