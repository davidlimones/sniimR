datos_juguete <- function() {
  data.frame(
    fecha = as.Date(c("2026-01-05", "2026-01-20", "2026-02-05", "2026-02-20", "2026-03-05",
                      "2026-01-05", "2026-02-05", "2026-03-05", "2026-03-20")),
    producto = c(rep("A", 5), rep("B", 4)), calidad = "Primera",
    precio_frec = c(10, 10, 11, 12, 12, 20, 20, 22, 26)
  )
}

test_that("Jevons encadenado: cambios medios de log precios", {
  i <- sniim_indice(datos_juguete())
  expect_equal(i$mes, as.Date(c("2026-01-01", "2026-02-01", "2026-03-01")))
  lA <- c(log(10), mean(log(c(11, 12))), log(12))
  lB <- c(log(20), log(20), mean(log(c(22, 26))))
  expect_equal(i$dln, c(0, mean(c(diff(lA)[1], diff(lB)[1])), mean(c(diff(lA)[2], diff(lB)[2]))))
  expect_equal(i$ln, cumsum(i$dln))
  expect_equal(i$n, c(2, 2, 2))
  expect_equal(attr(i, "productos"), c("A | Primera", "B | Primera"))
})

test_that("dato parcial: días 1 a 8 contra el mes anterior completo", {
  i <- sniim_indice(datos_juguete(), dia_parcial = 8)
  lA_ene <- log(10); lB_ene <- log(20)
  expect_equal(i$parcial[2], mean(c(log(11) - lA_ene, log(20) - lB_ene)))
  expect_true(is.na(i$parcial[1]))
  expect_equal(i$n_parcial, c(0, 2, 2))
})

test_that("cobertura excluye productos con pocos meses", {
  d <- rbind(datos_juguete(), data.frame(fecha = as.Date("2026-03-02"), producto = "C",
                                         calidad = "Primera", precio_frec = 5))
  i <- sniim_indice(d, cobertura = 0.8)
  expect_false("C | Primera" %in% attr(i, "productos"))
  i2 <- sniim_indice(d, cobertura = 0.3)
  expect_true("C | Primera" %in% attr(i2, "productos"))
})

test_that("media diaria geométrica y columnas de pecuarios", {
  d <- data.frame(fecha = as.Date(c("2026-01-05", "2026-01-05", "2026-02-05")),
                  producto = "res", precio = c(4, 9, 6))
  i <- sniim_indice(d, media_diaria = "geometrica")
  expect_equal(i$dln[2], log(6) - log(6))
  i <- sniim_indice(d)
  expect_equal(i$dln[2], log(6) - log(6.5))
})

test_that("errores claros", {
  expect_error(sniim_indice(data.frame(x = 1)), "fecha")
  expect_error(sniim_indice(data.frame(fecha = Sys.Date(), producto = "a", precio = -1)), "positivos")
})
