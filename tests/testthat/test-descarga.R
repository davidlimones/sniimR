test_that("sniim_frutas: descarga, filtra y guarda en la caché", {
  opciones_prueba()
  withr::local_options(sniimR.dias_cierre = -100000)   # todo mes cuenta como cerrado
  cont <- new.env(); cont$n <- 0L
  local_mocked_bindings(sniim_get = get_simulado(cont))

  x <- sniim_frutas("2026-11-01", "2026-11-04")
  expect_equal(nrow(x), 154)
  expect_named(x, c("fecha", "destino_id", "destino", "producto", "calidad", "presentacion",
                    "origen", "precio_min", "precio_max", "precio_frec", "obs", "unidad"))
  expect_equal(unique(x$unidad), "pesos por kg")
  expect_equal(unique(x$destino_id), "100")
  expect_equal(cont$n, 2L)                       # catálogo + un mes

  y <- sniim_frutas("2026-11-03", "2026-11-03", producto = "aguacate hass")
  expect_equal(cont$n, 2L)                       # todo salió de la caché
  expect_equal(nrow(y), 1)
  expect_equal(y$precio_frec, 35.56)

  z <- sniim_frutas("2026-11", producto = "133")  # ID de "Aguacate Hass - Primera"
  expect_equal(nrow(z), 2)
  expect_true(all(z$calidad == "Primera"))

  o <- sniim_frutas("2026-11", origen = "michoacan")
  expect_true(all(o$origen == "Michoacán"))

  info <- sniim_cache_info()
  expect_setequal(info$tipo, c("catalogos", "frutas"))
  expect_equal(sniim_cache_borrar("frutas"), 1L)
})

test_that("sniim_frutas: un mes no cerrado se vuelve a pedir", {
  opciones_prueba()
  withr::local_options(sniimR.dias_cierre = 100000)
  cont <- new.env(); cont$n <- 0L
  local_mocked_bindings(sniim_get = get_simulado(cont))
  sniim_frutas("2026-11-03", "2026-11-04")
  sniim_frutas("2026-11-03", "2026-11-04")
  expect_equal(cont$n, 3L)                       # catálogo (30 días) + 2 veces el mes
})

test_that("sniim_frutas: un mes que falla se reporta y se sigue", {
  opciones_prueba()
  local_mocked_bindings(sniim_get = function(url) {
    if (grepl("ConsultaFrutas", url)) return(fixture("frutas_formulario.html"))
    if (grepl("fechaInicio=01/10", url)) stop(sniimR:::error_sniim("falló", "sniim_error_consulta"))
    fixture("frutas_resultados.html")
  })
  expect_warning(x <- sniim_frutas("2026-10", "2026-11-04"), "No se descargaron")
  expect_equal(attr(x, "meses_fallidos"), "100 2026-10")
  expect_equal(nrow(x), 154)
})

test_that("sniim_frutas: valida argumentos", {
  opciones_prueba()
  expect_error(sniim_frutas("2026-10", "2026-09"), "anterior")
  expect_error(sniim_frutas("2026-10", precio = "litro"))
})

test_that("sniim_pecuarios: los cuatro productos en un formato común", {
  opciones_prueba()
  withr::local_options(sniimR.dias_cierre = -100000)
  cont <- new.env(); cont$n <- 0L
  local_mocked_bindings(sniim_get = get_simulado(cont))
  x <- sniim_pecuarios(desde = "2026-10-01", hasta = "2026-11-04")
  expect_setequal(unique(x$producto), c("huevo", "pollo", "res", "cerdo"))
  expect_s3_class(x$fecha, "Date")
  expect_true(all(x$unidad == "pesos por kg"))
  expect_true(all(is.finite(x$precio[x$producto %in% c("huevo", "pollo")])))
  # en res y cerdo, sin mínimo o sin máximo el precio queda NA (como en indices_sniim.R)
  r <- x[x$producto == "res" & is.na(x$precio_min), ]
  expect_true(all(is.na(r$precio)))
  expect_equal(cont$n, 8L)                       # 4 productos x 2 meses
  h <- sniim_pecuarios("huevo", "2026-10", destino = "iztapalapa")
  expect_equal(nrow(h), 8)
  expect_equal(cont$n, 8L)
  r <- sniim_pecuarios("res", "2026-11-03", "2026-11-04", destino = "1554")
  expect_true(all(grepl("Frigorífico y Empacadora", r$destino)))
})

test_that("sniim_pecuarios: res y cerdo comparten página pero no se confunden", {
  opciones_prueba()
  local_mocked_bindings(sniim_get = function(url) fixture("res_resultados.html"))
  expect_error(sniim_pecuarios("cerdo", "2026-11"), class = "sniim_error_estructura")
})

test_that("si la caché no se puede escribir, la consulta igual se devuelve", {
  opciones_prueba()
  local_mocked_bindings(sniim_get = get_simulado())
  withr::local_options(sniimR.cache_dir = "/sniimR-no-existe-y-no-se-puede-crear")
  expect_warning(x <- sniim_pecuarios("huevo", "2026-10"), "cach")
  expect_equal(nrow(x), 8)
})
