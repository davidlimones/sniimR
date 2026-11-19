test_that("una respuesta 200 se devuelve como texto UTF-8", {
  opciones_prueba()
  local_mocked_bindings(
    peticion_http = function(url) list(estado = 200L, contenido = charToRaw("<html>ok</html>"), url = url),
    esperar = function(s) invisible()
  )
  expect_equal(sniimR:::sniim_get("http://x"), "<html>ok</html>")
})

test_that("los errores 500 se reintentan con las esperas configuradas", {
  opciones_prueba()
  withr::local_options(sniimR.reintentos = c(30, 60, 90))
  n <- 0
  esperas <- numeric()
  local_mocked_bindings(
    peticion_http = function(url) {
      n <<- n + 1
      if (n < 3) list(estado = 500L, contenido = raw(), url = url)
      else list(estado = 200L, contenido = charToRaw("bien"), url = url)
    },
    esperar = function(s) esperas <<- c(esperas, s)
  )
  expect_equal(sniimR:::sniim_get("http://x"), "bien")
  expect_equal(n, 3)
  expect_equal(esperas, c(30, 60))
})

test_that("si fallan todos los intentos hay descanso y error de consulta", {
  opciones_prueba()
  withr::local_options(sniimR.reintentos = c(30, 60, 90), sniimR.descanso = 120)
  esperas <- numeric()
  local_mocked_bindings(
    peticion_http = function(url) list(estado = 500L, contenido = raw(), url = url),
    esperar = function(s) esperas <<- c(esperas, s)
  )
  expect_error(sniimR:::sniim_get("http://x"), class = "sniim_error_consulta")
  expect_equal(esperas, c(30, 60, 90, 120))
})

test_that("tras varios errores 500 seguidos se detiene", {
  opciones_prueba()
  withr::local_options(sniimR.reintentos = c(1, 1, 1), sniimR.max_errores = 6)
  n <- 0
  local_mocked_bindings(
    peticion_http = function(url) { n <<- n + 1; list(estado = 500L, contenido = raw(), url = url) },
    esperar = function(s) invisible()
  )
  expect_error(sniimR:::sniim_get("http://x"), class = "sniim_error_consulta")   # 4 errores
  expect_error(sniimR:::sniim_get("http://x"), class = "sniim_error_saturado")   # 5.º y 6.º
  expect_equal(n, 6)
})

test_that("las fallas de conexión cuentan como errores y se reintentan", {
  opciones_prueba()
  n <- 0
  local_mocked_bindings(
    peticion_http = function(url) { n <<- n + 1; if (n == 1) stop("Timeout") else list(estado = 200L, contenido = charToRaw("ya"), url = url) },
    esperar = function(s) invisible()
  )
  expect_equal(sniimR:::sniim_get("http://x"), "ya")
})

test_that("un 404 no se reintenta: la ruta cambió", {
  opciones_prueba()
  n <- 0
  local_mocked_bindings(
    peticion_http = function(url) { n <<- n + 1; list(estado = 404L, contenido = raw(), url = url) },
    esperar = function(s) invisible()
  )
  expect_error(sniimR:::sniim_get("http://x"), class = "sniim_error_ruta")
  expect_equal(n, 1)
})

test_that("se respeta la pausa entre consultas", {
  opciones_prueba()
  withr::local_options(sniimR.pausa = 4)
  esperas <- numeric()
  local_mocked_bindings(
    peticion_http = function(url) list(estado = 200L, contenido = charToRaw("a"), url = url),
    esperar = function(s) esperas <<- c(esperas, s)
  )
  sniimR:::sniim_get("http://x")
  sniimR:::sniim_get("http://x")
  expect_length(esperas, 1)
  expect_gt(esperas, 3)
  expect_lte(esperas, 4)
})
