test_that("a_numero limpia signos de pesos, comas y guiones", {
  expect_equal(sniimR:::a_numero(c("$45.00", "1,234.5", "-", "", " 7 ")),
               c(45, 1234.5, NA, NA, 7))
})

test_that("como_fecha acepta AAAA-MM, AAAA-MM-DD y Date", {
  expect_equal(sniimR:::como_fecha("2024-02", "x"), as.Date("2024-02-01"))
  expect_equal(sniimR:::como_fecha("2024-02", "x", fin = TRUE), as.Date("2024-02-29"))
  expect_equal(sniimR:::como_fecha("2024-02-10", "x", fin = TRUE), as.Date("2024-02-10"))
  expect_equal(sniimR:::como_fecha(as.Date("2020-05-03"), "x"), as.Date("2020-05-03"))
  expect_error(sniimR:::como_fecha("ayer", "desde"), "No entiendo")
  expect_error(sniimR:::como_fecha(c("2020-01", "2020-02"), "desde"))
})

test_that("fin_de_mes y meses_entre", {
  expect_equal(sniimR:::fin_de_mes(as.Date(c("2023-02-10", "2024-12-31"))),
               as.Date(c("2023-02-28", "2024-12-31")))
  expect_length(sniimR:::meses_entre(as.Date("2023-11-15"), as.Date("2024-02-01")), 4)
})

test_that("a_utf8 convierte latin1 y respeta UTF-8", {
  latin <- as.raw(c(0x4d, 0xe9, 0x78, 0x69, 0x63, 0x6f))      # "México" en latin1
  expect_equal(sniimR:::a_utf8(latin), "México")
  utf <- charToRaw(enc2utf8("México"))
  expect_equal(sniimR:::a_utf8(utf), "México")
})

test_that("normaliza quita acentos y mayúsculas", {
  expect_equal(sniimR:::normaliza("  Michoacán  PRIMERA "), "michoacan primera")
})

test_that("arma_url deja las diagonales de las fechas", {
  u <- sniimR:::arma_url("http://x/y.aspx", list(fechaInicio = "01/10/2026", Origen = "Todos"))
  expect_equal(u, "http://x/y.aspx?fechaInicio=01/10/2026&Origen=Todos")
})

test_that("las URL de consulta tienen los parámetros del sitio", {
  u <- sniimR:::url_frutas(as.Date("2026-10-01"), as.Date("2026-10-31"), "100", "kg")
  expect_match(u, "ResultadosConsultaFechaFrutasYHortalizas.aspx?fechaInicio=01/10/2026&fechaFinal=31/10/2026", fixed = TRUE)
  expect_match(u, "DestinoId=100", fixed = TRUE)
  expect_match(u, "PreciosPorId=2", fixed = TRUE)
  u <- sniimR:::url_pecuario("res", as.Date("2024-02-01"), NA)
  expect_match(u, "e_Can.asp?destino=0&del=1&al=29&mes=2&anio=2024&RegPag=5000&Var=Bov", fixed = TRUE)
  u <- sniimR:::url_pecuario("huevo", as.Date("2024-02-01"), "H01")
  expect_match(u, "e_Hue.asp?prod=H01&destino=0&sem=0&mes=2", fixed = TRUE)
})

test_that("el User-Agent identifica al paquete y se puede cambiar", {
  expect_match(sniimR:::user_agent(), "^sniimR/")
  withr::local_options(sniimR.user_agent = "otro/1.0")
  expect_equal(sniimR:::user_agent(), "otro/1.0")
})
