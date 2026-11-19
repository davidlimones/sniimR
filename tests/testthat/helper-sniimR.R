# Utilidades para las pruebas -------------------------------------------------

fixture <- function(nombre) {
  ruta <- test_path("fixtures", nombre)
  sniimR:::a_utf8(readBin(ruta, "raw", file.size(ruta)))
}

# Opciones para pruebas sin esperas y con una caché temporal
opciones_prueba <- function(env = parent.frame()) {
  e <- sniimR:::.estado; e$ultima <- NULL; e$errores_seguidos <- 0L
  withr::local_options(list(
    sniimR.pausa = 0, sniimR.reintentos = c(1, 1), sniimR.descanso = 0,
    sniimR.max_errores = 6, sniimR.verbose = FALSE, sniimR.cache = TRUE,
    sniimR.cache_dir = withr::local_tempdir(.local_envir = env),
    sniimR.dias_cierre = 7
  ), .local_envir = env)
}

# sniim_get simulado: responde con el fixture que corresponde a la URL
get_simulado <- function(contador = NULL) {
  function(url) {
    if (!is.null(contador)) contador$n <- contador$n + 1L
    f <- if (grepl("ConsultaFrutasYHortalizas", url)) "frutas_formulario.html"
    else if (grepl("ResultadosConsultaFecha", url)) "frutas_resultados.html"
    else if (grepl("e_SelHue", url)) "huevo_formulario.html"
    else if (grepl("e_SelEnt", url)) "pollo_formulario.html"
    else if (grepl("e_SelCan.*Bov", url)) "res_formulario.html"
    else if (grepl("e_SelCan.*Por", url)) "cerdo_formulario.html"
    else if (grepl("e_Hue", url)) "huevo_resultados.html"
    else if (grepl("e_Ent", url)) "pollo_resultados.html"
    else if (grepl("e_Can.*Var=Bov", url)) "res_resultados.html"
    else if (grepl("e_Can.*Var=Por", url)) "cerdo_resultados.html"
    else stop("URL no prevista en la prueba: ", url)
    fixture(f)
  }
}
