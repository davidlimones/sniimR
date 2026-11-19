# sniimR

<!-- badges: start -->
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

Cliente en R para los precios públicos al mayoreo del **Sistema Nacional de
Información e Integración de Mercados (SNIIM)** de la Secretaría de Economía
(<http://www.economia-sniim.gob.mx>), que no tiene API.

## Qué descarga

| Función | Datos | Desde | Frecuencia |
|---|---|---|---|
| `sniim_frutas()` | Frutas y hortalizas por central de abasto, producto, calidad, presentación y origen | 1998 | diaria (días hábiles) |
| `sniim_pecuarios("huevo")` | Huevo por central de abasto, mayoreo y menudeo | 2000 | semanal (miércoles) |
| `sniim_pecuarios("pollo")` | Pollo entero por centro de distribución, marca y origen | 2000 | diaria |
| `sniim_pecuarios("res")` | Carne en canal de bovinos por rastro y tipo (mín. y máx.) | 2000 | diaria |
| `sniim_pecuarios("cerdo")` | Carne en canal de porcinos por rastro y tipo (canal y capote) | 2000 | diaria |
| `sniim_catalogo()` | Productos, orígenes y destinos con su ID, leídos del sitio | — | — |
| `sniim_indice()` | Índice mensual encadenado de Jevons y dato parcial de los días 1 a 8 | — | mensual |

Todas devuelven `data.frame` con `fecha` de clase `Date`, precios numéricos
(sin `$` ni comas; `-` pasa a `NA`) y una columna `unidad`.

## Instalación

```r
# Desde GitHub (requiere el paquete remotes)
remotes::install_github("davidlimones/sniimR")
```

Depende solo de `curl` y `xml2`.

## Uso

### Catálogos

```r
library(sniimR)

cat_fyh <- sniim_catalogo("frutas")
subset(cat_fyh, campo == "destino")      # centrales de abasto; 100 = Iztapalapa
subset(cat_fyh, grepl("Jitomate", nombre))

sniim_catalogo("pollo")                  # destinos con claves como "DFCDB"
```

### Frutas y hortalizas

```r
# Todo lo de la Central de Abasto de Iztapalapa en octubre de 2026 (pesos por kg)
oct <- sniim_frutas("2026-10")

# Un producto (todas sus calidades) en varios meses
jit <- sniim_frutas("2024-01", "2024-06", producto = "jitomate saladette")

# Otro destino y el precio por presentación comercial
gdl <- sniim_frutas("2026-10", destino = "Guadalajara", precio = "presentacion")
```

Se hace **una consulta por destino y mes** con todos los productos y
orígenes; `producto` y `origen` se filtran después. Así la caché de un mes
sirve para cualquier producto.

### Pecuarios

```r
huevo <- sniim_pecuarios("huevo", "2026-01", "2026-10", destino = "Iztapalapa")
subset(huevo, variedad == "Mayoreo")

canal <- sniim_pecuarios(c("res", "cerdo"), "2026-10")
pollo <- sniim_pecuarios("pollo", "2026-10", destino = "DFCDB")   # ID del catálogo
```

Columnas comunes: `fecha`, `producto`, `producto_sniim`, `variedad`
(presentación, marca o tipo), `destino`, `origen`, `precio_frec`,
`precio_min`, `precio_max`, `precio` (el frecuente o, si no hay, el punto
medio de mínimo y máximo) y `unidad`, más los pesos, el número de canales y el
precio del capote cuando aplican. Por omisión se pide huevo blanco (`"H01"`) y
pollo entero (`"P01"`); `clave = "0"` trae todos.

### Índice mensual

```r
fyh <- sniim_frutas("2000-01", "2026-10")
ind <- sniim_indice(fyh, cobertura = 0.8, cobertura_desde = "2000-01-01",
                    dia_parcial = 8)
tail(ind)
#>   mes ln dln parcial n n_parcial dias
```

`dln` es el cambio mensual (media de Δ ln p de los productos con precio en
ambos meses) y `parcial` compara los días 1 a 8 del mes con el mes anterior
completo: lo que ya se sabe cuando el INEGI publica el INPC.

## Cortesía con el servidor

El sitio del SNIIM es lento, se satura (errores 500) y cambia de rutas sin
aviso. `sniimR`:

- espera **4 s** entre consultas (`options(sniimR.pausa = 4)`);
- reintenta a los **30, 60 y 90 s** (`sniimR.reintentos`) ante errores 5xx,
  tiempos agotados o fallas de conexión;
- descansa **2 minutos** tras una consulta que falló en todos sus intentos
  (`sniimR.descanso`) y sigue con el mes siguiente; los meses que faltaron
  quedan en `attr(x, "meses_fallidos")`;
- **se detiene** tras 6 errores del servidor seguidos (`sniimR.max_errores`);
- no reintenta un 4xx: suele indicar que la ruta cambió;
- se identifica con el User-Agent `sniimR/<versión>` (`sniimR.user_agent`).

## Caché

Cada consulta mensual se guarda en `tools::R_user_dir("sniimR", "cache")`
(o en `options(sniimR.cache_dir = ...)`) como el HTML de sus páginas, así que
corregir el intérprete no obliga a descargar de nuevo. Un mes se considera
cerrado cuando se descargó al menos 7 días después de su último día
(`sniimR.dias_cierre`); los meses abiertos se vuelven a pedir.

```r
sniim_cache_info()            # qué hay y cuánto pesa
sniim_cache_borrar("frutas")  # borrar una parte
sniim_frutas("2026-10", actualizar = TRUE)   # forzar la descarga
```

## Si el sitio cambia

Los intérpretes leen las columnas por su encabezado y comprueban el título de
cada página. Si el SNIIM cambia una tabla, se obtiene un error de clase
`sniim_error_estructura` en lugar de datos mal acomodados. Las pruebas en
`tests/testthat/test-estructura-sitio.R` consultan el sitio real (se saltan
en CRAN o sin conexión) y avisan del cambio; las demás usan HTML guardado en
`tests/testthat/fixtures`.

Desde noviembre de 2026 las consultas pecuarias se atienden por GET en
`e_<pagina>.asp`; el paquete ya usa esas rutas.

## Licencia

MIT © David Limones
