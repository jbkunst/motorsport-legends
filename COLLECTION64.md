# Actualizar la colección 1:64

La [planilla motorsport164](https://docs.google.com/spreadsheets/d/1SMbQIUjMQw3a_wk0ph5cuBJbWzVYkbAZnTt9HPxMZG8/edit#gid=132013729) registra tus miniaturas y su estado. Los resultados de carreras guardados en el repositorio aportan pilotos, equipo, clasificación y otros datos deportivos.

## Diagrama del flujo

![Flujo simétrico: datos endurance, planilla y datos WRC; dos ramas de procesamiento y CSV; unificación central; salidas HTML y CSV.](outputs/visualizations/collection64-diagram.png)

[Abrir el diagrama adaptable en el navegador](outputs/html/collection64-diagram.html).

La fuente del diagrama es [collection64-symmetric.html](outputs/visualizations/collection64-symmetric.html), que dibuja los nodos y las conexiones en SVG. Si se modifica, actualizar también la versión para navegador y su imagen. Mantener las cinco columnas imaginarias: `1-3-5 → 2-4 → 2-4 → 3 → 2-4`, con endurance y WRC reflejados alrededor del centro.

| Etapa | Entradas | Script | CSV generado |
| --- | --- | --- | --- |
| Endurance | `motorsport164` + `data/endurance/` | `R/endurance/90-endurance-collection64.R` | `outputs/csv/endurance_collection64.csv` |
| WRC | `motorsport164` + `data/wrc/` | `R/wrc/90-wrc-collection64.R` | `outputs/csv/wrc_collection64.csv` |
| Unificación | Los dos CSV anteriores | `R/collection64.R` | `outputs/csv/collection64.csv` |

Cada rama también guarda su propio HTML. La unificación produce `outputs/html/collection64.html`.

Los cruces de endurance usan evento, año, número y marca. Los de WRC usan evento, año y número. Solo los registros con coincidencia pasan al resultado de cada rama. El control final compara la colección unificada con la planilla, incluyendo la marca.

`media164` y los análisis `99-*` para posts siguen flujos propios.

## Pasos para actualizar collection64.html

1. **Guardar los cambios en Google Sheets.** Mantener las columnas `event_slug`, `year`, `number`, `name`, `make`, `scale64_maker`, `scale64_status` y `note`. Usar los estados existentes: `own`, `exists_164_no_own` o `incoming`, según corresponda. El script lee el CSV publicado de `motorsport164` mediante `google_sheet_collection_data()` en `R/00-helpers.R`; no hace falta exportar la planilla manualmente.

2. **Abrir una sesión de R desde la raíz del repositorio.** Las rutas relativas deben resolverse desde `motorsport-legends`. Si la sesión está en otra carpeta, en este equipo:

   ```r
   setwd("C:/Users/jbkun/Documents/Dev/motorsport-legends")
   source("renv/activate.R")
   ```

   Usar el entorno `renv` del proyecto. En una instalación nueva, o si faltan sus paquetes, ejecutar `renv::restore()` antes de reconstruir. La conexión a Internet es necesaria para leer la planilla y, si hace falta, buscar imágenes WRC.

   Si se necesitan imágenes WRC que aún no están en caché, la sesión debe tener configurada `SERPER_API_KEY`. Comprobar solo su presencia, sin mostrar su valor:

   ```r
   nzchar(Sys.getenv("SERPER_API_KEY"))
   ```

   El helper consulta primero `outputs/csv/wrc/serper_wrc_images.csv`. Puede reconstruir sin clave: si falta una imagen, avisa y mantiene el auto sin foto. Ese resultado vacío no se guarda en caché. Para completar las búsquedas pendientes, configurar la clave en el `.Renviron` local, que está excluido de Git, reiniciar R y reconstruir. No pegar la clave en el chat ni guardarla en scripts.

3. **Ejecutar el constructor principal.**

   ```r
   source("R/collection64.R")
   ```

   El script define `rebuild_sources <- TRUE` internamente, ejecuta las dos ramas `90-*`, lee sus CSV, unifica los campos y escribe las salidas. No hace falta ejecutar previamente cada rama. Asignar `rebuild_sources` en la consola no cambia esa asignación interna.

   Esta reconstrucción utiliza los resultados deportivos locales; no descarga automáticamente carreras que falten en `data/`. La rama WRC puede consultar Serper para búsquedas sin resultados válidos en caché.

4. **Revisar los controles antes de dar la colección por actualizada.** En la consola aparece `Sheet collection check`. Examinar:

   ```r
   collection64_checks
   collection64_sheet_checks
   ```

   El primero muestra problemas de campos básicos; el segundo, registros de la planilla que no aparecen en la colección unificada. Estos controles imprimen los problemas y permiten que el script siga guardando archivos: un HTML generado no prueba que todos los autos se hayan incorporado.

   Validar contra **la lista vigente de `motorsport164`**, usando las claves de cada entrada. El total esperado se obtiene de esa lista en cada ejecución; no fijar una cantidad de autos como criterio de éxito. Además de los registros faltantes, comprobar duplicados y entradas que no correspondan a la lista:

   ```r
   collection64 |>
     dplyr::count(source, event_slug, year, number, make) |>
     dplyr::filter(n > 1)

   dplyr::anti_join(
     collection64_joined_keys,
     collection64_sheet_keys,
     by = dplyr::join_by(source, event_slug, year, number, make)
   )
   ```

   Para cada alta o cambio solicitado, verificar una sola entrada con la identidad, fabricante y estado esperados tanto en el CSV como en los datos de la tabla HTML. Si una entrada no aparece, revisar las claves de cruce y la existencia del archivo de esa carrera. Si el CSV publicado aún no refleja un cambio de la planilla, esperar a que lo refleje antes de repetir la reconstrucción.

   Revisar las fotos pendientes por separado:

   Las imágenes WRC obtenidas con Serper requieren inspección visual y contraste con su fuente, incluso si ya están en caché. Para el Toyota Celica Twin Cam Turbo nº21 del Safari 1985, se verificó la foto del [comunicado oficial de Toyota del 11 de abril de 1985](https://global.toyota/en/detail/7790632). La búsqueda general también devuelve el nº5 de 1984 y fotos del RAC; el constructor limita esa entrada al archivo oficial de Toyota. Si esa fuente no aparece entre los resultados, conserva el auto sin foto. La URL de imagen se toma del resultado de Serper; no se inserta ni se modifica su puntuación manualmente en la caché.

   ```r
   collection64 |>
     dplyr::filter(is.na(photo_url) | photo_url == "") |>
     dplyr::select(
       event_slug, year, number, name, scale64_maker, scale64_status
     ) |>
     print(n = Inf)
   ```

   **Un auto sin foto puede estar correctamente incorporado.** Contexto verificado el 2026-12-13: el Hyundai i20 N Rally1 Hybrid nº11 de Monte Carlo 2024 ya está en la colección con estado `incoming`; solo tiene pendiente la foto. Volver a comprobar su estado en futuras actualizaciones.

5. **Abrir el HTML actualizado.** Desde la misma sesión:

   ```r
   browseURL(normalizePath("outputs/html/collection64.html", winslash = "/"))
   ```

   También se puede abrir el archivo desde el explorador. Si ya estaba abierto en el navegador, recargarlo. Mantener `outputs/html/lib/` junto al HTML: la tabla usa esos recursos porque se guarda con `selfcontained = FALSE`.

## Archivos que se actualizan

- `outputs/csv/endurance_collection64.csv` y `outputs/html/endurance_collection64.html`.
- `outputs/csv/wrc_collection64.csv` y `outputs/html/wrc_collection64.html`.
- `outputs/csv/collection64.csv` y `outputs/html/collection64.html`.
- Recursos bajo `outputs/html/lib/` y, cuando hay búsquedas de imágenes, la caché WRC.

La planilla sigue siendo el lugar para corregir posesión, fabricante de la miniatura y notas. Los CSV de colección y los HTML son salidas regenerables.
