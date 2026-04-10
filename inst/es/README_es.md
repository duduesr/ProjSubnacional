# Versión en Español — ProjSubnacional

## Estrategia de internacionalización

El paquete `ProjSubnacional` fue desarrollado con documentación en **inglés**
(idioma estándar para paquetes de R publicados en CRAN/GitHub). Sin embargo,
es posible ofrecer una versión completamente en español de dos formas:

---

### Opción A — Paquete paralelo `ProjSubnacionalES`

Crear un paquete separado `ProjSubnacionalES` que:

1. Importe todas las funciones de `ProjSubnacional` via `Imports:`.
2. Re-exporte cada función con documentación Roxygen completamente en español.
3. Mantenga los mismos datos incorporados (o los re-exponga con nombres en español).

**Ventaja**: los usuarios hispanohablantes instalan `ProjSubnacionalES` y
obtienen ayuda (`?modelo_exponencial`) completamente en español.

**Estructura sugerida:**
```
ProjSubnacionalES/
  R/
    modelo_exponencial.R    # wraps exponential_model(), docs in Spanish
    modelo_lineal.R         # wraps linear_model()
    modelo_logistico.R      # wraps logistic_model()
    participacion_constante.R
    participacion_crecimiento.R
    aplicar_metodos.R
    diagnostico.R
    exportar_tabla_html.R
    exportar_analisis.R
    exportar_diagnostico_html.R
  DESCRIPTION               # Language: es
```

Ejemplo de función envolvente:
```r
#' Modelo de Crecimiento Exponencial
#'
#' Proyecta la población usando el modelo exponencial. Ver también
#' \code{\link[ProjSubnacional]{exponential_model}}.
#'
#' @inheritParams ProjSubnacional::exponential_model
#' @export
modelo_exponencial <- function(pop1, pop2, date1, date2,
                                target_years = NULL, ref_day = "01/01") {
  ProjSubnacional::exponential_model(
    pop1 = pop1, pop2 = pop2, date1 = date1, date2 = date2,
    target_years = target_years, 
  )
}
```

---

### Opción B — Mensajes traducidos via `gettext`/`.po` files

Para traducir sólo los mensajes de error y advertencia (sin cambiar nombres de
funciones), el paquete puede incluir archivos `.po` estándar de R:

```
ProjSubnacional/
  po/
    es.po    # Spanish translations of all message strings
    R-es.po  # Translations of R-level messages
```

El archivo `inst/es/translations_es.R` de este paquete contiene todas las
cadenas de mensajes con sus traducciones al español listas para convertir
a formato `.po`.

Para generar los archivos `.po`:
```r
tools::update_pkg_po(".")
```

---

### Recomendación

Para un uso académico o gubernamental en América Latina, se recomienda la
**Opción A** (paquete paralelo). Esta estrategia es la más utilizada en
paquetes de R con audiencias multilingüe (por ejemplo, el ecosistema
`tidyverse` en la comunidad latinoamericana).

Los archivos de traducción ya disponibles en `inst/es/translations_es.R`
contienen todos los elementos necesarios para implementar cualquiera de las
dos opciones.
