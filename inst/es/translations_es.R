# Spanish (es) translation for ProjSubnacional
# =============================================================================
# This file provides Spanish translations for function titles, parameter
# descriptions and messages used throughout the package.
#
# To activate a full Spanish interface, copy the R/ files to R/es/ and replace
# the @title, @description and @param Roxygen tags with the translations below.
# Alternatively, generate a separate R package (e.g. ProjSubnacionalES) that
# re-exports all functions with Spanish documentation by wrapping each function
# and using Roxygen in Spanish. See inst/es/README_es.md for details.
# =============================================================================

# Function: exponential_model
# -----------------------------------------------------------------------------
# @title Modelo de Crecimiento Exponencial
# @description Proyecta la población usando el modelo de crecimiento exponencial
#   (geométrico). También puede desplazar temporalmente las poblaciones censales
#   a una fecha de referencia (por ejemplo, el 1 de enero del año censal).
# @param pop1 Numérico. Población en la primera fecha de referencia.
# @param pop2 Numérico. Población en la segunda fecha de referencia.
# @param date1 Fecha del primer censo (formato "AAAA-MM-DD").
# @param date2 Fecha del segundo censo (formato "AAAA-MM-DD").
# @param target_years Vector numérico. Años objetivo para la proyección.
# @param shift_to_date Lógico. Si TRUE, desplaza las poblaciones al 1 de enero.
# @return Data frame con columnas: year, population, model.

# Function: linear_model
# -----------------------------------------------------------------------------
# @title Modelo de Crecimiento Lineal
# @description Proyecta la población usando un modelo lineal (aritmético).
# @param pop1 Numérico. Población en el primer censo.
# @param pop2 Numérico. Población en el segundo censo.
# @param year1 Numérico. Año del primer censo.
# @param year2 Numérico. Año del segundo censo.
# @param target_years Vector numérico. Años objetivo para la proyección.
# @return Data frame con columnas: year, population, model.

# Function: logistic_model
# -----------------------------------------------------------------------------
# @title Modelo de Crecimiento Logístico
# @description Proyecta la población usando la curva logística (curva S),
#   que supone que el crecimiento se desacelera al aproximarse a la capacidad
#   de carga K.
# @param pop1 Numérico. Población en el primer censo.
# @param pop2 Numérico. Población en el segundo censo.
# @param year1 Numérico. Año del primer censo.
# @param year2 Numérico. Año del segundo censo.
# @param target_years Vector numérico. Años objetivo.
# @param k_factor Numérico. Factor multiplicador para calcular K (por defecto 2).
# @param k_value Numérico o NULL. Capacidad de carga explícita.
# @param lower Numérico. Asíntota inferior (por defecto 0).
# @return Data frame con columnas: year, population, model.

# Function: constant_share
# -----------------------------------------------------------------------------
# @title Método de Participación Constante
# @description Distribuye la población proyectada de un área mayor a las
#   subáreas manteniendo constante la participación de cada subárea observada
#   en el último año de referencia.
# @param sub_pop Vector numérico. Poblaciones de las subáreas en el año de referencia.
# @param major_pop_ref Numérico. Población del área mayor en el año de referencia.
# @param major_pop_proj Vector numérico. Proyecciones del área mayor.
# @param target_years Vector numérico. Años objetivo.
# @param sub_names Vector de caracteres. Nombres/IDs de las subáreas.
# @param round_result Lógico. Si TRUE, redondea y aplica corrección de rastrillo.
# @return Data frame con columnas: year, area, population, model.

# Function: share_of_growth
# -----------------------------------------------------------------------------
# @title Método de Participación del Crecimiento
# @description Distribuye el crecimiento del área mayor a las subáreas
#   proporcionalmente a la participación de cada subárea en el crecimiento
#   intercensal observado.
# @param sub_pop1 Vector numérico. Poblaciones de subáreas en el primer censo.
# @param sub_pop2 Vector numérico. Poblaciones de subáreas en el segundo censo.
# @param major_pop1 Numérico. Población del área mayor en el primer censo.
# @param major_pop2 Numérico. Población del área mayor en el segundo censo.
# @param major_pop_proj Vector numérico. Proyecciones del área mayor.
# @param target_years Vector numérico. Años objetivo.
# @param sub_names Vector de caracteres. Nombres/IDs de las subáreas.
# @param round_result Lógico. Redondear con corrección de rastrillo.
# @return Data frame con columnas: year, area, population, model.

# Function: methods_application
# -----------------------------------------------------------------------------
# @title Aplicación de Todos los Métodos de Proyección Subnacional
# @description Interfaz unificada que aplica todos los métodos disponibles
#   (exponencial, lineal, logístico con variantes de K) a un conjunto de
#   subáreas, restringiendo los resultados para que los totales de las subáreas
#   coincidan con las proyecciones del área mayor.
# @param sub_data Data frame con columnas: area, pop1, pop2.
# @param major_proj Data frame con columnas: year, population.
# @param year1 Numérico. Año del primer censo.
# @param year2 Numérico. Año del segundo censo.
# @param target_years Vector numérico. Años objetivo.
# @param k_factors Vector numérico. Factores K para el modelo logístico.
# @param include_exponential Lógico. Incluir método exponencial.
# @param include_linear Lógico. Incluir método lineal.
# @param round_result Lógico. Redondear resultados.
# @return Data frame con columnas: year, area, population, model.

# Function: diagnostic
# -----------------------------------------------------------------------------
# @title Análisis Diagnóstico de Resultados de Proyección
# @description Calcula estadísticas descriptivas y comparativas para uno o más
#   escenarios de proyección subnacional.
# @param proj_data Data frame con columnas: year, area, population, model.
# @param census_pop2 Vector numérico nombrado (opcional). Poblaciones censales
#   observadas en el año base.
# @param base_year Numérico. Año base para comparación.
# @param verbose Lógico. Imprimir resumen en consola.
# @return Lista con: totals, growth_rates, summary.

# Messages (R message/stop strings) — Spanish translations:
# -----------------------------------------------------------------------------
# "`pop1` and `pop2` must be numeric."
#   => "`pop1` y `pop2` deben ser numéricos."
# "`pop1` and `pop2` must be positive."
#   => "`pop1` y `pop2` deben ser positivos."
# "`date2` must be later than `date1`."
#   => "`date2` debe ser posterior a `date1`."
# "Major-area growth is zero; share-of-growth method is undefined."
#   => "El crecimiento del área mayor es cero; el método no está definido."
# "HTML table saved to: "
#   => "Tabla HTML guardada en: "
# "Diagnostic HTML saved to: "
#   => "HTML de diagnóstico guardado en: "
# "Analysis CSV saved to: "
#   => "CSV de análisis guardado en: "
